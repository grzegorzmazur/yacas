// Mathematica's built-in functions for the Rubi engine; see
// yacas/rubibuiltins.h.

#include "yacas/rubibuiltins.h"

#include "yacas/lispatom.h"
#include "yacas/lispenvironment.h"
#include "yacas/lisperror.h"
#include "yacas/lispeval.h"
#include "yacas/numbers.h"
#include "yacas/rubieval.h"
#include "yacas/rubiform.h"
#include "yacas/rubimatch.h"
#include "yacas/rubinumeric.h"

#include <cmath>
#include <cstdio>
#include <functional>
#include <limits>
#include <map>
#include <string>
#include <string_view>
#include <unordered_map>

namespace {

using yacas::mp::ZZ;
using Args = std::vector<LispPtr>;
using R = long double;
using Result = std::optional<LispPtr>;

Args elements(const LispPtr& e)
{
    Args out;
    if (LispPtr* sub = e->SubList())
        for (LispIterator it(*sub); it.getObj(); ++it)
            out.push_back(*it);
    return out;
}

LispPtr list(const Args& xs)
{
    LispObject* first = xs.empty() ? nullptr : xs[0]->Copy();
    LispPtr* tail = first ? &first->Nixed() : nullptr;
    for (std::size_t i = 1; i < xs.size(); ++i) {
        *tail = xs[i]->Copy();
        tail = &(*tail)->Nixed();
    }
    return LispPtr(LispSubList::New(first));
}

// an exact rational, n/d with d > 0
struct Q {
    ZZ n, d;
};

int compare(const Q& a, const Q& b)
{
    ZZ l = a.n;
    l *= b.d;
    ZZ r = b.n;
    r *= a.d;
    return l < r ? -1 : (r < l ? 1 : 0);
}

class Builtins {
public:
    Builtins(LispEnvironment& env, RubiEvaluator& ev) : env_(env), ev_(ev) {}

    Result call(const std::string& f, const Args& xs);

private:
    // ------------------------------------------------------------ helpers

    LispPtr atom(const std::string& s) const { return LispPtr(LispAtom::New(env_, s)); }
    LispPtr boolean(bool b) const { return LispPtr((b ? env_.iTrue : env_.iFalse)->Copy()); }
    LispPtr make(const std::string& h, const Args& as) const
    {
        Args xs{atom(h)};
        xs.insert(xs.end(), as.begin(), as.end());
        return list(xs);
    }

    const LispString* head(const LispPtr& e) const
    {
        const LispPtr* sub = e->SubList();
        return sub && *sub ? (*sub)->String() : nullptr;
    }
    bool is(const LispPtr& e, const char* h, std::size_t n) const
    {
        const LispString* s = head(e);
        return s && *s == h && elements(e).size() == n + 1;
    }
    static Args args(const LispPtr& e)
    {
        Args xs = elements(e);
        if (!xs.empty())
            xs.erase(xs.begin());
        return xs;
    }

    bool isInteger(const LispPtr& e) const
    {
        if (e->SubList())
            return false;
        const BigNumber* b = e->Number(env_.Precision());
        return b && b->IsInt();
    }
    bool isFloat(const LispPtr& e) const
    {
        if (e->SubList())
            return false;
        const BigNumber* b = e->Number(env_.Precision());
        return b && !b->IsInt();
    }
    bool isRational(const LispPtr& e) const
    {
        if (!is(e, "Rational", 2))
            return false;
        const Args pq = args(e);
        return isInteger(pq[0]) && isInteger(pq[1]);
    }
    bool isReal(const LispPtr& e) const { return isInteger(e) || isFloat(e) || isRational(e); }
    bool isNumber(const LispPtr& e) const
    {
        if (isReal(e))
            return true;
        if (!is(e, "Complex", 2))
            return false;
        const Args ri = args(e);
        return isReal(ri[0]) && isReal(ri[1]);
    }
    // Rational and Complex numbers are atoms in Mathematica
    bool isAtom(const LispPtr& e) const { return !e->SubList() || isRational(e) || isNumber(e); }

    std::optional<Q> exact(const LispPtr& e) const
    {
        if (isInteger(e))
            return Q{ZZ(std::string_view(*e->String())), ZZ(1)};
        if (isRational(e)) {
            const Args pq = args(e);
            Q q{ZZ(std::string_view(*pq[0]->String())), ZZ(std::string_view(*pq[1]->String()))};
            if (q.d.is_zero())
                return std::nullopt;
            if (q.d.is_negative()) {
                q.n.neg();
                q.d.neg();
            }
            return q;
        }
        return std::nullopt;
    }

    bool isNumeric(const LispPtr& e) const
    {
        if (isNumber(e))
            return true;
        if (!e->SubList()) {
            const LispString* s = e->String();
            static const char* const constants[] = {"Pi", "E", "gamma", "Catalan", "GoldenRatio", "Degree"};
            for (const char* c : constants)
                if (s && *s == c)
                    return true;
            return false;
        }
        const LispString* h = head(e);
        static const char* const numericFunctions[] = {
            "Plus", "Times", "Power", "Rational", "Complex", "Ln", "Log", "Exp", "Sqrt", "Sin", "Cos", "Tan",
            "Cot", "Sec", "Csc", "ArcSin", "ArcCos", "ArcTan", "ArcCot", "ArcSec", "ArcCsc", "Sinh", "Cosh",
            "Tanh", "Coth", "Sech", "Csch", "ArcSinh", "ArcCosh", "ArcTanh", "ArcCoth", "ArcSech", "ArcCsch",
            "Abs", "Re", "Im", "Conjugate", "sin", "cos", "tan", "cot", "sec", "csc",
            // these don't change a value, so N(Together(Sqrt(2))) is a number
            "Together", "Simplify", "FullSimplify", "Expand", "Factor", "Cancel"};
        bool known = false;
        for (const char* f : numericFunctions)
            if (h && *h == f)
                known = true;
        if (!known)
            return false;
        for (const LispPtr& a : args(e))
            if (!isNumeric(a))
                return false;
        return true;
    }

    // the value of a numeric expression
    std::optional<RubiNumber> value(const LispPtr& e) const
    {
        if (!isNumeric(e))
            return std::nullopt;
        return RubiNumeric(env_, e, -1);
    }

    // a - b compared with 0: -1, 0, 1, or nothing when a or b is not a real
    // number or numeric expression or they are too close to tell
    std::optional<int> order(const LispPtr& a, const LispPtr& b) const
    {
        auto qa = exact(a);
        auto qb = exact(b);
        if (qa && qb)
            return compare(*qa, *qb);
        auto va = value(a);
        auto vb = value(b);
        if (!va || !vb)
            return std::nullopt;
        RubiNumber d{va->value - vb->value, va->error + vb->error};
        d.error += std::abs(d.value);
        // real numbers only
        RubiNumber im{std::complex<R>(d.value.imag()), d.error};
        if (RubiZeroValue(im) != RubiZero::Yes)
            return std::nullopt;
        RubiNumber re{std::complex<R>(d.value.real()), d.error};
        switch (RubiZeroValue(re)) {
        case RubiZero::Yes:
            return 0;
        case RubiZero::No:
            return d.value.real() < 0 ? -1 : 1;
        default:
            return std::nullopt;
        }
    }

    LispPtr floatAtom(R x) const
    {
        char buf[64];
        std::snprintf(buf, sizeof buf, "%.*Lg", std::numeric_limits<R>::digits10, x);
        std::string s(buf);
        std::string mantissa = s, exponent;
        if (const auto e = s.find('e'); e != std::string::npos) {
            mantissa = s.substr(0, e);
            exponent = s.substr(e + 1);
            if (!exponent.empty() && exponent[0] == '+')
                exponent.erase(0, 1);
        }
        if (mantissa.find('.') == std::string::npos)
            mantissa += ".0";
        return atom(exponent.empty() ? mantissa : mantissa + "e" + exponent);
    }

    // ------------------------------------------------------------ functions

    Result possibleZeroQ(const LispPtr& u);
    Result comparison(const std::string& f, const Args& xs);
    Result equal(const LispPtr& a, const LispPtr& b);
    Result numeric(const LispPtr& u);
    Result part(const LispPtr& u, const Args& is);
    Result reIm(const std::string& f, const LispPtr& u);
    bool freeQ(const LispPtr& u, const LispPtr& form);
    bool all(const Args& xs, const std::function<bool(const LispPtr&)>& p) const
    {
        if (xs.empty())
            return false;
        for (const LispPtr& x : xs)
            if (!p(x))
                return false;
        return true;
    }

    LispEnvironment& env_;
    RubiEvaluator& ev_;
};

Result Builtins::call(const std::string& f, const Args& xs)
{
    const std::size_t n = xs.size();
    if (f == "PossibleZeroQ" && n == 1)
        return possibleZeroQ(xs[0]);
    if ((f == "Quiet" || f == "Refine") && (n == 1 || n == 2))
        return xs[0];
    if (f == "Equal" && n == 2)
        return equal(xs[0], xs[1]);
    if (f == "Unequal" && n == 2) {
        Result r = equal(xs[0], xs[1]);
        if (r)
            return boolean((*r)->String() == env_.iFalse->String());
        return std::nullopt;
    }
    if ((f == "Greater" || f == "Less" || f == "GreaterEqual" || f == "LessEqual") && n >= 2)
        return comparison(f, xs);
    if (f == "IntegerQ" && n == 1)
        return boolean(isInteger(xs[0]));
    if (f == "NumberQ" && n == 1)
        return boolean(isNumber(xs[0]));
    if (f == "NumericQ" && n == 1)
        return boolean(isNumeric(xs[0]));
    if ((f == "EvenQ" || f == "OddQ") && n == 1) {
        if (!isInteger(xs[0]))
            return boolean(false);
        const std::string& s = *xs[0]->String();
        const bool even = (s.back() - '0') % 2 == 0;
        return boolean(even == (f == "EvenQ"));
    }
    if (f == "Head" && n == 1) {
        const LispPtr& u = xs[0];
        if (!u->SubList()) {
            if (isInteger(u))
                return atom("Integer");
            if (isFloat(u))
                return atom("Real");
            const LispString* s = u->String();
            return atom(s && !s->empty() && (*s)[0] == '"' ? "String" : "Symbol");
        }
        const Args es = elements(u);
        return es.empty() ? std::nullopt : Result(es[0]);
    }
    if (f == "N" && (n == 1 || n == 2))
        return numeric(xs[0]);
    if ((f == "Re" || f == "Im" || f == "Abs" || f == "Conjugate") && n == 1)
        return reIm(f, xs[0]);
    if (f == "FreeQ" && n == 2)
        return boolean(freeQ(xs[0], xs[1]));
    if (f == "Length" && n == 1)
        return atom(std::to_string(isAtom(xs[0]) ? 0 : args(xs[0]).size()));
    if ((f == "First" || f == "Last" || f == "Rest" || f == "Most") && n == 1) {
        if (isAtom(xs[0]))
            return std::nullopt;
        const Args es = elements(xs[0]);
        Args as(es.begin() + 1, es.end());
        if (as.empty())
            return std::nullopt;
        if (f == "First")
            return as.front();
        if (f == "Last")
            return as.back();
        if (f == "Rest")
            as.erase(as.begin());
        else
            as.pop_back();
        Args ys{es[0]};
        ys.insert(ys.end(), as.begin(), as.end());
        return ev_.Evaluate(list(ys));
    }
    if (f == "Part" && n >= 2)
        return part(xs[0], Args(xs.begin() + 1, xs.end()));
    // Rubi's own, where its definitions need what the engine doesn't have
    if (f == "IntegersQ")
        return boolean(all(xs, [&](const LispPtr& x) { return isInteger(x); }));
    if (f == "FractionQ")
        return boolean(all(xs, [&](const LispPtr& x) { return isRational(x); }));
    if (f == "RationalQ")
        return boolean(all(xs, [&](const LispPtr& x) { return isInteger(x) || isRational(x); }));
    if (f == "HalfIntegerQ")
        return boolean(all(xs, [&](const LispPtr& x) {
            auto q = exact(x);
            return isRational(x) && q && q->d == ZZ(2);
        }));
    return std::nullopt;
}

Result Builtins::possibleZeroQ(const LispPtr& u)
{
    if (auto q = exact(u))
        return boolean(q->n.is_zero());
    switch (RubiPossibleZero(env_, u)) {
    case RubiZero::Yes:
        return boolean(true);
    case RubiZero::No:
        return boolean(false);
    case RubiZero::Unknown:
        break;
    }
    // yacas's Simplify, when the numbers can't tell
    try {
        LispPtr y, r;
        FromRubiForm(env_, y, u);
        LispPtr c = make("Simplify", {y});
        env_.iEvaluator->Eval(env_, r, c);
        return boolean(!r->SubList() && r->String() && *r->String() == "0");
    } catch (const LispError&) {
        return boolean(false);
    }
}

Result Builtins::equal(const LispPtr& a, const LispPtr& b)
{
    if (RubiSame(a, b))
        return boolean(true);
    auto qa = exact(a);
    auto qb = exact(b);
    if (qa && qb)
        return boolean(compare(*qa, *qb) == 0);
    auto va = value(a);
    auto vb = value(b);
    if (!va || !vb)
        return std::nullopt;
    RubiNumber d{va->value - vb->value, va->error + vb->error};
    d.error += std::abs(d.value);
    switch (RubiZeroValue(d)) {
    case RubiZero::Yes:
        return boolean(true);
    case RubiZero::No:
        return boolean(false);
    default:
        return std::nullopt;
    }
}

Result Builtins::comparison(const std::string& f, const Args& xs)
{
    for (std::size_t i = 0; i + 1 < xs.size(); ++i) {
        const auto o = order(xs[i], xs[i + 1]);
        if (!o)
            return std::nullopt;
        const bool holds = f == "Greater" ? *o > 0 : f == "Less" ? *o < 0 : f == "GreaterEqual" ? *o >= 0 : *o <= 0;
        if (!holds)
            return boolean(false);
    }
    return boolean(true);
}

Result Builtins::numeric(const LispPtr& u)
{
    if (isFloat(u))
        return u;
    const auto v = value(u);
    if (!v)
        return u;
    const RubiNumber im{std::complex<R>(v->value.imag()), v->error};
    if (RubiZeroValue(im) == RubiZero::Yes)
        return floatAtom(v->value.real());
    return make("Complex", {floatAtom(v->value.real()), floatAtom(v->value.imag())});
}

Result Builtins::reIm(const std::string& f, const LispPtr& u)
{
    if (isReal(u)) {
        if (f == "Im")
            return atom("0");
        if (f == "Abs") {
            if (auto q = exact(u); q && q->n.is_negative())
                return ev_.Evaluate(make("Times", {atom("-1"), u}));
            if (isFloat(u) && (*u->String())[0] == '-')
                return atom(u->String()->substr(1));
        }
        return u;
    }
    if (!isNumber(u))
        return std::nullopt;
    const Args ri = args(u);
    if (f == "Re")
        return ri[0];
    if (f == "Im")
        return ri[1];
    if (f == "Conjugate")
        return ev_.Evaluate(make("Complex", {ri[0], make("Times", {atom("-1"), ri[1]})}));
    // Abs
    return ev_.Evaluate(make("Power", {make("Plus", {make("Power", {ri[0], atom("2")}), make("Power", {ri[1], atom("2")})}),
                                       make("Rational", {atom("1"), atom("2")})}));
}

Result Builtins::part(const LispPtr& u, const Args& is)
{
    LispPtr e = u;
    for (const LispPtr& i : is) {
        if (!isInteger(i) || i->String()->size() > 9 || isAtom(e))
            return std::nullopt;
        const Args es = elements(e);
        long k = std::stol(*i->String());
        if (k < 0)
            k += static_cast<long>(es.size());
        if (k < 0 || k >= static_cast<long>(es.size()))
            return std::nullopt;
        e = es[static_cast<std::size_t>(k)];
    }
    return e;
}

bool Builtins::freeQ(const LispPtr& u, const LispPtr& form)
{
    bool patterns = false;
    std::function<void(const LispPtr&)> scan = [&](const LispPtr& e) {
        const LispString* h = head(e);
        if (h && (*h == "Pattern" || *h == "Blank" || *h == "Optional" || *h == "BlankSequence"))
            patterns = true;
        for (const LispPtr& x : elements(e))
            scan(x);
    };
    scan(form);
    std::function<bool(const LispPtr&)> found = [&](const LispPtr& e) {
        if (patterns ? ev_.Match(form, e, [](const RubiMatcher::Bindings&) { return true; }) : RubiSame(form, e))
            return true;
        if (isAtom(e))
            return false;
        for (const LispPtr& x : elements(e))
            if (found(x))
                return true;
        return false;
    };
    return !found(u);
}

} // namespace

std::optional<LispPtr> RubiBuiltin(LispEnvironment& aEnvironment, RubiEvaluator& aEvaluator, const LispString* f,
                                   const std::vector<LispPtr>& args)
{
    // most calls are of functions that are not built in
    static const std::unordered_map<std::string, bool> names = [] {
        std::unordered_map<std::string, bool> m;
        for (const char* s : {"PossibleZeroQ", "Quiet", "Refine", "Equal", "Unequal", "Greater", "Less",
                              "GreaterEqual", "LessEqual", "IntegerQ", "NumberQ", "NumericQ", "EvenQ", "OddQ",
                              "Head", "N", "Re", "Im", "Abs", "Conjugate", "FreeQ", "Length", "First", "Last",
                              "Rest", "Most", "Part", "IntegersQ", "FractionQ", "RationalQ", "HalfIntegerQ"})
            m[s] = true;
        return m;
    }();
    if (!f || !names.count(*f))
        return std::nullopt;
    return Builtins(aEnvironment, aEvaluator).call(*f, args);
}
