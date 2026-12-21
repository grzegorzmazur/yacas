// Mathematica's polynomial built-in functions for the Rubi engine; see
// yacas/rubipolynomial.h.

#include "yacas/rubipolynomial.h"

#include "yacas/lispatom.h"
#include "yacas/lispenvironment.h"
#include "yacas/lisperror.h"
#include "yacas/numbers.h"
#include "yacas/rubicanonical.h"
#include "yacas/rubieval.h"
#include "yacas/rubimatch.h"

#include <algorithm>
#include <cmath>
#include <functional>
#include <iterator>
#include <map>
#include <utility>

namespace {

using Args = std::vector<LispPtr>;
using Result = std::optional<LispPtr>;

// a multiplication may make at most this many terms
constexpr std::size_t MaxTerms = 200000;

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

class Polynomials {
public:
    Polynomials(LispEnvironment& env, RubiEvaluator& ev) : env_(env), ev_(ev) {}

    Result call(const std::string& f, const Args& xs);

private:
    // a variable form, base^unit: x is x^1
    struct Form {
        LispPtr base, unit;
    };

    LispPtr atom(const std::string& s) const { return LispPtr(LispAtom::New(env_, s)); }
    LispPtr make(const std::string& h, const Args& as) const
    {
        Args xs{atom(h)};
        xs.insert(xs.end(), as.begin(), as.end());
        return list(xs);
    }
    LispPtr eval(const std::string& h, const Args& as) { return ev_.Evaluate(make(h, as)); }
    LispPtr boolean(bool b) const { return LispPtr((b ? env_.iTrue : env_.iFalse)->Copy()); }
    bool isTrue(const LispPtr& e) const { return !e->SubList() && e->String() == env_.iTrue->String(); }

    const LispString* head(const LispPtr& e) const
    {
        const LispPtr* sub = e->SubList();
        return sub && *sub ? (*sub)->String() : nullptr;
    }
    bool is(const LispPtr& e, const char* h) const
    {
        const LispString* s = head(e);
        return s && *s == h;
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
    bool isZero(const LispPtr& e) const { return isInteger(e) && *e->String() == "0"; }
    bool isOne(const LispPtr& e) const { return isInteger(e) && *e->String() == "1"; }
    std::optional<long> smallInteger(const LispPtr& e) const
    {
        if (!isInteger(e) || e->String()->size() > 9)
            return std::nullopt;
        return std::stol(*e->String());
    }
    // a number with a minus sign: -2, -1/2, -0.5
    bool negativeNumber(const LispPtr& e) const
    {
        if (is(e, "Rational"))
            return negativeNumber(args(e)[0]);
        return !e->SubList() && e->Number(env_.Precision()) && (*e->String())[0] == '-';
    }
    // an exponent that puts its power into the denominator: -2, -n, -2*n
    bool negativeExponent(const LispPtr& e) const
    {
        if (is(e, "Times")) {
            const Args fs = args(e);
            return !fs.empty() && negativeNumber(fs[0]);
        }
        return negativeNumber(e);
    }

    bool occurs(const LispPtr& e, const LispPtr& v) const
    {
        if (RubiSame(e, v))
            return true;
        if (!e->SubList())
            return false;
        for (const LispPtr& x : args(e))
            if (occurs(x, v))
                return true;
        return false;
    }

    Args terms(const LispPtr& e) const
    {
        if (isZero(e))
            return {};
        return is(e, "Plus") ? args(e) : Args{e};
    }
    Args factors(const LispPtr& e) const { return is(e, "Times") ? args(e) : Args{e}; }

    Form form(const LispPtr& f)
    {
        if (is(f, "Power") && args(f).size() == 2)
            return {args(f)[0], args(f)[1]};
        return {f, atom("1")};
    }
    // the exponent k when factor is form^k
    Result power(const LispPtr& factor, const Form& F)
    {
        if (RubiSame(factor, F.base))
            return eval("Power", {F.unit, atom("-1")});
        if (is(factor, "Power") && args(factor).size() == 2 && RubiSame(args(factor)[0], F.base))
            return eval("Times", {args(factor)[1], make("Power", {F.unit, atom("-1")})});
        return std::nullopt;
    }
    // a term as c*form^k: {k, c}
    std::pair<LispPtr, LispPtr> split(const LispPtr& term, const Form& F)
    {
        Args ks, cs;
        for (const LispPtr& f : factors(term)) {
            if (auto k = power(f, F))
                ks.push_back(*k);
            else
                cs.push_back(f);
        }
        return {ks.empty() ? atom("0") : eval("Plus", ks), cs.empty() ? atom("1") : eval("Times", cs)};
    }
    // the terms of e expanded, in canonical order
    Args expanded(const LispPtr& e, const Form* F) { return terms(expand(e, F)); }
    LispPtr expand(const LispPtr& e, const Form* F);
    Args expandTerms(const LispPtr& e, const Form* F);
    Args multiply(const Args& a, const Args& b);

    Result coefficient(const LispPtr& u, const LispPtr& f, const LispPtr& n);
    std::optional<std::vector<std::pair<LispPtr, LispPtr>>> collect(const LispPtr& u, const LispPtr& f);
    Result exponent(const LispPtr& u, const LispPtr& f, const LispPtr* h);
    Result coefficientList(const LispPtr& u, const LispPtr& f);
    bool polynomialQ(const LispPtr& e, const Form& F);
    std::pair<LispPtr, LispPtr> fraction(const LispPtr& u);
    std::pair<LispPtr, LispPtr> together(const LispPtr& e);
    Result division(const LispPtr& u, const LispPtr& v, const LispPtr& x);
    Result apart(const LispPtr& u, const LispPtr& x);
    std::optional<LispPtr> variable(const LispPtr& u);
    LispPtr replace(const LispPtr& e, const LispPtr& x, const LispPtr& v) const
    {
        if (RubiSame(e, x))
            return v;
        if (!e->SubList())
            return e;
        Args ys;
        for (const LispPtr& y : elements(e))
            ys.push_back(replace(y, x, v));
        return list(ys);
    }
    LispPtr fractionOf(const LispPtr& u)
    {
        auto [n, d] = together(u);
        return isOne(d) ? n : eval("Times", {n, make("Power", {d, atom("-1")})});
    }

    LispEnvironment& env_;
    RubiEvaluator& ev_;
};

// ---------------------------------------------------------------- Expand

Args Polynomials::multiply(const Args& a, const Args& b)
{
    if (a.size() * b.size() > MaxTerms)
        throw LispErrGeneric("Rubi: Expand would make too many terms");
    Args products;
    for (const LispPtr& x : a)
        for (const LispPtr& y : b)
            products.push_back(isOne(x) ? y : isOne(y) ? x : eval("Times", {x, y}));
    // like terms combined; a single product stays whole, though it may be a
    // sum kept as it is (Expand(u, x) of a sum free of x)
    if (products.size() == 1)
        return products;
    return terms(eval("Plus", products));
}

Args Polynomials::expandTerms(const LispPtr& e, const Form* F)
{
    if (!e->SubList())
        return {e};
    auto sum = [&](const LispPtr& s) { return is(s, "Plus") && (!F || occurs(s, F->base)); };
    auto powerOfSum = [&](const LispPtr& p) -> std::optional<long> {
        if (!is(p, "Power") || args(p).size() != 2 || !sum(args(p)[0]))
            return std::nullopt;
        auto n = smallInteger(args(p)[1]);
        if (!n || *n < 2)
            return std::nullopt;
        return n;
    };
    auto power = [&](const LispPtr& base, long n) {
        Args b = expandTerms(base, F), r{atom("1")};
        for (; n > 0; n >>= 1) {
            if (n & 1)
                r = multiply(r, b);
            if (n > 1)
                b = multiply(b, b);
        }
        return r;
    };
    if (is(e, "Plus")) {
        Args out;
        for (const LispPtr& a : args(e))
            for (const LispPtr& t : expandTerms(a, F))
                out.push_back(t);
        return out;
    }
    if (is(e, "Times")) {
        Args ts{atom("1")};
        for (const LispPtr& a : args(e)) {
            if (sum(a))
                ts = multiply(ts, expandTerms(a, F));
            else if (auto n = powerOfSum(a))
                ts = multiply(ts, power(args(a)[0], *n));
            else
                ts = multiply(ts, {a});
        }
        return ts;
    }
    if (auto n = powerOfSum(e))
        return power(args(e)[0], *n);
    return {e};
}

LispPtr Polynomials::expand(const LispPtr& e, const Form* F)
{
    const Args ts = expandTerms(e, F);
    if (ts.empty())
        return atom("0");
    return ts.size() == 1 ? ts[0] : eval("Plus", ts);
}

// ---------------------------------------------- coefficients and exponents

// the exponents of form in u, each with its coefficient, in canonical order
// of the exponents
std::optional<std::vector<std::pair<LispPtr, LispPtr>>> Polynomials::collect(const LispPtr& u, const LispPtr& f)
{
    const Form F = form(f);
    std::vector<std::pair<LispPtr, Args>> by;
    for (const LispPtr& t : expanded(u, &F)) {
        auto [k, c] = split(t, F);
        auto it = std::find_if(by.begin(), by.end(), [&](const auto& p) { return RubiSame(p.first, k); });
        if (it == by.end())
            by.push_back({k, {c}});
        else
            it->second.push_back(c);
    }
    std::vector<std::pair<LispPtr, LispPtr>> out;
    for (const auto& [k, cs] : by)
        out.push_back({k, cs.size() == 1 ? cs[0] : eval("Plus", cs)});
    std::stable_sort(out.begin(), out.end(),
                     [&](const auto& a, const auto& b) { return RubiOrder(env_, a.first, b.first) < 0; });
    return out;
}

Result Polynomials::coefficient(const LispPtr& u, const LispPtr& f, const LispPtr& n)
{
    auto ks = collect(u, f);
    if (!ks)
        return std::nullopt;
    for (const auto& [k, c] : *ks)
        if (RubiSame(k, n))
            return c;
    return atom("0");
}

Result Polynomials::exponent(const LispPtr& u, const LispPtr& f, const LispPtr* h)
{
    auto ks = collect(u, f);
    if (!ks)
        return std::nullopt;
    if (ks->empty())
        return eval("Times", {atom("-1"), atom("Infinity")});
    Args es;
    for (const auto& kc : *ks)
        es.push_back(kc.first);
    if (h && is(*h, "List"))
        return make("List", es);
    if (h && !(*h)->SubList() && (*h)->String() && *(*h)->String() == "List")
        return make("List", es);
    return ev_.Call(h ? *h : atom("Max"), es);
}

Result Polynomials::coefficientList(const LispPtr& u, const LispPtr& f)
{
    auto ks = collect(u, f);
    if (!ks)
        return std::nullopt;
    if (ks->empty())
        return make("List", {});
    std::map<long, LispPtr> cs;
    long top = 0;
    for (const auto& [k, c] : *ks) {
        auto n = smallInteger(k);
        if (!n || *n < 0 || *n > 100000)
            return std::nullopt;
        cs[*n] = c;
        top = std::max(top, *n);
    }
    Args out;
    for (long i = 0; i <= top; ++i)
        out.push_back(cs.count(i) ? cs[i] : atom("0"));
    return make("List", out);
}

bool Polynomials::polynomialQ(const LispPtr& e, const Form& F)
{
    if (!occurs(e, F.base))
        return true;
    if (auto k = power(e, F)) {
        auto n = smallInteger(*k);
        return isInteger(*k) && (!n || *n >= 0) && !negativeNumber(*k);
    }
    if (is(e, "Plus") || is(e, "Times")) {
        for (const LispPtr& a : args(e))
            if (!polynomialQ(a, F))
                return false;
        return true;
    }
    if (is(e, "Power") && args(e).size() == 2) {
        const LispPtr n = args(e)[1];
        return isInteger(n) && !negativeNumber(n) && polynomialQ(args(e)[0], F);
    }
    return false;
}

// ------------------------------------------------- numerators, Together

// u as numerator/denominator, by the signs of exponents
std::pair<LispPtr, LispPtr> Polynomials::fraction(const LispPtr& u)
{
    Args nums, dens;
    for (const LispPtr& f : factors(u)) {
        if (is(f, "Rational") && args(f).size() == 2) {
            nums.push_back(args(f)[0]);
            dens.push_back(args(f)[1]);
        } else if (is(f, "Power") && args(f).size() == 2 && negativeExponent(args(f)[1])) {
            dens.push_back(eval("Power", {args(f)[0], make("Times", {atom("-1"), args(f)[1]})}));
        } else
            nums.push_back(f);
    }
    auto product = [&](const Args& xs) { return xs.empty() ? atom("1") : xs.size() == 1 ? xs[0] : eval("Times", xs); };
    return {product(nums), product(dens)};
}

std::pair<LispPtr, LispPtr> Polynomials::together(const LispPtr& e)
{
    if (!e->SubList() || is(e, "Rational") || is(e, "Complex"))
        return fraction(e);
    if (is(e, "Plus")) {
        std::vector<std::pair<LispPtr, LispPtr>> parts;
        bool fractions = false;
        for (const LispPtr& a : args(e)) {
            parts.push_back(together(a));
            fractions = fractions || !isOne(parts.back().second);
        }
        if (!fractions) {
            Args nums;
            for (const auto& p : parts)
                nums.push_back(p.first);
            return {eval("Plus", nums), atom("1")};
        }
        // the common denominator: each base with the largest exponent, and
        // the least common multiple of the numbers
        std::vector<std::pair<LispPtr, LispPtr>> bases;
        Args numbers;
        for (const auto& p : parts)
            for (const LispPtr& f : factors(p.second)) {
                if (isInteger(f)) {
                    numbers.push_back(f);
                    continue;
                }
                LispPtr b = f, k = atom("1");
                if (is(f, "Power") && args(f).size() == 2) {
                    b = args(f)[0];
                    k = args(f)[1];
                }
                auto it = std::find_if(bases.begin(), bases.end(), [&](const auto& q) { return RubiSame(q.first, b); });
                if (it == bases.end())
                    bases.push_back({b, k});
                else if (isTrue(ev_.Call(atom("Greater"), {k, it->second})))
                    it->second = k;
            }
        Args ds;
        if (!numbers.empty())
            ds.push_back(ev_.Call(atom("LCM"), numbers));
        for (const auto& [b, k] : bases)
            ds.push_back(eval("Power", {b, k}));
        const LispPtr d = ds.empty() ? atom("1") : eval("Times", ds);
        Args ns;
        for (const auto& [n, den] : parts)
            ns.push_back(eval("Times", {n, d, make("Power", {den, atom("-1")})}));
        return {expand(eval("Plus", ns), nullptr), d};
    }
    if (is(e, "Times")) {
        Args fs;
        for (const LispPtr& a : args(e)) {
            auto [n, d] = together(a);
            fs.push_back(n);
            fs.push_back(make("Power", {d, atom("-1")}));
        }
        // what is the same on both sides cancels in the product
        return fraction(eval("Times", fs));
    }
    if (is(e, "Power") && args(e).size() == 2) {
        const LispPtr k = args(e)[1];
        auto [n, d] = together(args(e)[0]);
        if (isInteger(k))
            return fraction(eval("Times", {make("Power", {n, k}), make("Power", {d, make("Times", {atom("-1"), k})})}));
        return fraction(eval("Power", {eval("Times", {n, make("Power", {d, atom("-1")})}), k}));
    }
    return {e, atom("1")};
}

// ---------------------------------------------------------------- division

Result Polynomials::division(const LispPtr& u, const LispPtr& v, const LispPtr& x)
{
    auto cu = collect(u, x);
    auto cv = collect(v, x);
    if (!cu || !cv || cv->empty())
        return std::nullopt;
    auto vector = [&](const std::vector<std::pair<LispPtr, LispPtr>>& cs) -> std::optional<Args> {
        long top = -1;
        std::map<long, LispPtr> m;
        for (const auto& [k, c] : cs) {
            auto n = smallInteger(k);
            if (!n || *n < 0 || *n > 10000)
                return std::nullopt;
            m[*n] = c;
            top = std::max(top, *n);
        }
        Args out;
        for (long i = 0; i <= top; ++i)
            out.push_back(m.count(i) ? m[i] : atom("0"));
        return out;
    };
    auto r = vector(*cu);
    auto w = vector(*cv);
    if (!r || !w)
        return std::nullopt;
    const long du = static_cast<long>(r->size()) - 1, dv = static_cast<long>(w->size()) - 1;
    Args q(static_cast<std::size_t>(std::max(0L, du - dv + 1)), atom("0"));
    const LispPtr inverse = make("Power", {(*w)[static_cast<std::size_t>(dv)], atom("-1")});
    for (long k = du; k >= dv; --k) {
        const LispPtr c = (*r)[static_cast<std::size_t>(k)];
        if (isZero(c))
            continue;
        const LispPtr qc = expand(eval("Times", {c, inverse}), nullptr);
        q[static_cast<std::size_t>(k - dv)] = qc;
        for (long j = 0; j < dv; ++j) {
            LispPtr& t = (*r)[static_cast<std::size_t>(k - dv + j)];
            t = expand(eval("Plus", {t, make("Times", {atom("-1"), qc, (*w)[static_cast<std::size_t>(j)]})}), nullptr);
        }
        (*r)[static_cast<std::size_t>(k)] = atom("0");
    }
    auto poly = [&](const Args& cs, long n) {
        Args ts;
        for (long i = 0; i < n && i < static_cast<long>(cs.size()); ++i)
            ts.push_back(make("Times", {cs[static_cast<std::size_t>(i)], make("Power", {x, atom(std::to_string(i))})}));
        return ts.empty() ? atom("0") : eval("Plus", ts);
    };
    return make("List", {poly(q, static_cast<long>(q.size())), poly(*r, dv)});
}

// ------------------------------------------------------------- partial fractions

// the variable Apart(u) decomposes in: the one symbol every factor of the
// denominator that is not a number has
std::optional<LispPtr> Polynomials::variable(const LispPtr& u)
{
    const LispPtr d = together(u).second;
    std::optional<std::vector<std::string>> common;
    for (const LispPtr& f : factors(d)) {
        if (isInteger(f))
            continue;
        std::vector<std::string> names;
        std::function<void(const LispPtr&)> scan = [&](const LispPtr& e) {
            if (!e->SubList()) {
                if (e->String() && !e->Number(env_.Precision()) && (*e->String())[0] != '"')
                    names.push_back(*e->String());
                return;
            }
            for (const LispPtr& y : args(e))
                scan(y);
        };
        scan(f);
        std::sort(names.begin(), names.end());
        names.erase(std::unique(names.begin(), names.end()), names.end());
        if (!common)
            common = names;
        else {
            std::vector<std::string> both;
            std::set_intersection(common->begin(), common->end(), names.begin(), names.end(), std::back_inserter(both));
            common = both;
        }
    }
    if (!common || common->size() != 1)
        return std::nullopt;
    return atom(common->front());
}

// partial fractions in x of a rational function whose denominator is a
// product of powers of linear factors in x; anything else as it is.
//
// The part of linear factor L = c0 + c1 x to the power k comes from the
// Taylor coefficients of u L^k at the root of L. Linear factors elsewhere,
// above or below, give theirs by the binomial series of (alpha + c t)^p,
// alpha the factor at the root: kept as one factor, such as (b c - a d)/b,
// it makes coefficients like Mathematica's.
Result Polynomials::apart(const LispPtr& u, const LispPtr& x)
{
    auto [num, den] = together(u);
    if (!occurs(den, x) || !polynomialQ(num, form(x)))
        return u;
    // linear factors with their exponents, the rest of the numerator, and
    // the constants
    struct Linear {
        LispPtr base;
        long power;
        LispPtr c0, c1;
    };
    std::vector<Linear> linears;
    Args constants, others;
    auto linear = [&](const LispPtr& f, long sign) -> bool {
        LispPtr b = f;
        long k = 1;
        if (is(f, "Power") && args(f).size() == 2) {
            auto m = smallInteger(args(f)[1]);
            if (!m || *m < 1)
                return false;
            b = args(f)[0];
            k = *m;
        }
        auto cs = collect(b, x);
        if (!cs)
            return false;
        for (const auto& [e, c] : *cs)
            if (!isZero(e) && !isOne(e))
                return false;
        linears.push_back({b, sign * k, *coefficient(b, x, atom("0")), *coefficient(b, x, atom("1"))});
        return true;
    };
    for (const LispPtr& f : factors(num)) {
        if (!occurs(f, x))
            constants.push_back(f);
        else if (!linear(f, 1))
            others.push_back(f);
    }
    for (const LispPtr& f : factors(den)) {
        if (!occurs(f, x))
            constants.push_back(make("Power", {f, atom("-1")}));
        else if (!linear(f, -1))
            return u;
    }
    const LispPtr scale = constants.empty() ? atom("1") : eval("Times", constants);
    const LispPtr other = others.empty() ? atom("1") : eval("Times", others);
    Args terms;

    // the polynomial part, when the numerator's degree is at least the
    // denominator's
    long up = 0, down = 0;
    for (const Linear& l : linears)
        (l.power > 0 ? up : down) += std::abs(l.power);
    auto otherDegree = smallInteger(*exponent(other, x, nullptr));
    if (!otherDegree)
        return u;
    if (up + *otherDegree >= down) {
        Args ns{other}, ds;
        for (const Linear& l : linears)
            (l.power > 0 ? ns : ds).push_back(make("Power", {l.base, atom(std::to_string(std::abs(l.power)))}));
        auto qr = division(expand(eval("Times", ns), nullptr), expand(eval("Times", ds), nullptr), x);
        if (!qr)
            return u;
        terms.push_back(eval("Times", {scale, args(*qr)[0]}));
    }

    auto binomial = [](long p, long m) {
        // C(p, m) for any integer p
        long double r = 1;
        for (long i = 1; i <= m; ++i)
            r = r * static_cast<long double>(p - i + 1) / static_cast<long double>(i);
        return static_cast<long long>(std::llround(r));
    };
    auto integer = [&](long long v) { return atom(std::to_string(v)); };
    auto product = [&](const Args& a, const Args& b, long order) {
        Args c;
        for (long m = 0; m < order; ++m) {
            Args sum;
            for (long l = 0; l <= m; ++l)
                sum.push_back(make("Times", {a[static_cast<std::size_t>(l)], b[static_cast<std::size_t>(m - l)]}));
            c.push_back(eval("Plus", sum));
        }
        return c;
    };
    for (std::size_t i = 0; i < linears.size(); ++i) {
        const Linear& L = linears[i];
        if (L.power > 0)
            continue;
        const long k = -L.power;
        const LispPtr root = fractionOf(eval("Times", {atom("-1"), L.c0, make("Power", {L.c1, atom("-1")})}));
        // Taylor coefficients at the root, x = root + t, to order k - 1, of
        // the other factors: polynomial ones by their coefficients
        Args h(static_cast<std::size_t>(k), atom("0"));
        h[0] = atom("1");
        if (!isOne(other)) {
            auto cs = collect(other, x);
            if (!cs)
                return u;
            Args s;
            for (long j = 0; j < k; ++j) {
                Args sum;
                for (const auto& [e, c] : *cs) {
                    auto m = smallInteger(e);
                    if (!m || *m < 0)
                        return u;
                    if (*m == j)
                        sum.push_back(c);
                    else if (*m > j)
                        sum.push_back(make("Times", {integer(binomial(*m, j)), c, make("Power", {root, integer(*m - j)})}));
                }
                s.push_back(sum.empty() ? atom("0") : fractionOf(eval("Plus", sum)));
            }
            h = s;
        }
        // linear ones by the binomial series
        for (std::size_t j = 0; j < linears.size(); ++j) {
            if (j == i)
                continue;
            const Linear& M = linears[j];
            const LispPtr alpha = fractionOf(ev_.Evaluate(replace(M.base, x, root)));
            if (isZero(alpha))
                return u;
            Args s;
            for (long m = 0; m < k; ++m)
                s.push_back(eval("Times", {integer(binomial(M.power, m)), make("Power", {M.c1, integer(m)}),
                                           make("Power", {alpha, integer(M.power - m)})}));
            h = product(h, s, k);
        }
        // h_j t^j/(c1^k t^k) with t = L/c1: h_j c1^-j / L^(k-j)
        for (long j = 0; j < k; ++j)
            terms.push_back(eval("Times", {scale, h[static_cast<std::size_t>(j)], make("Power", {L.c1, integer(-j)}),
                                           make("Power", {L.base, integer(j - k)})}));
    }
    return eval("Plus", terms);
}

// ------------------------------------------------------------------ calls

Result Polynomials::call(const std::string& f, const Args& xs)
{
    const std::size_t n = xs.size();
    if (f == "Expand" && (n == 1 || n == 2)) {
        if (n == 1)
            return expand(xs[0], nullptr);
        const Form F = form(xs[1]);
        return expand(xs[0], &F);
    }
    if (f == "Distribute" && (n == 1 || n == 3)) {
        const std::string g = n == 3 && xs[1]->String() ? std::string(*xs[1]->String()) : std::string("Plus");
        const std::string h = n == 3 && xs[2]->String() ? std::string(*xs[2]->String()) : std::string("Times");
        if (!is(xs[0], h.c_str()))
            return xs[0];
        std::vector<Args> choices{{}};
        for (const LispPtr& a : args(xs[0])) {
            const Args options = is(a, g.c_str()) ? args(a) : Args{a};
            std::vector<Args> next;
            for (const Args& c : choices)
                for (const LispPtr& o : options) {
                    next.push_back(c);
                    next.back().push_back(o);
                }
            if (next.size() > MaxTerms)
                throw LispErrGeneric("Rubi: Distribute would make too many terms");
            choices = std::move(next);
        }
        Args ts;
        for (const Args& c : choices)
            ts.push_back(eval(h, c));
        return eval(g, ts);
    }
    if (f == "Coefficient" && (n == 2 || n == 3))
        return coefficient(xs[0], xs[1], n == 3 ? xs[2] : atom("1"));
    if (f == "CoefficientList" && n == 2)
        return coefficientList(xs[0], xs[1]);
    if (f == "Exponent" && (n == 2 || n == 3))
        return exponent(xs[0], xs[1], n == 3 ? &xs[2] : nullptr);
    if (f == "PolynomialQ" && n == 2) {
        const Args vs = is(xs[1], "List") ? args(xs[1]) : Args{xs[1]};
        for (const LispPtr& v : vs)
            if (!polynomialQ(xs[0], form(v)))
                return boolean(false);
        return boolean(true);
    }
    if ((f == "Numerator" || f == "Denominator") && n == 1) {
        auto [num, den] = fraction(xs[0]);
        return f == "Numerator" ? num : den;
    }
    if (f == "Together" && n == 1) {
        auto [num, den] = together(xs[0]);
        return isOne(den) ? num : eval("Times", {num, make("Power", {den, atom("-1")})});
    }
    if ((f == "Simplify" || f == "FullSimplify") && n >= 1) {
        // the smallest of u, Expand(u) and Together(u) by leaf count; a
        // start on Mathematica's Simplify (#441)
        std::function<long(const LispPtr&)> leaves = [&](const LispPtr& e) -> long {
            if (!e->SubList())
                return 1;
            long c = 0;
            for (const LispPtr& y : elements(e))
                c += leaves(y);
            return c;
        };
        LispPtr best = xs[0];
        long size = leaves(best);
        for (const LispPtr& c : {expand(xs[0], nullptr), fractionOf(xs[0])}) {
            const long s = leaves(c);
            if (s < size) {
                best = c;
                size = s;
            }
        }
        return best;
    }
    if (f == "Apart" && (n == 1 || n == 2)) {
        auto x = n == 2 ? std::optional<LispPtr>(xs[1]) : variable(xs[0]);
        if (!x)
            return xs[0];
        return apart(xs[0], *x);
    }
    if ((f == "PolynomialQuotient" || f == "PolynomialRemainder" || f == "PolynomialQuotientRemainder") && n == 3) {
        auto qr = division(xs[0], xs[1], xs[2]);
        if (!qr || f == "PolynomialQuotientRemainder")
            return qr;
        return args(*qr)[f == "PolynomialQuotient" ? 0 : 1];
    }
    return std::nullopt;
}

} // namespace

std::optional<LispPtr> RubiPolynomial(LispEnvironment& aEnvironment, RubiEvaluator& aEvaluator, const std::string& f,
                                      const std::vector<LispPtr>& args)
{
    return Polynomials(aEnvironment, aEvaluator).call(f, args);
}
