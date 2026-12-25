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
#include "yacas/rubimpoly.h"

#include <algorithm>
#include <cmath>
#include <functional>
#include <iterator>
#include <map>
#include <numeric>
#include <string>
#include <tuple>
#include <unordered_map>
#include <utility>

namespace {

using Args = std::vector<LispPtr>;
using Result = std::optional<LispPtr>;

// a multiplication may make at most this many terms
constexpr std::size_t MaxTerms = 200000;

// the text of an expression, as the key of the results remembered
void key(const LispPtr& e, std::string& out)
{
    if (LispPtr* sub = e->SubList()) {
        out += '(';
        for (LispIterator it(*sub); it.getObj(); ++it) {
            key(*it, out);
            out += ' ';
        }
        out += ')';
    } else if (const LispString* s = e->String()) {
        out += *s;
    } else {
        out += "#" + std::to_string(reinterpret_cast<std::uintptr_t>(e.ptr()));
    }
}

// results of Simplify and of bringing over a common denominator, by the
// text of the expression: Rubi does them to the same subexpressions over
// and over (as UnifyTerms divides each term by each other and simplifies),
// and Simplify and Together do a sum's parts before the sum; Mathematica
// remembers Simplify's results too
struct Remembered {
    static constexpr std::size_t Max = 50000;
    std::unordered_map<std::string, LispPtr> simplified;
    std::unordered_map<std::string, std::pair<LispPtr, LispPtr>> together;
    // collect(u, f): the exponents of f in u with their coefficients
    std::unordered_map<std::string, std::vector<std::pair<LispPtr, LispPtr>>> collected;
};

Remembered& rememberedOf(LispEnvironment& env)
{
    static std::map<const LispEnvironment*, Remembered> remembered;
    return remembered[&env];
}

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
    // Apart(u) and Apart(u, x) (#616)
    Result apartCall(const Args& xs);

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
    std::vector<std::pair<LispPtr, LispPtr>> collectNew(const LispPtr& u, const LispPtr& f);
    Result exponent(const LispPtr& u, const LispPtr& f, const LispPtr* h);
    Result coefficientList(const LispPtr& u, const LispPtr& f);
    bool polynomialQ(const LispPtr& e, const Form& F);
    std::pair<LispPtr, LispPtr> fraction(const LispPtr& u);
    std::pair<LispPtr, LispPtr> together(const LispPtr& e);
    // together(e), e not brought together before
    std::pair<LispPtr, LispPtr> togetherNew(const LispPtr& e);
    Result division(const LispPtr& u, const LispPtr& v, const LispPtr& x);
    Result polynomialDivision(const LispPtr& u, const LispPtr& v, const LispPtr& x);
    std::optional<Args> coefficientsIn(const LispPtr& p, const LispPtr& x, long n);
    Result apart(const LispPtr& u, const LispPtr& x);
    Result apartGeneral(const LispPtr& num, const LispPtr& den, const LispPtr& x);
    Result apartInPowers(const LispPtr& u, const LispPtr& x);
    LispPtr normal(const LispPtr& e);
    std::optional<Args> coefficientsOf(const LispPtr& p, const LispPtr& x);
    void trim(Args& a);
    Args plus(const Args& a, const Args& b, bool minus);
    Args times(const Args& a, const Args& b);
    std::pair<Args, Args> quotientRemainder(Args a, const Args& b);
    std::optional<std::pair<Args, Args>> bezout(const Args& a, const Args& b);
    LispPtr polynomialOf(const Args& a, const LispPtr& x);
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

    // ------------------------------------------------ polynomials, #440
    // An expression as a polynomial in its kernels (what is not a sum, a
    // product, a positive integer power or a number) with integer
    // coefficients, over a positive integer denominator. Kernels are
    // independent variables, so what holds for these polynomials holds for
    // the expressions; I is a kernel (Complex(a, b) is a + b I), so some
    // common factors over the Gaussian rationals are missed.
    //
    // Powers b^(c t) of the same b and t, c positive rational numbers, are
    // powers of one kernel, b^(t/L) with L the least common multiple of the
    // denominators of the c, as in Mathematica, whose Factor(1 + 2 E^x +
    // E^(2 x)) is (1 + E^x)^2 (#539): E^(2 x) is (E^x)^2, alone too, and
    // E^x with E^(x/2) is (E^(x/2))^2.
    struct Kernels {
        Args list;
        // kernels that are powers of others: {kernel, index, power}
        std::vector<std::tuple<LispPtr, std::size_t, unsigned>> powers;
        std::size_t index(const LispPtr& k) const
        {
            for (std::size_t i = 0; i < list.size(); ++i)
                if (RubiSame(list[i], k))
                    return i;
            return list.size();
        }
    };
    // b^e as {b, c, t}, e = c t with c the numerical content of e, a
    // positive rational number {p, q}; none when e is a number or c is not
    // positive
    struct PowerOf {
        LispPtr base;
        long p, q;
        LispPtr t;
    };
    std::optional<PowerOf> powerOf(const LispPtr& k);
    std::optional<std::pair<long, long>> smallRational(const LispPtr& e) const;
    std::vector<std::tuple<LispPtr, LispPtr, unsigned>> mergePowers(Kernels& ks);
    struct Polynomial {
        RubiPoly p;
        yacas::mp::ZZ den;
    };
    void collectKernels(const LispPtr& e, Kernels& ks);
    Kernels kernels(const Args& es);
    std::optional<yacas::mp::ZZ> integer(const LispPtr& e) const;
    Polynomial polynomial(const LispPtr& e, const Kernels& ks);
    LispPtr expression(const RubiPoly& p, const yacas::mp::ZZ& den, const Kernels& ks);
    bool kernel(const LispPtr& e) const;
    Result polynomialGcd(const Args& xs);
    LispPtr cancel(const LispPtr& u);
    bool commonFactor(const LispPtr& num, const LispPtr& den, const LispPtr& x);
    LispPtr cancelled(const LispPtr& num, const LispPtr& den);
    LispPtr factoredDenominator(const LispPtr& den, const RubiPoly& g, const RubiPoly& dp, const Kernels& ks);
    Result discriminant(const LispPtr& u, const LispPtr& x);
    // the factors of a polynomial: {unit, {factor, power}, ...}
    std::pair<LispPtr, std::vector<std::pair<LispPtr, unsigned>>> factorList(const LispPtr& u, bool full);
    LispPtr factor(const LispPtr& u, bool full);
    LispPtr simplify(const LispPtr& u);
    // simplify(u), u not simplified before
    LispPtr simplifyNew(const LispPtr& u);
    // Log(r), r a positive rational number, as a sum of multiples of
    // logarithms of primes, when r is not 1 or a prime
    LispPtr logParts(const LispPtr& r);
    // u with such logarithms taken apart; null when there are none
    LispPtr logsExpanded(const LispPtr& u);
    // forms of u by Sin(w)^2 + Cos(w)^2 = 1 and Cosh(w)^2 - Sinh(w)^2 = 1
    // (#570), as Simplify's candidates
    Args pythagorean(const LispPtr& u);
    Args multipleAngles(const LispPtr& u);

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
    // in full, as a polynomial in the kernels: the same terms, without
    // canonicalizing each product on the way (#502)
    if (!F && e->SubList()) {
        const Kernels ks = kernels({e});
        // a sum to a power too high for a kernel to be expanded is left to
        // expandTerms
        bool high = false;
        for (const LispPtr& k : ks.list)
            if (is(k, "Power") && args(k).size() == 2 && is(args(k)[0], "Plus") && isInteger(args(k)[1]) &&
                args(k)[1]->String()->front() != '-')
                high = true;
        if (!high) {
            const Polynomial p = polynomial(e, ks);
            if (p.p.terms().size() > MaxTerms)
                throw LispErrGeneric("Rubi: Expand would make too many terms");
            return expression(p.p, p.den, ks);
        }
    }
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
    // remembered: Rubi's ExpandToSum asks for each coefficient of a
    // polynomial in turn, which expanded it each time (#529)
    std::string k;
    key(u, k);
    k += '\x01';
    key(f, k);
    auto& collected = rememberedOf(env_).collected;
    if (const auto m = collected.find(k); m != collected.end())
        return m->second;
    if (collected.size() >= Remembered::Max)
        collected.clear();
    auto out = collectNew(u, f);
    collected.emplace(std::move(k), out);
    return out;
}

std::vector<std::pair<LispPtr, LispPtr>> Polynomials::collectNew(const LispPtr& u, const LispPtr& f)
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
    std::string k;
    key(e, k);
    auto& together = rememberedOf(env_).together;
    if (const auto m = together.find(k); m != together.end())
        return m->second;
    if (together.size() >= Remembered::Max)
        together.clear();
    auto r = togetherNew(e);
    together.emplace(std::move(k), r);
    return r;
}

std::pair<LispPtr, LispPtr> Polynomials::togetherNew(const LispPtr& e)
{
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

// ------------------------------------------------------ polynomial GCDs

std::optional<yacas::mp::ZZ> Polynomials::integer(const LispPtr& e) const
{
    if (!isInteger(e))
        return std::nullopt;
    return yacas::mp::ZZ(std::string_view(*e->String()));
}

// whether e is a kernel: not a sum, product, positive integer power or
// exact number
bool Polynomials::kernel(const LispPtr& e) const
{
    if (!e->SubList())
        return !isInteger(e);
    if (is(e, "Plus") || is(e, "Times"))
        return false;
    if (is(e, "Rational") && args(e).size() == 2 && isInteger(args(e)[0]) && isInteger(args(e)[1]))
        return false;
    if (is(e, "Complex") && args(e).size() == 2) {
        for (const LispPtr& a : args(e))
            if (!isInteger(a) && !(is(a, "Rational") && args(a).size() == 2))
                return true;
        return false;
    }
    if (is(e, "Power") && args(e).size() == 2) {
        auto k = smallInteger(args(e)[1]);
        return !(k && *k > 0 && *k <= 64);
    }
    return true;
}

void Polynomials::collectKernels(const LispPtr& e, Kernels& ks)
{
    if (kernel(e)) {
        if (ks.index(e) == ks.list.size())
            ks.list.push_back(e);
        return;
    }
    if (is(e, "Complex")) {
        const LispPtr i = make("Complex", {atom("0"), atom("1")});
        if (ks.index(i) == ks.list.size())
            ks.list.push_back(i);
        return;
    }
    if (e->SubList())
        for (const LispPtr& a : is(e, "Power") ? Args{args(e)[0]} : args(e))
            collectKernels(a, ks);
}

// e as {p, q}, p/q in lowest terms, q > 0, both small
std::optional<std::pair<long, long>> Polynomials::smallRational(const LispPtr& e) const
{
    if (auto n = smallInteger(e))
        return std::make_pair(*n, 1L);
    if (is(e, "Rational") && args(e).size() == 2) {
        auto n = smallInteger(args(e)[0]), d = smallInteger(args(e)[1]);
        if (n && d && *d > 0)
            return std::make_pair(*n, *d);
    }
    return std::nullopt;
}

std::optional<Polynomials::PowerOf> Polynomials::powerOf(const LispPtr& k)
{
    if (!is(k, "Power") || args(k).size() != 2)
        return std::nullopt;
    const LispPtr b = args(k)[0], e = args(k)[1];
    // numerical exponents stay as they are: (-1)^(1/3) and (-1)^(2/3) are
    // separate kernels, as in Mathematica
    if ((!e->SubList() && e->Number(env_.Precision())) || is(e, "Rational") || is(e, "Complex"))
        return std::nullopt;
    // the numerical coefficient of a term and the rest of it
    auto split = [&](const LispPtr& u) -> std::optional<std::tuple<long, long, Args>> {
        if (auto c = smallRational(u))
            return std::make_tuple(c->first, c->second, Args{});
        if (is(u, "Times") && !args(u).empty())
            if (auto c = smallRational(args(u)[0])) {
                Args rest = args(u);
                rest.erase(rest.begin());
                return std::make_tuple(c->first, c->second, rest);
            }
        if (is(u, "Rational") || is(u, "Complex") || (!u->SubList() && u->Number(env_.Precision())))
            return std::nullopt;
        return std::make_tuple(1L, 1L, Args{u});
    };
    auto product = [&](const Args& fs) { return fs.size() == 1 ? fs[0] : make("Times", fs); };
    if (!is(e, "Plus")) {
        auto c = split(e);
        if (!c || std::get<0>(*c) <= 0)
            return std::nullopt;
        return PowerOf{b, std::get<0>(*c), std::get<1>(*c), product(std::get<2>(*c))};
    }
    // a sum's content: the gcd of the numerators over the lcm of the
    // denominators of its terms' coefficients
    long p = 0, q = 1;
    std::vector<std::tuple<long, long, Args>> terms;
    for (const LispPtr& u : args(e)) {
        auto c = split(u);
        if (!c)
            return std::nullopt;
        terms.push_back(*c);
        const long n = std::get<0>(*c), d = std::get<1>(*c);
        p = std::gcd(p, std::abs(n));
        q = std::lcm(q, d);
        if (q > 1000000)
            return std::nullopt;
    }
    if (p == 0)
        return std::nullopt;
    // content p/q' with q' = q / gcd: the coefficients n/d over p/q
    if (p == 1 && q == 1)
        return PowerOf{b, 1, 1, e};
    Args ts;
    for (const auto& [n, d, rest] : terms) {
        // (n/d) / (p/q) = n q / (d p), an integer
        const long m = n * (q / d) / p;
        Args fs{atom(std::to_string(m))};
        fs.insert(fs.end(), rest.begin(), rest.end());
        ts.push_back(eval("Times", fs));
    }
    const long g = std::gcd(p, q);
    return PowerOf{b, p / g, q / g, eval("Plus", ts)};
}

// the powers of one kernel in ks merged (see Kernels): taken out of the
// list, the kernels they are powers of put in; {kernel, of, power}
std::vector<std::tuple<LispPtr, LispPtr, unsigned>> Polynomials::mergePowers(Kernels& ks)
{
    struct Group {
        LispPtr base, t;
        long lcm = 1;
        std::vector<std::pair<std::size_t, PowerOf>> members;
    };
    std::vector<Group> groups;
    for (std::size_t i = 0; i < ks.list.size(); ++i) {
        auto po = powerOf(ks.list[i]);
        if (!po)
            continue;
        auto g = std::find_if(groups.begin(), groups.end(), [&](const Group& h) {
            return RubiSame(h.base, po->base) && RubiSame(h.t, po->t);
        });
        if (g == groups.end()) {
            groups.push_back(Group{po->base, po->t});
            g = groups.end() - 1;
        }
        g->lcm = std::lcm(g->lcm, po->q);
        g->members.emplace_back(i, *po);
    }
    std::vector<std::tuple<LispPtr, LispPtr, unsigned>> out;
    std::vector<bool> gone(ks.list.size(), false);
    Args added;
    for (const Group& g : groups) {
        // the members are the kernel to the powers c L, positive integers
        std::vector<unsigned> powers;
        bool small = g.lcm <= 64;
        for (const auto& member : g.members) {
            const long k = member.second.p * (g.lcm / member.second.q);
            small = small && k <= 64;
            powers.push_back(static_cast<unsigned>(k));
        }
        if (!small || (g.members.size() == 1 && powers[0] == 1))
            continue;
        // the kernel: a member to the power 1, else b^(t/L), distributed
        // over a sum as the members' exponents are
        LispPtr v;
        for (std::size_t j = 0; j < g.members.size(); ++j)
            if (powers[j] == 1)
                v = ks.list[g.members[j].first];
        if (!v) {
            const LispPtr r = make("Rational", {atom("1"), atom(std::to_string(g.lcm))});
            LispPtr e;
            if (is(g.t, "Plus")) {
                Args ts;
                for (const LispPtr& u : args(g.t))
                    ts.push_back(eval("Times", {r, u}));
                e = eval("Plus", ts);
            } else {
                e = eval("Times", {r, g.t});
            }
            v = eval("Power", {g.base, e});
            // b^(t/L) may be no such power after all (E^(Log(y)/2) is
            // Sqrt(y)): then the members stay kernels
            if (!kernel(v) || !powerOf(v))
                continue;
            added.push_back(v);
        }
        for (std::size_t j = 0; j < g.members.size(); ++j) {
            const std::size_t i = g.members[j].first;
            if (RubiSame(ks.list[i], v))
                continue;
            gone[i] = true;
            out.emplace_back(ks.list[i], v, powers[j]);
        }
    }
    Args list;
    for (std::size_t i = 0; i < ks.list.size(); ++i)
        if (!gone[i])
            list.push_back(ks.list[i]);
    for (const LispPtr& v : added)
        list.push_back(v);
    ks.list = list;
    return out;
}

// the kernels of es, the last in canonical order first: the polynomials'
// main variable, the one whose leading coefficient a GCD makes positive
Polynomials::Kernels Polynomials::kernels(const Args& es)
{
    Kernels ks;
    for (const LispPtr& e : es)
        collectKernels(e, ks);
    const auto powers = mergePowers(ks);
    std::stable_sort(ks.list.begin(), ks.list.end(),
                     [&](const LispPtr& a, const LispPtr& b) { return RubiOrder(env_, a, b) < 0; });
    for (const auto& [k, v, n] : powers)
        ks.powers.emplace_back(k, ks.index(v), n);
    return ks;
}

Polynomials::Polynomial Polynomials::polynomial(const LispPtr& e, const Kernels& ks)
{
    using yacas::mp::ZZ;
    const std::size_t n = ks.list.size();
    if (auto z = integer(e))
        return {RubiPoly::constant(n, *z), ZZ(1)};
    if (!kernel(e)) {
        if (is(e, "Rational"))
            return {RubiPoly::constant(n, *integer(args(e)[0])), *integer(args(e)[1])};
        if (is(e, "Complex")) {
            const Polynomial re = polynomial(args(e)[0], ks), im = polynomial(args(e)[1], ks);
            const RubiPoly i = RubiPoly::variable(n, ks.index(make("Complex", {atom("0"), atom("1")})));
            ZZ d = re.den;
            d *= im.den;
            return {re.p * im.den + im.p * re.den * i, d};
        }
        if (is(e, "Power")) {
            const Polynomial b = polynomial(args(e)[0], ks);
            const unsigned k = static_cast<unsigned>(*smallInteger(args(e)[1]));
            ZZ d = b.den;
            d.pow(k);
            return {b.p.pow(k), d};
        }
        const bool plus = is(e, "Plus");
        Polynomial r{RubiPoly::constant(n, ZZ(plus ? 0 : 1)), ZZ(1)};
        for (const LispPtr& a : args(e)) {
            const Polynomial t = polynomial(a, ks);
            if (plus) {
                // over the least common multiple of the denominators
                const ZZ g = yacas::mp::gcd(r.den, t.den);
                ZZ fr = t.den, ft = r.den;
                fr /= g;
                ft /= g;
                r.p = r.p * fr + t.p * ft;
                r.den *= fr;
            } else {
                r.p = r.p * t.p;
                r.den *= t.den;
            }
        }
        return r;
    }
    const std::size_t i = ks.index(e);
    if (i == n)
        for (const auto& [k, j, m] : ks.powers)
            if (RubiSame(k, e))
                return {RubiPoly::variable(n, j).pow(m), ZZ(1)};
    return {RubiPoly::variable(n, i), ZZ(1)};
}

LispPtr Polynomials::expression(const RubiPoly& p, const yacas::mp::ZZ& den, const Kernels& ks)
{
    Args ts;
    for (const auto& [m, c] : p.terms()) {
        Args fs{make("Rational", {atom(c.to_string()), atom(den.to_string())})};
        for (std::size_t i = 0; i < m.size(); ++i)
            if (m[i])
                fs.push_back(make("Power", {ks.list[i], atom(std::to_string(m[i]))}));
        ts.push_back(make("Times", fs));
    }
    return ts.empty() ? atom("0") : eval("Plus", ts);
}

// PolynomialGCD(p1, p2, ...): the gcd of the polynomials, their rational
// coefficients made integers
Result Polynomials::polynomialGcd(const Args& xs)
{
    const Kernels ks = kernels(xs);
    RubiPoly g(ks.list.size());
    for (const LispPtr& x : xs)
        g = RubiPoly::gcd(g, polynomial(x, ks).p);
    return expression(g, yacas::mp::ZZ(1), ks);
}

// Apart(u) and Apart(u, x): u's gcd in x cancelled first, as Mathematica's
// Apart does (#616). Only a gcd in x: cancelling factors free of x would only
// rewrite the linear ones, d + c d x as d (1 + c x) next to another d + c d x.
Result Polynomials::apartCall(const Args& xs)
{
    const auto x = xs.size() == 2 ? std::optional<LispPtr>(xs[1]) : variable(xs[0]);
    if (!x)
        return xs[0];
    if (auto r = apartInPowers(xs[0], *x))
        return r;
    const auto [num, den] = together(xs[0]);
    if (!commonFactor(num, den, *x))
        return apart(xs[0], *x);
    const LispPtr r = cancelled(num, den);
    return apart(r ? r : xs[0], *x);
}

// Apart in a kernel b^t, t not a number, when u has other powers b^(c t) of
// it, c rational: each as a power of a new symbol y standing for b^(t/L),
// L the least common multiple of the denominators of the c, so that
// x^(2 n) counts as (x^n)^2, as in Mathematica (#654; Factor does the same,
// #539). None when x is no such kernel or u has no other power of it.
Result Polynomials::apartInPowers(const LispPtr& u, const LispPtr& x)
{
    if (!is(x, "Power") || args(x).size() != 2)
        return std::nullopt;
    const LispPtr b = args(x)[0];
    const LispPtr t = args(x)[1];
    if ((!t->SubList() && t->Number(env_.Precision())) || is(t, "Rational") || is(t, "Complex"))
        return std::nullopt;
    // c for b^(c t)
    auto content = [&](const LispPtr& e) -> std::optional<std::pair<long, long>> {
        if (!is(e, "Power") || args(e).size() != 2 || !RubiSame(args(e)[0], b))
            return std::nullopt;
        return smallRational(eval("Times", {args(e)[1], make("Power", {t, atom("-1")})}));
    };
    long lcm = 1;
    bool other = false;
    std::function<void(const LispPtr&)> scan = [&](const LispPtr& e) {
        if (const auto c = content(e)) {
            lcm = std::lcm(lcm, c->second);
            other = other || c->first != c->second;
        } else if (e->SubList()) {
            for (const LispPtr& a : args(e))
                scan(a);
        }
    };
    scan(u);
    if (!other)
        return std::nullopt;
    const LispPtr y = ev_.Fresh("y");
    std::function<LispPtr(const LispPtr&)> substitute = [&](const LispPtr& e) {
        if (const auto c = content(e))
            return make("Power", {y, atom(std::to_string(c->first * (lcm / c->second)))});
        if (!e->SubList())
            return e;
        Args es;
        for (const LispPtr& a : elements(e))
            es.push_back(substitute(a));
        return list(es);
    };
    const Result r = apartCall({ev_.Evaluate(substitute(u)), y});
    if (!r)
        return std::nullopt;
    const LispPtr root = eval("Power", {b, eval("Times", {t, make("Rational", {atom("1"), atom(std::to_string(lcm))})})});
    return ev_.Evaluate(replace(*r, y, root));
}

// whether num and den have a polynomial gcd in which x occurs
bool Polynomials::commonFactor(const LispPtr& num, const LispPtr& den, const LispPtr& x)
{
    const Kernels ks = kernels({num, den});
    const std::size_t i = ks.index(x);
    return i < ks.list.size() && RubiPoly::gcd(polynomial(num, ks).p, polynomial(den, ks).p).has(i);
}

// num/den with their polynomial gcd cancelled; null when there is none
LispPtr Polynomials::cancelled(const LispPtr& num, const LispPtr& den)
{
    const Kernels ks = kernels({num, den});
    const Polynomial n = polynomial(num, ks), d = polynomial(den, ks);
    if (d.p.isZero())
        return LispPtr();
    const RubiPoly g = RubiPoly::gcd(n.p, d.p);
    if (g.isConstant() && g.constantTerm() == 1 && n.den == 1 && d.den == 1)
        return LispPtr();
    // (n.p/n.den)/(d.p/d.den) = (n.p/g * d.den)/(d.p/g * n.den)
    RubiPoly np = *n.p.divide(g) * d.den, dp = *d.p.divide(g) * n.den;
    // the numbers that are left: their gcd too, and a positive denominator
    yacas::mp::ZZ c = yacas::mp::gcd(np.content(), dp.content());
    if (dp.leadingCoefficient().is_negative())
        c.neg();
    if (!c.is_zero()) {
        np = *np.divide(c);
        dp = *dp.divide(c);
    }
    const LispPtr nn = expression(np, yacas::mp::ZZ(1), ks), dd = factoredDenominator(den, g, dp, ks);
    return isOne(dd) ? nn : eval("Times", {nn, make("Power", {dd, atom("-1")})});
}

// dp, which is den over g times a number, as a number times den's factors
// with g divided out of them: Mathematica's Together and Cancel keep a
// denominator's factors (#502); dp expanded when that doesn't work out
LispPtr Polynomials::factoredDenominator(const LispPtr& den, const RubiPoly& g, const RubiPoly& dp, const Kernels& ks)
{
    using yacas::mp::ZZ;
    RubiPoly rest = g;
    Args fs;
    for (const LispPtr& f : factors(den)) {
        LispPtr base = f;
        long k = 1;
        if (is(f, "Power") && args(f).size() == 2)
            if (auto m = smallInteger(args(f)[1]); m && *m > 0) {
                base = args(f)[0];
                k = *m;
            }
        Polynomial F = polynomial(base, ks);
        if (F.p.isConstant())
            continue;
        // numbers go to the coefficient: the factor's primitive part
        if (const ZZ c = F.p.content(); F.den != 1 || c != 1) {
            F = {*F.p.divide(c), ZZ(1)};
            base = expression(F.p, ZZ(1), ks);
        }
        // g divides the product of the factors: out of one copy at a time
        while (k > 0 && !rest.isConstant()) {
            const RubiPoly h = RubiPoly::gcd(rest, F.p);
            if (h.isConstant())
                break;
            rest = *rest.divide(h);
            fs.push_back(expression(*F.p.divide(h), F.den, ks));
            --k;
        }
        if (k > 0)
            fs.push_back(k == 1 ? base : make("Power", {base, atom(std::to_string(k))}));
    }
    const LispPtr product = fs.empty() ? atom("1") : eval("Times", fs);
    const Polynomial P = polynomial(product, ks);
    if (!rest.isConstant() || P.p.isZero())
        return expression(dp, ZZ(1), ks);
    // dp = r product, r = lc(dp) P.den / lc(P.p), when they are proportional
    const ZZ a = dp.leadingCoefficient(), b = P.p.leadingCoefficient();
    if (!(dp * b - P.p * a).isZero())
        return expression(dp, ZZ(1), ks);
    ZZ rn = a;
    rn *= P.den;
    return eval("Times", {eval("Rational", {atom(rn.to_string()), atom(b.to_string())}), product});
}

// Cancel(u): in each term, the gcd of numerator and denominator cancelled
LispPtr Polynomials::cancel(const LispPtr& u)
{
    if (is(u, "Plus")) {
        Args ts;
        for (const LispPtr& t : args(u))
            ts.push_back(cancel(t));
        return eval("Plus", ts);
    }
    auto [num, den] = fraction(u);
    if (isOne(den))
        return u;
    const LispPtr r = cancelled(num, den);
    return r ? r : u;
}

// Discriminant(u, x), u a polynomial in x
Result Polynomials::discriminant(const LispPtr& u, const LispPtr& x)
{
    if (!polynomialQ(u, form(x)))
        return std::nullopt;
    const LispPtr e = expand(u, nullptr);
    Kernels ks = kernels({e});
    const std::size_t v = ks.index(x);
    if (v == ks.list.size())
        return std::nullopt;
    const Polynomial p = polynomial(e, ks);
    const int d = p.p.degree(v);
    auto r = p.p.discriminant(v);
    if (!r)
        return std::nullopt;
    // Discriminant(c u, x) is c^(2 d - 2) Discriminant(u, x)
    yacas::mp::ZZ den = p.den;
    den.pow(static_cast<unsigned>(2 * d - 2));
    return expression(*r, den, ks);
}

// a polynomial as {unit, {factor, power}, ...}: square-free factors, those
// in one variable split by their rational roots too when full
std::pair<LispPtr, std::vector<std::pair<LispPtr, unsigned>>> Polynomials::factorList(const LispPtr& u, bool full)
{
    const Kernels ks = kernels({u});
    const Polynomial p = polynomial(u, ks);
    const RubiPoly::Factors fs = full ? p.p.factor() : p.p.squareFree();
    std::vector<std::pair<LispPtr, unsigned>> out;
    for (const auto& [f, k] : fs.factors)
        out.push_back({expression(f, yacas::mp::ZZ(1), ks), k});
    return {eval("Rational", {atom(fs.unit.to_string()), atom(p.den.to_string())}), out};
}

// Factor(u) (full) or FactorSquareFree(u): over a common denominator, the
// factors of numerator and denominator; u itself when nothing factors
LispPtr Polynomials::factor(const LispPtr& u, bool full)
{
    auto [num, den] = together(u);
    bool cancels = false;
    if (!isOne(den))
        if (const LispPtr c = cancelled(num, den)) {
            auto nd = fraction(c);
            num = nd.first;
            den = nd.second;
            cancels = true;
        }
    std::size_t parts = 0;
    Args fs;
    for (int side = 0; side < 2; ++side) {
        auto [unit, factors] = factorList(expand(side ? den : num, nullptr), full);
        if (!isOne(unit))
            ++parts;
        fs.push_back(side ? make("Power", {unit, atom("-1")}) : unit);
        for (const auto& [f, k] : factors) {
            ++parts;
            const long e = side ? -static_cast<long>(k) : static_cast<long>(k);
            fs.push_back(make("Power", {f, atom(std::to_string(e))}));
            if (k > 1)
                ++parts;
        }
    }
    if (parts <= 1 && isOne(den))
        return cancels ? num : u;
    return eval("Times", fs);
}

// --------------------------------------------------------------- Simplify

namespace {

long leafCount(const LispPtr& e)
{
    if (!e->SubList())
        return 1;
    long c = 0;
    for (const LispPtr& y : elements(e))
        c += leafCount(y);
    return c;
}

// beyond this many leaves Simplify doesn't factor
constexpr long MaxFactorLeaves = 400;

} // namespace

// Simplify(u), a start on Mathematica's (#504): bottom up, each
// subexpression replaced by the smallest of it, Expand, Together and Factor
// of it, and its forms by Sin^2 + Cos^2 = 1 and Cosh^2 - Sinh^2 = 1 (#570),
// by leaf count (Mathematica's default complexity), the first of equals
LispPtr Polynomials::simplify(const LispPtr& u)
{
    if (!u->SubList() || is(u, "Rational") || is(u, "Complex"))
        return u;
    // a product of powers of atoms is as simple as it gets
    std::function<bool(const LispPtr&)> monomial = [&](const LispPtr& e) {
        if (!e->SubList() || is(e, "Rational") || is(e, "Complex"))
            return true;
        if (is(e, "Times")) {
            for (const LispPtr& f : args(e))
                if (!monomial(f))
                    return false;
            return true;
        }
        return is(e, "Power") && !args(e)[0]->SubList() && !args(e)[1]->SubList();
    };
    if (monomial(u))
        return u;
    std::string k;
    key(u, k);
    auto& simplified = rememberedOf(env_).simplified;
    if (const auto m = simplified.find(k); m != simplified.end())
        return m->second;
    if (simplified.size() >= Remembered::Max)
        simplified.clear();
    const LispPtr r = simplifyNew(u);
    simplified.emplace(std::move(k), r);
    return r;
}

LispPtr Polynomials::simplifyNew(const LispPtr& u)
{
    Args es = elements(u);
    bool changed = false;
    for (std::size_t i = 1; i < es.size(); ++i) {
        LispPtr s = simplify(es[i]);
        if (!RubiSame(s, es[i])) {
            es[i] = s;
            changed = true;
        }
    }
    const LispPtr v = changed ? ev_.Evaluate(list(es)) : u;
    if (!v->SubList())
        return v;
    LispPtr best = v;
    long size = leafCount(v);
    auto consider = [&](const LispPtr& c) {
        const long s = leafCount(c);
        if (s < size) {
            best = c;
            size = s;
        }
    };
    consider(expand(v, nullptr));
    consider(fractionOf(v));
    if (leafCount(v) <= MaxFactorLeaves)
        consider(factor(v, true));
    if (const LispPtr w = logsExpanded(v))
        consider(w);
    for (const LispPtr& c : pythagorean(v))
        consider(c);
    for (const LispPtr& c : multipleAngles(v))
        consider(c);
    return best;
}

LispPtr Polynomials::logParts(const LispPtr& r)
{
    std::optional<long> n, d = 1;
    if (isInteger(r)) {
        n = smallInteger(r);
    } else if (is(r, "Rational") && args(r).size() == 2) {
        n = smallInteger(args(r)[0]);
        d = smallInteger(args(r)[1]);
    }
    // up to 10^9: trial division up to 31623
    if (!n || !d || *n <= 0 || *d <= 0)
        return LispPtr();
    std::map<long, long> powers;
    auto factor = [&](long m, long sign) {
        for (long p = 2; p * p <= m; p += p == 2 ? 1 : 2)
            while (m % p == 0) {
                powers[p] += sign;
                m /= p;
            }
        if (m > 1)
            powers[m] += sign;
    };
    factor(*n, 1);
    factor(*d, -1);
    if (powers.empty() || (powers.size() == 1 && powers.begin()->second == 1))
        return LispPtr();
    Args ts;
    for (const auto& [p, k] : powers)
        ts.push_back(make("Times", {atom(std::to_string(k)), make("Ln", {atom(std::to_string(p))})}));
    return make("Plus", ts);
}

// Mathematica's Simplify takes logarithms of numbers apart where that is
// simpler: Log(4)/Log(2) is 2 (#544)
LispPtr Polynomials::logsExpanded(const LispPtr& u)
{
    bool changed = false;
    std::function<LispPtr(const LispPtr&)> walk = [&](const LispPtr& e) -> LispPtr {
        if (!e->SubList())
            return e;
        if (is(e, "Ln") && args(e).size() == 1) {
            if (const LispPtr parts = logParts(args(e)[0])) {
                changed = true;
                return parts;
            }
            return e;
        }
        Args es = elements(e);
        bool any = false;
        for (std::size_t i = 1; i < es.size(); ++i) {
            const LispPtr w = walk(es[i]);
            if (w.ptr() != es[i].ptr()) {
                es[i] = w;
                any = true;
            }
        }
        return any ? list(es) : e;
    };
    const LispPtr w = walk(u);
    return changed ? ev_.Evaluate(w) : LispPtr();
}

// u with the even powers of Sin and Cosh written in Cos and Sinh, and u with
// those of Cos and Sinh written in Sin and Cosh, each as it is, expanded and
// over a common denominator; none when u has no such powers (#570)
Args Polynomials::pythagorean(const LispPtr& u)
{
    // F(w)^2 is c + s*G(w)^2
    struct Swap {
        const char* f;
        const char* g;
        int c, s;
    };
    static const Swap swaps[2][2] = {{{"Sin", "Cos", 1, -1}, {"Cosh", "Sinh", 1, 1}},
                                     {{"Cos", "Sin", 1, -1}, {"Sinh", "Cosh", -1, 1}}};
    Args out;
    for (const auto& set : swaps) {
        bool found = false;
        std::function<LispPtr(const LispPtr&)> walk = [&](const LispPtr& e) -> LispPtr {
            if (!e->SubList())
                return e;
            if (is(e, "Power") && args(e).size() == 2) {
                const Args be = args(e);
                const auto n = smallInteger(be[1]);
                if (n && *n != 0 && *n % 2 == 0 && *n >= -1000 && *n <= 1000) {
                    for (const Swap& s : set) {
                        if (is(be[0], s.f) && args(be[0]).size() == 1) {
                            found = true;
                            const LispPtr g2 = make("Power", {make(s.g, args(be[0])), atom("2")});
                            const LispPtr sum = make("Plus", {atom(std::to_string(s.c)), make("Times", {atom(std::to_string(s.s)), g2})});
                            return make("Power", {sum, atom(std::to_string(*n / 2))});
                        }
                    }
                }
            }
            Args es = elements(e);
            for (std::size_t i = 1; i < es.size(); ++i)
                es[i] = walk(es[i]);
            return list(es);
        };
        const LispPtr r = walk(u);
        if (!found)
            continue;
        const LispPtr v = ev_.Evaluate(r);
        out.push_back(v);
        out.push_back(expand(v, nullptr));
        out.push_back(fractionOf(v));
    }
    return out;
}

// u with its trig functions of multiple angles expanded, over a common
// denominator, as it is and with the even powers swapped as pythagorean()
// does, when u has a trig function of k z and one of z, k an integer other
// than 0, 1 and -1: Mathematica's Simplify gives 1/2 for Csc(2 x) Sin(x)
// Cos(x) and Cos(x) for Sin(x) Sin(2 x)/(1 - Cos(2 x)) (#657); none
// otherwise
Args Polynomials::multipleAngles(const LispPtr& u)
{
    static const char* const trig[] = {"Sin",  "Cos",  "Tan",  "Cot",  "Sec",  "Csc",
                                       "Sinh", "Cosh", "Tanh", "Coth", "Sech", "Csch"};
    Args angles;
    std::function<void(const LispPtr&)> scan = [&](const LispPtr& e) {
        if (!e->SubList())
            return;
        const Args as = args(e);
        if (as.size() == 1 && std::any_of(std::begin(trig), std::end(trig), [&](const char* f) { return is(e, f); }) &&
            std::none_of(angles.begin(), angles.end(), [&](const LispPtr& a) { return RubiSame(a, as[0]); }))
            angles.push_back(as[0]);
        for (const LispPtr& a : as)
            scan(a);
    };
    scan(u);
    bool multiple = false;
    for (std::size_t i = 0; i < angles.size() && !multiple; ++i)
        for (std::size_t j = 0; j < angles.size() && !multiple; ++j) {
            if (i == j)
                continue;
            const auto k = smallInteger(eval("Times", {angles[i], make("Power", {angles[j], atom("-1")})}));
            multiple = k && *k != 0 && *k != 1 && *k != -1;
        }
    if (!multiple)
        return {};
    const LispPtr w = fractionOf(eval("TrigExpand", {u}));
    Args out{w};
    for (const LispPtr& c : pythagorean(w))
        out.push_back(c);
    return out;
}

// ---------------------------------------------------------------- division

Result Polynomials::polynomialDivision(const LispPtr& u, const LispPtr& v, const LispPtr& x)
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

// the coefficients of p, a polynomial in x of degree below n, by power
std::optional<Args> Polynomials::coefficientsIn(const LispPtr& p, const LispPtr& x, long n)
{
    auto cs = collect(p, x);
    if (!cs)
        return std::nullopt;
    Args out(static_cast<std::size_t>(n), atom("0"));
    for (const auto& [e, c] : *cs) {
        auto k = smallInteger(e);
        if (!k || *k < 0 || *k >= n)
            return std::nullopt;
        out[static_cast<std::size_t>(*k)] = c;
    }
    return out;
}

// {quotient, remainder} of u by v in x. For a rational function u = N/D, D
// depending on x and prime to v, as Mathematica's PolynomialQuotientRemainder
// does it: the remainder is the polynomial r of degree below v's with
// N - r D a multiple of v (r = N/D modulo v), and the quotient (u - r)/v.
// Rubi's rules for P(x) (d + e x)^m (a + c x^2)^p with m < 0 count on it.
Result Polynomials::division(const LispPtr& u, const LispPtr& v, const LispPtr& x)
{
    auto [num, den] = together(u);
    if (isOne(den) || !occurs(den, x))
        return polynomialDivision(u, v, x);
    auto e = exponent(v, x, nullptr);
    auto n = e ? smallInteger(*e) : std::nullopt;
    if (!n || *n < 1 || *n > 8)
        return std::nullopt;
    const std::size_t m = static_cast<std::size_t>(*n);
    auto remainder = [&](const LispPtr& p) -> std::optional<Args> {
        auto qr = polynomialDivision(expand(p, nullptr), v, x);
        if (!qr)
            return std::nullopt;
        return coefficientsIn(args(*qr)[1], x, *n);
    };
    // r = sum r_j x^j: sum r_j (D x^j mod v) = N mod v, a linear system
    auto b = remainder(num);
    if (!b)
        return std::nullopt;
    std::vector<Args> a(m, Args(m + 1, atom("0")));
    for (std::size_t j = 0; j < m; ++j) {
        auto c = remainder(eval("Times", {den, make("Power", {x, atom(std::to_string(j))})}));
        if (!c)
            return std::nullopt;
        for (std::size_t i = 0; i < m; ++i)
            a[i][j] = (*c)[i];
    }
    for (std::size_t i = 0; i < m; ++i)
        a[i][m] = (*b)[i];
    // Gaussian elimination, simplifying as it goes
    for (std::size_t c = 0; c < m; ++c) {
        std::size_t p = c;
        while (p < m && isZero(fractionOf(a[p][c])))
            ++p;
        if (p == m)
            return std::nullopt;
        std::swap(a[p], a[c]);
        for (std::size_t i = 0; i < m; ++i) {
            if (i == c || isZero(a[i][c]))
                continue;
            const LispPtr f = fractionOf(eval("Times", {a[i][c], make("Power", {a[c][c], atom("-1")})}));
            for (std::size_t j = c; j <= m; ++j)
                a[i][j] = fractionOf(eval("Plus", {a[i][j], make("Times", {atom("-1"), f, a[c][j]})}));
        }
    }
    Args ts;
    for (std::size_t j = 0; j < m; ++j)
        ts.push_back(make("Times", {fractionOf(eval("Times", {a[j][m], make("Power", {a[j][j], atom("-1")})})),
                                    make("Power", {x, atom(std::to_string(j))})}));
    const LispPtr r = eval("Plus", ts);
    auto qr = polynomialDivision(expand(eval("Plus", {num, make("Times", {atom("-1"), r, den})}), nullptr), v, x);
    if (!qr)
        return std::nullopt;
    const LispPtr q = eval("Times", {args(*qr)[0], make("Power", {den, atom("-1")})});
    return make("List", {q, r});
}

// ------------------------------------------------------------- partial fractions

// the variable Apart(u) decomposes in: the last of its denominator's
// variables in canonical order (#642). Mathematica's Variables: inside sums,
// products and powers with rational exponents only; anything else that is
// not a number, x^n with a symbolic n for one, is a variable as a whole.
// Mathematica seems to decompose in the last of them: x for (a + b x)(c + d x),
// x^n for (a + b x^n)(c + d x^n) (SmartApart on Rubi's symbolic powers, #523),
// and x for g^2 (f + g x), which the one symbol every factor has, g, made a
// decomposition in g (7.1.5 #37 cycled)
std::optional<LispPtr> Polynomials::variable(const LispPtr& u)
{
    const LispPtr d = together(u).second;
    Args vs;
    std::function<void(const LispPtr&)> scan = [&](const LispPtr& e) {
        if ((!e->SubList() && e->Number(env_.Precision())) || is(e, "Rational") || is(e, "Complex"))
            return;
        if (is(e, "Plus") || is(e, "Times")) {
            for (const LispPtr& y : args(e))
                scan(y);
            return;
        }
        if (is(e, "Power") && args(e).size() == 2 && (isInteger(args(e)[1]) || is(args(e)[1], "Rational"))) {
            scan(args(e)[0]);
            return;
        }
        if (!e->SubList() && (!e->String() || (*e->String())[0] == '"'))
            return;
        if (std::none_of(vs.begin(), vs.end(), [&](const LispPtr& v) { return RubiSame(v, e); }))
            vs.push_back(e);
    };
    scan(d);
    if (vs.empty())
        return std::nullopt;
    LispPtr last = vs[0];
    for (const LispPtr& v : vs)
        if (RubiOrder(env_, v, last) > 0)
            last = v;
    return last;
}

// --- polynomials in x whose coefficients are rational functions of the
// other symbols, as their coefficients from the constant one up (#507)

// e over a common denominator, its gcd cancelled: Together's form, 0 when
// e is zero
LispPtr Polynomials::normal(const LispPtr& e)
{
    auto [n, d] = together(e);
    if (isOne(d))
        return n;
    if (const LispPtr r = cancelled(n, d))
        return r;
    return eval("Times", {n, make("Power", {d, atom("-1")})});
}

std::optional<Args> Polynomials::coefficientsOf(const LispPtr& p, const LispPtr& x)
{
    auto cs = collect(p, x);
    if (!cs)
        return std::nullopt;
    Args out;
    for (const auto& [e, c] : *cs) {
        auto m = smallInteger(e);
        if (!m || *m < 0 || *m > 1000)
            return std::nullopt;
        if (out.size() <= static_cast<std::size_t>(*m))
            out.resize(static_cast<std::size_t>(*m) + 1, atom("0"));
        out[static_cast<std::size_t>(*m)] = normal(eval("Plus", {out[static_cast<std::size_t>(*m)], c}));
    }
    trim(out);
    return out;
}

// zeros at the top go, also a coefficient that is zero once expanded: the
// coefficients are Together's forms, and Together leaves a sum without
// denominators as it is, such as a (b - c) - a b + a c (#525)
void Polynomials::trim(Args& a)
{
    while (!a.empty() && (isZero(a.back()) ||
                          ((is(a.back(), "Plus") || is(a.back(), "Times")) && isZero(expand(a.back(), nullptr)))))
        a.pop_back();
}

Args Polynomials::plus(const Args& a, const Args& b, bool minus)
{
    Args c(std::max(a.size(), b.size()), atom("0"));
    for (std::size_t i = 0; i < c.size(); ++i) {
        const LispPtr u = i < a.size() ? a[i] : atom("0");
        LispPtr v = i < b.size() ? b[i] : atom("0");
        if (minus)
            v = make("Times", {atom("-1"), v});
        c[i] = normal(eval("Plus", {u, v}));
    }
    trim(c);
    return c;
}

Args Polynomials::times(const Args& a, const Args& b)
{
    if (a.empty() || b.empty())
        return {};
    Args c(a.size() + b.size() - 1);
    for (std::size_t k = 0; k < c.size(); ++k) {
        Args sum;
        for (std::size_t i = 0; i <= k && i < a.size(); ++i)
            if (k - i < b.size())
                sum.push_back(make("Times", {a[i], b[k - i]}));
        c[k] = normal(eval("Plus", sum));
    }
    trim(c);
    return c;
}

// quotient and remainder of a by b, b not zero
std::pair<Args, Args> Polynomials::quotientRemainder(Args a, const Args& b)
{
    Args q;
    const LispPtr inverse = normal(make("Power", {b.back(), atom("-1")}));
    while (a.size() >= b.size()) {
        const std::size_t shift = a.size() - b.size();
        const LispPtr f = normal(eval("Times", {a.back(), inverse}));
        if (q.size() <= shift)
            q.resize(shift + 1, atom("0"));
        q[shift] = f;
        Args t(shift, atom("0"));
        for (const LispPtr& c : b)
            t.push_back(normal(eval("Times", {f, c})));
        a = plus(a, t, true);
        // the leading coefficient goes; when it doesn't, it wasn't zeroed
        if (a.size() >= b.size() + shift)
            return {{}, {}};
    }
    return {q, a};
}

// s and t with s a + t b = 1, a and b coprime; none when they aren't
std::optional<std::pair<Args, Args>> Polynomials::bezout(const Args& a, const Args& b)
{
    Args r0 = a, r1 = b, s0{atom("1")}, s1, t0, t1{atom("1")};
    while (!r1.empty()) {
        auto [q, r] = quotientRemainder(r0, r1);
        if (q.empty() && r.empty())
            return std::nullopt;
        Args s2 = plus(s0, times(q, s1), true), t2 = plus(t0, times(q, t1), true);
        r0 = r1;
        r1 = r;
        s0 = s1;
        s1 = s2;
        t0 = t1;
        t1 = t2;
    }
    if (r0.size() != 1)
        return std::nullopt;
    const LispPtr g = normal(make("Power", {r0[0], atom("-1")}));
    auto scale = [&](Args v) {
        for (LispPtr& c : v)
            c = normal(eval("Times", {c, g}));
        trim(v);
        return v;
    };
    return std::make_pair(scale(s0), scale(t0));
}

LispPtr Polynomials::polynomialOf(const Args& a, const LispPtr& x)
{
    Args ts;
    for (std::size_t i = 0; i < a.size(); ++i)
        if (!isZero(a[i]))
            ts.push_back(eval("Times", {a[i], make("Power", {x, atom(std::to_string(i))})}));
    return ts.empty() ? atom("0") : eval("Plus", ts);
}

// partial fractions in x of num/den over the factors of den in x, whatever
// their degree: the polynomial part, then each factor's part, split off by
// Bezout's identity, its powers by division by the factor (#507). None when
// den isn't a product of powers of coprime polynomials in x.
Result Polynomials::apartGeneral(const LispPtr& num, const LispPtr& den, const LispPtr& x)
{
    Args constants;
    struct Part {
        LispPtr base;
        long power;
        Args p;
    };
    std::vector<Part> parts;
    for (const LispPtr& f : factors(den)) {
        if (!occurs(f, x)) {
            constants.push_back(make("Power", {f, atom("-1")}));
            continue;
        }
        LispPtr b = f;
        long k = 1;
        if (is(f, "Power") && args(f).size() == 2) {
            auto m = smallInteger(args(f)[1]);
            if (!m || *m < 1)
                return std::nullopt;
            b = args(f)[0];
            k = *m;
        }
        // its factors in x, where Factor finds some
        const LispPtr fb = factor(b, true);
        for (const LispPtr& g : factors(fb)) {
            if (!occurs(g, x)) {
                constants.push_back(make("Power", {g, atom(std::to_string(-k))}));
                continue;
            }
            LispPtr gb = g;
            long gk = 1;
            if (is(g, "Power") && args(g).size() == 2) {
                auto m = smallInteger(args(g)[1]);
                if (!m || *m < 1)
                    return std::nullopt;
                gb = args(g)[0];
                gk = *m;
            }
            auto cs = coefficientsOf(gb, x);
            if (!cs || cs->size() < 2)
                return std::nullopt;
            auto same = std::find_if(parts.begin(), parts.end(), [&](const Part& q) { return RubiSame(q.base, gb); });
            if (same != parts.end())
                same->power += gk * k;
            else
                parts.push_back({gb, gk * k, *cs});
        }
    }
    const LispPtr scale = constants.empty() ? atom("1") : eval("Times", constants);
    auto n = coefficientsOf(num, x);
    if (!n)
        return std::nullopt;
    // the denominator's powers, expanded
    std::vector<Args> powers;
    Args d{atom("1")};
    for (const Part& q : parts) {
        Args qk{atom("1")};
        for (long j = 0; j < q.power; ++j)
            qk = times(qk, q.p);
        powers.push_back(qk);
        d = times(d, qk);
    }
    // a's remainder by b; none when the division fails, which must not pass
    // for a zero remainder (#525)
    auto remainder = [&](const Args& a, const Args& b) -> std::optional<Args> {
        if (a.size() < b.size())
            return a;
        auto [q, r] = quotientRemainder(a, b);
        if (q.empty() && r.empty())
            return std::nullopt;
        return r;
    };
    auto [poly, rest] = quotientRemainder(*n, d);
    if (poly.empty() && rest.empty() && n->size() >= d.size())
        return std::nullopt;
    if (n->size() < d.size())
        rest = *n;
    Args terms;
    for (std::size_t i = 0; i < poly.size(); ++i)
        if (!isZero(poly[i]))
            terms.push_back(eval("Times", {normal(eval("Times", {scale, poly[i]})), make("Power", {x, atom(std::to_string(i))})}));
    // rest/d = sum of r_i/q_i^k_i: peel the parts off one by one
    for (std::size_t i = 0; i < parts.size(); ++i) {
        Args others{atom("1")};
        for (std::size_t j = i + 1; j < parts.size(); ++j)
            others = times(others, powers[j]);
        Args ri = rest;
        if (i + 1 < parts.size()) {
            // rest/(P O) = (rest t mod P)/P + (rest s mod O)/O, s P + t O = 1
            auto st = bezout(powers[i], others);
            if (!st)
                return std::nullopt;
            auto r1 = remainder(times(rest, st->second), powers[i]);
            auto r2 = remainder(times(rest, st->first), others);
            if (!r1 || !r2)
                return std::nullopt;
            ri = *r1;
            rest = *r2;
        }
        // ri/q^k: ri = c0 + c1 q + ..., each c of lower degree than q
        const Part& q = parts[i];
        for (long j = q.power; j >= 1 && !ri.empty(); --j) {
            auto [quotient, c] = quotientRemainder(ri, q.p);
            if (quotient.empty() && c.empty() && ri.size() >= q.p.size())
                return std::nullopt;
            if (ri.size() < q.p.size()) {
                c = ri;
                quotient.clear();
            }
            if (!c.empty()) {
                Args cs;
                for (const LispPtr& a : c)
                    cs.push_back(normal(eval("Times", {scale, a})));
                // the numerator over a common denominator, as Mathematica
                // gives it: (1 + x)/(2 (1 + x^2)^2)
                terms.push_back(eval("Times", {normal(polynomialOf(cs, x)), make("Power", {q.base, atom(std::to_string(-j))})}));
            }
            ri = quotient;
        }
    }
    return terms.empty() ? atom("0") : eval("Plus", terms);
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
        else if (!linear(f, -1)) {
            // a factor of higher degree: the general way (#507)
            if (auto r = apartGeneral(num, den, x))
                return *r;
            return u;
        }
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
        // a term for each power of x, its coefficient over a common
        // denominator, as Mathematica's Apart gives it
        auto cs = collect(args(*qr)[0], x);
        if (!cs)
            return u;
        for (const auto& [e, c] : *cs)
            terms.push_back(eval("Times", {fractionOf(eval("Times", {scale, c})), make("Power", {x, e})}));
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
        if (isOne(den))
            return num;
        if (const LispPtr r = cancelled(num, den))
            return r;
        return eval("Times", {num, make("Power", {den, atom("-1")})});
    }
    if (f == "Cancel" && n == 1)
        return cancel(xs[0]);
    if (f == "PolynomialGCD" && n >= 1)
        return polynomialGcd(xs);
    if (f == "Discriminant" && n == 2)
        return discriminant(xs[0], xs[1]);
    if ((f == "Factor" || f == "FactorSquareFree") && n == 1)
        return factor(xs[0], f == "Factor");
    if (f == "FactorSquareFreeList" && n == 1) {
        auto [unit, factors] = factorList(expand(xs[0], nullptr), false);
        Args out{make("List", {unit, atom("1")})};
        for (const auto& [g, k] : factors)
            out.push_back(make("List", {g, atom(std::to_string(k))}));
        return make("List", out);
    }
    if ((f == "Simplify" || f == "FullSimplify") && n >= 1)
        return simplify(xs[0]);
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
    Polynomials p(aEnvironment, aEvaluator);
    if (f == "Apart" && (args.size() == 1 || args.size() == 2))
        return p.apartCall(args);
    return p.call(f, args);
}

void RubiForgetRemembered(LispEnvironment& aEnvironment)
{
    rememberedOf(aEnvironment) = Remembered();
}
