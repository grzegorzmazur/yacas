// Mathematica's built-in functions for the Rubi engine; see
// yacas/rubibuiltins.h.

#include "yacas/rubibuiltins.h"

#include "yacas/lispatom.h"
#include "yacas/lispenvironment.h"
#include "yacas/lisperror.h"
#include "yacas/lispeval.h"
#include "yacas/numbers.h"
#include "yacas/rubieval.h"
#include "yacas/rubicanonical.h"
#include "yacas/rubiform.h"
#include "yacas/rubimatch.h"
#include "yacas/rubinumeric.h"
#include "yacas/rubipolynomial.h"

#include <algorithm>
#include <atomic>
#include <cmath>
#include <cstdio>
#include <functional>
#include <limits>
#include <map>
#include <set>
#include <string>
#include <string_view>
#include <tuple>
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

// ------------------------------------------------ integer factors (#600)

// a b mod m, for 0 <= a, b < m
ZZ mulMod(ZZ a, const ZZ& b, const ZZ& m)
{
    a *= b;
    a %= m;
    return a;
}

// a^e mod m, for 0 <= a < m and e >= 0
ZZ powMod(const ZZ& a, const ZZ& e, const ZZ& m)
{
    ZZ r(1);
    unsigned long i = e.no_bits();
    while (i > 0) {
        --i;
        r = mulMod(r, r, m);
        if (e.test(i))
            r = mulMod(r, a, m);
    }
    return r;
}

// whether a^d, squared up to s - 1 times, reaches n - 1 (or a^d is 1):
// whether n passes Miller-Rabin's test for the base a
bool strongProbablePrime(const ZZ& n, const ZZ& n1, const ZZ& d, unsigned long s, int a)
{
    ZZ x = powMod(ZZ(a), d, n);
    if (x == 1 || x == n1)
        return true;
    for (unsigned long r = 1; r < s; ++r) {
        x = mulMod(x, x, n);
        if (x == n1)
            return true;
    }
    return false;
}

// whether n, odd and above 2^32, is prime: Miller-Rabin with the primes up
// to 37 as bases, which decides it below 3*10^23 and takes a larger
// composite for a prime with a chance under 4^-12
bool probablePrime(const ZZ& n)
{
    ZZ n1 = n;
    n1 -= 1;
    ZZ d = n1;
    unsigned long s = 0;
    while (d.is_even()) {
        d >>= 1;
        ++s;
    }
    for (int a : {2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37})
        if (!strongProbablePrime(n, n1, d, s, a))
            return false;
    return true;
}

// |a - b|
ZZ distance(ZZ a, const ZZ& b)
{
    a -= b;
    a.abs();
    return a;
}

// Pollard's rho in Brent's form for n with x^2 + c: a factor of n other than
// 1 and n, or nothing after about 2^17 steps
class Brent {
public:
    Brent(const ZZ& n, int c) : n_(n), c_(c) {}

    std::optional<ZZ> factor()
    {
        constexpr unsigned long limit = 1UL << 16;
        ZZ g(1);
        unsigned long r = 1;
        while (g == 1 && r <= limit) {
            x_ = y_;
            for (unsigned long i = 0; i < r; ++i)
                y_ = f(y_);
            g = cycle(r);
            r *= 2;
        }
        if (g == n_)
            g = backtrack();
        if (g == 1 || g == n_)
            return std::nullopt;
        return g;
    }

private:
    static constexpr unsigned long batch = 64;

    ZZ f(ZZ x) const
    {
        x = mulMod(x, x, n_);
        x += c_;
        if (x >= n_)
            x -= n_;
        return x;
    }

    // r more steps from y, the distances to x multiplied up batch by batch:
    // the gcd of the product with n once it is not 1
    ZZ cycle(unsigned long r)
    {
        ZZ g(1);
        unsigned long k = 0;
        while (k < r && g == 1) {
            ys_ = y_;
            const unsigned long steps = std::min(batch, r - k);
            for (unsigned long i = 0; i < steps; ++i) {
                y_ = f(y_);
                q_ = mulMod(q_, distance(x_, y_), n_);
            }
            g = gcd(q_, n_);
            k += batch;
        }
        return g;
    }

    // the last batch's product was a multiple of n: its steps one by one
    ZZ backtrack()
    {
        for (unsigned long i = 0; i < batch; ++i) {
            ys_ = f(ys_);
            const ZZ g = gcd(distance(x_, ys_), n_);
            if (!(g == 1))
                return g;
        }
        return n_;
    }

    const ZZ& n_;
    int c_;
    ZZ x_;
    ZZ y_{2};
    ZZ ys_;
    ZZ q_{1};
};

// a factor of n (odd, composite, no factor below 2^16) other than 1 and n,
// by Pollard's rho in Brent's form with x^2 + c for c = 1, 2
std::optional<ZZ> rho(const ZZ& n)
{
    for (int c = 1; c <= 2; ++c)
        if (auto g = Brent(n, c).factor())
            return g;
    return std::nullopt;
}

// n with the factors p divided out, each counted sign times in powers
void divideOut(ZZ& n, int p, std::map<ZZ, long>& powers, long sign)
{
    ZZ r = n;
    r %= p;
    while (r.is_zero()) {
        n /= p;
        powers[ZZ(p)] += sign;
        r = n;
        r %= p;
    }
}

// the prime factors of n > 0 into powers, each counted sign times: trial
// division below 2^16, then Miller-Rabin and Pollard's rho on what is left;
// false when rho gives up
bool factorInto(ZZ n, std::map<ZZ, long>& powers, long sign)
{
    int p = 2;
    while (p < 65536 && n > ZZ(1)) {
        ZZ pp(p);
        pp *= p;
        if (pp > n)
            break;
        divideOut(n, p, powers, sign);
        p += p == 2 ? 1 : 2;
    }
    std::vector<ZZ> rest;
    if (n > ZZ(1))
        rest.push_back(n);
    ZZ small(65536);
    small *= 65536;
    while (!rest.empty()) {
        const ZZ m = rest.back();
        rest.pop_back();
        // m has no factor below 2^16, so below 2^32 it is prime
        if (m < small || probablePrime(m)) {
            powers[m] += sign;
            continue;
        }
        const auto g = rho(m);
        if (!g)
            return false;
        ZZ h = m;
        h /= *g;
        rest.push_back(*g);
        rest.push_back(h);
    }
    return true;
}

class Builtins {
public:
    Builtins(LispEnvironment& env, RubiEvaluator& ev) : env_(env), ev_(ev) {}

    Result call(const std::string& f, const Args& xs);
    // -f(-a) when a is syntactically negative, for the odd functions
    // Mathematica takes the sign out of besides the trig ones (#595)
    std::optional<LispPtr> oddValue(const std::string& f, const LispPtr& a);
    // FactorInteger(q) for a rational q of any size, as Mathematica gives it:
    // {{p, k}, ...} by increasing p, k < 0 for the denominator's primes,
    // {-1, 1} first for q < 0 (#600)
    Result factorInteger(const LispPtr& q) const;

private:
    LispPtr derivative(const LispPtr& u, const LispPtr& x);
    std::optional<LispPtr> derivativeOf(const std::string& f, const LispPtr& a);

    // TrigReduce, TrigExpand and TrigToExp (#559)
    LispPtr trigReduce(const LispPtr& u);
    // the product of the factors {F, argument, power} of one kind (Sin and
    // Cos, or Sinh and Cosh) as a sum of functions of sums of arguments
    LispPtr reduceProduct(const std::vector<std::tuple<std::string, LispPtr, long>>& fs, bool hyperbolic);
    bool positiveLead(const LispPtr& k) const;
    LispPtr trigExpand(const LispPtr& u);
    // {sine, cosine} (or {sinh, cosh}) of a, a taken apart at sums and
    // integer multiples
    std::pair<LispPtr, LispPtr> sineCosine(const LispPtr& a, bool hyperbolic);
    LispPtr trigToExp(const LispPtr& u);
    LispPtr evaluate(const LispPtr& e) { return ev_.Evaluate(e); }

    // what Mathematica makes of f(a), f a trig or hyperbolic function: by
    // the sign of a, an imaginary factor and multiples of Pi/2 (#560)
    std::optional<LispPtr> trigValue(const std::string& f, const LispPtr& a);
    bool syntacticallyNegative(const LispPtr& e) const;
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
            static const char* const constants[] = {"Pi", "E", "EulerGamma", "Catalan", "GoldenRatio", "Degree"};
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

    // 1 for Infinity, -1 for -Infinity, 0 for anything else
    int infinity(const LispPtr& e) const
    {
        if (!e->SubList()) {
            const LispString* s = e->String();
            return s && *s == "Infinity" ? 1 : 0;
        }
        if (is(e, "Times", 2)) {
            const Args xs = args(e);
            if (isReal(xs[0]) && infinity(xs[1]) != 0) {
                const auto q = exact(xs[0]);
                if (q && !q->n.is_zero())
                    return q->n.is_negative() ? -infinity(xs[1]) : infinity(xs[1]);
                if (!q && isFloat(xs[0]))
                    return (*xs[0]->String())[0] == '-' ? -infinity(xs[1]) : infinity(xs[1]);
            }
        }
        return 0;
    }

    // whether e is a real number or a numeric expression with a real value
    bool real(const LispPtr& e) const
    {
        if (exact(e))
            return true;
        auto v = value(e);
        if (!v)
            return false;
        RubiNumber im{std::complex<R>(v->value.imag()), v->error + std::abs(v->value)};
        return RubiZeroValue(im) == RubiZero::Yes;
    }

    // a - b compared with 0: -1, 0, 1, or nothing when a or b is not a real
    // number or numeric expression or they are too close to tell. Infinity
    // is above every real number and -Infinity below, as in Mathematica
    // (Exponent[0, x] is -Infinity).
    std::optional<int> order(const LispPtr& a, const LispPtr& b) const
    {
        const int ia = infinity(a);
        const int ib = infinity(b);
        if (ia || ib) {
            if (ia && ib)
                return ia == ib ? 0 : ia;
            if (ia)
                return real(b) ? std::optional<int>(ia) : std::nullopt;
            return real(a) ? std::optional<int>(-ib) : std::nullopt;
        }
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
    Result lists(const std::string& f, const Args& xs);
    Result numbers(const std::string& f, const Args& xs);
    LispPtr replaceAll(const LispPtr& e, const Args& rules);
    std::optional<LispPtr> replacePart(const LispPtr& e, const Args& path, std::size_t i, const LispPtr& x);
    bool matches(const LispPtr& form, const LispPtr& e)
    {
        return ev_.Match(form, e, [](const RubiMatcher::Bindings&) { return true; });
    }
    bool isTrue(const LispPtr& e) const { return !e->SubList() && e->String() == env_.iTrue->String(); }
    std::optional<long> smallInteger(const LispPtr& e) const
    {
        if (!isInteger(e) || e->String()->size() > 9)
            return std::nullopt;
        return std::stol(*e->String());
    }
    LispPtr fromQ(const Q& q) const
    {
        if (q.d == ZZ(1))
            return atom(q.n.to_string());
        return make("Rational", {atom(q.n.to_string()), atom(q.d.to_string())});
    }
    Result comparison(const std::string& f, const Args& xs);
    Result equal(const LispPtr& a, const LispPtr& b);
    Result numeric(const LispPtr& u);
    Result part(const LispPtr& u, const Args& is);
    Result reIm(const std::string& f, const LispPtr& u);
    bool freeQ(const LispPtr& u, const LispPtr& form);
    LispPtr unifyTerm(const LispPtr& term, Args lst, const LispPtr& x);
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

// --------------------------------------------------------------- D (#498)

// f'(a) for the functions of one argument whose derivative Mathematica
// knows, in Mathematica's form
std::optional<LispPtr> Builtins::derivativeOf(const std::string& f, const LispPtr& a)
{
    auto pow = [&](const LispPtr& b, const LispPtr& e) { return make("Power", {b, e}); };
    auto times = [&](const Args& xs) { return make("Times", xs); };
    auto plus = [&](const Args& xs) { return make("Plus", xs); };
    auto call1 = [&](const char* g) { return make(g, {a}); };
    const LispPtr m1 = atom("-1"), two = atom("2");
    const LispPtr half = make("Rational", {atom("1"), two}), mhalf = make("Rational", {m1, two});
    const LispPtr a2 = pow(a, two);
    // 1 - a^2, 1 + a^2
    const LispPtr oneMinus = plus({atom("1"), times({m1, a2})}), onePlus = plus({atom("1"), a2});
    if (f == "Ln")
        return pow(a, m1);
    if (f == "Sin")
        return call1("Cos");
    if (f == "Cos")
        return times({m1, call1("Sin")});
    if (f == "Tan")
        return pow(call1("Sec"), two);
    if (f == "Cot")
        return times({m1, pow(call1("Csc"), two)});
    if (f == "Sec")
        return times({call1("Sec"), call1("Tan")});
    if (f == "Csc")
        return times({m1, call1("Cot"), call1("Csc")});
    if (f == "Sinh")
        return call1("Cosh");
    if (f == "Cosh")
        return call1("Sinh");
    if (f == "Tanh")
        return pow(call1("Sech"), two);
    if (f == "Coth")
        return times({m1, pow(call1("Csch"), two)});
    if (f == "Sech")
        return times({m1, call1("Sech"), call1("Tanh")});
    if (f == "Csch")
        return times({m1, call1("Coth"), call1("Csch")});
    if (f == "ArcSin")
        return pow(oneMinus, mhalf);
    if (f == "ArcCos")
        return times({m1, pow(oneMinus, mhalf)});
    if (f == "ArcTan")
        return pow(onePlus, m1);
    if (f == "ArcCot")
        return times({m1, pow(onePlus, m1)});
    if (f == "ArcSec" || f == "ArcCsc") {
        // 1/(a^2 Sqrt(1 - 1/a^2))
        const LispPtr r = times({pow(plus({atom("1"), times({m1, pow(a, atom("-2"))})}), mhalf), pow(a, atom("-2"))});
        return f == "ArcSec" ? r : times({m1, r});
    }
    if (f == "ArcSinh")
        return pow(onePlus, mhalf);
    if (f == "ArcCosh")
        return times({pow(plus({m1, a}), mhalf), pow(plus({atom("1"), a}), mhalf)});
    if (f == "ArcTanh" || f == "ArcCoth")
        return pow(oneMinus, m1);
    if (f == "ArcSech")
        // -1/(a (1 + a) Sqrt((1 - a)/(1 + a)))
        return times({m1, pow(a, m1), pow(plus({atom("1"), a}), m1),
                      pow(times({plus({atom("1"), times({m1, a})}), pow(plus({atom("1"), a}), m1)}), mhalf)});
    if (f == "ArcCsch")
        return times({m1, pow(plus({atom("1"), pow(a, atom("-2"))}), mhalf), pow(a, atom("-2"))});
    if (f == "Erf" || f == "Erfc" || f == "Erfi") {
        // 2 E^(-a^2)/Sqrt(Pi), its negative, 2 E^(a^2)/Sqrt(Pi)
        const LispPtr e = pow(atom("E"), f == "Erfi" ? a2 : times({m1, a2}));
        return times({atom(f == "Erfc" ? "-2" : "2"), e, pow(atom("Pi"), mhalf)});
    }
    if (f == "ExpIntegralEi")
        return times({pow(atom("E"), a), pow(a, m1)});
    if (f == "LogIntegral")
        return pow(call1("Ln"), m1);
    if (f == "SinIntegral" || f == "CosIntegral" || f == "SinhIntegral" || f == "CoshIntegral") {
        const char* g = f == "SinIntegral" ? "Sin" : f == "CosIntegral" ? "Cos" : f == "SinhIntegral" ? "Sinh" : "Cosh";
        return times({call1(g), pow(a, m1)});
    }
    if (f == "FresnelS" || f == "FresnelC")
        return make(f == "FresnelS" ? "Sin" : "Cos", {times({half, atom("Pi"), a2})});
    if (f == "Gamma")
        return times({call1("Gamma"), make("PolyGamma", {atom("0"), a})});
    if (f == "LogGamma")
        return make("PolyGamma", {atom("0"), a});
    if (f == "LambertW" || f == "ProductLog")
        return times({call1(f.c_str()), pow(a, m1), pow(plus({atom("1"), call1(f.c_str())}), m1)});
    return std::nullopt;
}

// ------------------------------------------------------- trig (#559)

namespace {
const char* const Circular[] = {"Sin", "Cos", "Tan", "Cot", "Sec", "Csc"};
const char* const Hyperbolic[] = {"Sinh", "Cosh", "Tanh", "Coth", "Sech", "Csch"};

// the odd functions Mathematica takes the sign out of, besides the trig and
// hyperbolic ones of trigValue (#595)
const std::set<std::string, std::less<>> OddFunctions{
    "ArcSin", "ArcTan", "ArcCot", "ArcCsc", "ArcSinh", "ArcTanh", "ArcCoth", "ArcCsch",
    "Erf", "Erfi", "FresnelS", "FresnelC", "SinIntegral", "SinhIntegral", "InverseErf"};

// the index of h among fs, or -1
int indexOf(const LispString* h, const char* const (&fs)[6])
{
    if (!h)
        return -1;
    for (int i = 0; i < 6; ++i)
        if (*h == fs[i])
            return i;
    return -1;
}
} // namespace

// whether k, a frequency, leads with a positive coefficient: of k = -3 x
// and 3 x, Sin(3 x) is the one Mathematica writes
bool Builtins::positiveLead(const LispPtr& k) const
{
    LispPtr t = k;
    if (is(t, "Plus", args(t).size()) && !args(t).empty())
        t = args(t)[0];
    if (head(t) && *head(t) == "Times" && !args(t).empty())
        t = args(t)[0];
    if (auto q = exact(t))
        return !q->n.is_negative();
    if (isFloat(t))
        return t->String()->front() != '-';
    return true;
}

LispPtr Builtins::reduceProduct(const std::vector<std::tuple<std::string, LispPtr, long>>& fs, bool hyperbolic)
{
    // the product as a sum of c E^(i K) (E^K when hyperbolic): {K, c}
    std::vector<std::pair<LispPtr, LispPtr>> terms{{atom("0"), atom("1")}};
    const LispPtr half = make("Rational", {atom("1"), atom("2")});
    const LispPtr minusHalf = make("Rational", {atom("-1"), atom("2")});
    for (const auto& [f, a, k] : fs) {
        // the coefficients of E^(i a) and E^(-i a)
        LispPtr up = half, down = half;
        if (f == "Sin") {
            up = make("Complex", {atom("0"), minusHalf});
            down = make("Complex", {atom("0"), half});
        } else if (f == "Sinh") {
            down = minusHalf;
        }
        for (long r = 0; r < k; ++r) {
            std::vector<std::pair<LispPtr, LispPtr>> next;
            for (const auto& [kk, c] : terms)
                for (int sign : {1, -1}) {
                    const LispPtr k2 = evaluate(make("Plus", {kk, make("Times", {atom(std::to_string(sign)), a})}));
                    const LispPtr c2 = evaluate(make("Times", {c, sign > 0 ? up : down}));
                    auto it = std::find_if(next.begin(), next.end(),
                                           [&](const auto& t) { return RubiSame(t.first, k2); });
                    if (it == next.end())
                        next.emplace_back(k2, c2);
                    else
                        it->second = evaluate(make("Plus", {it->second, c2}));
                }
            terms = next;
            if (terms.size() > 4096)
                throw LispErrGeneric("Rubi: TrigReduce would make too many terms");
        }
    }
    // c E^(i K) + d E^(-i K) = (c + d) Cos(K) + i (c - d) Sin(K), and
    // (c + d) Cosh(K) + (c - d) Sinh(K)
    Args out;
    std::vector<bool> done(terms.size(), false);
    for (std::size_t i = 0; i < terms.size(); ++i) {
        if (done[i])
            continue;
        done[i] = true;
        const auto& [k, c] = terms[i];
        if (isInteger(k) && *k->String() == "0") {
            out.push_back(c);
            continue;
        }
        const LispPtr minusK = evaluate(make("Times", {atom("-1"), k}));
        LispPtr d = atom("0");
        for (std::size_t j = i + 1; j < terms.size(); ++j)
            if (!done[j] && RubiSame(terms[j].first, minusK)) {
                d = terms[j].second;
                done[j] = true;
                break;
            }
        const bool keep = positiveLead(k);
        const LispPtr arg = keep ? k : minusK;
        const LispPtr cUp = keep ? c : d, cDown = keep ? d : c;
        const LispPtr even = make("Plus", {cUp, cDown});
        const LispPtr odd = make("Plus", {cUp, make("Times", {atom("-1"), cDown})});
        out.push_back(make("Times", {even, make(hyperbolic ? "Cosh" : "Cos", {arg})}));
        out.push_back(make("Times", {hyperbolic ? odd : make("Times", {make("Complex", {atom("0"), atom("1")}), odd}),
                                     make(hyperbolic ? "Sinh" : "Sin", {arg})}));
    }
    return evaluate(make("Plus", out));
}

// products and positive integer powers of Sin and Cos (of Sinh and Cosh) as
// sums of those of sums of their arguments, as Mathematica's TrigReduce
LispPtr Builtins::trigReduce(const LispPtr& u)
{
    if (head(u) && *head(u) == "Plus") {
        Args ts;
        for (const LispPtr& t : args(u))
            ts.push_back(trigReduce(t));
        return evaluate(make("Plus", ts));
    }
    const Args factors = head(u) && *head(u) == "Times" ? args(u) : Args{u};
    std::vector<std::tuple<std::string, LispPtr, long>> circular, hyperbolic;
    long circularDegree = 0, hyperbolicDegree = 0;
    Args others;
    for (const LispPtr& f : factors) {
        LispPtr b = f;
        long k = 1;
        if (is(f, "Power", 2) && isInteger(args(f)[1]) && args(f)[1]->String()->size() <= 3
            && args(f)[1]->String()->front() != '-') {
            b = args(f)[0];
            k = std::stol(*args(f)[1]->String());
        }
        const int c = indexOf(head(b), Circular), h = indexOf(head(b), Hyperbolic);
        if (args(b).size() == 1 && k > 0 && (c == 0 || c == 1)) {
            circular.emplace_back(Circular[c], args(b)[0], k);
            circularDegree += k;
        } else if (args(b).size() == 1 && k > 0 && (h == 0 || h == 1)) {
            hyperbolic.emplace_back(Hyperbolic[h], args(b)[0], k);
            hyperbolicDegree += k;
        } else {
            others.push_back(f);
        }
    }
    if (circularDegree <= 1 && hyperbolicDegree <= 1)
        return u;
    if (circularDegree > 1)
        others.push_back(reduceProduct(circular, false));
    else
        for (const auto& [f, a, k] : circular)
            others.push_back(make("Power", {make(f, {a}), atom(std::to_string(k))}));
    if (hyperbolicDegree > 1)
        others.push_back(reduceProduct(hyperbolic, true));
    else
        for (const auto& [f, a, k] : hyperbolic)
            others.push_back(make("Power", {make(f, {a}), atom(std::to_string(k))}));
    return evaluate(make("Times", others));
}

std::pair<LispPtr, LispPtr> Builtins::sineCosine(const LispPtr& a, bool hyperbolic)
{
    const char* sine = hyperbolic ? "Sinh" : "Sin";
    const char* cosine = hyperbolic ? "Cosh" : "Cos";
    if (head(a) && *head(a) == "Plus" && args(a).size() >= 2) {
        const Args ts = args(a);
        const auto [s1, c1] = sineCosine(ts[0], hyperbolic);
        const auto [s2, c2] = sineCosine(make("Plus", Args(ts.begin() + 1, ts.end())), hyperbolic);
        // Sin(a + b) = Sin(a) Cos(b) + Cos(a) Sin(b), Cos(a + b) = Cos(a)
        // Cos(b) - Sin(a) Sin(b), Cosh(a + b) = Cosh(a) Cosh(b) + Sinh(a)
        // Sinh(b)
        return {make("Plus", {make("Times", {s1, c2}), make("Times", {c1, s2})}),
                make("Plus", {make("Times", {c1, c2}),
                              make("Times", {atom(hyperbolic ? "1" : "-1"), s1, s2})})};
    }
    if (head(a) && *head(a) == "Times" && args(a).size() >= 2 && isInteger(args(a)[0])
        && args(a)[0]->String()->size() <= 3) {
        const long n = std::stol(*args(a)[0]->String());
        const Args as = args(a);
        const Args rest(as.begin() + 1, as.end());
        const LispPtr y = rest.size() == 1 ? rest[0] : make("Times", rest);
        const auto [s, c] = sineCosine(y, hyperbolic);
        // Sin(n y) and Cos(n y) by Sin((k + 1) y) = Sin(k y) Cos(y) + Cos(k
        // y) Sin(y) and so on; Sin(-y) = -Sin(y)
        LispPtr sk = s, ck = c;
        for (long k = 1; k < std::labs(n); ++k) {
            const LispPtr sn = make("Plus", {make("Times", {sk, c}), make("Times", {ck, s})});
            const LispPtr cn = make("Plus", {make("Times", {ck, c}), make("Times", {atom(hyperbolic ? "1" : "-1"), sk, s})});
            sk = evaluate(make("Expand", {sn}));
            ck = evaluate(make("Expand", {cn}));
        }
        if (n < 0)
            sk = make("Times", {atom("-1"), sk});
        return {sk, ck};
    }
    return {make(sine, {a}), make(cosine, {a})};
}

// sines and cosines of sums and integer multiples as polynomials in those of
// the parts, expanded, as Mathematica's TrigExpand
LispPtr Builtins::trigExpand(const LispPtr& u)
{
    std::function<LispPtr(const LispPtr&)> walk = [&](const LispPtr& e) -> LispPtr {
        if (!e->SubList() || isNumber(e))
            return e;
        Args es = elements(e);
        for (std::size_t i = 1; i < es.size(); ++i)
            es[i] = walk(es[i]);
        const LispPtr w = list(es);
        const int c = indexOf(head(w), Circular), h = indexOf(head(w), Hyperbolic);
        if ((c < 0 && h < 0) || args(w).size() != 1)
            return w;
        const LispPtr a = args(w)[0];
        const bool apart = (head(a) && *head(a) == "Plus")
                           || (head(a) && *head(a) == "Times" && isInteger(args(a)[0]));
        if (!apart)
            return w;
        const auto [s, co] = sineCosine(a, h >= 0);
        const LispPtr minusOne = atom("-1");
        switch (c >= 0 ? c : h) {
        case 0: return s;
        case 1: return co;
        case 2: return make("Times", {s, make("Power", {co, minusOne})});
        case 3: return make("Times", {co, make("Power", {s, minusOne})});
        case 4: return make("Power", {co, minusOne});
        default: return make("Power", {s, minusOne});
        }
    };
    return evaluate(make("Expand", {walk(u)}));
}

// the trig and hyperbolic functions as exponentials, as Mathematica's
// TrigToExp
LispPtr Builtins::trigToExp(const LispPtr& u)
{
    std::function<LispPtr(const LispPtr&)> walk = [&](const LispPtr& e) -> LispPtr {
        if (!e->SubList() || isNumber(e))
            return e;
        Args es = elements(e);
        for (std::size_t i = 1; i < es.size(); ++i)
            es[i] = walk(es[i]);
        const LispPtr w = list(es);
        const int c = indexOf(head(w), Circular), h = indexOf(head(w), Hyperbolic);
        if ((c < 0 && h < 0) || args(w).size() != 1)
            return w;
        const LispPtr z = args(w)[0];
        const LispPtr i = make("Complex", {atom("0"), atom("1")});
        // E^(i z) and E^(-i z), or E^z and E^-z
        const LispPtr p = make("Power", {atom("E"), c >= 0 ? make("Times", {i, z}) : z});
        const LispPtr m = make("Power", {atom("E"), make("Times", {atom("-1"), c >= 0 ? make("Times", {i, z}) : z})});
        const LispPtr half = make("Rational", {atom("1"), atom("2")});
        auto inv = [&](const LispPtr& x) { return make("Power", {x, atom("-1")}); };
        const LispPtr minusHalf = make("Rational", {atom("-1"), atom("2")});
        // Sin(z) = I/2 E^(-I z) - I/2 E^(I z), Sinh(z) = E^z/2 - E^-z/2,
        // written out as Mathematica's TrigToExp writes them
        const LispPtr sine = c >= 0 ? make("Plus", {make("Times", {make("Complex", {atom("0"), half}), m}),
                                                    make("Times", {make("Complex", {atom("0"), minusHalf}), p})})
                                    : make("Plus", {make("Times", {half, p}), make("Times", {minusHalf, m})});
        const LispPtr cosine = make("Plus", {make("Times", {half, p}), make("Times", {half, m})});
        switch (c >= 0 ? c : h) {
        case 0: return sine;
        case 1: return cosine;
        case 2: return make("Times", {sine, inv(cosine)});
        case 3: return make("Times", {cosine, inv(sine)});
        case 4: return inv(cosine);
        default: return inv(sine);
        }
    };
    return evaluate(walk(u));
}

// ------------------------------------------- trig function values (#560)

// a number below 0, a product led by one, or a sum whose first term is such
bool Builtins::syntacticallyNegative(const LispPtr& e) const
{
    if (auto q = exact(e))
        return q->n.is_negative();
    if (isFloat(e))
        return e->String()->front() == '-';
    const LispString* h = head(e);
    if (h && (*h == "Times" || *h == "Plus") && !args(e).empty()) {
        const LispPtr first = args(e)[0];
        return *h == "Times" ? (exact(first) || isFloat(first)) && syntacticallyNegative(first)
                             : syntacticallyNegative(first);
    }
    return false;
}

std::optional<LispPtr> Builtins::trigValue(const std::string& f, const LispPtr& a)
{
    static const std::vector<std::string> circular{"Sin", "Cos", "Tan", "Cot", "Sec", "Csc"};
    static const std::vector<std::string> hyperbolic{"Sinh", "Cosh", "Tanh", "Coth", "Sech", "Csch"};
    const auto ci = std::find(circular.begin(), circular.end(), f);
    const auto hi = std::find(hyperbolic.begin(), hyperbolic.end(), f);
    const bool isCircular = ci != circular.end();
    const int k = static_cast<int>(isCircular ? ci - circular.begin() : hi - hyperbolic.begin());
    const LispPtr i = make("Complex", {atom("0"), atom("1")}), minusI = make("Complex", {atom("0"), atom("-1")});
    auto call1 = [&](const std::string& g, const LispPtr& x) { return make(g, {x}); };
    auto times = [&](const Args& fs) { return ev_.Evaluate(make("Times", fs)); };

    // of an inverse function of the same family (#571): Sin and Cos (Sinh
    // and Cosh) of each in Mathematica's forms, the other four from them
    if (head(a) && args(a).size() == 1) {
        const std::string g = *head(a);
        const LispPtr z = args(a)[0];
        const LispPtr one = atom("1"), m1 = atom("-1");
        auto sqrt = [&](const LispPtr& x) { return make("Power", {x, make("Rational", {one, atom("2")})}); };
        auto plus = [&](const Args& ts) { return make("Plus", ts); };
        auto tm = [&](const Args& fs) { return make("Times", fs); };
        auto inv = [&](const LispPtr& x) { return make("Power", {x, m1}); };
        auto sq = [&](const LispPtr& x) { return make("Power", {x, atom("2")}); };
        // 1 - z^2, 1 + z^2, 1 - 1/z^2, 1 + 1/z^2
        auto oneMinus = [&](const LispPtr& x) { return plus({one, tm({m1, x})}); };
        LispPtr s, c;
        if (isCircular) {
            if (g == "ArcSin") {
                s = z;
                c = sqrt(oneMinus(sq(z)));
            } else if (g == "ArcCos") {
                s = sqrt(oneMinus(sq(z)));
                c = z;
            } else if (g == "ArcTan") {
                s = tm({z, inv(sqrt(plus({one, sq(z)})))});
                c = inv(sqrt(plus({one, sq(z)})));
            } else if (g == "ArcCot") {
                s = inv(tm({sqrt(plus({one, inv(sq(z))})), z}));
                c = inv(sqrt(plus({one, inv(sq(z))})));
            } else if (g == "ArcSec") {
                s = sqrt(oneMinus(inv(sq(z))));
                c = inv(z);
            } else if (g == "ArcCsc") {
                s = inv(z);
                c = sqrt(oneMinus(inv(sq(z))));
            }
        } else {
            if (g == "ArcSinh") {
                s = z;
                c = sqrt(plus({one, sq(z)}));
            } else if (g == "ArcCosh") {
                s = tm({sqrt(plus({m1, z})), sqrt(plus({one, z}))});
                c = z;
            } else if (g == "ArcTanh") {
                s = tm({z, inv(sqrt(oneMinus(sq(z))))});
                c = inv(sqrt(oneMinus(sq(z))));
            } else if (g == "ArcCoth") {
                s = inv(tm({sqrt(oneMinus(inv(sq(z)))), z}));
                c = inv(sqrt(oneMinus(inv(sq(z)))));
            } else if (g == "ArcSech") {
                s = tm({sqrt(tm({oneMinus(z), inv(plus({one, z}))})), plus({one, z}), inv(z)});
                c = inv(z);
            } else if (g == "ArcCsch") {
                s = inv(z);
                c = sqrt(plus({one, inv(sq(z))}));
            }
        }
        if (s) {
            switch (k) {
            case 0:
                return ev_.Evaluate(s);
            case 1:
                return ev_.Evaluate(c);
            case 2:
                return ev_.Evaluate(tm({s, inv(c)}));
            case 3:
                return ev_.Evaluate(tm({c, inv(s)}));
            case 4:
                return ev_.Evaluate(inv(c));
            default:
                return ev_.Evaluate(inv(s));
            }
        }
    }

    // f(0)
    if (isInteger(a) && *a->String() == "0") {
        if (k == 0 || k == 2)
            return atom("0");
        if (k == 1 || k == 4)
            return atom("1");
        return std::nullopt;
    }

    // Sin(I b) = I Sinh(b), Cos(I b) = Cosh(b), Sinh(I b) = I Sin(b), ...
    {
        const Args fs = head(a) && *head(a) == "Times" ? args(a) : Args{a};
        if (!fs.empty() && is(fs[0], "Complex", 2) && isInteger(args(fs[0])[0]) && *args(fs[0])[0]->String() == "0") {
            const LispPtr b = times({minusI, a});
            const std::vector<std::string>& other = isCircular ? hyperbolic : circular;
            // the factor: I for Sin/Tan, -I for Cot/Csc, 1 for Cos/Sec
            static const int factor[] = {1, 0, 1, -1, 0, -1};
            const LispPtr g = call1(other[k], b);
            if (factor[k] == 0)
                return ev_.Evaluate(g);
            return times({factor[k] > 0 ? i : minusI, g});
        }
    }

    // shifts by multiples of Pi/2
    if (isCircular) {
        LispPtr rest;
        std::optional<Q> c;
        auto piCoefficient = [&](const LispPtr& t) -> std::optional<Q> {
            if (!t->SubList() && t->String() && *t->String() == "Pi")
                return Q{ZZ(1), ZZ(1)};
            if (is(t, "Times", 2) && !args(t)[1]->SubList() && args(t)[1]->String() && *args(t)[1]->String() == "Pi")
                return exact(args(t)[0]);
            return std::nullopt;
        };
        if (auto p = piCoefficient(a)) {
            c = p;
            rest = atom("0");
        } else if (head(a) && *head(a) == "Plus") {
            Args others;
            for (const LispPtr& t : args(a)) {
                auto p = c ? std::nullopt : piCoefficient(t);
                if (p)
                    c = p;
                else
                    others.push_back(t);
            }
            if (c)
                rest = ev_.Evaluate(make("Plus", others));
        }
        if (c) {
            // q = 2 c, the number of quarter turns, if an integer
            ZZ twice = c->n;
            twice *= ZZ(2);
            ZZ r = twice;
            r %= c->d;
            if (r.is_zero()) {
                twice /= c->d;
                ZZ m(k == 2 || k == 3 ? 2 : 4);
                ZZ q = twice;
                q %= m;
                if (q.is_negative())
                    q += m;
                const long n = std::stol(q.to_string());
                // f(r + n Pi/2): {function, sign} by f and n
                static const char* const fn[6][4] = {{"Sin", "Cos", "Sin", "Cos"}, {"Cos", "Sin", "Cos", "Sin"},
                                                     {"Tan", "Cot", "", ""},       {"Cot", "Tan", "", ""},
                                                     {"Sec", "Csc", "Sec", "Csc"}, {"Csc", "Sec", "Csc", "Sec"}};
                static const int sign[6][4] = {{1, 1, -1, -1}, {1, -1, -1, 1}, {1, -1, 0, 0},
                                               {1, -1, 0, 0},  {1, -1, -1, 1}, {1, 1, -1, -1}};
                const LispPtr g = call1(fn[k][n], rest);
                return sign[k][n] > 0 ? ev_.Evaluate(g) : times({atom("-1"), g});
            }
        }
    }

    // Sin(-b) = -Sin(b), Cos(-b) = Cos(b), ...
    if (syntacticallyNegative(a)) {
        const LispPtr b = times({atom("-1"), a});
        const bool even = k == 1 || k == 4;
        const LispPtr g = call1(f, b);
        return even ? ev_.Evaluate(g) : times({atom("-1"), g});
    }
    return std::nullopt;
}

std::optional<LispPtr> Builtins::oddValue(const std::string& f, const LispPtr& a)
{
    if (!syntacticallyNegative(a))
        return std::nullopt;
    const LispPtr minusA = ev_.Evaluate(make("Times", {atom("-1"), a}));
    return ev_.Evaluate(make("Times", {atom("-1"), make(f, {minusA})}));
}

Result Builtins::factorInteger(const LispPtr& x) const
{
    const auto q = exact(x);
    if (!q)
        return std::nullopt;
    if (q->n.is_zero())
        return make("List", {make("List", {atom("0"), atom("1")})});
    ZZ num = q->n;
    num.abs();
    std::map<ZZ, long> powers;
    if (!factorInto(num, powers, 1) || !factorInto(q->d, powers, -1))
        return std::nullopt;
    Args pairs;
    if (q->n.is_negative())
        pairs.push_back(make("List", {atom("-1"), atom("1")}));
    if (powers.empty() && !q->n.is_negative())
        pairs.push_back(make("List", {atom("1"), atom("1")}));
    for (const auto& [p, k] : powers)
        pairs.push_back(make("List", {atom(p.to_string()), atom(std::to_string(k))}));
    return make("List", pairs);
}

// D(u, x): what isn't known stays D(v, x) for the part v
LispPtr Builtins::derivative(const LispPtr& u, const LispPtr& x)
{
    if (freeQ(u, x))
        return atom("0");
    if (RubiSame(u, x))
        return atom("1");
    const LispString* h = head(u);
    const Args as = args(u);
    LispPtr d;
    if (h && *h == "Plus") {
        Args ts;
        for (const LispPtr& a : as)
            ts.push_back(derivative(a, x));
        d = make("Plus", ts);
    } else if (h && *h == "Times") {
        Args ts;
        for (std::size_t i = 0; i < as.size(); ++i) {
            if (freeQ(as[i], x))
                continue;
            Args fs;
            for (std::size_t j = 0; j < as.size(); ++j)
                fs.push_back(j == i ? derivative(as[i], x) : as[j]);
            ts.push_back(make("Times", fs));
        }
        d = make("Plus", ts);
    } else if (h && *h == "Power" && as.size() == 2) {
        const LispPtr &b = as[0], &e = as[1];
        if (freeQ(e, x))
            // e b^(e - 1) b'
            d = make("Times", {e, make("Power", {b, make("Plus", {e, atom("-1")})}), derivative(b, x)});
        else if (freeQ(b, x))
            // b^e Log(b) e'
            d = make("Times", {u, make("Ln", {b}), derivative(e, x)});
        else
            // b^e (e' Log(b) + e b'/b)
            d = make("Times", {u, make("Plus", {make("Times", {derivative(e, x), make("Ln", {b})}),
                                               make("Times", {e, derivative(b, x), make("Power", {b, atom("-1")})})})});
    } else if (h && *h == "PolyLog" && as.size() == 2 && freeQ(as[0], x)) {
        // PolyLog(n - 1, a)/a a'
        d = make("Times", {make("PolyLog", {make("Plus", {as[0], atom("-1")}), as[1]}),
                           make("Power", {as[1], atom("-1")}), derivative(as[1], x)});
    } else if (h && as.size() == 1) {
        if (auto f = derivativeOf(*h, as[0]))
            d = make("Times", {*f, derivative(as[0], x)});
    }
    if (!d)
        return make("D", {u, x});
    return ev_.Evaluate(d);
}

// Rubi's UnifyTerm[term, lst, x], as its definition does it (#514): the
// first element of lst whose quotient by term simplifies to something free
// of x becomes (1 + quotient) term; term goes at the end when there's none.
// A quotient of two terms free of x but for a power of x with a numeric
// exponent, different exponents, isn't simplified: it can't be free of x,
// and UnifyTerm drops it. UnifySum does this for every pair of terms.
LispPtr Builtins::unifyTerm(const LispPtr& term, Args lst, const LispPtr& x)
{
    // the exponent of x in t, free of x but for x to a number; none else
    auto exponent = [&](const LispPtr& t) -> std::optional<LispPtr> {
        LispPtr k = atom("0");
        bool found = false;
        const bool product = head(t) && *head(t) == "Times";
        for (const LispPtr& g : product ? args(t) : Args{t}) {
            if (freeQ(g, x))
                continue;
            if (found)
                return std::nullopt;
            found = true;
            if (RubiSame(g, x))
                k = atom("1");
            else if (is(g, "Power", 2) && RubiSame(args(g)[0], x) && isNumber(args(g)[1]))
                k = args(g)[1];
            else
                return std::nullopt;
        }
        return k;
    };
    const auto k = exponent(term);
    for (LispPtr& e : lst) {
        if (k)
            if (const auto ke = exponent(e); ke && !RubiSame(*ke, *k))
                continue;
        const LispPtr q = ev_.Call(atom("Simplify"), {ev_.Call(atom("Times"), {e, ev_.Call(atom("Power"), {term, atom("-1")})})});
        if (freeQ(q, x)) {
            e = ev_.Call(atom("Times"), {ev_.Call(atom("Plus"), {atom("1"), q}), term});
            return make("List", lst);
        }
    }
    lst.push_back(term);
    return make("List", lst);
}

Result Builtins::call(const std::string& f, const Args& xs)
{
    const std::size_t n = xs.size();
    if (f == "PossibleZeroQ" && n == 1)
        return possibleZeroQ(xs[0]);
    if ((f == "Quiet" || f == "Refine") && (n == 1 || n == 2))
        return xs[0];
    // Equal(e1, e2, ...): each equal to the next; Unequal(e1, e2, ...): no
    // two equal
    if (f == "Equal" && n >= 1) {
        bool all = true;
        for (std::size_t i = 0; i + 1 < n; ++i) {
            const Result r = equal(xs[i], xs[i + 1]);
            if (r && (*r)->String() == env_.iFalse->String())
                return boolean(false);
            all = all && r;
        }
        return all ? Result(boolean(true)) : std::nullopt;
    }
    if (f == "Unequal" && n >= 1) {
        bool all = true;
        for (std::size_t i = 0; i < n; ++i)
            for (std::size_t j = i + 1; j < n; ++j) {
                const Result r = equal(xs[i], xs[j]);
                if (r && (*r)->String() == env_.iTrue->String())
                    return boolean(false);
                all = all && r;
            }
        return all ? Result(boolean(true)) : std::nullopt;
    }
    if ((f == "Greater" || f == "Less" || f == "GreaterEqual" || f == "LessEqual") && n >= 2)
        return comparison(f, xs);
    // Inequality(a, Less, b, LessEqual, c, ...): each neighbour's comparison
    // (#510); undecided ones leave it as it is
    if (f == "Inequality" && n >= 3 && n % 2 == 1) {
        bool all = true;
        for (std::size_t i = 1; i < n; i += 2) {
            const LispString* op = xs[i]->SubList() ? nullptr : xs[i]->String();
            if (!op || (*op != "Less" && *op != "LessEqual" && *op != "Greater" && *op != "GreaterEqual" &&
                        *op != "Equal" && *op != "Unequal"))
                return std::nullopt;
            const LispPtr r = ev_.Call(xs[i], {xs[i - 1], xs[i + 1]});
            if (!r->SubList() && r->String() == env_.iFalse->String())
                return boolean(false);
            all = all && !r->SubList() && r->String() == env_.iTrue->String();
        }
        return all ? Result(boolean(true)) : std::nullopt;
    }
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
    if (f == "UnifyTerm" && n == 3 && head(xs[1]) && *head(xs[1]) == "List")
        return unifyTerm(xs[0], args(xs[1]), xs[2]);
    // D(u, x) (#498)
    if (f == "D" && n == 2 && !xs[1]->SubList() && xs[1]->String() && !isNumber(xs[1]))
        return derivative(xs[0], xs[1]);
    // PolyLog(1, z) = -Log(1 - z), PolyLog(0, z) = z/(1 - z), as Mathematica
    // evaluates them (#498)
    if (f == "PolyLog" && n == 2 && isInteger(xs[0]) && (*xs[0]->String() == "1" || *xs[0]->String() == "0")) {
        const LispPtr oneMinus = make("Plus", {atom("1"), make("Times", {atom("-1"), xs[1]})});
        if (*xs[0]->String() == "1")
            return ev_.Evaluate(make("Times", {atom("-1"), make("Ln", {oneMinus})}));
        return ev_.Evaluate(make("Times", {xs[1], make("Power", {oneMinus, atom("-1")})}));
    }
    // #559
    if (f == "TrigReduce" && n == 1)
        return trigReduce(xs[0]);
    if (f == "TrigExpand" && n == 1)
        return trigExpand(xs[0]);
    if (f == "TrigToExp" && n == 1)
        return trigToExp(xs[0]);
    // Derivative(0, f, x) is f(x), as Mathematica's Derivative[0][f] is f
    // (#554)
    if (f == "Derivative" && n == 3 && isInteger(xs[0]) && *xs[0]->String() == "0")
        return ev_.Call(xs[1], {xs[2]});
    // Gamma(n) = (n - 1)! for a positive integer n
    if (f == "Gamma" && n == 1 && isInteger(xs[0]) && xs[0]->String()->size() <= 3
        && xs[0]->String()->front() != '-' && *xs[0]->String() != "0") {
        ZZ r(1);
        for (long k = 2; k < std::stol(*xs[0]->String()); ++k)
            r *= ZZ(static_cast<int>(k));
        return atom(r.to_string());
    }
    // Gamma(1, z) = E^(-z) and ExpIntegralE(0, z) = E^(-z)/z, as Mathematica
    // evaluates them (#553)
    if ((f == "Gamma" || f == "ExpIntegralE") && n == 2 && isInteger(xs[0])
        && *xs[0]->String() == (f == "Gamma" ? "1" : "0")) {
        const LispPtr e = make("Power", {atom("E"), make("Times", {atom("-1"), xs[1]})});
        if (f == "Gamma")
            return ev_.Evaluate(e);
        return ev_.Evaluate(make("Times", {e, make("Power", {xs[1], atom("-1")})}));
    }

    // #560
    if (n == 1 && (f == "Sin" || f == "Cos" || f == "Tan" || f == "Cot" || f == "Sec" || f == "Csc" || f == "Sinh"
                   || f == "Cosh" || f == "Tanh" || f == "Coth" || f == "Sech" || f == "Csch"))
        return trigValue(f, xs[0]);
    // Log(1) = 0, Log(E) = 1, Log(E^k) = k for a number k (#498)
    if (f == "Ln" && n == 1) {
        if (isInteger(xs[0]) && *xs[0]->String() == "1")
            return atom("0");
        if (!xs[0]->SubList() && xs[0]->String() && *xs[0]->String() == "E")
            return atom("1");
        if (is(xs[0], "Power", 2) && !args(xs[0])[0]->SubList() && *args(xs[0])[0]->String() == "E" &&
            isReal(args(xs[0])[1]) && !isFloat(args(xs[0])[1]))
            return args(xs[0])[1];
        return std::nullopt;
    }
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
        // the head of the evaluated arguments left: not evaluated again
        return ev_.Call(es[0], as);
    }
    if (f == "Part" && n >= 2)
        return part(xs[0], Args(xs.begin() + 1, xs.end()));
    if (auto r = lists(f, xs))
        return r;
    if (auto r = numbers(f, xs))
        return r;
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

// lists and expressions as lists (#484)
Result Builtins::lists(const std::string& f, const Args& xs)
{
    const std::size_t n = xs.size();
    if (f == "Identity" && n == 1)
        return xs[0];
    if (f == "ListQ" && n == 1) {
        const LispString* h = head(xs[0]);
        return boolean(h && *h == "List");
    }
    if (f == "AtomQ" && n == 1)
        return boolean(isAtom(xs[0]));
    if (f == "LeafCount" && n == 1) {
        std::function<long(const LispPtr&)> count = [&](const LispPtr& e) -> long {
            if (!e->SubList())
                return 1;
            long c = 0;
            for (const LispPtr& x : elements(e))
                c += count(x);
            return c;
        };
        return atom(std::to_string(count(xs[0])));
    }
    if (f == "Unique" && n <= 1) {
        static std::atomic<unsigned long> counter{0};
        std::string name = "$";
        if (n == 1 && !xs[0]->SubList() && xs[0]->String()) {
            name = *xs[0]->String();
            if (name.size() >= 2 && name.front() == '"')
                name = name.substr(1, name.size() - 2);
        }
        return atom(name + "$" + std::to_string(++counter));
    }
    if ((f == "Order") && n == 2) {
        const int o = RubiOrder(env_, xs[0], xs[1]);
        return atom(o < 0 ? "1" : o > 0 ? "-1" : "0");
    }
    if (f == "OrderedQ" && n == 1 && !isAtom(xs[0])) {
        const Args es = args(xs[0]);
        for (std::size_t i = 0; i + 1 < es.size(); ++i)
            if (RubiOrder(env_, es[i], es[i + 1]) > 0)
                return boolean(false);
        return boolean(true);
    }
    // Map(f, e), Scan(f, e) and Apply(f, e): f of e's arguments; an atom is
    // left alone
    if ((f == "Map" || f == "Scan" || f == "Apply") && n == 2) {
        const LispPtr& fn = xs[0];
        const LispPtr& e = xs[1];
        if (isAtom(e))
            return f == "Scan" ? atom("Null") : e;
        const Args es = elements(e);
        if (f == "Apply")
            return ev_.Call(fn, Args(es.begin() + 1, es.end()));
        if (f == "Scan") {
            try {
                for (std::size_t i = 1; i < es.size(); ++i)
                    ev_.Call(fn, {es[i]});
            } catch (const RubiReturn& r) {
                return r.value;
            }
            return atom("Null");
        }
        Args ys;
        for (std::size_t i = 1; i < es.size(); ++i)
            ys.push_back(ev_.Call(fn, {es[i]}));
        // the results are evaluated: only the call of e's head is left
        return ev_.Call(es[0], ys);
    }
    if (f == "ReplaceAll" && n == 2) {
        const LispString* hr = head(xs[1]);
        const Args rules = hr && *hr == "List" ? args(xs[1]) : Args{xs[1]};
        for (const LispPtr& r : rules) {
            const LispString* k = head(r);
            if (!k || (*k != "Rule" && *k != "RuleDelayed") || args(r).size() != 2)
                return std::nullopt;
        }
        return ev_.Evaluate(replaceAll(xs[0], rules));
    }
    // the rest work on a compound expression's arguments, whatever its head
    if (n == 0 || isAtom(xs[0]))
        return std::nullopt;
    const LispPtr& e = xs[0];
    const Args es = elements(e);
    const LispPtr h = es[0];
    const Args as(es.begin() + 1, es.end());
    // e's head of evaluated arguments: not evaluated again
    auto rebuild = [&](const Args& ys) { return ev_.Call(h, ys); };
    if ((f == "Append" || f == "Prepend") && n == 2) {
        Args ys = as;
        if (f == "Append")
            ys.push_back(xs[1]);
        else
            ys.insert(ys.begin(), xs[1]);
        return rebuild(ys);
    }
    if (f == "Reverse" && n == 1)
        return rebuild(Args(as.rbegin(), as.rend()));
    if (f == "Drop" && n == 2) {
        long from = 0, to = -1; // the positions to drop, 0-based, inclusive
        const long size = static_cast<long>(as.size());
        if (auto k = smallInteger(xs[1])) {
            if (*k >= 0) {
                from = 0;
                to = std::min(*k, size) - 1;
            } else {
                from = std::max(0L, size + *k);
                to = size - 1;
            }
        } else if (head(xs[1]) && *head(xs[1]) == "List") {
            const Args ks = args(xs[1]);
            auto a = ks.size() >= 1 ? smallInteger(ks[0]) : std::nullopt;
            auto b = ks.size() == 2 ? smallInteger(ks[1]) : a;
            if (!a || !b || ks.size() > 2)
                return std::nullopt;
            auto position = [&](long k) { return k > 0 ? k - 1 : size + k; };
            from = position(*a);
            to = position(*b);
            if (from < 0 || to >= size)
                return std::nullopt;
        } else
            return std::nullopt;
        Args ys;
        for (long i = 0; i < size; ++i)
            if (i < from || i > to)
                ys.push_back(as[static_cast<std::size_t>(i)]);
        return rebuild(ys);
    }
    if (f == "Flatten" && (n == 1 || n == 2)) {
        long levels = 1000000;
        if (n == 2) {
            auto k = smallInteger(xs[1]);
            if (!k)
                return std::nullopt;
            levels = *k;
        }
        Args ys;
        std::function<void(const LispPtr&, long)> flatten = [&](const LispPtr& x, long level) {
            const LispString* hx = head(x);
            if (level < levels && hx && head(e) && hx == head(e)) {
                for (const LispPtr& y : args(x))
                    flatten(y, level + 1);
            } else
                ys.push_back(x);
        };
        for (const LispPtr& a : as)
            flatten(a, 0);
        return rebuild(ys);
    }
    if (f == "Sort" && (n == 1 || n == 2)) {
        Args ys = as;
        if (n == 1)
            std::stable_sort(ys.begin(), ys.end(),
                             [&](const LispPtr& a, const LispPtr& b) { return RubiOrder(env_, a, b) < 0; });
        else
            std::stable_sort(ys.begin(), ys.end(),
                             [&](const LispPtr& a, const LispPtr& b) { return isTrue(ev_.Call(xs[1], {a, b})); });
        Args zs{h};
        zs.insert(zs.end(), ys.begin(), ys.end());
        return list(zs);
    }
    if (f == "MemberQ" && n == 2) {
        for (const LispPtr& a : as)
            if (matches(xs[1], a))
                return boolean(true);
        return boolean(false);
    }
    if (f == "DeleteCases" && n >= 2 && n <= 4) {
        long most = -1;
        if (n == 4) {
            auto k = smallInteger(xs[3]);
            if (!k)
                return std::nullopt;
            most = *k;
        }
        Args ys;
        for (const LispPtr& a : as) {
            if (most != 0 && matches(xs[1], a)) {
                if (most > 0)
                    --most;
                continue;
            }
            ys.push_back(a);
        }
        return rebuild(ys);
    }
    if (f == "Select" && (n == 2 || n == 3)) {
        long most = -1;
        if (n == 3) {
            auto k = smallInteger(xs[2]);
            if (!k)
                return std::nullopt;
            most = *k;
        }
        Args ys;
        for (const LispPtr& a : as) {
            if (most == 0)
                break;
            if (isTrue(ev_.Call(xs[1], {a}))) {
                ys.push_back(a);
                if (most > 0)
                    --most;
            }
        }
        return rebuild(ys);
    }
    if (f == "ReplacePart" && (n == 2 || n == 3)) {
        // ReplacePart(e, pos -> x), ReplacePart(e, {pos -> x, ...}), ReplacePart(e, x, pos)
        std::vector<std::pair<LispPtr, LispPtr>> changes;
        if (n == 3)
            changes.emplace_back(xs[2], xs[1]);
        else {
            const LispString* hr = head(xs[1]);
            const Args rules = hr && *hr == "List" ? args(xs[1]) : Args{xs[1]};
            for (const LispPtr& r : rules) {
                const LispString* k = head(r);
                if (!k || (*k != "Rule" && *k != "RuleDelayed") || args(r).size() != 2)
                    return std::nullopt;
                changes.emplace_back(args(r)[0], args(r)[1]);
            }
        }
        LispPtr r = e;
        for (const auto& [pos, x] : changes) {
            const LispString* hp = head(pos);
            const Args path = hp && *hp == "List" ? args(pos) : Args{pos};
            auto changed = replacePart(r, path, 0, x);
            if (!changed)
                return std::nullopt;
            r = *changed;
        }
        return ev_.Evaluate(r);
    }
    return std::nullopt;
}

// e with the rules applied to the largest subexpressions they match
LispPtr Builtins::replaceAll(const LispPtr& e, const Args& rules)
{
    for (const LispPtr& r : rules) {
        const Args lr = args(r);
        std::optional<LispPtr> result;
        ev_.Match(lr[0], e, [&](const RubiMatcher::Bindings& b) {
            result = ev_.Substitute(lr[1], b);
            return true;
        });
        if (result)
            return *result;
    }
    if (isAtom(e))
        return e;
    Args ys;
    for (const LispPtr& x : elements(e))
        ys.push_back(replaceAll(x, rules));
    return list(ys);
}

std::optional<LispPtr> Builtins::replacePart(const LispPtr& e, const Args& path, std::size_t i, const LispPtr& x)
{
    if (i == path.size())
        return x;
    auto k = smallInteger(path[i]);
    if (!k || isAtom(e))
        return std::nullopt;
    Args es = elements(e);
    long p = *k < 0 ? static_cast<long>(es.size()) + *k : *k;
    if (p < 0 || p >= static_cast<long>(es.size()))
        return std::nullopt;
    auto changed = replacePart(es[static_cast<std::size_t>(p)], path, i + 1, x);
    if (!changed)
        return std::nullopt;
    es[static_cast<std::size_t>(p)] = *changed;
    return list(es);
}

// numbers (#484)
Result Builtins::numbers(const std::string& f, const Args& xs)
{
    const std::size_t n = xs.size();
    if ((f == "Max" || f == "Min") && n >= 1) {
        Args all;
        for (const LispPtr& x : xs) {
            const LispString* h = head(x);
            if (h && *h == "List") {
                for (const LispPtr& y : args(x))
                    all.push_back(y);
            } else
                all.push_back(x);
        }
        if (all.empty())
            return std::nullopt;
        LispPtr best = all[0];
        for (std::size_t i = 1; i < all.size(); ++i) {
            const auto o = order(all[i], best);
            if (!o)
                return std::nullopt;
            if (f == "Max" ? *o > 0 : *o < 0)
                best = all[i];
        }
        if (all.size() == 1 && !order(best, best))
            return std::nullopt;
        return best;
    }
    if ((f == "GCD" || f == "LCM") && n >= 1) {
        std::vector<Q> qs;
        for (const LispPtr& x : xs) {
            auto q = exact(x);
            if (!q)
                return std::nullopt;
            qs.push_back(*q);
        }
        // gcd(a/b, c/d) = gcd(a, c)/lcm(b, d), lcm the other way round
        auto gcd = [](ZZ a, ZZ b) {
            ZZ g = yacas::mp::gcd(a, b);
            if (g.is_negative())
                g.neg();
            return g;
        };
        auto lcm = [&](const ZZ& a, const ZZ& b) {
            if (a.is_zero() || b.is_zero())
                return ZZ(0);
            ZZ p = a;
            p *= b;
            if (p.is_negative())
                p.neg();
            p /= gcd(a, b);
            return p;
        };
        const bool isGcd = f == "GCD";
        ZZ num = qs[0].n, den = qs[0].d;
        if (num.is_negative())
            num.neg();
        for (std::size_t i = 1; i < qs.size(); ++i) {
            num = isGcd ? gcd(num, qs[i].n) : lcm(num, qs[i].n);
            den = isGcd ? lcm(den, qs[i].d) : gcd(den, qs[i].d);
        }
        ZZ g = gcd(num, den);
        if (!g.is_zero() && !(g == ZZ(1))) {
            num /= g;
            den /= g;
        }
        return fromQ(Q{num, den});
    }
    // #510
    auto floorOf = [](const Q& q) {
        ZZ i = q.n;
        i /= q.d; // truncates towards zero
        ZZ back = i;
        back *= q.d;
        if (q.n.is_negative() && !(back == q.n))
            i -= ZZ(1);
        return i;
    };
    if (f == "Floor" && n == 1) {
        auto q = exact(xs[0]);
        if (!q)
            return std::nullopt;
        return atom(floorOf(*q).to_string());
    }
    if (f == "Quotient" && n == 2) {
        if (!isInteger(xs[0]) || !isInteger(xs[1]))
            return std::nullopt;
        Q q{ZZ(std::string_view(*xs[0]->String())), ZZ(std::string_view(*xs[1]->String()))};
        if (q.d.is_zero())
            return std::nullopt;
        if (q.d.is_negative()) {
            q.n.neg();
            q.d.neg();
        }
        return atom(floorOf(q).to_string());
    }
    if ((f == "Factorial" || f == "Binomial") && n == (f == "Factorial" ? 1u : 2u)) {
        auto small = [&](const LispPtr& e) -> std::optional<long> {
            if (!isInteger(e) || e->String()->size() > 9)
                return std::nullopt;
            return std::stol(*e->String());
        };
        auto top = small(xs[0]);
        if (!top)
            return std::nullopt;
        const long k = f == "Factorial" ? *top : small(xs[1]).value_or(-1);
        if (k < 0 || k > 100000)
            return std::nullopt;
        // n (n - 1) ... (n - k + 1) / k!, for any integer n
        ZZ num(1), den(1);
        for (long i = 0; i < k; ++i) {
            num *= ZZ(static_cast<int>(*top - i));
            if (f == "Binomial")
                den *= ZZ(static_cast<int>(i + 1));
        }
        num /= den;
        return atom(num.to_string());
    }
    // FunctionExpand(Gamma(n, z)), n a positive integer, as Mathematica's:
    // (n - 1)! E^(-z) Sum(z^k/k!, k = 0 ... n - 1); anything else as it is,
    // since the rules use it for nothing else (#546)
    if (f == "FunctionExpand" && n == 1) {
        const LispPtr& g = xs[0];
        if (is(g, "Gamma", 2) && isInteger(args(g)[0]) && args(g)[0]->String()->size() <= 3) {
            const long m = std::stol(*args(g)[0]->String());
            if (m >= 1 && m <= 100) {
                const LispPtr z = args(g)[1];
                Args ts;
                ZZ factorial(1);
                for (long k = 0; k < m; ++k) {
                    if (k > 0)
                        factorial *= ZZ(static_cast<int>(k));
                    ts.push_back(make("Times", {make("Rational", {atom("1"), atom(factorial.to_string())}),
                                                make("Power", {z, atom(std::to_string(k))})}));
                }
                // factorial is (m - 1)! now
                return ev_.Evaluate(make("Times", {atom(factorial.to_string()),
                                                   make("Power", {atom("E"), make("Times", {atom("-1"), z})}),
                                                   make("Plus", ts)}));
            }
        }
        return g;
    }
    if ((f == "IntegerPart" || f == "FractionalPart") && n == 1) {
        auto q = exact(xs[0]);
        if (!q)
            return std::nullopt;
        ZZ i = q->n;
        i /= q->d; // truncates towards zero
        if (f == "IntegerPart")
            return atom(i.to_string());
        ZZ r = i;
        r *= q->d;
        ZZ m = q->n;
        r.neg();
        m += r;
        ZZ g = yacas::mp::gcd(m, q->d);
        if (g.is_negative())
            g.neg();
        ZZ d = q->d;
        if (!g.is_zero() && !(g == ZZ(1))) {
            m /= g;
            d /= g;
        }
        return fromQ(Q{m, d});
    }
    if (f == "Mod" && n == 2) {
        auto a = exact(xs[0]);
        auto b = exact(xs[1]);
        if (!a || !b || b->n.is_zero() || !(a->d == ZZ(1)) || !(b->d == ZZ(1)))
            return std::nullopt;
        ZZ r = a->n;
        r %= b->n;
        if (!r.is_zero() && r.is_negative() != b->n.is_negative())
            r += b->n;
        return atom(r.to_string());
    }
    if (f == "CoprimeQ" && n >= 2) {
        for (std::size_t i = 0; i < n; ++i)
            for (std::size_t j = i + 1; j < n; ++j) {
                if (!isInteger(xs[i]) || !isInteger(xs[j]))
                    return boolean(false);
                ZZ g = yacas::mp::gcd(ZZ(std::string_view(*xs[i]->String())), ZZ(std::string_view(*xs[j]->String())));
                if (g.is_negative())
                    g.neg();
                if (!(g == ZZ(1)))
                    return boolean(false);
            }
        return boolean(true);
    }
    if (f == "Sign" && n == 1) {
        const auto o = order(xs[0], atom("0"));
        if (!o)
            return std::nullopt;
        return atom(std::to_string(*o));
    }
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
    // yacas's Simplify, when the numbers can't tell. Should it fail, u is
    // not known to be zero; the message it left is dropped, since nothing
    // failed for the user
    const std::string messages = env_.iErrorOutput.str();
    try {
        LispPtr y, r;
        FromRubiForm(env_, y, u);
        LispPtr c = make("Simplify", {y});
        env_.iEvaluator->Eval(env_, r, c);
        return boolean(!r->SubList() && r->String() && *r->String() == "0");
    } catch (const LispErrUserInterrupt&) {
        throw;
    } catch (const LispError&) {
        env_.iErrorOutput.str("");
        env_.iErrorOutput.clear();
        env_.iErrorOutput << messages;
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
                              "Rest", "Most", "Part", "IntegersQ", "FractionQ", "RationalQ", "HalfIntegerQ",
                              // #484
                              "Map", "Apply", "Scan", "Select", "MemberQ", "DeleteCases", "ReplaceAll", "ReplacePart",
                              "Append", "Prepend", "Drop", "Flatten", "Sort", "Reverse", "Order", "OrderedQ", "ListQ",
                              "AtomQ", "LeafCount", "Identity", "Unique", "Max", "Min", "GCD", "LCM", "IntegerPart",
                              "FractionalPart", "FactorInteger", "CoprimeQ", "Mod", "Sign",
                              // #510
                              "Floor", "Quotient", "Factorial", "Binomial", "Inequality",
                              // #546
                              "FunctionExpand",
                              // #514
                              "UnifyTerm",
                              // #498
                              "D", "Ln", "PolyLog",
                              // #559
                              "TrigReduce", "TrigExpand", "TrigToExp",
                              // #554
                              "Derivative",
                              // #553
                              "Gamma", "ExpIntegralE",
                              // #560
                              "Sin", "Cos", "Tan", "Cot", "Sec", "Csc", "Sinh", "Cosh", "Tanh", "Coth", "Sech",
                              "Csch",
                              // #486
                              "Expand", "Distribute", "Coefficient", "CoefficientList", "Exponent", "PolynomialQ",
                              "Numerator", "Denominator", "Together", "PolynomialQuotient", "PolynomialRemainder",
                              "PolynomialQuotientRemainder", "Apart", "Simplify", "FullSimplify",
                              // #440
                              "Cancel", "PolynomialGCD", "Discriminant", "Factor", "FactorSquareFree",
                              "FactorSquareFreeList"})
            m[s] = true;
        return m;
    }();
    // integers and rationals of any size (#600)
    if (f && *f == "FactorInteger" && args.size() == 1)
        return Builtins(aEnvironment, aEvaluator).factorInteger(args[0]);
    // ArcTanh(-z) = -ArcTanh(z) and so on (#595)
    if (f && args.size() == 1 && OddFunctions.contains(*f))
        return Builtins(aEnvironment, aEvaluator).oddValue(*f, args[0]);
    if (!f || !names.count(*f))
        return std::nullopt;
    if (auto r = RubiPolynomial(aEnvironment, aEvaluator, *f, args))
        return r;
    return Builtins(aEnvironment, aEvaluator).call(*f, args);
}
