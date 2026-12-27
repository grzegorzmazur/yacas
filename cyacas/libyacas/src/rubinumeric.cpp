// Numeric evaluation for the Rubi engine; see yacas/rubinumeric.h.

#include "yacas/rubinumeric.h"

#include "yacas/lispatom.h"
#include "yacas/lispenvironment.h"
#include "yacas/mp/zz.hpp"
#include "yacas/numbers.h"

#include <cmath>
#include <cstdint>
#include <cstdlib>
#include <limits>
#include <map>
#include <numbers>
#include <string>
#include <vector>

namespace {

using yacas::mp::ZZ;
using C = std::complex<long double>;
using R = long double;
using Args = std::vector<LispPtr>;

// the relative precision the evaluation counts on: long double's, except
// where long double is IEEE quad, as in WebAssembly, whose C library
// computes powl, expl, logl and the complex functions in double (#712)
constexpr R Epsilon = std::numeric_limits<R>::digits > 64 ? R(std::numeric_limits<double>::epsilon())
                                                          : std::numeric_limits<R>::epsilon();

constexpr int Probes = 8;
// points from RealPoints on give the symbols real values (#558)
constexpr int RealPoints = 1000;
constexpr int RealProbes = 4;

Args arguments(const LispPtr& e)
{
    Args out;
    if (LispPtr* sub = e->SubList()) {
        LispIterator it(*sub);
        if (it.getObj())
            ++it;
        for (; it.getObj(); ++it)
            out.push_back(*it);
    }
    return out;
}

const LispString* headName(const LispPtr& e)
{
    const LispPtr* sub = e->SubList();
    if (!sub || !*sub)
        return nullptr;
    return (*sub)->String();
}

// the text of an expression, to tell calls apart
void text(const LispPtr& e, std::string& out)
{
    if (LispPtr* sub = e->SubList()) {
        out += '(';
        for (LispIterator it(*sub); it.getObj(); ++it) {
            text(*it, out);
            out += ' ';
        }
        out += ')';
    } else if (const LispString* s = e->String()) {
        out += *s;
    }
}

std::uint64_t mix(std::uint64_t z)
{
    z += 0x9e3779b97f4a7c15ULL;
    z = (z ^ (z >> 30)) * 0xbf58476d1ce4e5b9ULL;
    z = (z ^ (z >> 27)) * 0x94d049bb133111ebULL;
    return z ^ (z >> 31);
}

std::uint64_t hash(const std::string& s)
{
    std::uint64_t h = 0xcbf29ce484222325ULL;
    for (unsigned char c : s) {
        h ^= c;
        h *= 0x100000001b3ULL;
    }
    return h;
}

// a value for name at point k: modulus in [0.5, 2), any argument, so that
// both signs, both half-planes and branch cuts all come up
C pointValue(const std::string& name, int k)
{
    const std::uint64_t a = mix(hash(name) ^ mix(static_cast<std::uint64_t>(k) + 1));
    const std::uint64_t b = mix(a);
    const R u = static_cast<R>(a >> 11) / static_cast<R>(1ULL << 53);
    const R v = static_cast<R>(b >> 11) / static_cast<R>(1ULL << 53);
    const R pi = std::numbers::pi_v<R>;
    // real points: either sign
    if (k >= RealPoints)
        return C((0.5L + 1.5L * u) * (v < 0.5L ? -1 : 1), 0);
    return std::polar(0.5L + 1.5L * u, -pi + 2 * pi * v);
}

bool finite(const C& z)
{
    return std::isfinite(z.real()) && std::isfinite(z.imag());
}

C ipow(C a, long long n)
{
    const bool negative = n < 0;
    unsigned long long m = negative ? 0ULL - static_cast<unsigned long long>(n) : static_cast<unsigned long long>(n);
    C r(1);
    while (m) {
        if (m & 1)
            r *= a;
        a *= a;
        m >>= 1;
    }
    return negative ? C(1) / r : r;
}

using Fn = C (*)(C);

// Mathematica's values on the branch cuts (issue #447). Its numbers have no
// signed zeros, and on a cut a function takes the value continuous with the
// counter-clockwise side: Log[-2.] is Log[2.] + I Pi, the limit from above,
// but ArcSin[2.] is the limit from below. The C++ functions go by the sign
// of a zero part, so the argument gets +0 parts, or -0 ones where
// Mathematica's side is the other.
C plain(C z)
{
    return C(z.real() + 0.0L, z.imag() + 0.0L);
}

C log_(C z)
{
    return std::log(plain(z));
}

C sqrt_(C z)
{
    return std::sqrt(plain(z));
}

// the cuts (-inf, -1) and (1, inf): continuous from below on (1, inf)
C belowRight(C z)
{
    z = plain(z);
    return z.imag() == 0 && z.real() > 1 ? C(z.real(), -0.0L) : z;
}

// the cuts (-i inf, -i) and (i, i inf): continuous from the left on (-i inf, -i)
C leftBelow(C z)
{
    z = plain(z);
    return z.real() == 0 && z.imag() < -1 ? C(-0.0L, z.imag()) : z;
}

C asin_(C z)
{
    return std::asin(belowRight(z));
}

C acos_(C z)
{
    return std::acos(belowRight(z));
}

C atan_(C z)
{
    return std::atan(leftBelow(z));
}

C asinh_(C z)
{
    return std::asinh(leftBelow(z));
}

C acosh_(C z)
{
    return std::acosh(plain(z));
}

C atanh_(C z)
{
    return std::atanh(belowRight(z));
}

const std::map<std::string, Fn>& functions()
{
    static const std::map<std::string, Fn> fs = {
        {"Ln", [](C z) { return log_(z); }},
        {"Log", [](C z) { return log_(z); }},
        {"Exp", [](C z) { return std::exp(z); }},
        {"Sqrt", [](C z) { return sqrt_(z); }},
        {"Sin", [](C z) { return std::sin(z); }},
        {"Cos", [](C z) { return std::cos(z); }},
        {"Tan", [](C z) { return std::tan(z); }},
        {"Cot", [](C z) { return C(1) / std::tan(z); }},
        {"Sec", [](C z) { return C(1) / std::cos(z); }},
        {"Csc", [](C z) { return C(1) / std::sin(z); }},
        {"sin", [](C z) { return std::sin(z); }},
        {"cos", [](C z) { return std::cos(z); }},
        {"tan", [](C z) { return std::tan(z); }},
        {"cot", [](C z) { return C(1) / std::tan(z); }},
        {"sec", [](C z) { return C(1) / std::cos(z); }},
        {"csc", [](C z) { return C(1) / std::sin(z); }},
        {"ArcSin", [](C z) { return asin_(z); }},
        {"ArcCos", [](C z) { return acos_(z); }},
        {"ArcTan", [](C z) { return atan_(z); }},
        {"ArcCot", [](C z) { return atan_(C(1) / z); }},
        {"ArcSec", [](C z) { return acos_(C(1) / z); }},
        {"ArcCsc", [](C z) { return asin_(C(1) / z); }},
        {"Sinh", [](C z) { return std::sinh(z); }},
        {"Cosh", [](C z) { return std::cosh(z); }},
        {"Tanh", [](C z) { return std::tanh(z); }},
        {"Coth", [](C z) { return C(1) / std::tanh(z); }},
        {"Sech", [](C z) { return C(1) / std::cosh(z); }},
        {"Csch", [](C z) { return C(1) / std::sinh(z); }},
        {"ArcSinh", [](C z) { return asinh_(z); }},
        {"ArcCosh", [](C z) { return acosh_(z); }},
        {"ArcTanh", [](C z) { return atanh_(z); }},
        {"ArcCoth", [](C z) { return atanh_(C(1) / z); }},
        {"ArcSech", [](C z) { return acosh_(C(1) / z); }},
        {"ArcCsch", [](C z) { return asinh_(C(1) / z); }},
        {"Abs", [](C z) { return C(std::abs(z)); }},
        {"Re", [](C z) { return C(z.real()); }},
        {"Im", [](C z) { return C(z.imag()); }},
        {"Conjugate", [](C z) { return std::conj(z); }},
    };
    return fs;
}

const std::map<std::string, R>& constants()
{
    static const std::map<std::string, R> cs = {
        {"Pi", std::numbers::pi_v<R>},
        {"E", std::numbers::e_v<R>},
        {"EulerGamma", std::numbers::egamma_v<R>},
        {"Catalan", 0.915965594177219015054603514932384110774L},
        {"GoldenRatio", std::numbers::phi_v<R>},
        {"Degree", std::numbers::pi_v<R> / 180},
    };
    return cs;
}

// functions that don't change a value
bool transparent(const std::string& f)
{
    static const char* const names[] = {"Together", "Simplify", "FullSimplify", "Expand", "Factor",
                                        "Cancel", "Refine", "Quiet", "Hold"};
    for (const char* n : names)
        if (f == n)
            return true;
    return false;
}

class Evaluator {
public:
    Evaluator(LispEnvironment& env, int k) : env_(env), k_(k) {}

    std::optional<RubiNumber> operator()(const LispPtr& e)
    {
        if (!e->SubList())
            return atom(e);
        const LispString* h = headName(e);
        const Args as = arguments(e);
        if (!h)
            return generic(e);
        const std::string& f = *h;
        if (f == "Rational" && as.size() == 2)
            return quotient(as);
        if (f == "Complex" && as.size() == 2) {
            auto re = (*this)(as[0]);
            auto im = (*this)(as[1]);
            if (!re || !im)
                return std::nullopt;
            const C v = re->value + C(0, 1) * im->value;
            return RubiNumber{v, re->error + im->error + std::abs(v), re->opaque || im->opaque,
                              re->symbolic || im->symbolic};
        }
        if (f == "Plus")
            return sum(as);
        if (f == "Times")
            return product(as);
        if (f == "Power" && as.size() == 2)
            return power(as[0], as[1]);
        if (transparent(f) && !as.empty())
            return (*this)(as[0]);
        const auto& fs = functions();
        if (const auto it = fs.find(f); it != fs.end() && as.size() == 1)
            return function(it->second, as[0]);
        return generic(e);
    }

private:
    std::optional<RubiNumber> atom(const LispPtr& e)
    {
        const LispString* s = e->String();
        if (!s || s->empty())
            return std::nullopt;
        if (e->Number(env_.Precision())) {
            char* end = nullptr;
            const R v = std::strtold(s->c_str(), &end);
            if (!std::isfinite(v))
                return std::nullopt;
            return RubiNumber{C(v), std::abs(v)};
        }
        if ((*s)[0] == '"')
            return std::nullopt;
        const auto& cs = constants();
        if (const auto it = cs.find(*s); it != cs.end())
            return RubiNumber{C(it->second), it->second};
        if (*s == "True" || *s == "False" || *s == "Null" || *s == "Infinity" || *s == "ComplexInfinity" ||
            *s == "Indeterminate" || k_ < 0)
            return std::nullopt;
        const C v = pointValue(*s, k_);
        return RubiNumber{v, std::abs(v), false, true};
    }

    // a value for a call the evaluation doesn't know
    std::optional<RubiNumber> generic(const LispPtr& e)
    {
        if (k_ < 0)
            return std::nullopt;
        std::string t;
        text(e, t);
        const C v = pointValue(t, k_);
        return RubiNumber{v, std::abs(v), true, true};
    }

    std::optional<RubiNumber> quotient(const Args& as)
    {
        auto p = (*this)(as[0]);
        auto q = (*this)(as[1]);
        if (!p || !q || q->value == C(0))
            return std::nullopt;
        const C v = p->value / q->value;
        return RubiNumber{v, 3 * std::abs(v), false, false};
    }

    std::optional<RubiNumber> sum(const Args& as)
    {
        RubiNumber r{C(0), 0};
        for (const LispPtr& a : as) {
            auto t = (*this)(a);
            if (!t)
                return std::nullopt;
            r.value += t->value;
            r.error += t->error;
            r.opaque = r.opaque || t->opaque;
            r.symbolic = r.symbolic || t->symbolic;
        }
        r.error += std::abs(r.value);
        return finite(r.value) ? std::optional(r) : std::nullopt;
    }

    std::optional<RubiNumber> product(const Args& as)
    {
        std::vector<RubiNumber> ts;
        for (const LispPtr& a : as) {
            auto t = (*this)(a);
            if (!t)
                return std::nullopt;
            ts.push_back(*t);
        }
        // the error of each factor times the others' sizes
        const std::size_t n = ts.size();
        std::vector<R> before(n + 1, 1), after(n + 1, 1);
        for (std::size_t i = 0; i < n; ++i)
            before[i + 1] = before[i] * std::abs(ts[i].value);
        for (std::size_t i = n; i > 0; --i)
            after[i - 1] = after[i] * std::abs(ts[i - 1].value);
        RubiNumber r{C(1), 0};
        for (std::size_t i = 0; i < n; ++i) {
            r.value *= ts[i].value;
            r.error += ts[i].error * before[i] * after[i + 1];
            r.opaque = r.opaque || ts[i].opaque;
            r.symbolic = r.symbolic || ts[i].symbolic;
        }
        r.error += std::abs(r.value);
        return finite(r.value) && std::isfinite(r.error) ? std::optional(r) : std::nullopt;
    }

    std::optional<RubiNumber> power(const LispPtr& base, const LispPtr& exponent)
    {
        auto b = (*this)(base);
        auto x = (*this)(exponent);
        if (!b || !x)
            return std::nullopt;
        const bool opaque = b->opaque || x->opaque;
        const bool symbolic = b->symbolic || x->symbolic;
        // an exact integer exponent
        const LispString* s = exponent->SubList() ? nullptr : exponent->String();
        BigNumber* n = s ? exponent->Number(env_.Precision()) : nullptr;
        if (n && n->IsInt() && s->size() < 10) {
            const long long m = std::stoll(*s);
            if (b->value == C(0)) {
                if (m <= 0)
                    return std::nullopt;
                return RubiNumber{C(0), std::pow(b->error, static_cast<R>(m)), opaque, symbolic};
            }
            const C v = ipow(b->value, m);
            const R e = std::abs(static_cast<R>(m)) * std::abs(v) / std::abs(b->value) * b->error + std::abs(v);
            if (!finite(v) || !std::isfinite(e))
                return std::nullopt;
            return RubiNumber{v, e, opaque, symbolic};
        }
        if (b->value == C(0)) {
            if (x->value.real() <= 0)
                return std::nullopt;
            return RubiNumber{C(0), std::pow(b->error, x->value.real()), opaque, symbolic};
        }
        const C l = log_(b->value);
        const C v = std::exp(x->value * l);
        const R e = std::abs(v) * (std::abs(x->value) * b->error / std::abs(b->value) + std::abs(l) * x->error) + std::abs(v);
        if (!finite(v) || !std::isfinite(e))
            return std::nullopt;
        return RubiNumber{v, e, opaque, symbolic};
    }

    std::optional<RubiNumber> function(Fn f, const LispPtr& arg)
    {
        auto a = (*this)(arg);
        if (!a)
            return std::nullopt;
        const C v = f(a->value);
        if (!finite(v))
            return std::nullopt;
        // the size of the derivative, by a central difference
        const R h = std::cbrt(Epsilon) * std::max<R>(1, std::abs(a->value));
        const R d = std::abs(f(a->value + h) - f(a->value - h)) / (2 * h);
        const R e = (std::isfinite(d) ? d : std::numeric_limits<R>::infinity()) * a->error + std::abs(v);
        return RubiNumber{v, e, a->opaque, a->symbolic};
    }

    LispEnvironment& env_;
    int k_;
};

// ----------------------------------------------------- exact evaluation

// n/d, d > 0, in lowest terms
struct Q {
    ZZ n, d;
};

Q rational(ZZ n, ZZ d)
{
    if (d.is_negative()) {
        n.neg();
        d.neg();
    }
    ZZ g = gcd(n, d);
    if (g.is_negative())
        g.neg();
    if (!g.is_zero() && !(g == ZZ(1))) {
        n /= g;
        d /= g;
    }
    return Q{std::move(n), std::move(d)};
}

Q add(const Q& a, const Q& b)
{
    ZZ n = a.n;
    n *= b.d;
    ZZ m = b.n;
    m *= a.d;
    n += m;
    ZZ d = a.d;
    d *= b.d;
    return rational(std::move(n), std::move(d));
}

Q multiply(const Q& a, const Q& b)
{
    ZZ n = a.n;
    n *= b.n;
    ZZ d = a.d;
    d *= b.d;
    return rational(std::move(n), std::move(d));
}

// the value of an expression made of rationals, symbols, Plus, Times and
// integer powers, the symbols having rational values from point k; nothing
// for other expressions or a division by zero
class Exact {
public:
    Exact(LispEnvironment& env, int k) : env_(env), k_(k) {}

    std::optional<Q> operator()(const LispPtr& e)
    {
        if (!e->SubList()) {
            const LispString* s = e->String();
            if (!s || s->empty())
                return std::nullopt;
            if (BigNumber* b = e->Number(env_.Precision()))
                return b->IsInt() ? std::optional(Q{ZZ(std::string_view(*s)), ZZ(1)}) : std::nullopt;
            if ((*s)[0] == '"' || constants().count(*s) || *s == "True" || *s == "False" || *s == "Null" ||
                *s == "Infinity" || *s == "ComplexInfinity" || *s == "Indeterminate")
                return std::nullopt;
            return point(*s);
        }
        const LispString* h = headName(e);
        if (!h)
            return std::nullopt;
        const Args as = arguments(e);
        if (*h == "Rational" && as.size() == 2) {
            auto p = (*this)(as[0]);
            auto q = (*this)(as[1]);
            if (!p || !q || q->n.is_zero() || !(p->d == ZZ(1)) || !(q->d == ZZ(1)))
                return std::nullopt;
            return rational(p->n, q->n);
        }
        if (*h == "Plus" || *h == "Times") {
            Q r{ZZ(*h == "Plus" ? 0 : 1), ZZ(1)};
            for (const LispPtr& a : as) {
                auto t = (*this)(a);
                if (!t)
                    return std::nullopt;
                r = *h == "Plus" ? add(r, *t) : multiply(r, *t);
            }
            return r;
        }
        if (*h == "Power" && as.size() == 2) {
            const LispString* s = as[1]->SubList() ? nullptr : as[1]->String();
            BigNumber* n = s ? as[1]->Number(env_.Precision()) : nullptr;
            if (!n || !n->IsInt() || s->size() > 4)
                return std::nullopt;
            const int m = std::stoi(*s);
            auto b = (*this)(as[0]);
            if (!b || (m < 0 && b->n.is_zero()))
                return std::nullopt;
            ZZ p = b->n, q = b->d;
            p.pow(static_cast<unsigned>(std::abs(m)));
            q.pow(static_cast<unsigned>(std::abs(m)));
            return m < 0 ? rational(std::move(q), std::move(p)) : Q{std::move(p), std::move(q)};
        }
        return std::nullopt;
    }

private:
    // a rational value for a symbol: numerator and denominator up to 2^20
    Q point(const std::string& name) const
    {
        const std::uint64_t a = mix(hash(name) ^ mix(static_cast<std::uint64_t>(k_) + 101));
        const int n = static_cast<int>(a & 0xfffff) + 1;
        const int d = static_cast<int>((a >> 20) & 0xfffff) + 1;
        return rational(ZZ((a >> 40) & 1 ? -n : n), ZZ(d));
    }

    LispEnvironment& env_;
    int k_;
};

} // namespace

std::optional<RubiNumber> RubiNumeric(LispEnvironment& aEnvironment, const LispPtr& e, int k)
{
    return Evaluator(aEnvironment, k)(e);
}

RubiZero RubiZeroValue(const RubiNumber& n)
{
    const R eps = Epsilon;
    const R size = std::abs(n.value);
    if (!std::isfinite(n.error))
        return RubiZero::Unknown;
    if (size <= 256 * eps * n.error)
        return RubiZero::Yes;
    if (size > (1 << 20) * eps * n.error)
        return RubiZero::No;
    return RubiZero::Unknown;
}

namespace {

// whether e's value at point k is clearly away from zero, no unknown
// function in it
bool clearlyNonzero(LispEnvironment& aEnvironment, const LispPtr& e, int k)
{
    const auto n = RubiNumeric(aEnvironment, e, k);
    return n && !n->opaque && RubiZeroValue(*n) == RubiZero::No;
}

// a rational function exactly: a nonzero one vanishes at a random point
// with a negligible probability; none for other expressions
std::optional<RubiZero> exactZero(LispEnvironment& aEnvironment, const LispPtr& e)
{
    for (int k = 0; k < 3; ++k) {
        const auto q = Exact(aEnvironment, k)(e);
        if (!q)
            return std::nullopt;
        if (!q->n.is_zero())
            return RubiZero::No;
    }
    return RubiZero::Yes;
}

// at complex points: zero at two of them (one when e has no symbols), and
// not clearly nonzero at real ones
RubiZero numericZero(LispEnvironment& aEnvironment, const LispPtr& e)
{
    int zeros = 0;
    int needed = 2;
    bool doubt = false;
    for (int k = 0; k < Probes; ++k) {
        const auto n = RubiNumeric(aEnvironment, e, k);
        if (!n)
            continue;
        if (!n->symbolic)
            needed = 1;
        switch (RubiZeroValue(*n)) {
        case RubiZero::No:
            // an unknown function's value may be what makes it zero
            if (!n->opaque)
                return RubiZero::No;
            doubt = true;
            break;
        case RubiZero::Yes:
            ++zeros;
            break;
        case RubiZero::Unknown:
            break;
        }
        if (!n->symbolic)
            break;
    }
    if (zeros < needed || doubt)
        return RubiZero::Unknown;
    // zero off the real line may not be zero on it: the logarithms in
    // Log(1 - c^2 x^2) - Log(-c^2 x^2) - Log(1 - 1/(c x)) - Log(1 + 1/(c x))
    // have their cuts there, and it is 2 Pi I for 0 < c x < 1 (#558)
    for (int k = RealPoints; k < RealPoints + RealProbes; ++k)
        if (clearlyNonzero(aEnvironment, e, k))
            return RubiZero::No;
    return RubiZero::Yes;
}

} // namespace

RubiZero RubiPossibleZero(LispEnvironment& aEnvironment, const LispPtr& e)
{
    // a value clearly away from zero at a point settles it; this costs far
    // less than the exact evaluation, whose numbers grow with the degree
    if (clearlyNonzero(aEnvironment, e, 0))
        return RubiZero::No;
    if (const auto z = exactZero(aEnvironment, e))
        return *z;
    return numericZero(aEnvironment, e);
}
