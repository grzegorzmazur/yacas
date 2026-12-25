// The canonical evaluator of the Rubi engine; see yacas/rubicanonical.h for
// what it does.

#include "yacas/rubicanonical.h"

#include "yacas/lispatom.h"
#include "yacas/lispenvironment.h"
#include "yacas/numbers.h"
#include "yacas/standard.h"

#include <algorithm>
#include <cctype>
#include <map>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#define RESULT aEnvironment.iStack[aStackTop]
#define ARGUMENT(i) aEnvironment.iStack[aStackTop + i]

namespace {

using yacas::mp::ZZ;
using Args = std::vector<LispPtr>;

// ================================================================ integers

bool divides(const ZZ& p, const ZZ& n)
{
    ZZ r = n;
    r %= p;
    return r.is_zero();
}

// whether z fits comfortably into a long
bool small(const ZZ& z)
{
    return z.no_bits() <= 30;
}

long toLong(const ZZ& z)
{
    return std::stol(z.to_string());
}

// the integer part of n^(1/k), n >= 0, k >= 2
ZZ iroot(const ZZ& n, unsigned k)
{
    ZZ x(1);
    x <<= static_cast<unsigned>((n.no_bits() + k - 1) / k);
    for (;;) {
        ZZ t = x;
        t.pow(k - 1);
        ZZ y = n;
        y /= t;
        ZZ s = x;
        s *= static_cast<int>(k - 1);
        y += s;
        y /= static_cast<int>(k);
        if (!(y < x))
            return x;
        x = std::move(y);
    }
}

const std::vector<int>& smallPrimes()
{
    static const std::vector<int> primes = [] {
        std::vector<int> ps;
        std::vector<bool> composite(1000, false);
        for (int i = 2; i < 1000; ++i) {
            if (composite[i])
                continue;
            ps.push_back(i);
            for (int j = i * i; j < 1000; j += i)
                composite[j] = true;
        }
        return ps;
    }();
    return primes;
}

// n > 0 as a product of powers of the primes below 1000 and of what is
// left over, which is taken as a prime after taking out perfect powers
std::vector<std::pair<ZZ, long>> factor(ZZ n)
{
    std::vector<std::pair<ZZ, long>> out;
    for (int p : smallPrimes()) {
        ZZ pp(p);
        pp *= p;
        if (n < pp)
            break;
        long m = 0;
        const ZZ zp(p);
        while (divides(zp, n)) {
            n /= p;
            ++m;
        }
        if (m)
            out.emplace_back(zp, m);
    }
    if (ZZ(1) < n) {
        long m = 1;
        for (bool again = true; again;) {
            again = false;
            // all prime factors of n are above 1000, i.e. 10 bits
            for (unsigned k = 2; n.no_bits() >= 10 * k; ++k) {
                ZZ r = iroot(n, k);
                ZZ rk = r;
                rk.pow(k);
                if (rk == n) {
                    n = std::move(r);
                    m *= k;
                    again = true;
                    break;
                }
            }
        }
        out.emplace_back(n, m);
    }
    return out;
}

// =============================================================== rationals

// n/d with d > 0 and gcd(n, d) = 1
struct Q {
    ZZ n, d;

    Q() : n(0), d(1) {}
    explicit Q(int i) : n(i), d(1) {}
    Q(ZZ nn, ZZ dd) : n(std::move(nn)), d(std::move(dd))
    {
        if (d.is_negative()) {
            n.neg();
            d.neg();
        }
        if (d == 1)
            return;
        const ZZ g = gcd(n, d);
        if (g != 1) {
            n /= g;
            d /= g;
        }
    }

    int sign() const { return n.is_zero() ? 0 : (n.is_negative() ? -1 : 1); }
    bool isZero() const { return n.is_zero(); }
    bool isInt() const { return d == 1; }
    bool operator==(const Q&) const = default;
};

Q operator+(const Q& a, const Q& b)
{
    ZZ n = a.n;
    n *= b.d;
    ZZ m = b.n;
    m *= a.d;
    n += m;
    ZZ d = a.d;
    d *= b.d;
    return Q(std::move(n), std::move(d));
}

Q operator-(Q a)
{
    a.n.neg();
    return a;
}

Q operator-(const Q& a, const Q& b)
{
    return a + (-b);
}

Q operator*(const Q& a, const Q& b)
{
    ZZ n = a.n;
    n *= b.n;
    ZZ d = a.d;
    d *= b.d;
    return Q(std::move(n), std::move(d));
}

Q inverse(const Q& a)
{
    return Q(a.d, a.n);
}

Q abs(Q a)
{
    a.n.abs();
    return a;
}

int compare(const Q& a, const Q& b)
{
    ZZ l = a.n;
    l *= b.d;
    ZZ r = b.n;
    r *= a.d;
    return l < r ? -1 : (r < l ? 1 : 0);
}

bool operator<(const Q& a, const Q& b)
{
    return compare(a, b) < 0;
}

// towards zero
ZZ trunc(const Q& a)
{
    ZZ t = a.n;
    t /= a.d;
    return t;
}

ZZ floor(const Q& a)
{
    ZZ t = trunc(a);
    if (a.n.is_negative() && !a.isInt())
        t -= 1;
    return t;
}

// a^k, a != 0 when k < 0
Q power(const Q& a, long k)
{
    const Q b = k < 0 ? inverse(a) : a;
    const unsigned e = static_cast<unsigned>(k < 0 ? -k : k);
    ZZ n = b.n;
    ZZ d = b.d;
    n.pow(e);
    d.pow(e);
    return Q(std::move(n), std::move(d));
}

// a = s^q * r with s > 0 and r free of q-th powers, for a > 0
std::pair<Q, Q> rootOut(const Q& a, long q)
{
    ZZ sn(1), rn(1), sd(1), rd(1);
    for (const auto& [p, m] : factor(a.n)) {
        for (long i = 0; i < m / q; ++i)
            sn *= p;
        for (long i = 0; i < m % q; ++i)
            rn *= p;
    }
    for (const auto& [p, m] : factor(a.d)) {
        for (long i = 0; i < m / q; ++i)
            sd *= p;
        for (long i = 0; i < m % q; ++i)
            rd *= p;
    }
    return {Q(sn, sd), Q(rn, rd)};
}

// largest number of bits an exact power may have before it is left alone
constexpr unsigned long maxPowerBits = 1ul << 20;

// =================================================================== numbers

// an exact rational or a float
struct Real {
    bool exact = true;
    Q q;
    RefPtr<BigNumber> f;

    static Real of(Q q)
    {
        Real r;
        r.q = std::move(q);
        return r;
    }

    static Real of(const RefPtr<BigNumber>& f)
    {
        Real r;
        r.exact = false;
        r.f = f;
        return r;
    }
};

struct Num {
    Real re, im;
};

bool exactZero(const Real& r)
{
    return r.exact && r.q.isZero();
}

class Canonicalizer {
public:
    explicit Canonicalizer(LispEnvironment& env) :
        env_(env),
        Plus_(name("Plus")), Times_(name("Times")), Power_(name("Power")),
        Rational_(name("Rational")), Complex_(name("Complex")), Derivative_(name("Derivative")),
        E_(name("E")), Ln_(name("Ln")), Pi_(name("Pi")), Indeterminate_(name("Indeterminate")),
        zero_(integer(ZZ(0))), one_(integer(ZZ(1))), minusOne_(integer(ZZ(-1)))
    {
        static const char* const names[2][6] = {{"Sin", "Cos", "Tan", "Cot", "Sec", "Csc"},
                                                {"Sinh", "Cosh", "Tanh", "Coth", "Sech", "Csch"}};
        for (int f = 0; f < 2; ++f)
            for (int i = 0; i < 6; ++i)
                trig_[f][i] = name(names[f][i]);
    }

    LispPtr eval(const LispPtr& e);
    // h(as), as canonical already
    LispPtr top(const LispString* h, const Args& as);
    int order(const LispPtr& a, const LispPtr& b);

private:
    const LispString* name(const char* s) { return env_.HashTable().LookUp(s); }

    // ---------------------------------------------------------- structure

    static const LispString* head(const LispPtr& e)
    {
        LispPtr* sub = e->SubList();
        if (!sub || !*sub)
            return nullptr;
        return (*sub)->String();
    }

    static Args args(const LispPtr& e)
    {
        Args out;
        LispPtr* sub = e->SubList();
        if (sub && *sub)
            for (LispIterator it((*sub)->Nixed()); it.getObj(); ++it)
                out.push_back(*it);
        return out;
    }

    bool is(const LispPtr& e, const LispString* h, std::size_t n) const
    {
        return head(e) == h && args(e).size() == n;
    }

    static LispPtr make(const LispPtr& h, const Args& as)
    {
        LispObject* first = h->Copy();
        LispPtr* tail = &first->Nixed();
        for (const LispPtr& a : as) {
            *tail = a->Copy();
            tail = &(*tail)->Nixed();
        }
        return LispPtr(LispSubList::New(first));
    }

    LispPtr make(const LispString* h, const Args& as)
    {
        return make(LispPtr(LispAtom::New(env_, *h)), as);
    }

    static LispPtr integer(const ZZ& z) { return LispPtr(new LispNumber(new BigNumber(z))); }

    // the arguments of nested calls of h, spliced
    void flatten(const LispString* h, const Args& in, Args& out) const
    {
        for (const LispPtr& a : in) {
            if (head(a) == h) {
                Args inner = args(a);
                out.insert(out.end(), inner.begin(), inner.end());
            } else {
                out.push_back(a);
            }
        }
    }

    // base and exponent; anything but a power is its own base, exponent 1
    std::pair<LispPtr, LispPtr> baseExp(const LispPtr& e) const
    {
        if (is(e, Power_, 2)) {
            Args be = args(e);
            return {be[0], be[1]};
        }
        return {e, one_};
    }

    // ------------------------------------------------------------ numbers

    int prec() const { return env_.BinaryPrecision(); }

    RefPtr<BigNumber> newFloat()
    {
        RefPtr<BigNumber> z(new BigNumber("0", prec()));
        z->Precision(prec());
        return z;
    }

    RefPtr<BigNumber> toFloat(const Real& r)
    {
        if (!r.exact)
            return r.f;
        BigNumber n(r.q.n);
        n.BecomeFloat(prec());
        BigNumber d(r.q.d);
        d.BecomeFloat(prec());
        RefPtr<BigNumber> z = newFloat();
        z->Divide(n, d, prec());
        return z;
    }

    static int sign(const Real& r) { return r.exact ? r.q.sign() : r.f->Sign(); }

    Real add(const Real& a, const Real& b)
    {
        if (a.exact && b.exact)
            return Real::of(a.q + b.q);
        if (exactZero(a))
            return b;
        if (exactZero(b))
            return a;
        RefPtr<BigNumber> z = newFloat();
        z->Add(*toFloat(a), *toFloat(b), prec());
        return Real::of(z);
    }

    Real mul(const Real& a, const Real& b)
    {
        if (exactZero(a) || exactZero(b))
            return Real();
        if (a.exact && b.exact)
            return Real::of(a.q * b.q);
        RefPtr<BigNumber> z = newFloat();
        z->Multiply(*toFloat(a), *toFloat(b), prec());
        return Real::of(z);
    }

    Real neg(const Real& a)
    {
        if (a.exact)
            return Real::of(-a.q);
        RefPtr<BigNumber> z = newFloat();
        z->Negate(*a.f);
        return Real::of(z);
    }

    // 1/a, a != 0
    Real inv(const Real& a)
    {
        if (a.exact)
            return Real::of(inverse(a.q));
        BigNumber one(ZZ(1));
        one.BecomeFloat(prec());
        RefPtr<BigNumber> z = newFloat();
        z->Divide(one, *a.f, prec());
        return Real::of(z);
    }

    Real absolute(const Real& a) { return sign(a) < 0 ? neg(a) : a; }

    int compare(const Real& a, const Real& b)
    {
        if (a.exact && b.exact)
            return ::compare(a.q, b.q);
        RefPtr<BigNumber> x = toFloat(a);
        RefPtr<BigNumber> y = toFloat(b);
        return x->LessThan(*y) ? -1 : (y->LessThan(*x) ? 1 : 0);
    }

    static Num num(Q q) { return Num{Real::of(std::move(q)), Real()}; }
    static Num num(int i) { return num(Q(i)); }

    // an inexact zero imaginary part counts as real
    static bool isReal(const Num& n) { return sign(n.im) == 0; }
    static bool isZero(const Num& n) { return sign(n.re) == 0 && sign(n.im) == 0; }
    static bool isExactZero(const Num& n) { return exactZero(n.re) && exactZero(n.im); }

    static std::optional<Q> exactRational(const Num& n)
    {
        if (n.re.exact && exactZero(n.im))
            return n.re.q;
        return std::nullopt;
    }

    static bool isExact(const Num& n, int v)
    {
        auto q = exactRational(n);
        return q && *q == Q(v);
    }

    static std::optional<ZZ> exactInteger(const Num& n)
    {
        auto q = exactRational(n);
        if (q && q->isInt())
            return q->n;
        return std::nullopt;
    }

    Num add(const Num& a, const Num& b) { return Num{add(a.re, b.re), add(a.im, b.im)}; }

    Num mul(const Num& a, const Num& b)
    {
        if (isReal(a) && isReal(b))
            return Num{mul(a.re, b.re), Real()};
        return Num{add(mul(a.re, b.re), neg(mul(a.im, b.im))),
                   add(mul(a.re, b.im), mul(a.im, b.re))};
    }

    std::optional<Num> inv(const Num& a)
    {
        if (isZero(a))
            return std::nullopt;
        if (isReal(a))
            return Num{inv(a.re), Real()};
        const Real di = inv(add(mul(a.re, a.re), mul(a.im, a.im)));
        return Num{mul(a.re, di), neg(mul(a.im, di))};
    }

    std::optional<Num> power(const Num& b, long k)
    {
        Num x = b;
        if (k < 0) {
            auto i = inv(b);
            if (!i)
                return std::nullopt;
            x = *i;
            k = -k;
        }
        Num r = num(1);
        while (k) {
            if (k & 1)
                r = mul(r, x);
            k >>= 1;
            if (k)
                x = mul(x, x);
        }
        return r;
    }

    // I^p
    static Num unitI(long p)
    {
        switch (((p % 4) + 4) % 4) {
        case 0:
            return num(1);
        case 1:
            return Num{Real(), Real::of(Q(1))};
        case 2:
            return num(-1);
        default:
            return Num{Real(), Real::of(Q(-1))};
        }
    }

    std::optional<ZZ> integerAtom(const LispPtr& e) const
    {
        if (e->SubList())
            return std::nullopt;
        BigNumber* b = e->Number(env_.Precision());
        if (!b || !b->IsInt())
            return std::nullopt;
        return ZZ(std::string_view(*e->String()));
    }

    std::optional<Real> real(const LispPtr& e) const
    {
        if (!e->SubList()) {
            BigNumber* b = e->Number(env_.Precision());
            if (!b)
                return std::nullopt;
            if (b->IsInt())
                return Real::of(Q(ZZ(std::string_view(*e->String())), ZZ(1)));
            return Real::of(RefPtr<BigNumber>(b));
        }
        if (is(e, Rational_, 2)) {
            Args pq = args(e);
            auto p = integerAtom(pq[0]);
            auto q = integerAtom(pq[1]);
            if (p && q && !q->is_zero())
                return Real::of(Q(*p, *q));
        }
        return std::nullopt;
    }

    std::optional<Num> numeric(const LispPtr& e) const
    {
        if (auto r = real(e))
            return Num{*r, Real()};
        if (is(e, Complex_, 2)) {
            Args ri = args(e);
            auto re = real(ri[0]);
            auto im = real(ri[1]);
            if (re && im)
                return Num{*re, *im};
        }
        return std::nullopt;
    }

    LispPtr expr(const Real& r)
    {
        if (!r.exact)
            return LispPtr(new LispNumber(r.f.ptr()));
        if (r.q.isInt())
            return integer(r.q.n);
        return make(Rational_, {integer(r.q.n), integer(r.q.d)});
    }

    LispPtr expr(const Num& n)
    {
        if (isReal(n))
            return expr(n.re);
        return make(Complex_, {expr(n.re), expr(n.im)});
    }

    LispPtr expr(const Q& q) { return expr(Real::of(q)); }

    // ---------------------------------------------------------- radicals

    // Power(b, e) with an exact rational b > 0 and a fraction e
    bool isRadical(const LispPtr& f, Q* b = nullptr, Q* e = nullptr) const
    {
        if (!is(f, Power_, 2))
            return false;
        Args be = args(f);
        auto nb = numeric(be[0]);
        auto ne = numeric(be[1]);
        if (!nb || !ne)
            return false;
        auto qb = exactRational(*nb);
        auto qe = exactRational(*ne);
        if (!qb || !qe || qb->sign() <= 0 || qe->isInt())
            return false;
        if (b)
            *b = *qb;
        if (e)
            *e = *qe;
        return true;
    }

    std::optional<std::pair<Q, Args>> radicals(const Q& r, const std::vector<std::pair<Q, Q>>& rs);
    std::optional<LispPtr> rationalPower(const Q& b, const Q& e);
    LispPtr minusOnePower(const Q& e);
    std::optional<LispPtr> numberPower(const Num& b, const Num& e);
    void normalizeRadicals(Num& c, Args& factors);
    void intoIntegerPowers(Num& c, Args& factors);

    // ------------------------------------------------------- arithmetic

    LispPtr plus(const Args& in, int depth = 0);
    LispPtr times(const Args& in, int depth = 0);
    LispPtr power(const LispPtr& b, const LispPtr& e);
    LispPtr product(const Num& c, Args factors);

    // leading number and the rest of a term
    std::pair<Num, LispPtr> coefficient(const LispPtr& t) const
    {
        if (head(t) == Times_) {
            Args fs = args(t);
            if (fs.size() >= 2) {
                if (auto c = numeric(fs[0])) {
                    fs.erase(fs.begin());
                    return {*c, fs.size() == 1 ? fs[0] : make(LispPtr(LispAtom::New(env_, *Times_)), fs)};
                }
            }
        }
        return {num(1), t};
    }

    // number term (0 if none) and the other terms of a sum; anything else
    // is a sum of itself
    std::pair<Num, Args> constantTerm(const LispPtr& t) const
    {
        if (head(t) != Plus_)
            return {num(0), Args{t}};
        Args ts = args(t);
        if (!ts.empty()) {
            if (auto n = numeric(ts[0])) {
                ts.erase(ts.begin());
                return {*n, ts};
            }
        }
        return {num(0), ts};
    }

    // head and arguments of a call; Derivative(n, f, x) is Mathematica's
    // Derivative[n][f][x], whose head is Derivative[n][f]
    std::pair<LispPtr, Args> call(const LispPtr& e) const
    {
        Args as = args(e);
        if (head(e) == Derivative_ && as.size() == 3)
            return {make(LispPtr(LispAtom::New(env_, *Derivative_)), {as[0], as[1]}), {as[2]}};
        return {*e->SubList(), as};
    }

    void sort(Args& es)
    {
        std::stable_sort(es.begin(), es.end(),
                         [this](const LispPtr& a, const LispPtr& b) { return order(a, b) < 0; });
    }

    // ---------------------------------------------------------------- trig

    // the family (0 circular, 1 hyperbolic) and index in trig_ of a call of
    // one of the twelve functions with one argument
    std::optional<std::pair<int, int>> trigFunction(const LispPtr& e) const
    {
        const LispString* h = head(e);
        if (!h || args(e).size() != 1)
            return std::nullopt;
        for (int f = 0; f < 2; ++f)
            for (int i = 0; i < 6; ++i)
                if (trig_[f][i] == h)
                    return std::make_pair(f, i);
        return std::nullopt;
    }

    bool trigFactors(Args& factors);

    // -------------------------------------------------------------- order

    int numberOrder(const Num& a, const Num& b);
    int atomOrder(const LispPtr& a, const LispPtr& b) const;
    int fromTheEnd(const Args& a, const Args& b);

    LispEnvironment& env_;
    const LispString *Plus_, *Times_, *Power_, *Rational_, *Complex_, *Derivative_, *E_, *Ln_, *Pi_, *Indeterminate_;
    // Sin, Cos, Tan, Cot, Sec, Csc and Sinh ... Csch
    const LispString* trig_[2][6];
    LispPtr zero_, one_, minusOne_;
};

// ================================================================ radicals

// r * Product(b^e for (b, e) in rs), r and every b positive, every e a
// fraction: a rational coefficient and powers with fractional exponents,
// one per exponent; nothing when a power would be too big
std::optional<std::pair<Q, Args>> Canonicalizer::radicals(const Q& r,
                                                          const std::vector<std::pair<Q, Q>>& rs)
{
    std::map<ZZ, Q> exps;
    for (const auto& [b, e] : rs) {
        for (const auto& [p, m] : factor(b.n))
            exps[p] = exps[p] + e * Q(static_cast<int>(m));
        for (const auto& [p, m] : factor(b.d))
            exps[p] = exps[p] - e * Q(static_cast<int>(m));
    }

    // the coefficient's factors of the same primes
    ZZ cn = r.n;
    ZZ cd = r.d;
    for (auto& [p, x] : exps) {
        int k = 0;
        while (divides(p, cn)) {
            cn /= p;
            ++k;
        }
        while (divides(p, cd)) {
            cd /= p;
            --k;
        }
        if (k)
            x = x + Q(k);
    }

    Q c(cn, cd);
    std::map<Q, std::pair<ZZ, ZZ>> groups; // |fraction| -> (numerator, denominator)
    for (const auto& [p, x] : exps) {
        if (x.isZero())
            continue;
        const ZZ ip = trunc(x);
        const Q f = x - Q(ip, ZZ(1));
        if (!ip.is_zero()) {
            if (!small(ip) || p.no_bits() * static_cast<unsigned long>(std::abs(toLong(ip))) > maxPowerBits)
                return std::nullopt;
            c = c * ::power(Q(p, ZZ(1)), toLong(ip));
        }
        if (!f.isZero()) {
            auto& g = groups.try_emplace(abs(f), ZZ(1), ZZ(1)).first->second;
            (f.sign() > 0 ? g.first : g.second) *= p;
        }
    }

    Args out;
    for (const auto& [f, nd] : groups) {
        const auto& [n, d] = nd;
        if (d == 1)
            out.push_back(make(Power_, {integer(n), expr(f)}));
        else if (n == 1)
            out.push_back(make(Power_, {integer(d), expr(-f)}));
        else
            out.push_back(make(Power_, {expr(Q(n, d)), expr(f)}));
    }
    return std::make_pair(c, out);
}

// (-1)^e with the exponent reduced to 0 < e < 1
LispPtr Canonicalizer::minusOnePower(const Q& e)
{
    const ZZ k = floor(e * Q(ZZ(1), ZZ(2)));
    ZZ two_k = k;
    two_k *= 2;
    const Q r = e - Q(two_k, ZZ(1)); // 0 <= r < 2
    if (r.isZero())
        return one_;
    if (r == Q(1))
        return minusOne_;
    if (r == Q(ZZ(1), ZZ(2)))
        return expr(unitI(1));
    if (r == Q(ZZ(3), ZZ(2)))
        return expr(unitI(3));
    if (r < Q(1))
        return make(Power_, {minusOne_, expr(r)});
    return make(Times_, {minusOne_, make(Power_, {minusOne_, expr(r - Q(1))})});
}

// b^e for a rational b != 0 and a fraction e
std::optional<LispPtr> Canonicalizer::rationalPower(const Q& b, const Q& e)
{
    if (!small(e.n) || !small(e.d))
        return std::nullopt;

    if (b.sign() > 0) {
        auto r = radicals(Q(1), {{b, e}});
        if (!r)
            return std::nullopt;
        return product(num(r->first), r->second);
    }

    if (b == Q(-1))
        return minusOnePower(e);

    const Q a = -b;
    if (e.d == 2) {
        // (-a)^(p/2) = I^p * a^(p/2)
        auto r = radicals(Q(1), {{a, e}});
        if (!r)
            return std::nullopt;
        return product(mul(unitI(toLong(e.n)), num(r->first)), r->second);
    }

    // take out q-th powers, keep the sign under the root
    const auto [s, rest] = rootOut(a, toLong(e.d));
    const long p = toLong(e.n);
    if (s.n.no_bits() * static_cast<unsigned long>(std::abs(p)) > maxPowerBits)
        return std::nullopt;
    Q c = ::power(s, p);
    if (rest == Q(1))
        return times({expr(c), minusOnePower(e)});
    const ZZ k = trunc(e);
    const Q f = e - Q(k, ZZ(1));
    c = c * ::power(-rest, toLong(k));
    return product(num(c), {make(Power_, {expr(-rest), expr(f)})});
}

// b^e for numbers b and e, if there is something to compute
std::optional<LispPtr> Canonicalizer::numberPower(const Num& b, const Num& e)
{
    if (auto k = exactInteger(e)) {
        if (!small(*k))
            return std::nullopt;
        const long kk = toLong(*k);
        if (auto q = exactRational(b)) {
            if (q->isZero())
                return kk > 0 ? std::optional<LispPtr>(zero_) : std::nullopt;
            const unsigned long bits = std::max(q->n.no_bits(), q->d.no_bits());
            if (bits * static_cast<unsigned long>(std::abs(kk)) > maxPowerBits)
                return std::nullopt;
            return expr(::power(*q, kk));
        }
        if (b.re.exact && b.im.exact) {
            const unsigned long bits = 1 + std::max({b.re.q.n.no_bits(), b.re.q.d.no_bits(),
                                                     b.im.q.n.no_bits(), b.im.q.d.no_bits()});
            if (bits * static_cast<unsigned long>(std::abs(kk)) > maxPowerBits)
                return std::nullopt;
        }
        auto r = power(b, kk);
        if (!r)
            return std::nullopt;
        return expr(*r);
    }

    if (isExactZero(b)) {
        if (isReal(e) && sign(e.re) > 0)
            return zero_;
        return std::nullopt;
    }

    auto qe = exactRational(e);
    if (!qe)
        return std::nullopt;
    if (auto qb = exactRational(b))
        return rationalPower(*qb, *qe);
    // I^r = (-1)^(r/2), (-I)^r = (-1)^(-r/2)
    if (exactZero(b.re) && b.im.exact && abs(b.im.q) == Q(1))
        return minusOnePower(*qe * Q(b.im.q.n, ZZ(2)));
    return std::nullopt;
}

// radicals of a product, and its coefficient, in canonical form
void Canonicalizer::normalizeRadicals(Num& c, Args& factors)
{
    std::vector<std::pair<Q, Q>> rs;
    Args rest;
    for (const LispPtr& f : factors) {
        Q b, e;
        if (isRadical(f, &b, &e))
            rs.emplace_back(b, e);
        else
            rest.push_back(f);
    }
    if (rs.empty())
        return;

    // the coefficient is a unit times a positive rational r
    Num unit = c;
    Q r(1);
    if (auto q = exactRational(c)) {
        unit = num(q->sign());
        r = abs(*q);
    } else if (exactZero(c.re) && c.im.exact) {
        unit = Num{Real(), Real::of(Q(c.im.q.sign()))};
        r = abs(c.im.q);
    }

    auto n = radicals(r, rs);
    if (!n)
        return;
    c = mul(unit, num(n->first));
    rest.insert(rest.end(), n->second.begin(), n->second.end());
    factors = rest;
}

// a rational coefficient into powers of integers with symbolic exponents:
// 4*2^x is 2^(2+x)
void Canonicalizer::intoIntegerPowers(Num& c, Args& factors)
{
    auto q = exactRational(c);
    if (!q || q->isZero() || abs(*q) == Q(1))
        return;
    const int s = q->sign();
    ZZ n = abs(*q).n;
    ZZ d = q->d;
    for (LispPtr& f : factors) {
        if (!is(f, Power_, 2))
            continue;
        Args be = args(f);
        auto base = integerAtom(be[0]);
        if (!base || *base < ZZ(2) || numeric(be[1]))
            continue;
        int k = 0;
        while (divides(*base, n)) {
            n /= *base;
            ++k;
        }
        while (divides(*base, d)) {
            d /= *base;
            --k;
        }
        if (k)
            f = power(be[0], plus({be[1], integer(ZZ(k))}));
    }
    if (s < 0)
        n.neg();
    c = num(Q(n, d));
}

// ============================================================== arithmetic

LispPtr Canonicalizer::product(const Num& c, Args factors)
{
    if (isExactZero(c))
        return zero_;
    sort(factors);
    if (factors.empty())
        return expr(c);
    if (isExact(c, 1))
        return factors.size() == 1 ? factors[0] : make(Times_, factors);
    factors.insert(factors.begin(), expr(c));
    return make(Times_, factors);
}

// Mathematica writes the trig functions of one argument with integer
// exponents as Sin^a*Cos^b written with Tan, Cot, Sec and Csc wherever it can
// (#562): Csc^-a*Sec^-b for a, b <= 0, Tan^t*Sin^(a-t)*Sec^(-b-t) with
// t = min(a, -b) for a > 0 > b, Cot^t*Csc^(-a-t)*Cos^(b-t) with
// t = min(-a, b) for a < 0 < b, and the same for the hyperbolic functions;
// whether factors changed
bool Canonicalizer::trigFactors(Args& factors)
{
    // Sin^a*Cos^b of each function
    static const long sinExp[6] = {1, 0, 1, -1, 0, -1};
    static const long cosExp[6] = {0, 1, -1, 1, -1, 0};

    struct Group {
        int family;
        LispPtr arg;
        long a = 0, b = 0;
        std::vector<std::size_t> at;
        // the factors as they are: function index and exponent
        std::vector<std::pair<int, long>> in;
    };
    std::vector<Group> groups;
    for (std::size_t k = 0; k < factors.size(); ++k) {
        auto [base, x] = baseExp(factors[k]);
        auto fi = trigFunction(base);
        if (!fi)
            continue;
        auto n = numeric(x);
        auto z = n ? exactInteger(*n) : std::nullopt;
        if (!z || !small(*z))
            continue;
        const long e = toLong(*z);
        if (e > 1000 || e < -1000)
            continue;
        const LispPtr arg = args(base)[0];
        auto g = std::find_if(groups.begin(), groups.end(),
                              [&](const Group& h) { return h.family == fi->first && order(h.arg, arg) == 0; });
        if (g == groups.end()) {
            groups.push_back(Group{fi->first, arg});
            g = groups.end() - 1;
        }
        g->a += e * sinExp[fi->second];
        g->b += e * cosExp[fi->second];
        g->at.push_back(k);
        g->in.emplace_back(fi->second, e);
    }

    bool changed = false;
    std::vector<bool> removed(factors.size(), false);
    Args added;
    for (Group& g : groups) {
        // indices of Sin, Cos, Tan, Cot, Sec, Csc
        std::vector<std::pair<int, long>> out;
        const auto put = [&](int i, long e) {
            if (e > 0)
                out.emplace_back(i, e);
        };
        const long a = g.a, b = g.b;
        if (a >= 0 && b >= 0) {
            put(0, a);
            put(1, b);
        } else if (a <= 0 && b <= 0) {
            put(5, -a);
            put(4, -b);
        } else if (a > 0) {
            const long t = std::min(a, -b);
            put(2, t);
            put(0, a - t);
            put(4, -b - t);
        } else {
            const long t = std::min(-a, b);
            put(3, t);
            put(5, -a - t);
            put(1, b - t);
        }
        std::sort(out.begin(), out.end());
        std::sort(g.in.begin(), g.in.end());
        if (out == g.in)
            continue;
        changed = true;
        for (std::size_t k : g.at)
            removed[k] = true;
        for (const auto& [i, e] : out) {
            LispPtr f = make(trig_[g.family][i], {g.arg});
            added.push_back(e == 1 ? f : make(Power_, {f, integer(ZZ(e))}));
        }
    }
    if (!changed)
        return false;
    Args kept;
    for (std::size_t k = 0; k < factors.size(); ++k)
        if (!removed[k])
            kept.push_back(factors[k]);
    kept.insert(kept.end(), added.begin(), added.end());
    factors = kept;
    return true;
}

LispPtr Canonicalizer::plus(const Args& in, int depth)
{
    Args ts;
    flatten(Plus_, in, ts);

    Num sum = num(0);
    bool haveNumber = false;
    std::vector<std::pair<LispPtr, Num>> terms;
    for (const LispPtr& t : ts) {
        if (auto n = numeric(t)) {
            sum = add(sum, *n);
            haveNumber = true;
            continue;
        }
        auto [c, rest] = coefficient(t);
        bool found = false;
        for (auto& [r, k] : terms) {
            if (order(r, rest) == 0) {
                k = add(k, c);
                found = true;
                break;
            }
        }
        if (!found)
            terms.emplace_back(rest, c);
    }

    Args out;
    bool rebuilt = false;
    for (const auto& [r, k] : terms) {
        if (isExactZero(k))
            continue;
        if (isExact(k, 1)) {
            out.push_back(r);
            continue;
        }
        LispPtr t = times({expr(k), r});
        if (auto n = numeric(t)) {
            sum = add(sum, *n);
            haveNumber = true;
            continue;
        }
        // the coefficient may have changed the rest: Sqrt(2)/2 is 1/Sqrt(2)
        if (order(coefficient(t).second, r) != 0)
            rebuilt = true;
        out.push_back(t);
    }
    if (haveNumber && !isExactZero(sum))
        out.push_back(expr(sum));

    if (rebuilt && depth < 8) {
        for (std::size_t i = 0; i < out.size(); ++i)
            for (std::size_t j = i + 1; j < out.size(); ++j)
                if (order(coefficient(out[i]).second, coefficient(out[j]).second) == 0)
                    return plus(out, depth + 1);
    }

    if (out.empty())
        return haveNumber ? expr(sum) : zero_;
    sort(out);
    return out.size() == 1 ? out[0] : make(Plus_, out);
}

LispPtr Canonicalizer::times(const Args& in, int depth)
{
    Args fs;
    flatten(Times_, in, fs);

    struct Group {
        LispPtr base;
        Args exps;
        LispPtr original;
    };

    Num c = num(1);
    std::vector<Group> groups;
    for (const LispPtr& f : fs) {
        if (auto n = numeric(f)) {
            c = mul(c, *n);
            continue;
        }
        auto [b, x] = baseExp(f);
        auto same = std::find_if(groups.begin(), groups.end(),
                                 [&](const Group& g) { return order(g.base, b) == 0; });
        if (same == groups.end())
            groups.push_back(Group{b, {x}, f});
        else
            same->exps.push_back(x);
    }
    if (isExactZero(c))
        return zero_;

    Args factors;
    bool again = false;
    for (const Group& g : groups) {
        if (g.exps.size() == 1) {
            factors.push_back(g.original);
            continue;
        }
        LispPtr p = power(g.base, plus(g.exps));
        if (auto n = numeric(p)) {
            c = mul(c, *n);
        } else if (head(p) == Times_) {
            for (const LispPtr& f : args(p)) {
                if (auto m = numeric(f))
                    c = mul(c, *m);
                else
                    factors.push_back(f);
            }
            again = true;
        } else {
            factors.push_back(p);
        }
    }
    if (isExactZero(c))
        return zero_;

    // what came out of a power may combine with the other factors
    if (again && depth < 8) {
        Args all{expr(c)};
        all.insert(all.end(), factors.begin(), factors.end());
        return times(all, depth + 1);
    }

    trigFactors(factors);
    normalizeRadicals(c, factors);
    intoIntegerPowers(c, factors);

    // -(a + b) is -a - b
    if (factors.size() == 1 && isExact(c, -1) && head(factors[0]) == Plus_) {
        Args ts;
        for (const LispPtr& t : args(factors[0]))
            ts.push_back(times({minusOne_, t}));
        return plus(ts);
    }

    return product(c, factors);
}

LispPtr Canonicalizer::power(const LispPtr& b, const LispPtr& e)
{
    // E^Log(z) is z and E^(c Log(z)) is z^c, one Log(z) among the factors
    // (#547)
    if (!b->SubList() && b->String() == E_) {
        if (is(e, Ln_, 1))
            return args(e)[0];
        if (head(e) == Times_) {
            const Args fs = args(e);
            std::size_t logs = 0, at = 0;
            for (std::size_t i = 0; i < fs.size(); ++i)
                if (is(fs[i], Ln_, 1)) {
                    ++logs;
                    at = i;
                }
            if (logs == 1) {
                Args rest = fs;
                rest.erase(rest.begin() + static_cast<long>(at));
                return power(args(fs[at])[0], times(rest));
            }
        }
    }

    const auto nb = numeric(b);
    const auto ne = numeric(e);

    if (ne && isExactZero(*ne)) {
        if (nb && isZero(*nb))
            return make(Power_, {b, e});
        return one_;
    }
    if (ne && isExact(*ne, 1))
        return b;
    if (nb && isExact(*nb, 1))
        return b;

    if (nb && ne) {
        if (auto r = numberPower(*nb, *ne))
            return *r;
        return make(Power_, {b, e});
    }

    // E^(I*Pi*n/2) is I^n (#568)
    if (!b->SubList() && b->String() == E_ && is(e, Times_, 2)) {
        const Args cp = args(e);
        const auto c = numeric(cp[0]);
        if (c && !cp[1]->SubList() && cp[1]->String() == Pi_ && exactZero(c->re) && c->im.exact) {
            const Q h = c->im.q * Q(2);
            if (h.isInt() && small(h.n)) {
                const long n = ((toLong(h.n) % 4) + 4) % 4;
                if (n == 0)
                    return one_;
                if (n == 2)
                    return minusOne_;
                return expr(Num{Real::of(Q(0)), Real::of(Q(n == 1 ? 1 : -1))});
            }
        }
    }

    if (nb) {
        // (1/d)^x is d^(-x)
        auto q = exactRational(*nb);
        if (q && q->n == 1 && ZZ(1) < q->d)
            return power(integer(q->d), times({minusOne_, e}));
        return make(Power_, {b, e});
    }

    const bool integerExponent = ne && exactInteger(*ne);

    // 1/Sin(x) is Csc(x) (#562)
    if (integerExponent && trigFunction(b)) {
        Args fs{make(Power_, {b, e})};
        if (trigFactors(fs))
            return product(num(1), fs);
    }

    // (x^a)^n
    if (is(b, Power_, 2)) {
        Args xa = args(b);
        bool ok = integerExponent;
        if (!ok) {
            auto a = numeric(xa[1]);
            ok = a && isReal(*a) && compare(a->re, Real::of(Q(-1))) > 0
                 && compare(a->re, Real::of(Q(1))) <= 0;
        }
        if (ok)
            return power(xa[0], times({xa[1], e}));
    }

    // (a*b)^n
    if (head(b) == Times_) {
        Args fs = args(b);
        if (integerExponent) {
            Args ps;
            for (const LispPtr& f : fs)
                ps.push_back(power(f, e));
            return times(ps);
        }
        // exact positive numbers come out
        Args out, in;
        for (const LispPtr& f : fs) {
            auto n = numeric(f);
            auto q = n ? exactRational(*n) : std::nullopt;
            if (q) {
                if (abs(*q) != Q(1))
                    out.push_back(expr(abs(*q)));
                if (q->sign() < 0)
                    in.push_back(minusOne_);
            } else if (isRadical(f)) {
                out.push_back(f);
            } else {
                in.push_back(f);
            }
        }
        if (out.empty())
            return make(Power_, {b, e});
        Args ps;
        for (const LispPtr& o : out)
            ps.push_back(power(o, e));
        ps.push_back(power(times(in), e));
        return times(ps);
    }

    return make(Power_, {b, e});
}

LispPtr Canonicalizer::eval(const LispPtr& e)
{
    LispPtr* sub = e->SubList();
    if (!sub || !*sub)
        return e;

    const LispString* h = (*sub)->String();
    if (!h) {
        Args as;
        for (const LispPtr& a : args(e))
            as.push_back(eval(a));
        return make(eval(*sub), as);
    }

    if (h == Rational_ || h == Complex_) {
        if (auto n = numeric(e))
            return expr(*n);
    }

    Args as;
    for (const LispPtr& a : args(e))
        as.push_back(eval(a));
    return top(h, as);
}

LispPtr Canonicalizer::top(const LispString* h, const Args& as)
{
    // Rational(-1, 1 + 0) is a number once its arguments are
    if (h == Rational_ || h == Complex_) {
        LispPtr r = make(h, as);
        if (auto n = numeric(r))
            return expr(*n);
        return r;
    }

    if (h != Plus_ && h != Times_ && h != Power_)
        return make(h, as);
    // Indeterminate takes over a sum, a product or a power, as in
    // Mathematica: KernelSubst relies on it (#610)
    const auto indeterminate = [this](const LispPtr& a) { return !a->SubList() && a->String() == Indeterminate_; };
    if (std::any_of(as.begin(), as.end(), indeterminate))
        return LispPtr(LispAtom::New(env_, *Indeterminate_));
    if (h == Plus_)
        return plus(as);
    if (h == Times_)
        return times(as);
    if (as.size() == 2)
        return power(as[0], as[1]);
    return make(h, as);
}

// =================================================================== order

int Canonicalizer::numberOrder(const Num& a, const Num& b)
{
    if (int c = compare(a.re, b.re))
        return c;
    if (int c = compare(absolute(a.im), absolute(b.im)))
        return c;
    if (int c = compare(a.im, b.im))
        return c;
    const int ia = !a.re.exact + !a.im.exact;
    const int ib = !b.re.exact + !b.im.exact;
    return ia < ib ? -1 : (ib < ia ? 1 : 0);
}

int Canonicalizer::atomOrder(const LispPtr& a, const LispPtr& b) const
{
    const std::string& sa = *a->String();
    const std::string& sb = *b->String();
    const bool stringA = !sa.empty() && sa[0] == '"';
    const bool stringB = !sb.empty() && sb[0] == '"';
    if (stringA != stringB)
        return stringA ? -1 : 1;
    if (stringA)
        return sa < sb ? -1 : (sb < sa ? 1 : 0);

    // a < A < b < B
    const std::size_t n = std::min(sa.size(), sb.size());
    for (std::size_t i = 0; i < n; ++i) {
        const int ca = std::tolower(static_cast<unsigned char>(sa[i]));
        const int cb = std::tolower(static_cast<unsigned char>(sb[i]));
        if (ca != cb)
            return ca < cb ? -1 : 1;
    }
    if (sa.size() != sb.size())
        return sa.size() < sb.size() ? -1 : 1;
    for (std::size_t i = 0; i < n; ++i)
        if (sa[i] != sb[i])
            return std::islower(static_cast<unsigned char>(sa[i])) ? -1 : 1;
    return 0;
}

int Canonicalizer::fromTheEnd(const Args& a, const Args& b)
{
    std::size_t i = a.size();
    std::size_t j = b.size();
    while (i > 0 && j > 0)
        if (int c = order(a[--i], b[--j]))
            return c;
    if (i == j)
        return 0;
    return i == 0 ? -1 : 1;
}

int Canonicalizer::order(const LispPtr& a, const LispPtr& b)
{
    if (a.ptr() == b.ptr())
        return 0;

    const auto na = numeric(a);
    const auto nb = numeric(b);
    if (na && nb)
        return numberOrder(*na, *nb);
    if (na || nb)
        return na ? -1 : 1;

    const LispString* ha = head(a);
    const LispString* hb = head(b);

    // products: factors from the last, then the coefficients
    if (ha == Times_ || hb == Times_) {
        // the coefficient and the other factors of a term
        auto factors = [&](const LispPtr& t, const LispString* h) -> std::pair<Num, Args> {
            if (h != Times_)
                return {num(1), Args{t}};
            Args fs = args(t);
            if (fs.size() >= 2)
                if (auto c = numeric(fs[0])) {
                    fs.erase(fs.begin());
                    return {*c, std::move(fs)};
                }
            return {num(1), std::move(fs)};
        };
        const auto [ca, fa] = factors(a, ha);
        const auto [cb, fb] = factors(b, hb);
        if (int c = fromTheEnd(fa, fb))
            return c;
        return numberOrder(ca, cb);
    }

    if (is(a, Power_, 2) || is(b, Power_, 2)) {
        auto [ba, ea] = baseExp(a);
        auto [bb, eb] = baseExp(b);
        if (int c = order(ba, bb))
            return c;
        return order(ea, eb);
    }

    // sums: terms from the last, then the numbers
    if (ha == Plus_ || hb == Plus_) {
        auto [ka, ta] = constantTerm(a);
        auto [kb, tb] = constantTerm(b);
        if (int c = fromTheEnd(ta, tb))
            return c;
        return numberOrder(ka, kb);
    }

    const bool atomA = !a->SubList();
    const bool atomB = !b->SubList();
    if (atomA && atomB)
        return atomOrder(a, b);
    if (atomA != atomB)
        return atomA ? -1 : 1;

    LispPtr* sa = a->SubList();
    LispPtr* sb = b->SubList();
    if (!*sa || !*sb)
        return !*sa && !*sb ? 0 : (!*sa ? -1 : 1);
    const auto [ha2, xa] = call(a);
    const auto [hb2, xb] = call(b);
    if (int c = order(ha2, hb2))
        return c;
    if (xa.size() != xb.size())
        return xa.size() < xb.size() ? -1 : 1;
    for (std::size_t i = 0; i < xa.size(); ++i)
        if (int c = order(xa[i], xb[i]))
            return c;
    return 0;
}

} // namespace

void RubiCanonical(LispEnvironment& aEnvironment, LispPtr& aResult, const LispPtr& aExpression)
{
    aResult = Canonicalizer(aEnvironment).eval(aExpression)->Copy();
}

void RubiCanonicalCall(LispEnvironment& aEnvironment, LispPtr& aResult, const LispString* aHead, const std::vector<LispPtr>& aArguments)
{
    aResult = Canonicalizer(aEnvironment).top(aHead, aArguments)->Copy();
}

int RubiOrder(LispEnvironment& aEnvironment, const LispPtr& a, const LispPtr& b)
{
    return Canonicalizer(aEnvironment).order(a, b);
}

void LispRubiCanonical(LispEnvironment& aEnvironment, int aStackTop)
{
    LispPtr result;
    RubiCanonical(aEnvironment, result, ARGUMENT(1));
    RESULT = result;
}

void LispRubiOrder(LispEnvironment& aEnvironment, int aStackTop)
{
    RESULT = LispAtom::New(aEnvironment, std::to_string(RubiOrder(aEnvironment, ARGUMENT(1), ARGUMENT(2))));
}
