// Multivariate polynomials with integer coefficients for the Rubi engine;
// see yacas/rubimpoly.h.

#include "yacas/rubimpoly.h"

#include <algorithm>
#include <vector>
#include <random>
#include <optional>
#include <cstdint>
#include <numeric>
#include <string>
#include <utility>

using ZZ = RubiPoly::ZZ;

namespace {

bool divides(const ZZ& d, const ZZ& n)
{
    ZZ r = n;
    r %= d;
    return r.is_zero();
}

ZZ quotient(const ZZ& n, const ZZ& d)
{
    ZZ q = n;
    q /= d;
    return q;
}

ZZ absolute(ZZ z)
{
    z.abs();
    return z;
}

} // namespace

RubiPoly RubiPoly::constant(std::size_t variables, const ZZ& c)
{
    RubiPoly p(variables);
    p.add(Monomial(variables, 0), c);
    return p;
}

RubiPoly RubiPoly::variable(std::size_t variables, std::size_t v, unsigned k)
{
    RubiPoly p(variables);
    Monomial m(variables, 0);
    m[v] = k;
    p.add(m, ZZ(1));
    return p;
}

void RubiPoly::add(const Monomial& m, const ZZ& c)
{
    if (c.is_zero())
        return;
    auto [it, fresh] = terms_.try_emplace(m, c);
    if (!fresh) {
        it->second += c;
        if (it->second.is_zero())
            terms_.erase(it);
    }
}

bool RubiPoly::isConstant() const
{
    return terms_.empty() ||
           (terms_.size() == 1 && std::all_of(terms_.begin()->first.begin(), terms_.begin()->first.end(),
                                              [](unsigned k) { return k == 0; }));
}

ZZ RubiPoly::constantTerm() const
{
    auto it = terms_.find(Monomial(n_, 0));
    return it == terms_.end() ? ZZ(0) : it->second;
}

RubiPoly RubiPoly::operator+(const RubiPoly& p) const
{
    RubiPoly r = *this;
    for (const auto& [m, c] : p.terms_)
        r.add(m, c);
    return r;
}

RubiPoly RubiPoly::operator-() const
{
    RubiPoly r = *this;
    for (auto& t : r.terms_)
        t.second.neg();
    return r;
}

RubiPoly RubiPoly::operator-(const RubiPoly& p) const
{
    return *this + (-p);
}

RubiPoly RubiPoly::operator*(const RubiPoly& p) const
{
    RubiPoly r(n_);
    for (const auto& [m, c] : terms_)
        for (const auto& [q, d] : p.terms_) {
            Monomial s = m;
            for (std::size_t i = 0; i < n_; ++i)
                s[i] += q[i];
            ZZ cd = c;
            cd *= d;
            r.add(s, cd);
        }
    return r;
}

RubiPoly RubiPoly::operator*(const ZZ& c) const
{
    RubiPoly r(n_);
    if (c.is_zero())
        return r;
    for (const auto& [m, d] : terms_) {
        ZZ cd = d;
        cd *= c;
        r.terms_.emplace(m, cd);
    }
    return r;
}

RubiPoly RubiPoly::pow(unsigned k) const
{
    RubiPoly r = constant(n_, ZZ(1));
    RubiPoly b = *this;
    while (k) {
        if (k & 1)
            r = r * b;
        k >>= 1;
        if (k)
            b = b * b;
    }
    return r;
}

std::optional<RubiPoly> RubiPoly::divide(const RubiPoly& p) const
{
    if (p.isZero())
        return std::nullopt;
    const auto& [pm, pc] = *p.terms_.rbegin();
    RubiPoly r = *this, q(n_);
    while (!r.isZero()) {
        const auto [rm, rc] = *r.terms_.rbegin();
        Monomial m(n_);
        for (std::size_t i = 0; i < n_; ++i) {
            if (rm[i] < pm[i])
                return std::nullopt;
            m[i] = rm[i] - pm[i];
        }
        if (!divides(pc, rc))
            return std::nullopt;
        RubiPoly t(n_);
        t.add(m, quotient(rc, pc));
        q = q + t;
        r = r - t * p;
    }
    return q;
}

std::optional<RubiPoly> RubiPoly::divide(const ZZ& c) const
{
    if (c.is_zero())
        return std::nullopt;
    RubiPoly r(n_);
    for (const auto& [m, d] : terms_) {
        if (!divides(c, d))
            return std::nullopt;
        r.terms_.emplace(m, quotient(d, c));
    }
    return r;
}

int RubiPoly::degree(std::size_t v) const
{
    int k = -1;
    for (const auto& t : terms_)
        k = std::max(k, static_cast<int>(t.first[v]));
    return k;
}

std::vector<RubiPoly> RubiPoly::coefficients(std::size_t v) const
{
    std::vector<RubiPoly> cs(std::max(degree(v), 0) + 1, RubiPoly(n_));
    for (const auto& [m, c] : terms_) {
        Monomial s = m;
        s[v] = 0;
        cs[m[v]].add(s, c);
    }
    return cs;
}

RubiPoly RubiPoly::fromCoefficients(std::size_t variables, std::size_t v, const std::vector<RubiPoly>& cs)
{
    RubiPoly r(variables);
    for (std::size_t k = 0; k < cs.size(); ++k)
        for (const auto& [m, c] : cs[k].terms_) {
            Monomial s = m;
            s[v] += static_cast<unsigned>(k);
            r.add(s, c);
        }
    return r;
}

ZZ RubiPoly::content() const
{
    ZZ g(0);
    for (const auto& t : terms_) {
        g = yacas::mp::gcd(g, absolute(t.second));
        if (g == 1)
            break;
    }
    return g;
}

ZZ RubiPoly::leadingCoefficient() const
{
    return terms_.empty() ? ZZ(0) : terms_.rbegin()->second;
}

RubiPoly RubiPoly::normalized() const
{
    return leadingCoefficient().is_negative() ? -*this : *this;
}

// ------------------------------------------------------------------- gcd

namespace {

// arithmetic modulo a prime below 2^31
constexpr std::uint64_t Prime = 2147483629;

std::uint64_t modular(const ZZ& c)
{
    ZZ r = c;
    r %= ZZ(static_cast<int>(Prime));
    long long v = r.to_int();
    if (v < 0)
        v += static_cast<long long>(Prime);
    return static_cast<std::uint64_t>(v);
}

std::uint64_t power(std::uint64_t b, std::uint64_t e)
{
    std::uint64_t r = 1;
    for (; e; e >>= 1, b = b * b % Prime)
        if (e & 1)
            r = r * b % Prime;
    return r;
}

// the coefficients by power of v of p's image at the point, modulo Prime
std::vector<std::uint64_t> image(const RubiPoly& p, std::size_t v, const std::vector<std::uint64_t>& point)
{
    std::vector<std::uint64_t> cs(static_cast<std::size_t>(std::max(p.degree(v), 0)) + 1, 0);
    for (const auto& [m, c] : p.terms()) {
        std::uint64_t t = modular(c);
        for (std::size_t i = 0; i < m.size(); ++i)
            if (i != v && m[i])
                t = t * power(point[i], m[i]) % Prime;
        cs[m[v]] = (cs[m[v]] + t) % Prime;
    }
    return cs;
}

// the degree of the gcd of two polynomials modulo Prime
int gcdDegree(std::vector<std::uint64_t> a, std::vector<std::uint64_t> b)
{
    auto trim = [](std::vector<std::uint64_t>& p) {
        while (!p.empty() && p.back() == 0)
            p.pop_back();
    };
    trim(a);
    trim(b);
    while (!b.empty()) {
        // a mod b
        const std::uint64_t inverse = power(b.back(), Prime - 2);
        while (a.size() >= b.size()) {
            const std::uint64_t f = a.back() * inverse % Prime;
            const std::size_t shift = a.size() - b.size();
            for (std::size_t i = 0; i < b.size(); ++i)
                a[shift + i] = (a[shift + i] + Prime - f * b[i] % Prime) % Prime;
            trim(a);
        }
        std::swap(a, b);
    }
    return static_cast<int>(a.size()) - 1;
}

} // namespace

// whether the gcd of a and b, nonzero, has degree 0 in v, told by their
// images at a point modulo a prime. The image of the gcd divides the gcd of
// the images, and keeps its degree when the leading coefficients don't
// vanish there; a constant gcd of the images settles it.
bool RubiPoly::coprimeIn(const RubiPoly& a, const RubiPoly& b, std::size_t v)
{
    std::uint64_t seed = 0x9e3779b97f4a7c15ULL + v;
    for (int attempt = 0; attempt < 3; ++attempt) {
        std::vector<std::uint64_t> point(a.n_);
        for (auto& x : point) {
            seed = seed * 6364136223846793005ULL + 1442695040888963407ULL;
            x = (seed >> 33) % Prime;
        }
        const auto ia = image(a, v, point), ib = image(b, v, point);
        if (ia.back() == 0 || ib.back() == 0)
            continue;
        return gcdDegree(ia, ib) == 0;
    }
    return false;
}

RubiPoly RubiPoly::gcd(const RubiPoly& a, const RubiPoly& b)
{
    if (a.isZero())
        return b.normalized();
    if (b.isZero())
        return a.normalized();
    // most gcds are numbers: no variable of both in the gcd
    bool coprime = true;
    for (std::size_t v = 0; v < a.n_ && coprime; ++v)
        if (a.has(v) && b.has(v) && !coprimeIn(a, b, v))
            coprime = false;
    if (coprime)
        return constant(a.n_, yacas::mp::gcd(a.content(), b.content()));
    for (std::size_t v = 0; v < a.n_; ++v)
        if (a.has(v) || b.has(v))
            return gcdIn(a, b, v).normalized();
    return constant(a.n_, yacas::mp::gcd(absolute(a.constantTerm()), absolute(b.constantTerm())));
}

// the gcd of the coefficients in v
RubiPoly RubiPoly::contentIn(std::size_t v) const
{
    RubiPoly g(n_);
    for (const RubiPoly& c : coefficients(v)) {
        g = gcd(g, c);
        if (g.isConstant() && g.constantTerm() == 1)
            break;
    }
    return g;
}

// a and b nonzero, free of the variables before v, one of them with v
RubiPoly RubiPoly::gcdIn(const RubiPoly& a, const RubiPoly& b, std::size_t v)
{
    if (!a.has(v))
        return gcd(a, b.contentIn(v));
    if (!b.has(v))
        return gcd(b, a.contentIn(v));
    const RubiPoly ca = a.contentIn(v), cb = b.contentIn(v);
    return gcd(ca, cb) * primitiveGcd(*a.divide(ca), *b.divide(cb), v);
}

// the gcd of a and b, primitive in v and of positive degree in it, by the
// subresultant polynomial remainder sequence (Collins)
RubiPoly RubiPoly::primitiveGcd(RubiPoly a, RubiPoly b, std::size_t v)
{
    if (a.degree(v) < b.degree(v))
        std::swap(a, b);
    const std::size_t n = a.n_;
    RubiPoly g = constant(n, ZZ(1)), h = constant(n, ZZ(1));
    for (;;) {
        const int delta = a.degree(v) - b.degree(v);
        const RubiPoly r = pseudoRemainder(a, b, v);
        if (r.isZero())
            break;
        if (r.degree(v) == 0)
            return constant(n, ZZ(1));
        a = b;
        b = *r.divide(g * h.pow(delta));
        g = a.coefficients(v).back();
        h = delta == 0 ? h : *(g.pow(delta)).divide(h.pow(delta - 1));
    }
    return *b.divide(b.contentIn(v));
}

// lc(b)^(deg a - deg b + 1) a modulo b, in v
RubiPoly RubiPoly::pseudoRemainder(const RubiPoly& a, const RubiPoly& b, std::size_t v)
{
    const int db = b.degree(v);
    const RubiPoly lb = b.coefficients(v).back();
    int e = a.degree(v) - db + 1;
    RubiPoly r = a;
    while (!r.isZero() && r.degree(v) >= db) {
        const int dr = r.degree(v);
        const RubiPoly t = r.coefficients(v).back() * variable(a.n_, v, static_cast<unsigned>(dr - db));
        r = r * lb - t * b;
        --e;
    }
    return e > 0 ? r * lb.pow(static_cast<unsigned>(e)) : r;
}

// ------------------------------------------------------------ discriminant

// the resultant in v: the determinant of the Sylvester matrix, by Bareiss's
// fraction-free elimination
RubiPoly RubiPoly::resultant(const RubiPoly& a, const RubiPoly& b, std::size_t v)
{
    const std::size_t n = a.n_;
    const std::vector<RubiPoly> ca = a.coefficients(v), cb = b.coefficients(v);
    const std::size_t m = ca.size() - 1, k = cb.size() - 1, size = m + k;
    if (size == 0)
        return constant(n, ZZ(1));
    std::vector<std::vector<RubiPoly>> s(size, std::vector<RubiPoly>(size, RubiPoly(n)));
    for (std::size_t i = 0; i < k; ++i)
        for (std::size_t j = 0; j <= m; ++j)
            s[i][i + j] = ca[m - j];
    for (std::size_t i = 0; i < m; ++i)
        for (std::size_t j = 0; j <= k; ++j)
            s[k + i][i + j] = cb[k - j];
    bool negative = false;
    RubiPoly previous = constant(n, ZZ(1));
    for (std::size_t c = 0; c + 1 < size; ++c) {
        std::size_t p = c;
        while (p < size && s[p][c].isZero())
            ++p;
        if (p == size)
            return RubiPoly(n);
        if (p != c) {
            std::swap(s[p], s[c]);
            negative = !negative;
        }
        for (std::size_t i = c + 1; i < size; ++i) {
            for (std::size_t j = c + 1; j < size; ++j)
                s[i][j] = *(s[c][c] * s[i][j] - s[i][c] * s[c][j]).divide(previous);
            s[i][c] = RubiPoly(n);
        }
        previous = s[c][c];
    }
    return negative ? -s[size - 1][size - 1] : s[size - 1][size - 1];
}

std::optional<RubiPoly> RubiPoly::discriminant(std::size_t v) const
{
    const int d = degree(v);
    if (d < 1)
        return std::nullopt;
    if (d == 1)
        return constant(n_, ZZ(1));
    // the derivative in v
    std::vector<RubiPoly> cs = coefficients(v), ds;
    for (std::size_t k = 1; k < cs.size(); ++k)
        ds.push_back(cs[k] * ZZ(static_cast<int>(k)));
    const RubiPoly r = resultant(*this, fromCoefficients(n_, v, ds), v);
    auto q = r.divide(cs.back());
    if (!q)
        return std::nullopt;
    return (d * (d - 1) / 2) % 2 ? -*q : *q;
}

// ---------------------------------------------------------- factorization

RubiPoly RubiPoly::derivative(std::size_t v) const
{
    RubiPoly r(n_);
    for (const auto& [m, c] : terms_)
        if (m[v]) {
            Monomial s = m;
            --s[v];
            ZZ k = c;
            k *= static_cast<int>(m[v]);
            r.add(s, k);
        }
    return r;
}

// the square-free factors of this, primitive with positive leading
// coefficient, each to its power times power: first the content in the
// first variable that occurs, then Yun's algorithm in that variable
void RubiPoly::squareFreeInto(std::vector<std::pair<RubiPoly, unsigned>>& out, unsigned power) const
{
    std::size_t v = 0;
    while (v < n_ && !has(v))
        ++v;
    if (v == n_)
        return;
    const RubiPoly c = contentIn(v);
    c.squareFreeInto(out, power);
    RubiPoly f = (*divide(c)).normalized();
    // a power of v on its own
    const std::vector<RubiPoly> cs = f.coefficients(v);
    unsigned low = 0;
    while (cs[low].isZero())
        ++low;
    if (low) {
        out.push_back({variable(n_, v), low * power});
        f = *f.divide(variable(n_, v, low));
    }
    if (f.degree(v) < 1)
        return;
    const RubiPoly d = f.derivative(v);
    const RubiPoly a = gcd(f, d);
    RubiPoly b = *f.divide(a), cc = *d.divide(a);
    RubiPoly e = cc - b.derivative(v);
    for (unsigned i = 1; b.degree(v) > 0; ++i) {
        const RubiPoly g = gcd(b, e);
        if (g.degree(v) > 0)
            out.push_back({g, i * power});
        b = *b.divide(g);
        cc = *e.divide(g);
        e = cc - b.derivative(v);
    }
}

// what the factors leave out: this divided by their product, a number
static ZZ unitOf(const RubiPoly& p, const std::vector<std::pair<RubiPoly, unsigned>>& factors)
{
    RubiPoly product = RubiPoly::constant(p.variables(), ZZ(1));
    for (const auto& [f, k] : factors)
        product = product * f.pow(k);
    ZZ u = p.leadingCoefficient();
    u /= product.leadingCoefficient();
    return u;
}

RubiPoly::Factors RubiPoly::squareFree() const
{
    Factors r{ZZ(0), {}};
    if (isZero())
        return r;
    (*divide(content())).squareFreeInto(r.factors, 1);
    r.unit = unitOf(*this, r.factors);
    return r;
}

namespace {

// the positive divisors of n, when it is small enough to factor
std::optional<std::vector<long long>> divisors(ZZ n)
{
    n.abs();
    if (n.no_bits() > 40)
        return std::nullopt;
    long long m = std::stoll(n.to_string());
    std::vector<std::pair<long long, int>> primes;
    for (long long p = 2; p * p <= m; ++p)
        if (m % p == 0) {
            int k = 0;
            while (m % p == 0) {
                m /= p;
                ++k;
            }
            primes.push_back({p, k});
        }
    if (m > 1)
        primes.push_back({m, 1});
    std::vector<long long> ds{1};
    for (const auto& [p, k] : primes) {
        const std::size_t size = ds.size();
        long long q = 1;
        for (int i = 1; i <= k; ++i) {
            q *= p;
            for (std::size_t j = 0; j < size; ++j)
                ds.push_back(ds[j] * q);
        }
        if (ds.size() > 10000)
            return std::nullopt;
    }
    return ds;
}

} // namespace

// the factors q v - p of this, a polynomial in v only, by its rational
// roots p/q (each once; repeated roots are square-free factors already)
std::vector<RubiPoly> RubiPoly::linearFactors(std::size_t v) const
{
    std::vector<RubiPoly> out;
    const std::vector<RubiPoly> cs = coefficients(v);
    if (cs.size() < 3)
        return out;
    auto ps = divisors(cs.front().constantTerm()), qs = divisors(cs.back().constantTerm());
    if (!ps || !qs || cs.front().isZero())
        return out;
    RubiPoly f = *this;
    for (long long q : *qs)
        for (long long p : *ps)
            for (int sign : {1, -1}) {
                if (f.degree(v) < 2)
                    break;
                if (std::gcd(p, q) != 1)
                    continue;
                const RubiPoly l = variable(n_, v) * ZZ(std::to_string(q)) - constant(n_, ZZ(std::to_string(sign * p)));
                if (auto g = f.divide(l)) {
                    out.push_back(l);
                    f = *g;
                }
            }
    if (!out.empty())
        out.push_back(f.normalized());
    return out;
}

// ------------------------------------------- factors over the rationals, #530
//
// A square-free primitive polynomial in one variable, with integer
// coefficients, split into its irreducible factors by Zassenhaus's method:
// factors modulo a small prime p (Cantor and Zassenhaus), lifted to factors
// modulo p^K by Hensel's lemma, K large enough for the coefficients of any
// factor, and recombined: the products of subsets of the lifted factors that
// divide the polynomial are its factors.

namespace {

using u64 = std::uint64_t;
using Zp = std::vector<u64>; // coefficients modulo p, constant first
using Zx = std::vector<ZZ>;  // integer coefficients, constant first

void trimmed(Zp& a)
{
    while (!a.empty() && a.back() == 0)
        a.pop_back();
}

void trimmed(Zx& a)
{
    while (!a.empty() && a.back().is_zero())
        a.pop_back();
}

u64 powMod(u64 b, u64 e, u64 p)
{
    u64 r = 1;
    b %= p;
    while (e) {
        if (e & 1)
            r = r * b % p;
        b = b * b % p;
        e >>= 1;
    }
    return r;
}

u64 inverseMod(u64 a, u64 p)
{
    return powMod(a, p - 2, p);
}

Zp subP(Zp a, const Zp& b, u64 p)
{
    if (a.size() < b.size())
        a.resize(b.size(), 0);
    for (std::size_t i = 0; i < b.size(); ++i)
        a[i] = (a[i] + p - b[i]) % p;
    trimmed(a);
    return a;
}

Zp mulP(const Zp& a, const Zp& b, u64 p)
{
    if (a.empty() || b.empty())
        return {};
    Zp c(a.size() + b.size() - 1, 0);
    for (std::size_t i = 0; i < a.size(); ++i)
        if (a[i])
            for (std::size_t j = 0; j < b.size(); ++j)
                c[i + j] = (c[i + j] + a[i] * b[j]) % p;
    trimmed(c);
    return c;
}

// quotient and remainder, b not zero
std::pair<Zp, Zp> divP(Zp a, const Zp& b, u64 p)
{
    const u64 inv = inverseMod(b.back(), p);
    if (a.size() < b.size())
        return {{}, a};
    Zp q(a.size() - b.size() + 1, 0);
    for (std::size_t k = a.size(); k-- >= b.size();) {
        const u64 c = a[k] * inv % p;
        const std::size_t s = k - (b.size() - 1);
        q[s] = c;
        if (c)
            for (std::size_t j = 0; j < b.size(); ++j)
                a[s + j] = (a[s + j] + p - c * b[j] % p) % p;
        if (k == 0)
            break;
    }
    trimmed(a);
    trimmed(q);
    return {q, a};
}

Zp monicP(Zp a, u64 p)
{
    if (a.empty())
        return a;
    const u64 inv = inverseMod(a.back(), p);
    for (u64& c : a)
        c = c * inv % p;
    return a;
}

Zp gcdP(Zp a, Zp b, u64 p)
{
    while (!b.empty()) {
        Zp r = divP(a, b, p).second;
        a = std::move(b);
        b = std::move(r);
    }
    return monicP(a, p);
}

// s and t with s a + t b = 1, deg s < deg b, deg t < deg a; a, b coprime
std::pair<Zp, Zp> bezoutP(const Zp& a, const Zp& b, u64 p)
{
    Zp r0 = a, r1 = b, s0{1}, s1, t0, t1{1};
    while (!r1.empty()) {
        auto [q, r] = divP(r0, r1, p);
        Zp s2 = subP(s0, mulP(q, s1, p), p), t2 = subP(t0, mulP(q, t1, p), p);
        r0 = std::move(r1);
        r1 = std::move(r);
        s0 = std::move(s1);
        s1 = std::move(s2);
        t0 = std::move(t1);
        t1 = std::move(t2);
    }
    // r0 is a nonzero constant
    const u64 inv = inverseMod(r0[0], p);
    for (u64& c : s0)
        c = c * inv % p;
    for (u64& c : t0)
        c = c * inv % p;
    auto [q, s] = divP(s0, b, p);
    Zp t = mulP(q, a, p);
    t.resize(std::max(t.size(), t0.size()), 0);
    for (std::size_t i = 0; i < t0.size(); ++i)
        t[i] = (t[i] + t0[i]) % p;
    trimmed(t);
    return {s, t};
}

// a^e mod f, e given by its bits
Zp powModP(Zp a, const ZZ& e, const Zp& f, u64 p)
{
    Zp r{1};
    a = divP(a, f, p).second;
    for (unsigned long i = e.no_bits(); i-- > 0;) {
        r = divP(mulP(r, r, p), f, p).second;
        if (e.test(i))
            r = divP(mulP(r, a, p), f, p).second;
    }
    return r;
}

// the distinct-degree factors of monic square-free f: {g, d}, g the product
// of f's irreducible factors of degree d
std::vector<std::pair<Zp, std::size_t>> distinctDegree(Zp f, u64 p)
{
    std::vector<std::pair<Zp, std::size_t>> out;
    const Zp x{0, 1};
    Zp h = x;
    for (std::size_t d = 1; f.size() - 1 >= 2 * d; ++d) {
        h = powModP(h, ZZ(static_cast<int>(p)), f, p);
        const Zp g = gcdP(subP(h, x, p), f, p);
        if (g.size() > 1) {
            out.push_back({g, d});
            f = divP(f, g, p).first;
            h = divP(h, f, p).second;
        }
    }
    if (f.size() > 1)
        out.push_back({f, f.size() - 1});
    return out;
}

// the irreducible factors of degree d of monic g, a product of them (p odd)
void equalDegree(const Zp& g, std::size_t d, u64 p, std::mt19937_64& random, std::vector<Zp>& out)
{
    const std::size_t n = g.size() - 1;
    if (n == d) {
        out.push_back(g);
        return;
    }
    // (p^d - 1)/2
    ZZ e(1);
    for (std::size_t i = 0; i < d; ++i)
        e *= static_cast<int>(p);
    e -= 1;
    e /= 2;
    for (;;) {
        Zp a(n);
        for (u64& c : a)
            c = random() % p;
        trimmed(a);
        if (a.size() < 2)
            continue;
        Zp b = powModP(a, e, g, p);
        b = subP(b, Zp{1}, p);
        const Zp c = gcdP(b, g, p);
        if (c.size() > 1 && c.size() < g.size()) {
            equalDegree(c, d, p, random, out);
            equalDegree(divP(g, c, p).first, d, p, random, out);
            return;
        }
    }
}

// integer polynomials modulo m

ZZ residue(ZZ a, const ZZ& m)
{
    a %= m;
    if (a.is_negative())
        a += m;
    return a;
}

Zx reduced(Zx a, const ZZ& m)
{
    for (ZZ& c : a)
        c = residue(c, m);
    trimmed(a);
    return a;
}

Zx addM(Zx a, const Zx& b, const ZZ& m, bool minus = false)
{
    if (a.size() < b.size())
        a.resize(b.size());
    for (std::size_t i = 0; i < b.size(); ++i) {
        if (minus)
            a[i] -= b[i];
        else
            a[i] += b[i];
    }
    return reduced(a, m);
}

Zx mulM(const Zx& a, const Zx& b, const ZZ& m)
{
    if (a.empty() || b.empty())
        return {};
    Zx c(a.size() + b.size() - 1);
    for (std::size_t i = 0; i < a.size(); ++i)
        if (!a[i].is_zero())
            for (std::size_t j = 0; j < b.size(); ++j) {
                ZZ t = a[i];
                t *= b[j];
                c[i + j] += t;
            }
    return reduced(c, m);
}

// quotient and remainder by monic b, modulo m
std::pair<Zx, Zx> divM(Zx a, const Zx& b, const ZZ& m)
{
    a = reduced(a, m);
    if (a.size() < b.size())
        return {{}, a};
    Zx q(a.size() - b.size() + 1);
    for (std::size_t k = a.size(); k-- >= b.size();) {
        const ZZ c = residue(a[k], m);
        const std::size_t s = k - (b.size() - 1);
        q[s] = c;
        if (!c.is_zero())
            for (std::size_t j = 0; j < b.size(); ++j) {
                ZZ t = c;
                t *= b[j];
                a[s + j] -= t;
                a[s + j] = residue(a[s + j], m);
            }
        if (k == 0)
            break;
    }
    return {reduced(q, m), reduced(a, m)};
}

Zx fromP(const Zp& a)
{
    Zx out;
    for (u64 c : a)
        out.push_back(ZZ(static_cast<int>(c)));
    return out;
}

Zp toP(const Zx& a, u64 p)
{
    Zp out;
    const ZZ m(static_cast<int>(p));
    for (const ZZ& c : a)
        out.push_back(static_cast<u64>(residue(c, m).to_int()));
    trimmed(out);
    return out;
}

// Hensel step (von zur Gathen and Gerhard, Algorithm 15.10): from f = g h,
// s g + t h = 1 modulo m, h monic, to the same modulo m^2
void henselStep(const Zx& f, Zx& g, Zx& h, Zx& s, Zx& t, const ZZ& m2)
{
    const Zx e = addM(f, mulM(g, h, m2), m2, true);
    auto [q, r] = divM(mulM(s, e, m2), h, m2);
    const Zx g2 = addM(addM(g, mulM(t, e, m2), m2), mulM(q, g, m2), m2);
    const Zx h2 = addM(h, r, m2);
    const Zx b = addM(addM(mulM(s, g2, m2), mulM(t, h2, m2), m2), Zx{ZZ(1)}, m2, true);
    auto [c, d] = divM(mulM(s, b, m2), h2, m2);
    s = addM(s, d, m2, true);
    t = addM(addM(t, mulM(t, b, m2), m2, true), mulM(c, g2, m2), m2, true);
    g = g2;
    h = h2;
}

// monic factors modulo p^(2^k) of f, from its monic factors us modulo p:
// f = lc us[0] us[1] ... modulo p, lc f's leading coefficient
std::vector<Zx> lifted(const Zx& f, const std::vector<Zp>& us, u64 p, unsigned k, const ZZ& top)
{
    const ZZ lc = f.back();
    if (us.size() == 1) {
        // f lc^-1 modulo top: lc is invertible modulo p, so modulo top
        // (top a power of p): its inverse by Hensel, 1/lc = x with x lc = 1
        ZZ inv(static_cast<int>(inverseMod(residue(lc, ZZ(static_cast<int>(p))).to_int(), p)));
        ZZ m(static_cast<int>(p));
        for (unsigned i = 0; i < k; ++i) {
            ZZ m2 = m;
            m2 *= m;
            // inv = inv (2 - lc inv)
            ZZ t = lc;
            t *= inv;
            t = residue(t, m2);
            ZZ two(2);
            two -= t;
            inv *= two;
            inv = residue(inv, m2);
            m = m2;
        }
        Zx g = f;
        for (ZZ& c : g) {
            c *= inv;
        }
        return {reduced(g, top)};
    }
    const std::size_t half = us.size() / 2;
    const std::vector<Zp> left(us.begin(), us.begin() + half), right(us.begin() + half, us.end());
    Zp gp{static_cast<u64>(residue(lc, ZZ(static_cast<int>(p))).to_int())};
    for (const Zp& u : left)
        gp = mulP(gp, u, p);
    Zp hp{1};
    for (const Zp& u : right)
        hp = mulP(hp, u, p);
    auto [sp, tp] = bezoutP(gp, hp, p);
    Zx g = fromP(gp), h = fromP(hp), s = fromP(sp), t = fromP(tp);
    ZZ m(static_cast<int>(p));
    for (unsigned i = 0; i < k; ++i) {
        ZZ m2 = m;
        m2 *= m;
        henselStep(reduced(f, m2), g, h, s, t, m2);
        m = m2;
    }
    std::vector<Zx> out = lifted(g, left, p, k, top);
    for (Zx& u : lifted(h, right, p, k, top))
        out.push_back(std::move(u));
    return out;
}

ZZ symmetric(ZZ a, const ZZ& m, const ZZ& half)
{
    a = residue(a, m);
    if (a > half)
        a -= m;
    return a;
}

ZZ contentOf(const Zx& a)
{
    ZZ g(0);
    for (const ZZ& c : a)
        g = yacas::mp::gcd(g, c);
    return g;
}

// the quotient of a by b in Z[x], when b divides a
std::optional<Zx> divideZ(Zx a, const Zx& b)
{
    if (a.size() < b.size())
        return std::nullopt;
    Zx q(a.size() - b.size() + 1);
    for (std::size_t k = a.size(); k-- >= b.size();) {
        ZZ r = a[k];
        r %= b.back();
        if (!r.is_zero())
            return std::nullopt;
        ZZ c = a[k];
        c /= b.back();
        const std::size_t s = k - (b.size() - 1);
        q[s] = c;
        for (std::size_t j = 0; j < b.size(); ++j) {
            ZZ t = c;
            t *= b[j];
            a[s + j] -= t;
        }
        if (k == 0)
            break;
    }
    trimmed(a);
    if (!a.empty())
        return std::nullopt;
    return q;
}

const unsigned smallPrimes[] = {3,   5,   7,   11,  13,  17,  19,  23,  29,  31,  37,  41,  43,  47,  53,  59,
                                61,  67,  71,  73,  79,  83,  89,  97,  101, 103, 107, 109, 113, 127, 131, 137,
                                139, 149, 151, 157, 163, 167, 173, 179, 181, 191, 193, 197, 199, 211, 223, 227};

} // namespace

// the irreducible factors of f, square-free, primitive, with a positive
// leading coefficient and of degree at least 2; none when there are too many
// factors modulo every prime tried to recombine
static std::optional<std::vector<Zx>> irreducibleFactors(const Zx& f)
{
    const std::size_t n = f.size() - 1;
    const ZZ lc = f.back();
    // the prime: lc not a multiple, f square-free modulo it; of the first
    // few, the one with the fewest factors
    u64 best = 0;
    std::size_t fewest = 0;
    int tried = 0;
    for (unsigned q : smallPrimes) {
        const u64 p = q;
        if (residue(lc, ZZ(static_cast<int>(p))).is_zero())
            continue;
        Zp fp = toP(f, p);
        Zp df;
        for (std::size_t i = 1; i < fp.size(); ++i)
            df.push_back(fp[i] * (i % p) % p);
        trimmed(df);
        if (df.empty() || gcdP(fp, df, p).size() != 1)
            continue;
        std::size_t count = 0;
        for (const auto& [g, d] : distinctDegree(monicP(fp, p), p))
            count += (g.size() - 1) / d;
        if (!best || count < fewest) {
            best = p;
            fewest = count;
        }
        if (++tried == 5 || fewest == 1)
            break;
    }
    if (!best)
        return std::nullopt;
    if (fewest == 1)
        return std::vector<Zx>{f};
    if (fewest > 16)
        return std::nullopt;
    const u64 p = best;
    std::mt19937_64 random(p);
    std::vector<Zp> us;
    for (const auto& [g, d] : distinctDegree(monicP(toP(f, p), p), p))
        equalDegree(g, d, p, random, us);
    // a bound on the coefficients of lc times a factor (Mignotte):
    // 2^n sqrt(n+1) max|f_i|, times |lc|, times 2 for the signs
    ZZ bound(0);
    for (const ZZ& c : f) {
        ZZ a = c;
        a.abs();
        if (a > bound)
            bound = a;
    }
    bound *= static_cast<int>(n + 1);
    bound <<= static_cast<unsigned>(n + 1);
    ZZ alc = lc;
    alc.abs();
    bound *= alc;
    unsigned k = 0;
    ZZ top(static_cast<int>(p));
    while (top <= bound) {
        top *= top;
        ++k;
    }
    std::vector<Zx> ls = lifted(f, us, p, k, top);
    ZZ half = top;
    half >>= 1;
    // recombination: products of s of the lifted factors, s = 1, 2, ...
    std::vector<Zx> out;
    Zx g = f;
    for (std::size_t s = 1; 2 * s <= ls.size();) {
        bool found = false;
        std::vector<std::size_t> pick(s);
        std::iota(pick.begin(), pick.end(), 0);
        for (;;) {
            // lc(g) times the product, symmetric modulo top
            Zx h{g.back()};
            for (std::size_t i : pick)
                h = mulM(h, ls[i], top);
            for (ZZ& c : h)
                c = symmetric(c, top, half);
            trimmed(h);
            const ZZ c = contentOf(h);
            if (!c.is_zero())
                for (ZZ& x : h)
                    x /= c;
            if (!h.empty() && h.back().is_negative())
                for (ZZ& x : h)
                    x.neg();
            if (auto q = divideZ(g, h)) {
                out.push_back(h);
                g = *q;
                for (std::size_t j = pick.size(); j-- > 0;)
                    ls.erase(ls.begin() + static_cast<std::ptrdiff_t>(pick[j]));
                found = true;
                break;
            }
            // the next subset, in lexicographic order
            std::size_t i = s;
            while (i > 0 && pick[i - 1] == ls.size() - s + i - 1)
                --i;
            if (i == 0)
                break;
            ++pick[i - 1];
            for (std::size_t j = i; j < s; ++j)
                pick[j] = pick[j - 1] + 1;
        }
        if (!found)
            ++s;
    }
    if (g.size() > 1)
        out.push_back(g);
    return out;
}

// the irreducible factors over the rationals of this square-free polynomial
// in v alone (#530); its rational-root linear factors when there are too
// many factors to recombine; nothing when it is irreducible
std::vector<RubiPoly> RubiPoly::univariateFactors(std::size_t v) const
{
    const std::vector<RubiPoly> cs = coefficients(v);
    if (cs.size() < 3)
        return {};
    Zx f;
    for (const RubiPoly& c : cs)
        f.push_back(c.constantTerm());
    trimmed(f);
    const ZZ c = contentOf(f);
    for (ZZ& x : f)
        x /= c;
    if (f.back().is_negative())
        for (ZZ& x : f)
            x.neg();
    const auto gs = irreducibleFactors(f);
    if (!gs)
        return linearFactors(v);
    if (gs->size() < 2)
        return {};
    std::vector<RubiPoly> out;
    for (const Zx& g : *gs) {
        RubiPoly q(n_);
        for (std::size_t i = 0; i < g.size(); ++i)
            q = q + variable(n_, v, static_cast<unsigned>(i)) * g[i];
        out.push_back(q);
    }
    return out;
}

RubiPoly::Factors RubiPoly::factor() const
{
    Factors sf = squareFree(), r{sf.unit, {}};
    for (const auto& [f, k] : sf.factors) {
        std::size_t vars = 0, v = 0;
        for (std::size_t i = 0; i < n_; ++i)
            if (f.has(i)) {
                ++vars;
                v = i;
            }
        std::vector<RubiPoly> ls = vars == 1 ? f.univariateFactors(v) : std::vector<RubiPoly>();
        if (ls.empty())
            ls.push_back(f);
        for (const RubiPoly& l : ls)
            if (!l.isConstant())
                r.factors.push_back({l.normalized(), k});
    }
    r.unit = isZero() ? ZZ(0) : unitOf(*this, r.factors);
    return r;
}
