// Multivariate polynomials with integer coefficients for the Rubi engine;
// see yacas/rubimpoly.h.

#include "yacas/rubimpoly.h"

#include <algorithm>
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
        std::vector<RubiPoly> ls = vars == 1 ? f.linearFactors(v) : std::vector<RubiPoly>();
        if (ls.empty())
            ls.push_back(f);
        for (const RubiPoly& l : ls)
            if (!l.isConstant())
                r.factors.push_back({l.normalized(), k});
    }
    r.unit = isZero() ? ZZ(0) : unitOf(*this, r.factors);
    return r;
}
