/*
 *
 * This file is part of yacas.
 * Yacas is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as
 * published by the Free Software Foundation, either version 2.1
 * of the License, or (at your option) any later version.
 *
 * Yacas is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public
 * License along with yacas.  If not, see <http://www.gnu.org/licenses/>.
 *
 */

#include "yacas/mp/nn.hpp"

#include <bit>
#include <cctype>

namespace {
    using namespace yacas::mp;

    typedef NN::Limb Limb;
    typedef NN::Limb2 Limb2;

    static constexpr int LIMB_BITS = sizeof(Limb) * CHAR_BIT;

    void _mul(const Limb* __restrict p, unsigned n, Limb a, Limb* __restrict r)
    {
        if (n == 1) {
            const Limb2 v = static_cast<Limb2>(*p) * a;
            r[0] = static_cast<Limb>(v);
            r[1] = static_cast<Limb>(v >> LIMB_BITS);
            return;
        }

        Limb carry = 0;

        for (unsigned j = 0; j < n; ++j) {
            const Limb2 v = static_cast<Limb2>(*p++) * a + carry;
            carry = static_cast<Limb>(v >> LIMB_BITS);
            *r += static_cast<Limb>(v);
            carry += *r++ < static_cast<Limb>(v);
        }

        while (carry) {
            const Limb v = *r + carry;
            carry = v < *r;
            *r++ = v;
        }
    }

    // r -= p * a for the n limbs of p, returns what has to be taken from r[n]
    Limb sub_mul(Limb* __restrict r,
                 const Limb* __restrict p,
                 std::size_t n,
                 Limb a)
    {
        Limb2 t = 0;

        for (std::size_t i = 0; i < n; ++i) {
            t += static_cast<Limb2>(p[i]) * a;
            const Limb low = static_cast<Limb>(t);
            t >>= LIMB_BITS;
            t += r[i] < low;
            r[i] -= low;
        }

        return static_cast<Limb>(t);
    }

    bool ssub(NN& a, const NN& b)
    {
        if (a >= b) {
            a -= b;
            return true;
        }

        NN t(a);
        a = b;
        a -= t;

        return false;
    }

    void sadd(NN& a, bool& ap, const NN& b, bool bp)
    {
        if (ap == bp) {
            a += b;
            return;
        }

        if (ap && !bp) {
            ap = ssub(a, b);
            return;
        }

        NN t(a);
        a = b;
        ap = ssub(a, t);
    }

    void ssub(NN& a, bool& ap, const NN& b, bool bp)
    {
        sadd(a, ap, b, !bp);
        return;
    }

    // the value of a digit, 36 for anything else
    Limb digit_value(char c)
    {
        if (c >= '0' && c <= '9')
            return c - '0';
        if (c >= 'a' && c <= 'z')
            return c - 'a' + 10;
        if (c >= 'A' && c <= 'Z')
            return c - 'A' + 10;
        return 36;
    }

    const Limb2 log2x2to31[] = {
        2147483648, 1354911328, 1073741824, 924870866, 830760077, 764949109,
        715827882,  677455664,  646456993,  620761987, 599025414, 580332017,
        564035581,  549665672,  536870912,  525383038, 514993350, 505536792,
        496880929,  488918136,  481559945,  474732891, 468375400, 462435433,
        456868671,  451637109,  446707947,  442052706, 437646531, 433467612,
        429496729,  425716864,  422112891,  418671311, 415380038};
}

namespace yacas {
    namespace mp {

        const NN NN::ZERO = NN(0u);
        const NN NN::ONE = NN(1u);
        const NN NN::TWO = NN(2u);
        const NN NN::TEN = NN(10u);

        unsigned NN::MUL_TOOM22_THRESHOLD = 64;
        unsigned NN::MUL_TOOM33_THRESHOLD = 48;

        unsigned NN::PARSE_DC_THRESHOLD = 512;
        unsigned NN::TO_STRING_DC_THRESHOLD = 24;
        unsigned NN::DIV_REM_DC_THRESHOLD = 60;

        NN::NN(std::string_view s, unsigned b)
        {
            assert(b > 1);
            assert(b <= 36);

            auto p = s.cbegin();
            auto q = s.cend();

            while (p != q && std::isspace(static_cast<unsigned char>(*p)))
                ++p;

            while (p != q && std::isspace(static_cast<unsigned char>(*(q - 1))))
                --q;

            if (p == q)
                throw ParseError(s, s.length());

            for (; p != q; ++p) {
                const Limb d = digit_value(*p);

                if (d >= b)
                    throw ParseError(s, std::distance(s.cbegin(), p));

                mul(b);
                add(d);
            }

            drop_zeros();
        }

        std::string NN::to_string(unsigned base) const
        {
            assert(base > 1);
            assert(base <= 36);

            return _limbs.size() < TO_STRING_DC_THRESHOLD ? to_string_bc(base)
                                                          : to_string_dc(base);
        }

        std::string NN::to_string_bc(unsigned base) const
        {
            assert(base > 1);
            assert(base <= 36);

            if (_limbs.empty())
                return "0";

            if (base == 10 && _limbs.size() == 1)
                return std::to_string(_limbs.back());

            if (base == 10 && _limbs.size() == 2)
                return std::to_string(
                    (static_cast<Limb2>(_limbs.back()) << LIMB_BITS) +
                    _limbs.front());

            NN t(*this);
            std::string s;

            while (!t._limbs.empty()) {
                const Limb r = t.div_rem(base);
                s += r <= 9 ? r + '0' : r - 10 + 'a';
            }

            std::reverse(s.begin(), s.end());

            return s;
        }

        std::string NN::to_string_dc(unsigned base) const
        {
            assert(base > 1);
            assert(base <= 36);

            if (_limbs.size() < 3)
                return to_string(base);

            const unsigned k = (no_bits() * log2x2to31[base - 2]) >> 32;

            NN Bk(base);
            Bk.pow(k);

            NN Q(*this);
            const NN R = Q.div_rem(Bk);

            const std::string r = R.to_string(base);
            return Q.to_string(base) + std::string(k - r.length(), '0') + r;
        }

        void NN::shift_left(unsigned n)
        {
            // shifting zero must not create leading zero limbs
            if (is_zero())
                return;

            if (n >= LIMB_BITS) {
                _limbs.insert(_limbs.begin(), n / LIMB_BITS, 0);
                n %= LIMB_BITS;
            }

            if (!n)
                return;

            Limb c = 0;
            for (LimbsVector::iterator i = _limbs.begin(); i != _limbs.end(); ++i) {
                const Limb2 t = static_cast<Limb2>(*i) << n;
                *i = static_cast<Limb>(t) + c;
                c = static_cast<Limb>(t >> LIMB_BITS);
            }

            if (c)
                _limbs.push_back(c);
        }

        void NN::shift_right(unsigned n)
        {
            if (n / LIMB_BITS >= _limbs.size()) {
                _limbs.clear();
                return;
            }

            if (n >= LIMB_BITS) {
                _limbs.erase(_limbs.begin(), _limbs.begin() + n / LIMB_BITS);
                n %= LIMB_BITS;
            }

            if (!n)
                return;

            Limb c = 0;
            for (LimbsVector::reverse_iterator i = _limbs.rbegin();
                 i != _limbs.rend();
                 ++i) {
                const Limb t = *i << (LIMB_BITS - n);
                *i = (*i >> n) + c;
                c = t;
            }

            drop_zeros();
        }

        void NN::add(Limb a)
        {
            if (a == 0)
                return;

            if (_limbs.empty()) {
                _limbs.push_back(a);
                return;
            }

            _limbs.push_back(0);

            Limb* __restrict p = _limbs.data();

            Limb v = *p + a;
            Limb carry = v < *p;
            *p++ = v;

            while (carry) {
                v = *p + carry;
                carry = v < *p;
                *p++ = v;
            }

            drop_zeros();
        }

        void NN::sub(Limb a)
        {
            if (a == 0)
                return;

            assert(!_limbs.empty());

            Limb* __restrict p = _limbs.data();

            Limb v = *p - a;
            Limb borrow = v > *p;
            *p++ = v;

            while (borrow) {

                assert(p < _limbs.data() + _limbs.size());

                const Limb v = *p - borrow;
                borrow = v > *p;
                *p++ = v;
            }

            drop_zeros();
        }

        void NN::mul(Limb b)
        {
            if (_limbs.empty())
                return;

            if (b == 0) {
                _limbs.clear();
                return;
            }

            const unsigned n = static_cast<unsigned>(_limbs.size());
            _limbs.push_back(0);
            Limb* __restrict p = _limbs.data();

            Limb carry = 0;

            for (unsigned i = 0; i < n; ++i) {
                const Limb2 v = static_cast<Limb2>(*p) * b + carry;
                carry = static_cast<Limb>(v >> LIMB_BITS);
                *p++ = static_cast<Limb>(v);
            }

            while (carry) {
                const Limb v = *p + carry;
                carry = v < *p;
                *p++ = v;
            }

            drop_zeros();
        }

        void NN::div(Limb a) { div_rem(a); }

        void NN::rem(Limb a)
        {
            _limbs = {div_rem(a)};
            drop_zeros();
        }

        NN::Limb NN::div_rem(Limb a)
        {
            if (a == 0)
                throw DivisionByZeroError(to_string());

            const unsigned n = static_cast<unsigned>(_limbs.size());
            LimbsVector q(n, 0);

            Limb2 t = 0;

            const Limb* __restrict p = _limbs.data() + n - 1;
            Limb* __restrict qp = q.data() + n - 1;

            for (unsigned i = 0; i < n; ++i) {
                t <<= LIMB_BITS;
                t += *p--;
                *qp-- = static_cast<Limb>(t / a);
                t %= a;
            }

            _limbs = std::move(q);
            drop_zeros();

            return static_cast<Limb>(t);
        }

        void NN::add(const NN& a, unsigned shift)
        {
            if (this == &a) {
                if (shift == 0)
                    shift_left(1);
                else
                    add(NN(a), shift);
                return;
            }

            if (a.is_zero())
                return;

            if (is_zero()) {
                _limbs = a._limbs;
                _limbs.insert(_limbs.begin(), shift, 0);
                return;
            }

            const std::size_t na = a._limbs.size();

            if (na + shift > _limbs.size())
                _limbs.resize(na + shift + 1, 0);
            else
                _limbs.push_back(0);

            Limb* __restrict p = _limbs.data() + shift;
            const Limb* __restrict q = a._limbs.data();

            Limb carry = 0;

            for (unsigned i = 0; i < na; ++i) {
                // *q + carry can be 2^32, which a Limb would wrap to 0 (#601)
                const auto s = static_cast<Limb2>(*p) + *q++ + carry;
                carry = static_cast<Limb>(s >> LIMB_BITS);
                *p++ = static_cast<Limb>(s);
                assert(p <= _limbs.data() + _limbs.size());
            }

            while (carry) {
                const Limb v = *p + carry;
                carry = v < *p;
                *p++ = v;
                assert(p <= _limbs.data() + _limbs.size());
            }

            drop_zeros();
        }

        void NN::sub(const NN& a, unsigned shift)
        {
            if (a.is_zero())
                return;

#ifndef NDEBUG
            NN aa(a);
            aa._limbs.insert(aa._limbs.begin(), shift, 0);
            assert(*this >= aa);
#endif

            if (this == &a) {
                assert(shift == 0);
                clear();
                return;
            }

            const std::size_t na = a._limbs.size();

            if (na + shift > _limbs.size())
                _limbs.resize(na + shift + 1, 0);
            else
                _limbs.push_back(0);

            Limb* __restrict p = _limbs.data() + shift;
            const Limb* __restrict q = a._limbs.data();

            Limb borrow = 0;

            for (unsigned i = 0; i < na; ++i) {
                // *q + borrow can be 2^32, which a Limb would wrap to 0 (#601)
                const auto s = static_cast<Limb2>(*q++) + borrow;
                const Limb v = static_cast<Limb>(*p - s);
                borrow = s > *p;
                *p++ = v;
                assert(p <= _limbs.data() + _limbs.size());
            }

            while (borrow) {
                const Limb v = *p - borrow;
                borrow = v > *p;
                *p++ = v;
                assert(p <= _limbs.data() + _limbs.size());
            }

            drop_zeros();
        }

        void NN::mul(const NN& a)
        {
            const std::size_t m = std::max(_limbs.size(), a._limbs.size());
            const std::size_t n = std::min(_limbs.size(), a._limbs.size());

            if (n < MUL_TOOM22_THRESHOLD)
                mul_bc(a);
            else if (m < 2 * n)
                mul_toom22(a);
            else
                mul_unbalanced(a);
        }

        void NN::mul_bc(const NN& a)
        {
            const unsigned m = static_cast<unsigned>(_limbs.size());
            const unsigned n = static_cast<unsigned>(a._limbs.size());

            LimbsVector result(m + n, 0);

            Limb* __restrict r = result.data();

            if (m >= n) {
                const Limb* __restrict p = _limbs.data();
                for (unsigned i = 0; i < n; ++i)
                    if (const Limb u = a._limbs[i])
                        _mul(p, m, u, r + i);
            } else {
                const Limb* __restrict q = a._limbs.data();
                for (unsigned i = 0; i < m; ++i)
                    if (const Limb u = _limbs[i])
                        _mul(q, n, u, r + i);
            }

            _limbs = std::move(result);

            drop_zeros();
        }

        // Karatsuba's method, for factors of similar length
        void NN::mul_toom22(const NN& a)
        {
            const unsigned k = static_cast<unsigned>(
                std::max(_limbs.size(), a._limbs.size()) / 2);

            assert(_limbs.size() > k);
            assert(a._limbs.size() > k);

            NN x0(_limbs.begin(), _limbs.begin() + k);
            NN x1(_limbs.begin() + k, _limbs.end());
            const NN y0(a._limbs.begin(), a._limbs.begin() + k);
            const NN y1(a._limbs.begin() + k, a._limbs.end());

            // d <- (x1 - x0) * (y1 - y0)
            NN d(x1);
            const bool xp = ssub(d, x0);
            NN t(y1);
            const bool yp = ssub(t, y0);
            d.mul(t);

            x0.mul(y0);
            x1.mul(y1);

            // x0 * y1 + x1 * y0 = x0 * y0 + x1 * y1 - d
            _limbs = x0._limbs;
            x0.add(x1);
            if (xp == yp)
                x0.sub(d);
            else
                x0.add(d);

            add(x0, k);
            add(x1, 2 * k);
        }

        // cuts the longer factor into pieces as long as the shorter one
        void NN::mul_unbalanced(const NN& a)
        {
            const bool longer = _limbs.size() > a._limbs.size();
            const NN x(longer ? *this : a);
            const NN y(longer ? a : *this);

            const std::size_t m = x._limbs.size();
            const std::size_t n = y._limbs.size();

            clear();

            for (std::size_t i = 0; i < m; i += n) {
                NN t(x._limbs.begin() + i,
                     x._limbs.begin() + std::min(i + n, m));
                t.mul(y);
                add(t, static_cast<unsigned>(i));
            }
        }

        void NN::sqr()
        {
            const unsigned n = static_cast<unsigned>(_limbs.size());

            if (n < MUL_TOOM22_THRESHOLD)
                sqr_bc();
            else if (n < MUL_TOOM33_THRESHOLD)
                sqr_toom22();
            else
                sqr_toom33();
        }

        void NN::sqr_bc()
        {
            if (_limbs.empty())
                return;

            const unsigned n = static_cast<unsigned>(_limbs.size());

            LimbsVector c(2 * n, 0);

            const Limb* __restrict p = _limbs.data();
            Limb* __restrict r = c.data();

            for (unsigned i = 0; i < n; ++i)
                if (const Limb u = p[i])
                    _mul(p, n, u, r + i);

            _limbs = std::move(c);

            drop_zeros();
        }

        void NN::sqr_toom22()
        {
            const unsigned n = static_cast<unsigned>(_limbs.size());

            assert(n >= 2);

            const unsigned k = n / 2;

            NN x0, x1;

            x1._limbs.assign(_limbs.begin(), _limbs.begin() + k);
            x1.drop_zeros();
            x0._limbs.assign(_limbs.begin() + k, _limbs.end());
            x0.drop_zeros();

            NN d;
            if (x0 < x1) {
                d = x1;
                d.sub(x0);
            } else {
                d = x0;
                d.sub(x1);
            }

            d.sqr();
            x0.sqr();
            x1.sqr();

            _limbs = x1._limbs;
            x1.add(x0);
            add(x1, k);
            add(x0, 2 * k);
            sub(d, k);
        }

        void NN::sqr_toom33()
        {
            const unsigned n = static_cast<unsigned>(_limbs.size());

            assert(n >= 3);

            const unsigned k = (n + 1) / 3;

            NN x0, x1, x2;

            x0._limbs.assign(_limbs.begin(), _limbs.begin() + k);
            x0.drop_zeros();
            x1._limbs.assign(_limbs.begin() + k, _limbs.begin() + 2 * k);
            x1.drop_zeros();
            x2._limbs.assign(_limbs.begin() + 2 * k, _limbs.end());
            x2.drop_zeros();

            // p0 <- x0
            NN p0(x0);

            // t <- x0 + x2
            NN t(x0);
            t += x2;

            // p1 <- t + x1
            NN p1(t);
            p1 += x1;

            // p_1 <- t - x1
            NN p_1(t);
            bool p_1p = ssub(p_1, x1);

            // p_2 <- (p_1 + x2) * 2 − x0
            NN p_2(p_1);
            bool p_2p = p_1p;
            sadd(p_2, p_2p, x2, true);
            p_2.shift_left(1);
            ssub(p_2, p_2p, x0, true);

            NN pi(x2);

            pi.sqr();
            p_2.sqr();
            p1.sqr();
            p_1.sqr();
            p0.sqr();

            NN r0(p0);
            NN r4(pi);

            // r3 <- (p_2 - p1) / 3
            NN r3(p_2);
            bool r3p = ssub(r3, p1);
            r3.div(3);

            // r1 <- (p1 - p_1) / 2
            NN r1(p1);
            bool r1p = ssub(r1, p_1);
            r1.shift_right(1);

            // r2 <- p_1 - r0
            NN r2(p_1);
            bool r2p = ssub(r2, r0);

            // r3 <- (r2 − r3)/2 + 2 * pi
            r3p = !r3p;
            sadd(r3, r3p, r2, r2p);
            r3.shift_right(1);
            pi.shift_left(1);
            sadd(r3, r3p, pi, true);

            // r2 <- r2 + r1 - r4
            sadd(r2, r2p, r1, r1p);
            ssub(r2, r2p, r4, true);

            // r1 <- r1 - r3
            ssub(r1, r1p, r3, r3p);

            _limbs = r0._limbs;

            if (r1p)
                add(r1, k);
            if (r2p)
                add(r2, 2 * k);
            if (r3p)
                add(r3, 3 * k);

            add(r4, 4 * k);

            if (!r1p)
                sub(r1, k);
            if (!r2p)
                sub(r2, 2 * k);
            if (!r3p)
                sub(r3, 3 * k);
        }

        void NN::pow(unsigned n)
        {
            NN a(ONE);
            _limbs.swap(a._limbs);

            while (n) {
                if (n % 2) {
                    mul(a);
                    n -= 1;
                }
                a.sqr();
                n /= 2;
            }
        }

        NN NN::part(std::size_t from, std::size_t to) const
        {
            const std::size_t n = _limbs.size();

            return NN(_limbs.begin() + std::min(from, n),
                      _limbs.begin() + std::min(to, n));
        }

        void NN::div(const NN& d) { div_rem(d); }

        void NN::rem(const NN& d) { _limbs = std::move(div_rem(d)._limbs); }

        NN NN::div_rem(const NN& d)
        {
            if (d.is_zero())
                throw DivisionByZeroError(to_string());

            if (*this < d) {
                NN r;
                r._limbs.swap(_limbs);
                return r;
            }

            if (*this == d) {
                *this = ONE;
                return ZERO;
            }

            if (d._limbs.size() == 1)
                return NN(div_rem(d._limbs.front()));

            // the same quotient with a divisor whose highest bit is set
            const unsigned k = std::countl_zero(d._limbs.back());
            NN b(d);
            b.shift_left(k);
            shift_left(k);

            NN r(div_rem_normalized(b));
            r.shift_right(k);

            return r;
        }

        // As div_rem(), if the highest bit of d is set and d has two or more
        // limbs
        NN NN::div_rem_normalized(const NN& d)
        {
            if (*this < d) {
                NN r;
                r._limbs.swap(_limbs);
                return r;
            }

            const std::size_t n = d._limbs.size();
            const std::size_t m = _limbs.size() - n;
            const std::size_t threshold = std::max(DIV_REM_DC_THRESHOLD, 4u);

            if (n < threshold || m < threshold)
                return div_rem_bc(d);

            return m > n ? div_rem_unbalanced(d) : div_rem_dc(d);
        }

        // Knuth, The Art of Computer Programming, volume 2, 4.3.1, algorithm D
        NN NN::div_rem_bc(const NN& d)
        {
            // the remainder so far, with a limb more than the number
            NN rem;
            rem._limbs.swap(_limbs);
            rem._limbs.push_back(0);

            const std::size_t n = d._limbs.size();
            const std::size_t m = rem._limbs.size() - n;

            _limbs.resize(m, 0);

            Limb* const p = rem._limbs.data();
            const Limb* const b = d._limbs.data();
            const Limb b1 = b[n - 1];
            const Limb b2 = b[n - 2];

            for (std::size_t j = m; j-- > 0;) {
                // the digit from the two highest limbs, and the rest
                const Limb2 top =
                    static_cast<Limb2>(p[j + n]) << LIMB_BITS | p[j + n - 1];
                Limb2 q = p[j + n] < b1 ? top / b1 : LIMB_MAX;
                Limb2 rest = top - q * b1;

                // at most 1 too large after the next limb is considered
                while (rest <= LIMB_MAX &&
                       q * b2 > (rest << LIMB_BITS | p[j + n - 2])) {
                    --q;
                    rest += b1;
                }

                const Limb borrow = sub_mul(p + j, b, n, static_cast<Limb>(q));
                const bool too_large = p[j + n] < borrow;
                p[j + n] -= borrow;

                if (too_large) {
                    --q;
                    // add d back, without the carry, which cancels the borrow
                    Limb2 t = 0;
                    for (std::size_t i = 0; i < n; ++i) {
                        t += static_cast<Limb2>(p[i + j]) + b[i];
                        p[i + j] = static_cast<Limb>(t);
                        t >>= LIMB_BITS;
                    }
                    p[j + n] += static_cast<Limb>(t);
                }

                _limbs[j] = static_cast<Limb>(q);
            }

            drop_zeros();
            rem.drop_zeros();

            return rem;
        }

        // The quotient has more limbs than d. It is calculated in pieces with
        // as many limbs as d
        NN NN::div_rem_unbalanced(const NN& d)
        {
            const std::size_t n = d._limbs.size();
            std::size_t i = (_limbs.size() - n) / n * n;

            NN q(part(i, _limbs.size()));
            NN rem(q.div_rem_normalized(d));

            while (i > 0) {
                i -= n;

                NN t(part(i, i + n));
                t.add(rem, static_cast<unsigned>(n));
                rem = t.div_rem_normalized(d);

                q._limbs.insert(q._limbs.begin(), n, 0);
                q.add(t);
            }

            *this = std::move(q);

            return rem;
        }

        // The quotient of this number without its lowest limbs, and of d, which
        // leaves the remainder in this number. The quotient is first calculated
        // without the lowest k limbs of d, and then corrected.
        NN NN::div_rem_upper(const NN& d, std::size_t k, std::size_t lowest)
        {
            NN q(part(lowest + k, _limbs.size()));
            const NN r(q.div_rem_normalized(d.part(k, d._limbs.size())));

            NN rem(part(lowest, lowest + k));
            rem.add(r, static_cast<unsigned>(k));

            NN t(d.part(0, k));
            t.mul(q);
            while (rem < t) {
                q.sub(1);
                rem.add(d);
            }
            rem.sub(t);

            _limbs.resize(lowest);
            drop_zeros();
            add(rem, static_cast<unsigned>(lowest));

            return q;
        }

        // The quotient has at most as many limbs as d. If it has less, only as
        // many limbs of d are needed first. Otherwise its upper and its lower half
        // are calculated one after the other.
        // Brent and Zimmermann, Modern Computer Arithmetic, algorithm 1.8
        NN NN::div_rem_dc(const NN& d)
        {
            const std::size_t n = d._limbs.size();
            const std::size_t m = _limbs.size() - n;

            NN q;

            if (m < n) {
                q = div_rem_upper(d, n - m, 0);
            } else {
                const NN q1(div_rem_upper(d, m / 2, m / 2));
                q = div_rem_upper(d, m / 2, 0);
                q.add(q1, static_cast<unsigned>(m / 2));
            }

            _limbs.swap(q._limbs);

            return q;
        }
    }
}
