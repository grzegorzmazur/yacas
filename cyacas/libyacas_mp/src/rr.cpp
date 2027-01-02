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

#include "yacas/mp/rr.hpp"

#include <algorithm>
#include <array>
#include <cassert>
#include <cctype>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <utility>
#include <vector>

namespace {
    using namespace yacas::mp;

    // 10^n. The reference is valid until some more of them are asked for
    const NN& power_of_10(std::size_t n)
    {
        constexpr std::size_t no_small = 256;
        constexpr std::size_t no_large = 8;

        static thread_local std::vector<NN> small;

        if (n < no_small) {
            if (small.empty()) {
                small.reserve(no_small);
                small.push_back(NN::ONE);
            }

            while (small.size() <= n) {
                NN p(small.back());
                p *= 10;
                small.push_back(std::move(p));
            }

            return small[n];
        }

        // calculations use the same few over and over again
        static thread_local std::array<std::pair<std::size_t, NN>, no_large>
            large;
        static thread_local std::size_t next = 0;

        for (const auto& [m, p] : large)
            if (m == n)
                return p;

        auto& [m, p] = large[next];
        next = (next + 1) % no_large;

        m = 0;
        p = NN::TEN;
        p.pow(static_cast<unsigned>(n));
        m = n;

        return p;
    }

    ZZ scaled(const ZZ& z, std::size_t n)
    {
        ZZ t(z);
        if (n > 0)
            t *= ZZ(power_of_10(n));
        return t;
    }

    NN absolute(ZZ z)
    {
        z.abs();
        return z.to_NN();
    }

    // The number of decimal digits, 0 for 0
    std::size_t no_digits(const NN& a)
    {
        if (a.is_zero())
            return 0;

        // The number of bits leaves one or two possibilities. The margin is
        // for the rounding errors of the products
        constexpr double log10_2 = 0.30102999566398119521;
        constexpr double margin = 1e-6;

        const double bits = static_cast<double>(a.no_bits());
        const auto low = static_cast<std::size_t>(
            std::max((bits - 1) * log10_2 - margin, 0.));
        const auto high = static_cast<std::size_t>(bits * log10_2 + margin);

        return low == high || a < power_of_10(high) ? low + 1 : high + 1;
    }

    // The quotient by 10^n, rounded half to even
    NN div_power_of_10(const NN& a, std::size_t n)
    {
        static constexpr NN::Limb small[] = {1,
                                             10,
                                             100,
                                             1000,
                                             10000,
                                             100000,
                                             1000000,
                                             10000000,
                                             100000000,
                                             1000000000};

        NN q(a);
        auto half = std::strong_ordering::equal;

        if (n < std::size(small)) {
            const NN::Limb2 r = q.div_rem(small[n]);
            half = 2 * r <=> small[n];
        } else {
            const NN& p = power_of_10(n);
            NN r(q.div_rem(p));
            r <<= 1;
            half = r <=> p;
        }

        if (half > 0 || (half == 0 && !q.is_even()))
            q += 1;

        return q;
    }

    bool is_digit(char c) { return c >= '0' && c <= '9'; }

    bool is_space(char c)
    {
        return std::isspace(static_cast<unsigned char>(c)) != 0;
    }

    // Skip the sign, and return whether it is a minus
    bool skip_sign(std::string_view& s)
    {
        const bool negative = s.starts_with('-');
        if (negative || s.starts_with('+'))
            s.remove_prefix(1);
        return negative;
    }

    // Skip the digits, and return them
    std::string_view skip_digits(std::string_view& s)
    {
        std::size_t n = 0;
        while (n < s.size() && is_digit(s[n]))
            ++n;

        const std::string_view digits = s.substr(0, n);
        s.remove_prefix(n);
        return digits;
    }

    // The value of some digits, or twice the largest exponent if it is greater
    // than that
    RR::Exponent exponent_value(std::string_view digits)
    {
        RR::Exponent e = 0;
        for (const char c : digits) {
            if (e > RR::EXPONENT_MAX / 10)
                return 2 * RR::EXPONENT_MAX;
            e = 10 * e + (c - '0');
        }
        return e;
    }

    // n has at most 64 bits
    std::uint64_t to_uint64(const NN& n)
    {
        NN high(n);
        high >>= 32;
        NN low(n);
        low &= NN(0xffffffffu);
        return (std::uint64_t{high.to_unsigned()} << 32) | low.to_unsigned();
    }

    int sign(const ZZ& z)
    {
        if (z.is_zero())
            return 0;
        return z.is_negative() ? -1 : 1;
    }
}

namespace yacas {
    namespace mp {
        RR::RR(double x)
        {
            if (!std::isfinite(x))
                throw std::domain_error("yacas::mp::RR: number isn't finite");

            // an integer times a power of 2
            constexpr int no_bits = std::numeric_limits<double>::digits;
            int e = 0;
            const double m = std::scalbn(std::frexp(x, &e), no_bits);
            e -= no_bits;

            _mantissa = ZZ(static_cast<std::int64_t>(m));

            if (e >= 0) {
                _mantissa <<= static_cast<unsigned>(e);
            } else {
                // 2^e = 5^-e * 10^e
                while (e < 0 && _mantissa.is_even() && !_mantissa.is_zero()) {
                    _mantissa >>= 1;
                    ++e;
                }

                ZZ p(5);
                p.pow(static_cast<unsigned>(-e));
                _mantissa *= p;
                _exponent = e;
            }

            check();
        }

        RR::RR(std::string_view text)
        {
            std::string_view s(text);

            while (!s.empty() && is_space(s.front()))
                s.remove_prefix(1);
            while (!s.empty() && is_space(s.back()))
                s.remove_suffix(1);

            const bool negative = skip_sign(s);

            std::string digits(skip_digits(s));
            bool valid = !digits.empty();

            if (s.starts_with('.')) {
                s.remove_prefix(1);
                std::string_view fraction = skip_digits(s);
                valid = valid || !fraction.empty();

                while (fraction.ends_with('0'))
                    fraction.remove_suffix(1);

                digits += fraction;
                _exponent = -static_cast<Exponent>(fraction.size());
            }

            if (valid && (s.starts_with('e') || s.starts_with('E'))) {
                s.remove_prefix(1);
                const bool minus = skip_sign(s);
                const std::string_view e = skip_digits(s);
                valid = !e.empty();
                _exponent += minus ? -exponent_value(e) : exponent_value(e);
            }

            if (!valid || !s.empty())
                throw ParseError(text);

            // only 0 before the point, and nothing but zeros behind it
            _mantissa = ZZ(digits.empty() ? "0" : digits);
            if (negative)
                _mantissa.neg();

            check();
        }

        bool RR::is_integer() const
        {
            if (_exponent >= 0)
                return true;

            if (magnitude() <= 0)
                return false;

            NN m(absolute(_mantissa));
            return m.div_rem(power_of_10(static_cast<std::size_t>(-_exponent)))
                .is_zero();
        }

        ZZ RR::trunc() const
        {
            const Exponent n = magnitude();

            if (n <= 0)
                return ZZ();

            if (n > INTEGER_DIGITS_MAX)
                throw SizeError();

            if (_exponent >= 0)
                return scaled(_mantissa, static_cast<std::size_t>(_exponent));

            ZZ z(_mantissa);
            z /= ZZ(power_of_10(static_cast<std::size_t>(-_exponent)));
            return z;
        }

        ZZ RR::floor() const
        {
            ZZ z(trunc());
            if (is_negative() && !is_integer())
                z -= 1;
            return z;
        }

        double RR::to_double() const
        {
            // all numbers of this magnitude are infinite, or 0
            constexpr Exponent limit = 400;

            const Exponent n = magnitude();

            if (is_zero() || n < -limit)
                return 0;

            if (n > limit)
                return is_negative() ? -std::numeric_limits<double>::infinity()
                                     : std::numeric_limits<double>::infinity();

            // the absolute value is p / q
            NN p(absolute(_mantissa));
            NN q(NN::ONE);
            if (_exponent >= 0)
                p *= power_of_10(static_cast<std::size_t>(_exponent));
            else
                q = power_of_10(static_cast<std::size_t>(-_exponent));

            // and (m + r) * 2^e, where m has 63 or 64 bits and 0 <= r < 1
            const int e = static_cast<int>(p.no_bits()) -
                          static_cast<int>(q.no_bits()) - 63;
            if (e < 0)
                p <<= static_cast<unsigned>(-e);
            else
                q <<= static_cast<unsigned>(e);

            const bool exact = p.div_rem(q).is_zero();
            const std::uint64_t m = to_uint64(p);

            // Round to the bits of a double, which are fewer for the smallest
            // numbers
            constexpr int lowest = std::numeric_limits<double>::min_exponent -
                                   std::numeric_limits<double>::digits;
            const int no_bits = static_cast<int>(p.no_bits());
            const int drop = std::max(
                no_bits - std::numeric_limits<double>::digits, lowest - e);

            if (drop > no_bits)
                return 0;

            std::uint64_t kept = drop < 64 ? m >> drop : 0;
            const std::uint64_t half = std::uint64_t{1} << (drop - 1);
            const std::uint64_t rest = m & (half | (half - 1));

            if (rest > half || (rest == half && (!exact || kept % 2 == 1)))
                ++kept;

            const double x = std::ldexp(static_cast<double>(kept), e + drop);

            // not -x, which would be -0 for 0
            return is_negative() ? 0 - x : x;
        }

        std::string RR::to_string() const
        {
            std::string s(_mantissa.to_string());

            if (_exponent != 0) {
                s += 'e';
                s += std::to_string(_exponent);
            }

            return s;
        }

        RR::Exponent RR::magnitude() const
        {
            const std::size_t n = is_negative()
                                      ? no_digits(absolute(_mantissa))
                                      : no_digits(_mantissa.to_NN());

            return _exponent + static_cast<Exponent>(n);
        }

        void RR::round(unsigned digits)
        {
            assert(digits > 0);

            const bool negative = is_negative();
            _mantissa.abs();

            const std::size_t n = no_digits(_mantissa.to_NN());

            if (n > digits) {
                NN m(div_power_of_10(_mantissa.to_NN(), n - digits));
                _exponent += static_cast<Exponent>(n - digits);

                // 99.9 became 100
                if (m == power_of_10(digits)) {
                    m = power_of_10(digits - 1);
                    _exponent += 1;
                }

                _mantissa = ZZ(m);
            }

            if (negative)
                _mantissa.neg();

            check();
        }

        std::weak_ordering operator<=>(const RR& a, const RR& b)
        {
            const int s = sign(a._mantissa);

            if (s != sign(b._mantissa) || s == 0)
                return s <=> sign(b._mantissa);

            const RR::Exponent d = a._exponent - b._exponent;

            if (d == 0)
                return a._mantissa <=> b._mantissa;

            const auto magnitudes = a.magnitude() <=> b.magnitude();

            if (magnitudes != 0)
                return s > 0 ? magnitudes : 0 <=> magnitudes;

            // the same magnitude, so d isn't more than the number of digits
            if (d > 0)
                return scaled(a._mantissa, static_cast<std::size_t>(d)) <=>
                       b._mantissa;

            return a._mantissa <=>
                   scaled(b._mantissa, static_cast<std::size_t>(-d));
        }

        bool operator==(const RR& a, const RR& b) { return (a <=> b) == 0; }

        RR add(const RR& a, const RR& b, unsigned digits)
        {
            if (a.is_zero() || b.is_zero()) {
                RR r(a.is_zero() ? b : a);
                r.round(digits);
                return r;
            }

            const bool swapped = a._exponent < b._exponent;
            const RR& x = swapped ? b : a;
            const RR& y = swapped ? a : b;

            RR r;

            // With two digits more than necessary x ends in front of this
            // position. If y is completely behind it, then only the sign of y
            // can change the result, and a single digit stands for y. So 1e1000
            // isn't written out to add 1
            const RR::Exponent end =
                std::min(x._exponent, x.magnitude() - digits - 2);

            const bool behind = y.magnitude() <= end;

            r._exponent = behind ? end - 1 : y._exponent;
            r._mantissa =
                scaled(x._mantissa,
                       static_cast<std::size_t>(x._exponent - r._exponent));

            if (behind)
                r._mantissa += sign(y._mantissa);
            else
                r._mantissa += y._mantissa;

            r.round(digits);

            return r;
        }

        RR sub(const RR& a, const RR& b, unsigned digits)
        {
            RR t(b);
            t.neg();
            return add(a, t, digits);
        }

        RR mul(const RR& a, const RR& b, unsigned digits)
        {
            RR r;

            r._mantissa = a._mantissa;
            r._mantissa *= b._mantissa;
            r._exponent = a._exponent + b._exponent;
            r.round(digits);

            return r;
        }

        RR div(const RR& a, const RR& b, unsigned digits)
        {
            if (b.is_zero())
                throw RR::DivisionByZeroError();

            if (a.is_zero())
                return a;

            NN q(absolute(a._mantissa));
            const NN d(absolute(b._mantissa));

            // at least one digit more than necessary
            const std::size_t nq = no_digits(q);
            const std::size_t nd = no_digits(d) + digits + 1;
            const std::size_t shift = nd > nq ? nd - nq : 0;

            if (shift > 0)
                q *= power_of_10(shift);

            RR r;
            r._exponent =
                a._exponent - b._exponent - static_cast<RR::Exponent>(shift);

            // the rest of the digits only has to be different from 0
            if (!q.div_rem(d).is_zero()) {
                q *= 10;
                q += 1;
                r._exponent -= 1;
            }

            r._mantissa = ZZ(q);
            if (a.is_negative() != b.is_negative())
                r._mantissa.neg();

            r.round(digits);

            return r;
        }
    }
}
