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
#include <cstddef>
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

    int sign(const ZZ& z)
    {
        if (z.is_zero())
            return 0;
        return z.is_negative() ? -1 : 1;
    }
}

namespace yacas {
    namespace mp {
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
