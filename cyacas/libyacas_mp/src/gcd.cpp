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
#include <cassert>
#include <cstdint>
#include <limits>
#include <numeric>
#include <utility>

namespace {
    using namespace yacas::mp;

    typedef NN::Limb Limb;
    typedef NN::Limb2 Limb2;

    constexpr int LIMB_BITS = std::numeric_limits<Limb>::digits;

    // Several steps of Euclid's algorithm for a and b, a >= b, at once. After an
    // even number of steps, a is replaced by u0 * a - v0 * b and b by
    // v1 * b - u1 * a, and after an odd one by the same with the opposite signs.
    // The factors have less than 32 bits
    struct EuclidSteps {
        // x and y are the 62 highest bits of a, and the bits of b at the same
        // places. Collins' condition ensures that the quotients are those of a
        // and b.
        // Jebelean, A Double-Digit Lehmer-Euclid Algorithm for Finding the GCD
        // of Long Integers, J. Symb. Comp. 19, 145 (1995)
        EuclidSteps(Limb2 x, Limb2 y)
        {
            while (y != 0) {
                const Limb2 q = x / y;
                const Limb2 rest = x % y;
                const Limb2 u = u0 + q * u1;
                const Limb2 v = v0 + q * v1;

                if (rest < v || y - rest < v + v1)
                    return;

                x = y;
                y = rest;
                u0 = u1;
                v0 = v1;
                u1 = u;
                v1 = v;
                even = !even;
            }
        }

        // whether there is at least one step
        bool any() const { return v0 != 0; }

        Limb2 u0 = 1;
        Limb2 v0 = 0;
        Limb2 u1 = 0;
        Limb2 v1 = 1;
        bool even = true;
    };

    // the limb, or zero above the number
    Limb2 limb_at(const NN& a, std::size_t i)
    {
        return i < a.limbs().size() ? a.limbs()[i] : 0;
    }
}

namespace yacas {
    namespace mp {
        // Lehmer's method: most of the steps of Euclid's algorithm are done
        // with the highest bits of the numbers only
        NN gcd(NN a, NN b)
        {
            if (a < b)
                std::swap(a, b);

            while (b._limbs.size() > 2) {
                const std::size_t n = a._limbs.size();
                const int k = std::countl_zero(a._limbs.back());

                auto highest_bits = [&](const NN& x) {
                    const Limb2 t =
                        limb_at(x, n - 1) << LIMB_BITS | limb_at(x, n - 2);
                    const Limb2 next = limb_at(x, n - 3) << k >> LIMB_BITS;
                    return (t << k | next) >> 2;
                };

                const EuclidSteps steps(highest_bits(a), highest_bits(b));

                if (!steps.any()) {
                    a.rem(b);
                    std::swap(a, b);
                    continue;
                }

                b._limbs.resize(n, 0);

                // with signs, all sums of two products fit 64 bits
                const std::int64_t sign = steps.even ? 1 : -1;
                const std::int64_t u0 = sign * static_cast<std::int64_t>(steps.u0);
                const std::int64_t v0 = -sign * static_cast<std::int64_t>(steps.v0);
                const std::int64_t u1 = -sign * static_cast<std::int64_t>(steps.u1);
                const std::int64_t v1 = sign * static_cast<std::int64_t>(steps.v1);

                std::int64_t s = 0;
                std::int64_t t = 0;

                for (std::size_t i = 0; i < n; ++i) {
                    const std::int64_t x = a._limbs[i];
                    const std::int64_t y = b._limbs[i];
                    s += u0 * x + v0 * y;
                    t += u1 * x + v1 * y;
                    a._limbs[i] = static_cast<Limb>(s);
                    b._limbs[i] = static_cast<Limb>(t);
                    s >>= LIMB_BITS;
                    t >>= LIMB_BITS;
                }

                assert(s == 0 && t == 0);

                a.drop_zeros();
                b.drop_zeros();

                assert(b < a);
            }

            if (b.is_zero())
                return a;

            if (b._limbs.size() == 1)
                a.rem(b._limbs.front());
            else if (a._limbs.size() > 2)
                a.rem(b);

            // both fit 64 bits
            const Limb2 g =
                std::gcd(limb_at(a, 1) << LIMB_BITS | limb_at(a, 0),
                         limb_at(b, 1) << LIMB_BITS | limb_at(b, 0));

            NN r(static_cast<Limb>(g >> LIMB_BITS));
            r.shift_left(LIMB_BITS);
            r.add(static_cast<Limb>(g));

            return r;
        }
    }
}
