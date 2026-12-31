/*
 *
 * This file is part of yacas.
 * Yacas is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Lesset General Public License as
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

#ifndef YACAS_MP_TEST_NUMBERS_HPP
#define YACAS_MP_TEST_NUMBERS_HPP

#include "yacas/mp/nn.hpp"

#include <cstddef>
#include <cstdint>

namespace yacas::mp::test {
    /// Numbers for tests, always the same ones. Many of their limbs are 0, or
    /// the smallest or largest ones with or without the highest bit, because
    /// carries and estimated digits of quotients go wrong there first.
    class Numbers {
    public:
        NN operator()(std::size_t no_limbs)
        {
            NN a;
            for (std::size_t i = 0; i < no_limbs; ++i) {
                a <<= 32;
                a += limb();
            }
            return a;
        }

        NN::Limb limb()
        {
            const NN::Limb x = random();
            switch (random() % 8) {
            case 0:
                return 0;
            case 1:
                return 4294967295u;
            case 2:
                return 2147483648u;
            case 3:
                return 1 + x % 2;
            default:
                return x;
            }
        }

        NN::Limb random()
        {
            _state = _state * 6364136223846793005u + 1442695040888963407u;
            return static_cast<NN::Limb>(_state >> 32);
        }

    private:
        std::uint64_t _state = 1;
    };

    /// Another value for a threshold until the end of the block
    class Threshold {
    public:
        Threshold(unsigned& threshold, unsigned value) :
            _threshold(threshold),
            _old(threshold)
        {
            _threshold = value;
        }

        ~Threshold() { _threshold = _old; }

        Threshold(const Threshold&) = delete;
        Threshold& operator=(const Threshold&) = delete;

    private:
        unsigned& _threshold;
        unsigned _old;
    };
}

#endif
