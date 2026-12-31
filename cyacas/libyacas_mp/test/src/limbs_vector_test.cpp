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

#include "yacas/mp/limbs_vector.hpp"

#include <gtest/gtest.h>

#include <algorithm>
#include <cstdint>
#include <utility>
#include <vector>

using namespace yacas::mp;

typedef LimbsVector::Limb Limb;

static void expect_same(const LimbsVector& v, const std::vector<Limb>& w)
{
    ASSERT_EQ(v.size(), w.size());
    ASSERT_EQ(v.empty(), w.empty());
    ASSERT_TRUE(std::equal(v.begin(), v.end(), w.begin(), w.end()));
}

// the first 2 limbs are stored without allocating memory
TEST(YMP_LimbsVectorTest, construction)
{
    for (std::size_t n = 0; n < 6; ++n) {
        std::vector<Limb> w;
        for (std::size_t i = 0; i < n; ++i)
            w.push_back(static_cast<Limb>(i + 1));

        LimbsVector from_container(w);
        expect_same(from_container, w);
        LimbsVector copy(from_container);
        expect_same(copy, w);
        LimbsVector moved(std::move(copy));
        expect_same(moved, w);
        LimbsVector filled(n, 7);
        expect_same(filled, std::vector<Limb>(n, 7));

        // all of them, and the one moved from, can grow
        std::vector<Limb> empty;
        std::vector<Limb> sevens(n, 7);
        for (Limb i = 0; i < 9; ++i) {
            from_container.push_back(i);
            moved.push_back(i);
            w.push_back(i);
            copy.push_back(i);
            empty.push_back(i);
            filled.push_back(i);
            sevens.push_back(i);
            expect_same(from_container, w);
            expect_same(moved, w);
            expect_same(copy, empty);
            expect_same(filled, sevens);
        }
    }

    expect_same(LimbsVector({1, 2, 3}), {1, 2, 3});
}

TEST(YMP_LimbsVectorTest, comparison)
{
    ASSERT_TRUE(LimbsVector({1, 2}) == LimbsVector({1, 2}));
    ASSERT_TRUE(LimbsVector({1, 2}) != LimbsVector({2, 1}));
    ASSERT_TRUE(LimbsVector({5}) < LimbsVector({1, 1}));
    // the last limb is the most significant one
    ASSERT_TRUE(LimbsVector({2, 1}) < LimbsVector({1, 2}));
    ASSERT_TRUE(LimbsVector({1, 2, 3}) < LimbsVector({2, 2, 3}));
}

// a linear congruential generator, always with the same numbers
class Numbers {
public:
    Limb operator()()
    {
        _state = _state * 6364136223846793005u + 1442695040888963407u;
        return static_cast<Limb>(_state >> 32);
    }

    std::size_t below(std::size_t n) { return (*this)() % n; }

private:
    std::uint64_t _state = 1;
};

// change the size of both in the same way
static void resize_both(LimbsVector& v, std::vector<Limb>& w, Numbers& numbers)
{
    const Limb x = numbers();
    const std::size_t i = numbers.below(w.size() + 1);
    const std::size_t j = i + numbers.below(w.size() - i + 1);
    const std::size_t n = numbers.below(5);

    switch (numbers.below(5)) {
    case 0:
        v.insert(v.begin() + i, n, x);
        w.insert(w.begin() + i, n, x);
        break;
    case 1:
        v.erase(v.begin() + i, v.begin() + j);
        w.erase(w.begin() + i, w.begin() + j);
        break;
    case 2:
        v.resize(i + n, x);
        w.resize(i + n, x);
        break;
    case 3:
        v.reserve(i);
        v.assign(w.begin(), w.end());
        break;
    default:
        v.push_back(x);
        v.push_back(x);
        v.pop_back();
        w.push_back(x);
    }
}

// the same changes to a LimbsVector and to a std::vector, with copies and
// moves in between
TEST(YMP_LimbsVectorTest, random_changes)
{
    Numbers numbers;

    for (int run = 0; run < 200; ++run) {
        LimbsVector v;
        std::vector<Limb> w;

        for (int step = 0; step < 50; ++step) {
            resize_both(v, w, numbers);
            expect_same(v, w);

            const LimbsVector copy(v);
            resize_both(v, w, numbers);
            v = copy;
            w.assign(copy.begin(), copy.end());
            expect_same(v, w);

            LimbsVector moved(std::move(v));
            expect_same(moved, w);
            v.swap(moved);
            resize_both(v, w, numbers);
            expect_same(v, w);
        }
    }
}
