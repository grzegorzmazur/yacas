#include "yacas/permutation.h"

#include <gtest/gtest.h>

#include <algorithm>
#include <stdexcept>
#include <string>
#include <vector>

namespace {
    using yacas::Permutation;
    using yacas::mp::ZZ;
    using Cycles = std::vector<Permutation::Points>;

    Permutation::Points Images(const Permutation& p, Permutation::Point n)
    {
        Permutation::Points r;
        for (Permutation::Point i = 1; i <= n; ++i)
            r.push_back(p.image(i));
        return r;
    }

    // all permutations of the points 1, 2, ..., n
    std::vector<Permutation> All(Permutation::Point n)
    {
        std::vector<Permutation> r;
        Permutation::Points images = Images(Permutation(), n);
        do {
            r.push_back(Permutation::from_images(images));
        } while (std::ranges::next_permutation(images).found);
        return r;
    }
}

TEST(Permutation, normal_form)
{
    const Permutation p =
        Permutation::from_cycles({{6}, {5, 4}, {3, 1, 2}, {}});
    EXPECT_EQ(p.cycles(), (Cycles{{1, 2, 3}, {4, 5}}));
    EXPECT_EQ(p, Permutation::from_images({2, 3, 1, 5, 4, 6}));
    EXPECT_EQ(Permutation(), Permutation::from_images({1, 2, 3}));
}

TEST(Permutation, wrong_input)
{
    EXPECT_THROW(Permutation::from_cycles({{0, 1}}), std::invalid_argument);
    EXPECT_THROW(Permutation::from_cycles({{1, 2}, {2, 3}}),
                 std::invalid_argument);
    EXPECT_THROW(Permutation::from_cycles({{1}, {1, 2}}),
                 std::invalid_argument);
    EXPECT_THROW(Permutation::from_images({1, 3}), std::invalid_argument);
    EXPECT_THROW(Permutation::from_images({2, 2}), std::invalid_argument);
    EXPECT_THROW(Permutation::from_images({0, 1}), std::invalid_argument);
}

TEST(Permutation, first_factor_is_applied_first)
{
    const Permutation p = Permutation::from_cycles({{1, 2}});
    const Permutation q = Permutation::from_cycles({{2, 3}});
    EXPECT_EQ(Permutation::product({p, q}).cycles(), (Cycles{{1, 3, 2}}));
    EXPECT_EQ(Permutation::product({q, p}).cycles(), (Cycles{{1, 2, 3}}));
    EXPECT_EQ(Permutation::product({}), Permutation());
}

TEST(Permutation, properties)
{
    const Permutation p = Permutation::from_cycles({{2, 9}, {4, 7, 5}});
    EXPECT_EQ(p.support(), (Permutation::Points{2, 4, 5, 7, 9}));
    EXPECT_EQ(p.largest(), 9u);
    EXPECT_EQ(p.sign(), -1);
    EXPECT_EQ(p.order(), ZZ(6));
    EXPECT_EQ(Permutation().largest(), 0u);
    EXPECT_EQ(Permutation().sign(), 1);
    EXPECT_EQ(Permutation().order(), ZZ(1));
}

TEST(Permutation, order_can_be_large)
{
    // cycles of the lengths 2, 3, 5, ..., 43: the order is their product
    Cycles cycles;
    Permutation::Point next = 1;
    for (int length : {2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43}) {
        Permutation::Points c(length);
        for (auto& x : c)
            x = next++;
        cycles.push_back(c);
    }
    EXPECT_EQ(Permutation::from_cycles(cycles).order().to_string(),
              "13082761331670030");
}

TEST(Permutation, all_products_of_5_points)
{
    const std::vector<Permutation> all = All(5);
    ASSERT_EQ(all.size(), 120u);
    for (const Permutation& p : all) {
        for (const Permutation& q : all) {
            const Permutation r = Permutation::product({p, q});
            for (Permutation::Point x = 1; x <= 6; ++x)
                ASSERT_EQ(r.image(x), q.image(p.image(x)));
            ASSERT_EQ(r, Permutation::from_images(Images(r, 5)));
            ASSERT_EQ(r, Permutation::from_cycles(r.cycles()));
            ASSERT_EQ(r.sign(), p.sign() * q.sign());
        }
    }
}

TEST(Permutation, all_powers_of_6_points)
{
    for (const Permutation& p : All(6)) {
        ASSERT_EQ(Permutation::product({p, p.inverse()}), Permutation());
        ASSERT_EQ(p.power(p.order()), Permutation());

        Permutation power;
        for (int k = 0; k < 13; ++k) {
            ASSERT_EQ(p.power(ZZ(k)), power);
            ASSERT_EQ(p.power(ZZ(-k)), power.inverse());
            ASSERT_EQ(power == Permutation(),
                      k % std::stoi(p.order().to_string()) == 0);
            power = Permutation::product({power, p});
        }
    }
}
