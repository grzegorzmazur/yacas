#include "yacas/permutation.h"

#include <gtest/gtest.h>

#include <algorithm>
#include <random>
#include <stdexcept>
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

    Permutation Random(std::mt19937& engine, Permutation::Point n)
    {
        Permutation::Points images = Images(Permutation(), n);
        std::ranges::shuffle(images, engine);
        return Permutation::from_images(images);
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

TEST(Permutation, random)
{
    std::mt19937 engine(1);
    for (int i = 0; i < 500; ++i) {
        const Permutation::Point n = 1 + engine() % 12;
        const Permutation p = Random(engine, n);
        const Permutation q = Random(engine, n);
        const Permutation r = Permutation::product({p, q});

        for (Permutation::Point x = 1; x <= n + 1; ++x)
            ASSERT_EQ(r.image(x), q.image(p.image(x)));
        ASSERT_EQ(r, Permutation::from_images(Images(r, n)));
        ASSERT_EQ(r, Permutation::from_cycles(r.cycles()));
        ASSERT_EQ(r.sign(), p.sign() * q.sign());
        ASSERT_EQ(Permutation::product({p, p.inverse()}), Permutation());
        ASSERT_EQ(p.power(p.order()), Permutation());

        Permutation power;
        for (int k = 0; k < 15; ++k) {
            ASSERT_EQ(p.power(ZZ(k)), power);
            ASSERT_EQ(p.power(ZZ(-k)), power.inverse());
            power = Permutation::product({power, p});
        }
    }
}
