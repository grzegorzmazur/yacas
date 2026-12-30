#include "yacas/cycletypes.h"

#include <gtest/gtest.h>

#include <algorithm>
#include <map>
#include <stdexcept>
#include <vector>

namespace {
    using yacas::CycleType;
    using yacas::CycleTypes;
    using yacas::Permutation;
    using yacas::mp::ZZ;

    using Generators = std::vector<Permutation>;
    using Point = Permutation::Point;
    using Points = Permutation::Points;

    constexpr yacas::CycleTypesLimits Limits{.elements = 1000, .types = 100};

    CycleTypes CycleTypesOf(
        const Generators& generators,
        const yacas::CycleTypesLimits& limits,
        const yacas::PermutationGroup::Checkpoint& checkpoint = [] {
            // goes on until the end
        })
    {
        return yacas::cycle_types(generators, limits, checkpoint);
    }

    Permutation P(const std::vector<Points>& cycles)
    {
        return Permutation::from_cycles(cycles);
    }

    // the cycle of first, ..., last
    Permutation Cycle(Point first, Point last)
    {
        Points points;
        for (Point i = first; i <= last; ++i)
            points.push_back(i);
        return P({points});
    }

    // all elements, by multiplying with the generators until there are no
    // new ones
    Generators Elements(const Generators& generators)
    {
        Generators elements{Permutation()};
        for (std::size_t i = 0; i < elements.size(); ++i) {
            for (const Permutation& g : generators) {
                const Permutation p = Permutation::product({elements[i], g});
                if (std::ranges::find(elements, p) == elements.end())
                    elements.push_back(p);
            }
        }
        return elements;
    }

    // the types of all elements on the points which some of them move
    CycleTypes TypesOfElements(const Generators& generators)
    {
        const std::size_t n = yacas::MovedPoints(generators).size();
        CycleTypes types;
        for (const Permutation& p : Elements(generators)) {
            std::map<std::size_t, std::size_t> numbers;
            for (const Points& c : p.cycles())
                ++numbers[c.size()];
            CycleType type;
            if (const std::size_t moved = p.support().size(); moved < n)
                type.push_back({1, n - moved});
            for (const auto& [length, number] : numbers)
                type.push_back({length, number});
            types[type] += ZZ(1);
        }
        return types;
    }

    void ExpectRight(const Generators& generators)
    {
        ASSERT_EQ(CycleTypesOf(generators, Limits),
                  TypesOfElements(generators));
    }
}

TEST(CycleTypes, all_pairs_of_generators_of_4_points)
{
    const Generators all = Elements({Cycle(1, 2), Cycle(1, 4)});
    ASSERT_EQ(all.size(), 24u);
    for (const Permutation& p : all)
        for (const Permutation& q : all)
            ExpectRight({p, q});
}

TEST(CycleTypes, no_generators)
{
    const CycleTypes one{{CycleType(), ZZ(1)}};
    EXPECT_EQ(CycleTypesOf({}, Limits), one);
    EXPECT_EQ(CycleTypesOf({Permutation()}, Limits), one);
}

TEST(CycleTypes, cyclic_and_dihedral_groups)
{
    // cycles of the lengths 12, 4, 4 and 9
    const Permutation p = Permutation::product(
        {Cycle(1, 12), Cycle(13, 16), Cycle(20, 23), Cycle(30, 38)});
    ExpectRight({p});

    for (Point n = 3; n <= 12; ++n) {
        const Permutation r = Cycle(1, n);
        std::vector<Points> pairs;
        for (Point i = 1; i < n + 1 - i; ++i)
            pairs.push_back({i, n + 1 - i});
        const Permutation s = P(pairs);
        ExpectRight({r, s});
        ExpectRight({s, r});
        // two reflections
        ExpectRight({s, Permutation::product({s, r})});
        // a reflection which moves other points, too
        ExpectRight({r, Permutation::product({s, Cycle(20, 21)})});
    }
}

TEST(CycleTypes, all_and_all_even_permutations)
{
    ExpectRight({Cycle(1, 3), Cycle(3, 5)});
    ExpectRight({Cycle(1, 2), Cycle(2, 4), Cycle(4, 5)});

    // more elements than the limit; those of one type are n! / (1 * 2 * 25)
    const CycleTypes types = CycleTypesOf({Cycle(1, 2), Cycle(1, 28)},
                                          {.elements = 1000, .types = 4000});
    ZZ elements;
    for (const auto& [type, number] : types)
        elements += number;
    EXPECT_EQ(elements, ZZ("304888344611713860501504000000"));
    EXPECT_EQ(types.at({{1, 1}, {2, 1}, {25, 1}}),
              ZZ("6097766892234277210030080000"));
    // the partitions of 28
    EXPECT_EQ(types.size(), 3718u);
}

TEST(CycleTypes, generators_which_move_different_points)
{
    ExpectRight({Cycle(1, 3), Cycle(4, 7), Cycle(1, 2), Cycle(8, 9)});
    // the third generator connects the first two
    ExpectRight({P({{1, 2}}), P({{5, 6}}), P({{1, 5}, {2, 6}})});

    // 60 independent transpositions
    Generators generators;
    for (Point i = 1; i <= 60; ++i)
        generators.push_back(P({{2 * i - 1, 2 * i}}));
    const CycleTypes types = CycleTypesOf(generators, Limits);
    EXPECT_EQ(types.size(), 61u);
    EXPECT_EQ(types.at({{1, 60}, {2, 30}}), ZZ("118264581564861424"));
}

TEST(CycleTypes, limits)
{
    // the Mathieu group with 7920 elements
    const Generators m11{Cycle(1, 11), P({{3, 7, 11, 8}, {4, 10, 5, 6}})};
    EXPECT_THROW(CycleTypesOf(m11, {.elements = 7919, .types = 100}),
                 std::length_error);
    EXPECT_EQ(CycleTypesOf(m11, {.elements = 7920, .types = 100}).size(), 8u);
    EXPECT_THROW(CycleTypesOf(m11, {.elements = 7920, .types = 7}),
                 std::length_error);

    EXPECT_THROW(CycleTypesOf({Cycle(1, 2), Cycle(1, 200)}, Limits),
                 std::length_error);
    EXPECT_THROW(CycleTypesOf({Cycle(1, 30)}, {.elements = 1000, .types = 7}),
                 std::length_error);
}

TEST(CycleTypes, checkpoint_can_end_the_calculation)
{
    struct Stop : std::exception {};

    const Generators m11{Cycle(1, 11), P({{3, 7, 11, 8}, {4, 10, 5, 6}})};
    int calls = 0;
    CycleTypesOf(m11, {.elements = 7920, .types = 100}, [&calls] { ++calls; });
    const int all = calls;
    calls = 0;
    EXPECT_THROW(CycleTypesOf(m11,
                              {.elements = 7920, .types = 100},
                              [&calls, all] {
                                  if (++calls == all - 1)
                                      throw Stop();
                              }),
                 Stop);
}
