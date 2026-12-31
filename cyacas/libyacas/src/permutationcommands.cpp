// The kernel functions behind scripts/permutations.rep. They take and return
// permutations as Cycles({{1,2,3},{4,5}}), and take groups as the lists of
// their generators.

#include "yacas/arggetter.h"
#include "yacas/cycletypes.h"
#include "yacas/errors.h"
#include "yacas/groupstructure.h"
#include "yacas/lispatom.h"
#include "yacas/lispenvironment.h"
#include "yacas/lisperror.h"
#include "yacas/mathcommands.h"
#include "yacas/numbers.h"
#include "yacas/permutation.h"
#include "yacas/permutationgroup.h"
#include "yacas/standard.h"

#include <algorithm>
#include <array>
#include <charconv>
#include <concepts>
#include <format>
#include <list>
#include <numeric>
#include <optional>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

#define RESULT aEnvironment.iStack[aStackTop]
#define ARGUMENT(i) aEnvironment.iStack[aStackTop + i]

namespace {
    using yacas::Permutation;
    using yacas::PermutationGroup;
    using Point = Permutation::Point;
    using Points = Permutation::Points;

    // the elements of a list, nothing if x isn't a list
    std::optional<std::vector<LispPtr>> Elements(const LispEnvironment& env,
                                                 const LispPtr& x)
    {
        const LispPtr* sub = x->SubList();
        if (!sub || !*sub || (*sub)->String() != env.iList->String())
            return std::nullopt;
        std::vector<LispPtr> elements;
        for (LispObject* i = (*sub)->Nixed(); i; i = i->Nixed())
            elements.emplace_back(i);
        return elements;
    }

    bool IsNumberObject(const LispEnvironment& env, const LispPtr& x)
    {
        return x->Number(env.Precision()) != nullptr;
    }

    // a number as a point; throws if it isn't one
    Point ToPoint(const LispPtr& x)
    {
        const std::string& s = *x->String();
        Point point = 0;
        const char* end = s.c_str() + s.size();
        const auto [last, error] = std::from_chars(s.c_str(), end, point);
        if (error == std::errc::result_out_of_range && last == end)
            throw LispErrGeneric(
                std::format("permutation: the point {} is too large", s));
        if (error != std::errc() || last != end || point == 0)
            throw LispErrGeneric(
                std::format("permutation: {} is not a positive integer", s));
        return point;
    }

    // the points in a list; nothing if some of its elements aren't numbers
    std::optional<Points> ToPoints(const LispEnvironment& env,
                                   const LispPtr& list)
    {
        const auto elements = Elements(env, list);
        if (!elements)
            return std::nullopt;
        Points points;
        for (const LispPtr& x : *elements)
            if (IsNumberObject(env, x))
                points.push_back(ToPoint(x));
        if (points.size() != elements->size())
            return std::nullopt;
        return points;
    }

    // the cycles in a list of lists; nothing if it holds something else than
    // lists of numbers
    std::optional<std::vector<Points>> ToCycles(const LispEnvironment& env,
                                                const LispPtr& list)
    {
        const auto elements = Elements(env, list);
        if (!elements)
            return std::nullopt;
        std::vector<Points> cycles;
        for (const LispPtr& x : *elements) {
            if (IsNumberObject(env, x))
                throw LispErrGeneric(
                    std::format("permutation: {} is not a cycle, which has to "
                                "be a list like {{1,2,3}}",
                                static_cast<const std::string&>(*x->String())));
            if (auto points = ToPoints(env, x))
                cycles.push_back(std::move(*points));
        }
        if (cycles.size() != elements->size())
            return std::nullopt;
        return cycles;
    }

    // from_cycles or from_images, with the error as an error of yacas
    template <class F, class... Args> Permutation Checked(F f, Args&&... args)
    {
        try {
            return f(std::forward<Args>(args)...);
        } catch (const std::invalid_argument& e) {
            throw LispErrGeneric(std::string("permutation: ") + e.what());
        }
    }

    // the argument of Cycles(x), nothing for any other expression
    std::optional<LispPtr> CyclesArgument(const LispPtr& x)
    {
        const LispPtr* sub = x->SubList();
        if (!sub || !*sub)
            return std::nullopt;
        const LispPtr& head = *sub;
        if (!head->String() || *head->String() != "Cycles")
            return std::nullopt;
        const LispPtr& list = head->Nixed();
        if (!list || list->Nixed())
            return std::nullopt;
        return list;
    }

    // the permutation Cycles({...}), nothing for any other expression
    std::optional<Permutation> ToPermutation(const LispEnvironment& env,
                                             const LispPtr& x)
    {
        const auto list = CyclesArgument(x);
        if (!list)
            return std::nullopt;
        auto cycles = ToCycles(env, *list);
        if (!cycles)
            return std::nullopt;
        return Checked(Permutation::from_cycles, std::move(*cycles));
    }

    // whether x is a list of disjoint cycles in normal form
    bool IsNormalForm(const LispEnvironment& env, const LispPtr& x)
    {
        try {
            const auto cycles = ToCycles(env, x);
            return cycles &&
                   Permutation::from_cycles(*cycles).cycles() == *cycles;
        } catch (const LispError&) {
            // something in it isn't a cycle or a point
            return false;
        } catch (const std::invalid_argument&) {
            // a point occurs twice
            return false;
        }
    }

    // the permutation x, which is or is in the argument nr
    Permutation
    PermutationArgument(LispEnvironment& env, int top, int nr, const LispPtr& x)
    {
        const auto p = ToPermutation(env, x);
        CheckArg(p.has_value(), nr, env, top);
        return p.value();
    }

    // the permutations in the list which is the argument nr
    std::vector<Permutation> PermutationsArgument(LispEnvironment& env,
                                                  int top,
                                                  int nr,
                                                  const LispPtr& x)
    {
        CheckArgIsList(nr, env, top);
        const auto elements = Elements(env, x).value();
        std::vector<Permutation> ps;
        for (const LispPtr& p : elements)
            ps.push_back(PermutationArgument(env, top, nr, p));
        return ps;
    }

    // ends a long calculation when the user interrupts it
    PermutationGroup::Checkpoint InterruptCheck(LispEnvironment& env)
    {
        return [&env] {
            if (env.stop_evaluation) {
                env.stop_evaluation = false;
                throw LispErrUserInterrupt();
            }
        };
    }

    // the groups used last, the last one first, because finding out about a
    // group takes much longer than any question about it
    struct RecentGroups {
        static constexpr std::size_t MaxSize = 8;
        std::list<PermutationGroup> groups;
    };

    // the group with these generators; the reference is good until the next
    // call
    const PermutationGroup& Group(LispEnvironment& env,
                                  const std::vector<Permutation>& generators)
    {
        auto& groups = env.State<RecentGroups>().groups;
        if (const auto i = std::ranges::find(
                groups, generators, &PermutationGroup::generators);
            i != groups.end()) {
            groups.splice(groups.begin(), groups, i);
        } else {
            groups.emplace_front(generators, InterruptCheck(env));
            if (groups.size() > RecentGroups::MaxSize)
                groups.pop_back();
        }
        return groups.front();
    }

    LispPtr Integer(const yacas::mp::ZZ& n)
    {
        const RefPtr<BigNumber> number(new BigNumber(n));
        return LispPtr(new LispNumber(number));
    }

    template <std::integral T> LispPtr Integer(T x)
    {
        return Integer(yacas::mp::ZZ(x));
    }

    // {f(x), ...} for the elements x of xs
    template <class Range, class F>
    LispPtr List(const LispEnvironment& env, const Range& xs, F f)
    {
        LispPtr head(env.iList->Copy());
        LispPtr* tail = &head->Nixed();
        for (const auto& x : xs) {
            *tail = f(x);
            tail = &(*tail)->Nixed();
        }
        return LispPtr(LispSubList::New(head));
    }

    LispPtr List(const LispEnvironment& env, const Points& points)
    {
        return List(env, points, [](Point x) { return Integer(x); });
    }

    LispPtr Call(LispEnvironment& env, const char* name, const LispPtr& arg)
    {
        LispPtr head(LispAtom::New(env, name));
        head->Nixed() = arg->Copy();
        return LispPtr(LispSubList::New(head));
    }

    LispPtr Expression(LispEnvironment& env, const Permutation& p)
    {
        return Call(
            env, "Cycles", List(env, p.cycles(), [&env](const Points& c) {
                return List(env, c);
            }));
    }

    LispPtr Expression(LispEnvironment& env, const std::vector<Permutation>& ps)
    {
        return List(env, ps, [&env](const Permutation& p) {
            return Expression(env, p);
        });
    }

    // the list of positive integers which is the argument nr
    Points
    PointsArgument(LispEnvironment& env, int top, int nr, const LispPtr& x)
    {
        CheckArgIsList(nr, env, top);
        const auto points = ToPoints(env, x);
        CheckArg(points.has_value(), nr, env, top);
        return points.value();
    }

    // p has to move only the points 1, 2, ..., n
    void CheckDegree(const Permutation& p, std::size_t n)
    {
        if (p.largest() > n)
            throw LispErrGeneric(std::format(
                "permutation: it moves the point {}, but only {} are given",
                p.largest(),
                n));
    }
}

// whether the argument is a list of disjoint cycles in normal form
void LispPermutationIsNormal(LispEnvironment& aEnvironment, int aStackTop)
{
    InternalBoolean(
        aEnvironment, RESULT, IsNormalForm(aEnvironment, ARGUMENT(1)));
}

// whether all elements of a list are permutations
void LispPermutationAreAll(LispEnvironment& aEnvironment, int aStackTop)
{
    CheckArgIsList(1, aEnvironment, aStackTop);
    const auto elements = Elements(aEnvironment, ARGUMENT(1)).value();
    const bool all =
        std::ranges::all_of(elements, [&aEnvironment](const LispPtr& x) {
            const auto list = CyclesArgument(x);
            return list && IsNormalForm(aEnvironment, *list);
        });
    InternalBoolean(aEnvironment, RESULT, all);
}

// Cycles with the argument in normal form, or as it is if not all points are
// numbers yet
void LispPermutationNormalize(LispEnvironment& aEnvironment, int aStackTop)
{
    CheckArgIsList(1, aEnvironment, aStackTop);
    if (auto cycles = ToCycles(aEnvironment, ARGUMENT(1)))
        RESULT =
            Expression(aEnvironment,
                       Checked(Permutation::from_cycles, std::move(*cycles)));
    else
        RESULT = Call(aEnvironment, "Cycles", ARGUMENT(1));
}

// the permutation with a list of images, or PermutationCycles as it is if not
// all of them are numbers yet
void LispPermutationFromList(LispEnvironment& aEnvironment, int aStackTop)
{
    CheckArgIsList(1, aEnvironment, aStackTop);
    if (auto images = ToPoints(aEnvironment, ARGUMENT(1)))
        RESULT = Expression(aEnvironment,
                            Checked(Permutation::from_images, *images));
    else
        RESULT = Call(aEnvironment, "PermutationCycles", ARGUMENT(1));
}

// the images of 1, 2, ..., n
void LispPermutationToList(LispEnvironment& aEnvironment, int aStackTop)
{
    const Permutation p =
        PermutationArgument(aEnvironment, aStackTop, 1, ARGUMENT(1));
    const int n = GetShortIntegerArgument(aEnvironment, aStackTop, 2);
    CheckArg(n >= 0, 2, aEnvironment, aStackTop);
    CheckDegree(p, n);
    Points images(n);
    std::iota(images.begin(), images.end(), 1);
    for (const Points& c : p.cycles())
        for (std::size_t i = 0; i < c.size(); ++i)
            images[c[i] - 1] = c[(i + 1) % c.size()];
    RESULT = List(aEnvironment, images);
}

// the product of a list of permutations
void LispPermutationProduct(LispEnvironment& aEnvironment, int aStackTop)
{
    RESULT = Expression(aEnvironment,
                        Permutation::product(PermutationsArgument(
                            aEnvironment, aStackTop, 1, ARGUMENT(1))));
}

void LispPermutationInverse(LispEnvironment& aEnvironment, int aStackTop)
{
    RESULT = Expression(
        aEnvironment,
        PermutationArgument(aEnvironment, aStackTop, 1, ARGUMENT(1)).inverse());
}

void LispPermutationPower(LispEnvironment& aEnvironment, int aStackTop)
{
    const Permutation p =
        PermutationArgument(aEnvironment, aStackTop, 1, ARGUMENT(1));
    const BigNumber* n = ARGUMENT(2)->Number(aEnvironment.Precision());
    CheckArg(n && n->IsInt(), 2, aEnvironment, aStackTop);
    RESULT = Expression(aEnvironment,
                        p.power(yacas::mp::ZZ(*ARGUMENT(2)->String())));
}

void LispPermutationOrder(LispEnvironment& aEnvironment, int aStackTop)
{
    RESULT = Integer(
        PermutationArgument(aEnvironment, aStackTop, 1, ARGUMENT(1)).order());
}

void LispPermutationSign(LispEnvironment& aEnvironment, int aStackTop)
{
    RESULT = Integer(yacas::mp::ZZ(
        PermutationArgument(aEnvironment, aStackTop, 1, ARGUMENT(1)).sign()));
}

// the points moved
void LispPermutationSupport(LispEnvironment& aEnvironment, int aStackTop)
{
    RESULT = List(
        aEnvironment,
        PermutationArgument(aEnvironment, aStackTop, 1, ARGUMENT(1)).support());
}

// the image of a point
void LispPermutationImage(LispEnvironment& aEnvironment, int aStackTop)
{
    CheckArg(
        IsNumberObject(aEnvironment, ARGUMENT(1)), 1, aEnvironment, aStackTop);
    RESULT =
        Integer(PermutationArgument(aEnvironment, aStackTop, 2, ARGUMENT(2))
                    .image(ToPoint(ARGUMENT(1))));
}

// a list with the element at each i moved to the image of i
void LispPermutationPermute(LispEnvironment& aEnvironment, int aStackTop)
{
    CheckArgIsList(1, aEnvironment, aStackTop);
    const Permutation p =
        PermutationArgument(aEnvironment, aStackTop, 2, ARGUMENT(2));

    const auto elements = Elements(aEnvironment, ARGUMENT(1)).value();
    CheckDegree(p, elements.size());

    std::vector<LispPtr> moved(elements);
    for (const Points& c : p.cycles())
        for (std::size_t i = 0; i < c.size(); ++i)
            moved[c[(i + 1) % c.size()] - 1] = elements[c[i] - 1];
    RESULT = List(aEnvironment, moved, [](const LispPtr& x) {
        return LispPtr(x->Copy());
    });
}

// the number of elements of a group
void LispPermutationGroupOrder(LispEnvironment& aEnvironment, int aStackTop)
{
    const auto generators =
        PermutationsArgument(aEnvironment, aStackTop, 1, ARGUMENT(1));
    RESULT = Integer(Group(aEnvironment, generators).order());
}

// whether all permutations of a list, the second argument, are in a group
void LispPermutationGroupContains(LispEnvironment& aEnvironment, int aStackTop)
{
    const auto generators =
        PermutationsArgument(aEnvironment, aStackTop, 1, ARGUMENT(1));
    const auto ps =
        PermutationsArgument(aEnvironment, aStackTop, 2, ARGUMENT(2));
    const PermutationGroup& group = Group(aEnvironment, generators);
    const bool all = std::ranges::all_of(
        ps, [&group](const Permutation& p) { return group.contains(p); });
    InternalBoolean(aEnvironment, RESULT, all);
}

// the orbits of the points which a group moves
void LispPermutationGroupOrbits(LispEnvironment& aEnvironment, int aStackTop)
{
    const auto generators =
        PermutationsArgument(aEnvironment, aStackTop, 1, ARGUMENT(1));
    RESULT = List(aEnvironment,
                  yacas::orbits(generators),
                  [&aEnvironment](const Points& orbit) {
                      return List(aEnvironment, orbit);
                  });
}

// whether a group is primitive on the points which it moves
void LispPermutationGroupIsPrimitive(LispEnvironment& aEnvironment,
                                     int aStackTop)
{
    InternalBoolean(aEnvironment,
                    RESULT,
                    yacas::is_primitive(PermutationsArgument(
                        aEnvironment, aStackTop, 1, ARGUMENT(1))));
}

// generators of the subgroup which doesn't move the points of a list
void LispPermutationGroupStabilizer(LispEnvironment& aEnvironment,
                                    int aStackTop)
{
    const auto generators =
        PermutationsArgument(aEnvironment, aStackTop, 1, ARGUMENT(1));
    const Points points =
        PointsArgument(aEnvironment, aStackTop, 2, ARGUMENT(2));
    RESULT = Expression(aEnvironment,
                        Group(aEnvironment, generators)
                            .stabilizer(points, InterruptCheck(aEnvironment)));
}

// all elements of a group, if there aren't more than the second argument,
// which can be at most a million
void LispPermutationGroupElements(LispEnvironment& aEnvironment, int aStackTop)
{
    constexpr int MaxLimit = 1000000;
    const auto generators =
        PermutationsArgument(aEnvironment, aStackTop, 1, ARGUMENT(1));
    const int limit = GetShortIntegerArgument(aEnvironment, aStackTop, 2);
    CheckArg(limit <= MaxLimit, 2, aEnvironment, aStackTop);

    const PermutationGroup& group = Group(aEnvironment, generators);
    const yacas::mp::ZZ order = group.order();
    if (order > yacas::mp::ZZ(limit))
        throw LispErrGeneric(std::format(
            "permutation: the group has {} elements, which is more than {}",
            order.to_string(),
            limit));
    RESULT = Expression(aEnvironment, group.elements());
}

// the list of numbers n1, n2, ... for which LispPermutationGroupElement gives
// each element once if its numbers are from 1 to n1, 1 to n2, ...
void LispPermutationGroupChoices(LispEnvironment& aEnvironment, int aStackTop)
{
    const auto generators =
        PermutationsArgument(aEnvironment, aStackTop, 1, ARGUMENT(1));
    RESULT = List(aEnvironment,
                  Group(aEnvironment, generators).choices(),
                  [](std::size_t n) { return Integer(n); });
}

void LispPermutationGroupElement(LispEnvironment& aEnvironment, int aStackTop)
{
    const auto generators =
        PermutationsArgument(aEnvironment, aStackTop, 1, ARGUMENT(1));
    const Points numbers =
        PointsArgument(aEnvironment, aStackTop, 2, ARGUMENT(2));

    const PermutationGroup& group = Group(aEnvironment, generators);
    const std::vector<std::size_t> choices = group.choices();
    CheckArg(numbers.size() == choices.size(), 2, aEnvironment, aStackTop);
    std::vector<std::size_t> choice;
    for (std::size_t i = 0; i < choices.size(); ++i) {
        CheckArg(numbers[i] <= choices[i], 2, aEnvironment, aStackTop);
        choice.push_back(numbers[i] - 1);
    }
    RESULT = Expression(aEnvironment, group.element(choice));
}

// How many elements of a group have each cycle type, as a list of {how many,
// {{length, how many cycles}, ...}}. The group acts on the points 1, 2, ..., n,
// where n is the second argument.
void LispPermutationGroupCycleTypes(LispEnvironment& aEnvironment,
                                    int aStackTop)
{
    // With more types a polynomial gets near the limit for the depth of
    // expressions, and looking at more elements takes too long.
    constexpr yacas::CycleTypesLimits Limits{.elements = 10000000,
                                             .types = 8000};

    const auto generators =
        PermutationsArgument(aEnvironment, aStackTop, 1, ARGUMENT(1));
    CheckArg(
        IsNumberObject(aEnvironment, ARGUMENT(2)), 2, aEnvironment, aStackTop);
    const std::size_t n =
        *ARGUMENT(2)->String() == "0" ? 0 : ToPoint(ARGUMENT(2));
    for (const Permutation& p : generators)
        CheckDegree(p, n);
    const std::size_t fixed = n - yacas::MovedPoints(generators).size();

    yacas::CycleTypes types;
    try {
        types = yacas::cycle_types(
            generators, Limits, InterruptCheck(aEnvironment));
    } catch (const std::length_error& e) {
        throw LispErrGeneric(std::string("permutation: ") + e.what());
    }

    const auto pair = [&aEnvironment](const LispPtr& x, const LispPtr& y) {
        return List(aEnvironment, std::array{x, y}, [](const LispPtr& element) {
            return element;
        });
    };
    RESULT =
        List(aEnvironment, types, [&pair, &aEnvironment, fixed](const auto& x) {
            const auto& [type, elements] = x;
            return pair(Integer(elements),
                        List(aEnvironment,
                             yacas::with_fixed_points(type, fixed),
                             [&pair](const yacas::CycleCount& c) {
                                 return pair(Integer(c.length),
                                             Integer(c.number));
                             }));
        });
}

// generators of the smallest group which contains the elements of the first
// argument, and which the group generated by the second argument keeps
void LispPermutationGroupNormalClosure(LispEnvironment& aEnvironment,
                                       int aStackTop)
{
    const auto permutations =
        PermutationsArgument(aEnvironment, aStackTop, 1, ARGUMENT(1));
    const auto group =
        PermutationsArgument(aEnvironment, aStackTop, 2, ARGUMENT(2));
    RESULT = Expression(aEnvironment,
                        yacas::normal_closure(
                            permutations, group, InterruptCheck(aEnvironment)));
}

void LispPermutationGroupDerivedSubgroup(LispEnvironment& aEnvironment,
                                         int aStackTop)
{
    const auto group =
        PermutationsArgument(aEnvironment, aStackTop, 1, ARGUMENT(1));
    RESULT = Expression(
        aEnvironment,
        yacas::derived_subgroup(group, InterruptCheck(aEnvironment)));
}

void LispPermutationGroupCenter(LispEnvironment& aEnvironment, int aStackTop)
{
    const auto group =
        PermutationsArgument(aEnvironment, aStackTop, 1, ARGUMENT(1));
    RESULT = Expression(aEnvironment,
                        yacas::center(group, InterruptCheck(aEnvironment)));
}

void LispPermutationGroupIsAbelian(LispEnvironment& aEnvironment, int aStackTop)
{
    const auto group =
        PermutationsArgument(aEnvironment, aStackTop, 1, ARGUMENT(1));
    InternalBoolean(aEnvironment, RESULT, yacas::is_abelian(group));
}

void LispPermutationGroupIsSolvable(LispEnvironment& aEnvironment,
                                    int aStackTop)
{
    const auto group =
        PermutationsArgument(aEnvironment, aStackTop, 1, ARGUMENT(1));
    InternalBoolean(aEnvironment,
                    RESULT,
                    yacas::is_solvable(group, InterruptCheck(aEnvironment)));
}
