#include "yacas/groupstructure.h"

#include "yacas/mp/zz.hpp"
#include "yacas/stabilizerchain.h"

#include <algorithm>
#include <cstddef>
#include <numeric>
#include <optional>
#include <utility>

namespace yacas {

    namespace {
        using Checkpoint = PermutationGroup::Checkpoint;
        using Images = StabilizerChain::Images;
        using Point = StabilizerChain::Point;
        using Generators = std::vector<Permutation>;

        Images identity(std::size_t n)
        {
            Images r(n);
            std::iota(r.begin(), r.end(), Point(0));
            return r;
        }

        // the commutators of these, without the ones that are the identity
        std::vector<Images> commutators(const std::vector<Images>& gs)
        {
            std::vector<Images> r;
            for (std::size_t i = 0; i < gs.size(); ++i) {
                for (std::size_t j = 0; j < i; ++j) {
                    const Images ab = product(gs[i], gs[j]);
                    const Images ba = product(gs[j], gs[i]);
                    if (ab != ba)
                        r.push_back(product(inverse(ba), ab));
                }
            }
            return r;
        }

        Generators smallest_generators(const StabilizerChain& chain,
                                       const MovedPoints& points,
                                       const Checkpoint& checkpoint)
        {
            Generators r;
            for (const Images& g : chain.smallest_generators(checkpoint))
                r.push_back(points.permutation(g));
            return r;
        }

        struct Closure {
            StabilizerChain chain;
            std::vector<Images> generators;
        };

        // Each new generator at least doubles the group, so there are few.
        Closure closure(std::vector<Images> permutations,
                        const std::vector<Images>& group,
                        std::size_t n,
                        const Checkpoint& checkpoint)
        {
            Closure r{StabilizerChain::with_all_points(n), {}};
            while (!permutations.empty()) {
                const Images p = std::move(permutations.back());
                permutations.pop_back();
                if (r.chain.contains(p))
                    continue;
                r.chain.add({p}, checkpoint);
                r.generators.push_back(p);
                for (const Images& g : group)
                    permutations.push_back(conjugate(p, g));
            }
            return r;
        }

        // The permutation of the orbit of a which commutes with the generators
        // and moves a to b, if there is one. It moves a point a g to b g. The
        // other points stay where they are.
        std::optional<Images>
        commuting(Point a, Point b, const std::vector<Images>& generators)
        {
            Images r = identity(generators.front().size());
            std::vector<bool> known(r.size());
            r[a] = b;
            known[a] = true;
            Images orbit{a};
            for (std::size_t i = 0; i < orbit.size(); ++i) {
                const Point x = orbit[i];
                for (const Images& g : generators) {
                    const Point y = g[x];
                    const Point to = g[r[x]];
                    if (!known[y]) {
                        known[y] = true;
                        r[y] = to;
                        orbit.push_back(y);
                    } else if (r[y] != to) {
                        return std::nullopt;
                    }
                }
            }
            return r;
        }

        // the points to which the group moves a
        std::vector<bool>
        orbit_of(Point a, const std::vector<Images>& generators, std::size_t n)
        {
            std::vector<bool> found(n);
            found[a] = true;
            Images orbit{a};
            for (std::size_t i = 0; i < orbit.size(); ++i) {
                for (const Images& g : generators) {
                    const Point y = g[orbit[i]];
                    if (!found[y]) {
                        found[y] = true;
                        orbit.push_back(y);
                    }
                }
            }
            return found;
        }

        // Generators of the group of all permutations which commute with a
        // group and keep its orbits.
        std::vector<Images> centralizer(const std::vector<Images>& group,
                                        std::size_t n,
                                        const Checkpoint& checkpoint)
        {
            std::vector<Images> r;
            std::vector<bool> done(n);
            for (Point a = 0; a < n; ++a) {
                if (done[a])
                    continue;
                const std::vector<bool> orbit = orbit_of(a, group, n);
                // An element is determined by where it moves a, so the ones
                // found generate all those which move a to a reached point.
                std::vector<Images> found;
                std::vector<bool> reached = orbit_of(a, found, n);
                for (Point b = a; b < n; ++b) {
                    if (!orbit[b])
                        continue;
                    done[b] = true;
                    if (reached[b])
                        continue;
                    checkpoint();
                    if (auto c = commuting(a, b, group)) {
                        found.push_back(*c);
                        r.push_back(std::move(*c));
                        reached = orbit_of(a, found, n);
                    }
                }
            }
            return r;
        }

        // The elements of a group which are in another one. Each element of one
        // group has to commute with each element of the other.
        //
        // The products g c of their elements form a group. The pairs (g c, c)
        // do so, too, and act on two copies of the points. The pairs which
        // don't move the first copy have c = 1/g, which is in both groups.
        std::vector<Images> intersection(const std::vector<Images>& group,
                                         const std::vector<Images>& commuting,
                                         std::size_t n,
                                         const Checkpoint& checkpoint)
        {
            StabilizerChain products(n);
            products.add(group, checkpoint);
            products.add(commuting, checkpoint);
            const Images base = products.base();

            const auto pair = [n](const Images& first, const Images& second) {
                Images r = first;
                for (Point x : second)
                    r.push_back(static_cast<Point>(x + n));
                return r;
            };
            std::vector<Images> pairs;
            for (const Images& g : group)
                pairs.push_back(pair(g, identity(n)));
            for (const Images& c : commuting)
                pairs.push_back(pair(c, c));
            StabilizerChain chain(2 * n, base);
            chain.add(pairs, checkpoint);

            std::vector<Images> r;
            for (const Images& p : chain.generators(base.size())) {
                Images& c = r.emplace_back();
                for (std::size_t i = n; i < 2 * n; ++i)
                    c.push_back(static_cast<Point>(p[i] - n));
            }
            return r;
        }

        // Puts the smallest generators of groups which move different points
        // together to those of their direct product. In lexicographic order,
        // a product a b of elements of two of the groups comes after a and b.
        // So none of them is such a product.
        Generators direct_product(const std::vector<Generators>& groups)
        {
            Generators all;
            for (const Generators& g : groups)
                all.insert(all.end(), g.begin(), g.end());
            const MovedPoints points(all);
            std::ranges::sort(all, {}, [&points](const Permutation& p) {
                return points.images(p).value();
            });
            return all;
        }

        // f of each of the sets of generators which move different points
        template <class F>
        Generators for_parts(const Generators& group, const F& f)
        {
            std::vector<Generators> parts;
            for (const auto& set : independent_sets(group))
                parts.push_back(f(select(group, set)));
            return direct_product(parts);
        }

        bool have_odd(const Generators& ps)
        {
            return std::ranges::any_of(
                ps, [](const Permutation& p) { return p.sign() < 0; });
        }

        Generators closure_of_part(const Generators& permutations,
                                   const Generators& group,
                                   const Checkpoint& checkpoint)
        {
            Generators all = permutations;
            all.insert(all.end(), group.begin(), group.end());
            const MovedPoints points(all);
            const auto ps = points.images(permutations);
            const auto gs = points.images(group);
            if (closure_has_all_even_permutations(
                    ps, gs, points.size(), checkpoint))
                return generators_of_all(points.points(),
                                         have_odd(permutations));
            const Closure r = closure(ps, gs, points.size(), checkpoint);
            return smallest_generators(r.chain, points, checkpoint);
        }

        Generators derived_subgroup_of_part(const Generators& group,
                                            const Checkpoint& checkpoint)
        {
            const MovedPoints points(group);
            if (has_all_even_permutations(group))
                return generators_of_all(points.points(), false);
            const auto gs = points.images(group);
            auto cs = commutators(gs);
            if (cs.empty())
                return {};
            const Closure r =
                closure(std::move(cs), gs, points.size(), checkpoint);
            return smallest_generators(r.chain, points, checkpoint);
        }

        Generators center_of_part(const Generators& group,
                                  const Checkpoint& checkpoint)
        {
            const MovedPoints points(group);
            const std::size_t n = points.size();
            const auto gs = points.images(group);
            StabilizerChain r = StabilizerChain::with_all_points(n);
            if (is_abelian(group)) {
                r.add(gs, checkpoint);
            } else {
                const auto cs = centralizer(gs, n, checkpoint);
                if (cs.empty())
                    return {};
                r.add(intersection(gs, cs, n, checkpoint), checkpoint);
            }
            return smallest_generators(r, points, checkpoint);
        }

        bool is_part_solvable(const Generators& group,
                              const Checkpoint& checkpoint)
        {
            if (has_all_even_permutations(group))
                return false;
            const MovedPoints points(group);
            const std::size_t n = points.size();
            auto gs = points.images(group);
            StabilizerChain chain(n);
            chain.add(gs, checkpoint);
            mp::ZZ order = chain.order();
            for (;;) {
                auto cs = commutators(gs);
                if (cs.empty())
                    return true;
                Closure derived = closure(std::move(cs), gs, n, checkpoint);
                mp::ZZ smaller = derived.chain.order();
                if (smaller == order)
                    return false;
                gs = std::move(derived.generators);
                order = std::move(smaller);
            }
        }
    }

    Generators normal_closure(const Generators& permutations,
                              const Generators& group,
                              const Checkpoint& checkpoint)
    {
        Generators all = permutations;
        all.insert(all.end(), group.begin(), group.end());
        std::vector<Generators> parts;
        for (const auto& set : independent_sets(all)) {
            Generators own;
            Generators others;
            for (std::size_t i : set)
                (i < permutations.size() ? own : others).push_back(all[i]);
            parts.push_back(closure_of_part(own, others, checkpoint));
        }
        return direct_product(parts);
    }

    Generators derived_subgroup(const Generators& group,
                                const Checkpoint& checkpoint)
    {
        return for_parts(group, [&checkpoint](const Generators& part) {
            return derived_subgroup_of_part(part, checkpoint);
        });
    }

    Generators center(const Generators& group, const Checkpoint& checkpoint)
    {
        return for_parts(group, [&checkpoint](const Generators& part) {
            return center_of_part(part, checkpoint);
        });
    }

    bool is_abelian(const Generators& group)
    {
        for (std::size_t i = 0; i < group.size(); ++i)
            for (std::size_t j = 0; j < i; ++j)
                if (Permutation::product({group[i], group[j]}) !=
                    Permutation::product({group[j], group[i]}))
                    return false;
        return true;
    }

    bool is_solvable(const Generators& group, const Checkpoint& checkpoint)
    {
        return std::ranges::all_of(
            independent_sets(group), [&group, &checkpoint](const auto& set) {
                return is_part_solvable(select(group, set), checkpoint);
            });
    }
}
