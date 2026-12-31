#include "yacas/permutationgroup.h"

#include <algorithm>
#include <map>
#include <numeric>
#include <utility>

namespace yacas {

    namespace {
        using Points = Permutation::Points;
        using Images = StabilizerChain::Images;
        using Point = StabilizerChain::Point;

        // a partition of 0, 1, ..., n-1
        class Partition {
        public:
            explicit Partition(std::size_t n) : _parent(n), _parts(n)
            {
                std::iota(_parent.begin(), _parent.end(), 0);
            }

            // the smallest element of the part of i
            std::size_t part(std::size_t i)
            {
                while (_parent[i] != i) {
                    _parent[i] = _parent[_parent[i]];
                    i = _parent[i];
                }
                return i;
            }

            // unites the parts of i and j, and gives the first element which
            // had another smallest element before, if there is one
            std::optional<std::size_t> unite(std::size_t i, std::size_t j)
            {
                const auto [low, high] = std::minmax({part(i), part(j)});
                if (low == high)
                    return std::nullopt;
                _parent[high] = low;
                --_parts;
                return high;
            }

            std::size_t parts() const { return _parts; }

        private:
            std::vector<std::size_t> _parent;
            std::size_t _parts;
        };

        Partition orbits_of(const std::vector<Images>& generators,
                            std::size_t n)
        {
            Partition orbits(n);
            for (const Images& g : generators)
                for (std::size_t i = 0; i < n; ++i)
                    orbits.unite(i, g[i]);
            return orbits;
        }

        // The finest partition which the group keeps and in which the points of
        // each of these pairs are in the same part (Atkinson 1975): whenever
        // two parts are united, so are their images.
        Partition
        finest_partition(const std::vector<std::pair<Point, Point>>& pairs,
                         const std::vector<Images>& generators,
                         std::size_t n)
        {
            Partition parts(n);
            std::vector<std::size_t> changed;
            for (const auto& [x, y] : pairs)
                if (const auto high = parts.unite(x, y))
                    changed.push_back(*high);
            while (!changed.empty()) {
                const std::size_t x = changed.back();
                changed.pop_back();
                for (const Images& g : generators)
                    if (const auto high = parts.unite(g[x], g[parts.part(x)]))
                        changed.push_back(*high);
            }
            return parts;
        }

        bool is_prime(std::size_t n)
        {
            for (std::size_t i = 2; i * i <= n; ++i)
                if (n % i == 0)
                    return false;
            return n > 1;
        }

        // Whether p has a cycle whose length is a prime between n/2 and n-2.
        // Then a power of p is just this cycle, because the lengths of the
        // others are smaller.
        bool has_long_prime_cycle(const Images& p)
        {
            const std::size_t n = p.size();
            std::vector<bool> seen(n);
            for (std::size_t i = 0; i < n; ++i) {
                std::size_t length = 0;
                for (std::size_t j = i; !seen[j]; j = p[j]) {
                    seen[j] = true;
                    ++length;
                }
                if (2 * length > n)
                    return length + 2 < n && is_prime(length);
            }
            return false;
        }

        // Smaller groups are found faster by a chain.
        constexpr std::size_t SmallestGiant = 20;

        // a simple sequence of pseudorandom numbers, which only has to be
        // irregular, and the same each time
        class IrregularNumbers {
        public:
            // a number from 0 to bound-1
            std::size_t operator()(std::size_t bound)
            {
                _state = _state * 6364136223846793005U + 1442695040888963407U;
                return static_cast<std::size_t>((_state >> 33) % bound);
            }

        private:
            std::uint64_t _state = 1;
        };

        // Whether the group is known to contain all even permutations of the n
        // points. By a theorem of Jordan this is so if it is transitive and
        // contains a single cycle of prime length between n/2 and n-2. Looks
        // for one among products of the generators. If the group does contain
        // all even permutations, about one element in 1.5 ln n has one.
        bool is_giant(const std::vector<Images>& generators, std::size_t n)
        {
            if (n < SmallestGiant || orbits_of(generators, n).parts() != 1)
                return false;

            // The product replacement algorithm. It starts with ten products of
            // generators. They may generate a smaller group, but that doesn't
            // matter for the proof.
            std::vector<Images> pool;
            for (std::size_t i = 0;
                 i < std::max<std::size_t>(generators.size(), 10);
                 ++i) {
                const Images& g = generators[i % generators.size()];
                if (i < 10)
                    pool.push_back(g);
                else
                    pool[i % 10] = product(pool[i % 10], g);
            }
            Images p = pool.front();

            IrregularNumbers next;
            constexpr int Tries = 300;
            for (int k = 0; k < Tries; ++k) {
                const std::size_t i = next(pool.size());
                const std::size_t j =
                    (i + 1 + next(pool.size() - 1)) % pool.size();
                pool[i] = next(2) == 0 ? product(pool[i], pool[j])
                                       : product(pool[j], pool[i]);
                p = product(p, pool[i]);
                if (has_long_prime_cycle(p))
                    return true;
            }
            return false;
        }
    }

    MovedPoints::MovedPoints(const std::vector<Permutation>& ps)
    {
        for (const Permutation& p : ps) {
            const Points support = p.support();
            _points.insert(_points.end(), support.begin(), support.end());
        }
        std::ranges::sort(_points);
        const auto [first, last] = std::ranges::unique(_points);
        _points.erase(first, last);
    }

    std::optional<StabilizerChain::Point>
    MovedPoints::number(Permutation::Point point) const
    {
        const auto i = std::ranges::lower_bound(_points, point);
        if (i == _points.end() || *i != point)
            return std::nullopt;
        return static_cast<StabilizerChain::Point>(i - _points.begin());
    }

    std::optional<Images> MovedPoints::images(const Permutation& p) const
    {
        Images r(size());
        std::iota(r.begin(), r.end(), 0);
        for (const Points& cycle : p.cycles()) {
            auto from = number(cycle.back());
            for (Permutation::Point x : cycle) {
                const auto to = number(x);
                if (!from || !to)
                    return std::nullopt;
                r[*from] = *to;
                from = to;
            }
        }
        return r;
    }

    std::vector<Images>
    MovedPoints::images(const std::vector<Permutation>& ps) const
    {
        std::vector<Images> r;
        for (const Permutation& p : ps)
            r.push_back(images(p).value());
        return r;
    }

    Permutation MovedPoints::permutation(const Images& images) const
    {
        std::vector<Points> cycles;
        std::vector<bool> seen(images.size());
        for (std::size_t i = 0; i < images.size(); ++i) {
            Points cycle;
            for (std::size_t j = i; !seen[j]; j = images[j]) {
                seen[j] = true;
                cycle.push_back(_points[j]);
            }
            if (cycle.size() > 1)
                cycles.push_back(std::move(cycle));
        }
        return Permutation::from_cycles(std::move(cycles));
    }

    std::vector<Points> orbits(const std::vector<Permutation>& generators)
    {
        const MovedPoints points(generators);
        Partition partition =
            orbits_of(points.images(generators), points.size());

        std::vector<Points> r;
        // the index in r of the orbit whose smallest point is i
        std::vector<std::size_t> index(points.size());
        for (std::size_t i = 0; i < points.size(); ++i) {
            const std::size_t part = partition.part(i);
            if (part == i) {
                index[i] = r.size();
                r.emplace_back();
            }
            r[index[part]].push_back(points[i]);
        }
        return r;
    }

    bool is_primitive(const std::vector<Permutation>& generators)
    {
        const MovedPoints points(generators);
        const std::size_t n = points.size();
        const auto gs = points.images(generators);
        if (n > 0 && orbits_of(gs, n).parts() != 1)
            return false;
        for (Point i = 1; i < n; ++i)
            if (finest_partition({{0, i}}, gs, n).parts() != 1)
                return false;
        return true;
    }

    bool has_all_even_permutations(const std::vector<Permutation>& generators)
    {
        const MovedPoints points(generators);
        return is_giant(points.images(generators), points.size());
    }

    bool closure_has_all_even_permutations(
        const std::vector<Images>& permutations,
        const std::vector<Images>& group,
        std::size_t n,
        const StabilizerChain::Checkpoint& checkpoint)
    {
        if (n < SmallestGiant || permutations.empty())
            return false;
        std::vector<std::pair<Point, Point>> pairs;
        for (const Images& p : permutations)
            for (Point x = 0; x < n; ++x)
                pairs.emplace_back(x, p[x]);
        if (finest_partition(pairs, group, n).parts() != 1)
            return false;

        // Goes on from one element of the closure to the next by conjugates of
        // the permutations with elements of the group. The number of steps is
        // enough even if these are transpositions.
        IrregularNumbers next;
        Images g = group.empty() ? permutations.front() : group.front();
        Images p = permutations.front();
        for (std::size_t k = 0; k < 20 * n; ++k) {
            if (has_long_prime_cycle(p))
                return true;
            checkpoint();
            if (!group.empty())
                do {
                    g = product(g, group[next(group.size())]);
                } while (next(2) == 0);
            p = product(p,
                        conjugate(permutations[next(permutations.size())], g));
        }
        return false;
    }

    std::vector<Permutation> generators_of_all(const Points& points, bool odd)
    {
        const std::size_t n = points.size();
        std::vector<Permutation> r;
        if (odd) {
            for (std::size_t i = n; i > 1; --i)
                r.push_back(
                    Permutation::from_cycles({{points[i - 2], points[i - 1]}}));
        } else if (n > 2) {
            r.push_back(Permutation::from_cycles(
                {{points[n - 3], points[n - 2], points[n - 1]}}));
            for (std::size_t i = n - 2; i > 1; --i)
                r.push_back(
                    Permutation::from_cycles({{points[i - 2], points[i - 1]},
                                              {points[n - 2], points[n - 1]}}));
        }
        return r;
    }

    std::vector<std::vector<std::size_t>>
    independent_sets(const std::vector<Permutation>& ps)
    {
        const MovedPoints points(ps);
        Partition partition(points.size());
        std::vector<std::optional<std::size_t>> first(ps.size());
        for (std::size_t i = 0; i < ps.size(); ++i) {
            for (Permutation::Point x : ps[i].support()) {
                const std::size_t number = points.number(x).value();
                if (!first[i])
                    first[i] = number;
                partition.unite(*first[i], number);
            }
        }

        std::map<std::size_t, std::vector<std::size_t>> sets;
        for (std::size_t i = 0; i < ps.size(); ++i)
            if (first[i])
                sets[partition.part(*first[i])].push_back(i);
        std::vector<std::vector<std::size_t>> r;
        for (auto& [part, set] : sets)
            r.push_back(std::move(set));
        return r;
    }

    std::vector<Permutation> select(const std::vector<Permutation>& ps,
                                    const std::vector<std::size_t>& indices)
    {
        std::vector<Permutation> r;
        for (std::size_t i : indices)
            r.push_back(ps[i]);
        return r;
    }

    std::vector<Permutation>
    direct_product(const std::vector<std::vector<Permutation>>& groups)
    {
        // In lexicographic order, a product a b of elements of two of the
        // groups comes after a and b, so none of the generators is such a
        // product. Only the order of the generators has to be found.
        std::vector<Permutation> all;
        for (const auto& generators : groups)
            all.insert(all.end(), generators.begin(), generators.end());
        const MovedPoints points(all);
        std::ranges::sort(all, {}, [&points](const Permutation& p) {
            return points.images(p).value();
        });
        return all;
    }

    PermutationGroup::Part::Part(std::vector<Permutation> generators,
                                 const Checkpoint& checkpoint) :
        _generators(std::move(generators)),
        _points(_generators),
        _odd(std::ranges::any_of(
            _generators, [](const Permutation& p) { return p.sign() < 0; }))
    {
        const auto gs = _points.images(_generators);
        if (is_giant(gs, _points.size()))
            return;
        _chain.emplace(_points.size());
        _chain->add(gs, checkpoint);
    }

    bool PermutationGroup::Part::contains(const Permutation& p) const
    {
        const auto g = _points.images(p);
        if (!g)
            return false;
        return _chain ? _chain->contains(*g) : _odd || p.sign() > 0;
    }

    std::vector<std::size_t> PermutationGroup::Part::choices() const
    {
        if (_chain)
            return _chain->orbit_sizes();
        // for each point but the last one its image among those left; in an
        // even permutation the last two are determined by the others
        std::vector<std::size_t> r;
        for (std::size_t n = _points.size(); n > (_odd ? 1 : 2); --n)
            r.push_back(n);
        return r;
    }

    Permutation PermutationGroup::Part::element(
        const std::vector<std::size_t>& choice) const
    {
        if (_chain)
            return _points.permutation(_chain->element(choice));

        const std::size_t n = _points.size();
        Images images(n);
        std::iota(images.begin(), images.end(), 0);
        for (std::size_t i = 0; i < choice.size(); ++i)
            std::swap(images[i], images.at(i + choice[i]));
        Permutation p = _points.permutation(images);
        if (_odd || p.sign() > 0)
            return p;
        std::swap(images[n - 2], images[n - 1]);
        return _points.permutation(images);
    }

    void PermutationGroup::Part::for_each(
        const std::function<void(const Images&)>& f) const
    {
        _chain.value().for_each(f);
    }

    std::vector<Permutation>
    PermutationGroup::Part::stabilizer(const Points& points,
                                       const Checkpoint& checkpoint) const
    {
        const std::size_t n = _points.size();
        std::vector<bool> fixed(n);
        Images base;
        for (Permutation::Point x : points) {
            const auto i = _points.number(x);
            if (i && !fixed[*i]) {
                fixed[*i] = true;
                base.push_back(*i);
            }
        }

        if (!_chain) {
            Points others;
            for (std::size_t i = 0; i < n; ++i)
                if (!fixed[i])
                    others.push_back(_points[i]);
            return generators_of_all(others, _odd);
        }

        StabilizerChain chain(n, base);
        chain.add(_points.images(_generators), checkpoint);
        StabilizerChain subgroup = StabilizerChain::with_all_points(n);
        subgroup.add(chain.generators(base.size()), checkpoint);

        std::vector<Permutation> r;
        for (const Images& g : subgroup.smallest_generators(checkpoint))
            r.push_back(_points.permutation(g));
        return r;
    }

    PermutationGroup::PermutationGroup(std::vector<Permutation> generators,
                                       const Checkpoint& checkpoint) :
        _generators(std::move(generators)),
        _points(_generators),
        _part_of(_points.size())
    {
        for (const auto& set : independent_sets(_generators)) {
            const Part& part =
                _parts.emplace_back(select(_generators, set), checkpoint);
            for (Permutation::Point x : part.points().points())
                _part_of[_points.number(x).value()] = _parts.size() - 1;
        }
    }

    mp::ZZ PermutationGroup::order() const
    {
        mp::ZZ r(1);
        for (std::size_t n : choices())
            r *= mp::ZZ(n);
        return r;
    }

    bool PermutationGroup::contains(const Permutation& p) const
    {
        std::vector<std::vector<Points>> cycles(_parts.size());
        for (const Points& c : p.cycles()) {
            // if the cycle has points of other parts, too, this part finds it
            const auto i = _points.number(c.front());
            if (!i.has_value())
                return false;
            cycles[_part_of[*i]].push_back(c);
        }
        for (std::size_t i = 0; i < _parts.size(); ++i)
            if (!cycles[i].empty() &&
                !_parts[i].contains(Permutation::from_cycles(cycles[i])))
                return false;
        return true;
    }

    std::vector<std::size_t> PermutationGroup::choices() const
    {
        std::vector<std::size_t> r;
        for (const Part& part : _parts) {
            const auto choices = part.choices();
            r.insert(r.end(), choices.begin(), choices.end());
        }
        return r;
    }

    Permutation
    PermutationGroup::element(const std::vector<std::size_t>& choice) const
    {
        std::vector<Points> cycles;
        auto first = choice.begin();
        for (const Part& part : _parts) {
            const auto last = first + part.choices().size();
            const Permutation p = part.element({first, last});
            cycles.insert(cycles.end(), p.cycles().begin(), p.cycles().end());
            first = last;
        }
        return Permutation::from_cycles(cycles);
    }

    std::vector<Permutation> PermutationGroup::elements() const
    {
        std::vector<Images> all;
        for_each([&all](const Images& g) { all.push_back(g); });
        std::ranges::sort(all);

        std::vector<Permutation> r;
        for (const Images& g : all)
            r.push_back(_points.permutation(g));
        return r;
    }

    void PermutationGroup::for_each(
        const std::function<void(const Images&)>& f) const
    {
        // for each part the numbers which its points have in the whole group
        std::vector<Images> numbers;
        for (const Part& part : _parts) {
            Images& own = numbers.emplace_back();
            for (Permutation::Point x : part.points().points())
                own.push_back(_points.number(x).value());
        }

        // the element of the whole group, with the images under the elements of
        // the first parts filled in
        Images images(_points.size());
        const std::function<void(std::size_t)> fill =
            [this, &f, &numbers, &images, &fill](std::size_t i) {
                if (i == _parts.size()) {
                    f(images);
                    return;
                }
                const Images& own = numbers[i];
                _parts[i].for_each([&own, &images, &fill, i](const Images& g) {
                    for (std::size_t k = 0; k < g.size(); ++k)
                        images[own[k]] = own[g[k]];
                    fill(i + 1);
                });
            };
        fill(0);
    }

    std::vector<Permutation>
    PermutationGroup::stabilizer(const Points& points,
                                 const Checkpoint& checkpoint) const
    {
        std::vector<std::vector<Permutation>> stabilizers;
        for (const Part& part : _parts)
            stabilizers.push_back(part.stabilizer(points, checkpoint));
        return direct_product(stabilizers);
    }
}
