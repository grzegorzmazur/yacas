#include "yacas/permutationgroup.h"

#include <algorithm>
#include <numeric>
#include <utility>

namespace yacas {

    namespace {
        using Points = Permutation::Points;
        using Images = StabilizerChain::Images;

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

        std::vector<Images> images(const MovedPoints& points,
                                   const std::vector<Permutation>& ps)
        {
            std::vector<Images> r;
            for (const Permutation& p : ps)
                r.push_back(points.images(p).value());
            return r;
        }

        Partition orbits_of(const std::vector<Images>& generators,
                            std::size_t n)
        {
            Partition orbits(n);
            for (const Images& g : generators)
                for (std::size_t i = 0; i < n; ++i)
                    orbits.unite(i, g[i]);
            return orbits;
        }

        // The finest partition which the group keeps and in which 0 and i are
        // in the same part (Atkinson 1975): whenever two parts are united, so
        // are their images.
        Partition blocks_with(std::size_t i,
                              const std::vector<Images>& generators,
                              std::size_t n)
        {
            Partition blocks(n);
            blocks.unite(0, i);
            std::vector<std::size_t> changed{i};
            while (!changed.empty()) {
                const std::size_t x = changed.back();
                changed.pop_back();
                for (const Images& g : generators)
                    if (const auto high = blocks.unite(g[x], g[blocks.part(x)]))
                        changed.push_back(*high);
            }
            return blocks;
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

        // Whether the group is known to contain all even permutations of the n
        // points. By a theorem of Jordan this is so if it is transitive and
        // contains a single cycle of prime length between n/2 and n-2. Looks
        // for one among products of the generators. If the group does contain
        // all even permutations, about one element in 1.5 ln n has one.
        bool is_giant(const std::vector<Images>& generators, std::size_t n)
        {
            if (n < SmallestGiant || orbits_of(generators, n).parts() != 1)
                return false;

            // The product replacement algorithm, with a simple sequence of
            // pseudorandom numbers: it only has to be irregular, and the same
            // each time. It starts with ten products of generators. They may
            // generate a smaller group, but that doesn't matter for the proof.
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

            std::uint64_t state = 1;
            const auto next = [&state](std::size_t bound) {
                state = state * 6364136223846793005U + 1442695040888963407U;
                return static_cast<std::size_t>((state >> 33) % bound);
            };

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

        // the smallest generators (see StabilizerChain) of the group of all, or
        // all even, permutations of some points in ascending order
        std::vector<Permutation> giant_generators(const Points& points,
                                                  bool odd)
        {
            const std::size_t n = points.size();
            std::vector<Permutation> r;
            if (odd) {
                for (std::size_t i = n; i > 1; --i)
                    r.push_back(Permutation::from_cycles(
                        {{points[i - 2], points[i - 1]}}));
            } else if (n > 2) {
                r.push_back(Permutation::from_cycles(
                    {{points[n - 3], points[n - 2], points[n - 1]}}));
                for (std::size_t i = n - 2; i > 1; --i)
                    r.push_back(Permutation::from_cycles(
                        {{points[i - 2], points[i - 1]},
                         {points[n - 2], points[n - 1]}}));
            }
            return r;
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
            orbits_of(images(points, generators), points.size());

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
        const auto gs = images(points, generators);
        if (n > 0 && orbits_of(gs, n).parts() != 1)
            return false;
        for (std::size_t i = 1; i < n; ++i)
            if (blocks_with(i, gs, n).parts() != 1)
                return false;
        return true;
    }

    PermutationGroup::PermutationGroup(std::vector<Permutation> generators,
                                       const Checkpoint& checkpoint) :
        _generators(std::move(generators)),
        _points(_generators),
        _odd(std::ranges::any_of(
            _generators, [](const Permutation& p) { return p.sign() < 0; }))
    {
        const auto gs = images(_points, _generators);
        if (is_giant(gs, _points.size()))
            return;
        _chain.emplace(_points.size());
        _chain->add(gs, checkpoint);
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
        const auto g = _points.images(p);
        if (!g)
            return false;
        return _chain ? _chain->contains(*g) : _odd || p.sign() > 0;
    }

    std::vector<std::size_t> PermutationGroup::choices() const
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

    Permutation
    PermutationGroup::element(const std::vector<std::size_t>& choice) const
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

    std::vector<Permutation> PermutationGroup::elements() const
    {
        std::vector<Permutation> r;
        for (const Images& g : _chain.value().elements())
            r.push_back(_points.permutation(g));
        return r;
    }

    void PermutationGroup::for_each(
        const std::function<void(const Images&)>& f) const
    {
        _chain.value().for_each(f);
    }

    std::vector<Permutation>
    PermutationGroup::stabilizer(const Points& points,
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
            return giant_generators(others, _odd);
        }

        StabilizerChain chain(n, base);
        chain.add(images(_points, _generators), checkpoint);
        StabilizerChain subgroup = StabilizerChain::with_all_points(n);
        subgroup.add(chain.generators(base.size()), checkpoint);

        std::vector<Permutation> r;
        for (const Images& g : subgroup.smallest_generators(checkpoint))
            r.push_back(_points.permutation(g));
        return r;
    }
}
