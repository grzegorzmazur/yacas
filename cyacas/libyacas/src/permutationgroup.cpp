#include "yacas/permutationgroup.h"

#include <algorithm>
#include <numeric>
#include <utility>

namespace yacas {

    namespace {
        using Points = Permutation::Points;
        using Point = Permutation::Point;

        Points identity(std::size_t n)
        {
            Points r(n);
            std::iota(r.begin(), r.end(), 0);
            return r;
        }

        // the first point which p moves, p.size() if there is none
        std::size_t first_moved(const Points& p)
        {
            std::size_t i = 0;
            while (i < p.size() && p[i] == i)
                ++i;
            return i;
        }

        // p, then q
        Points product(const Points& p, const Points& q)
        {
            Points r(p.size());
            std::ranges::transform(
                p, r.begin(), [&q](Point x) { return q[x]; });
            return r;
        }

        Points inverse(const Points& p)
        {
            Points r(p.size());
            for (std::size_t i = 0; i < p.size(); ++i)
                r[p[i]] = static_cast<Point>(i);
            return r;
        }
    }

    PermutationGroup::PermutationGroup(std::vector<Permutation> generators,
                                       const Checkpoint& checkpoint) :
        _generators(std::move(generators))
    {
        for (const Permutation& p : _generators) {
            const Points support = p.support();
            _points.insert(_points.end(), support.begin(), support.end());
        }
        std::ranges::sort(_points);
        const auto [first, last] = std::ranges::unique(_points);
        _points.erase(first, last);

        // a chain in which each generator is in all levels whose base points
        // it doesn't move, and in the first one where it does
        for (const Permutation& p : _generators) {
            Images g = to_images(p).value();
            if (first_moved(g) == g.size())
                continue;
            std::size_t level = 0;
            while (level < _levels.size() &&
                   g[_levels[level].base] == _levels[level].base)
                ++level;
            add_generator(std::move(g), 0, level);
        }

        // Schreier's lemma: a level generates the whole stabilizer of the base
        // point before it if it contains the Schreier generators of that level
        for (std::size_t n = _levels.size(); n > 0;) {
            if (const auto changed = complete_level(n - 1, checkpoint))
                n = *changed + 1;
            else
                --n;
        }
    }

    mp::ZZ PermutationGroup::order() const
    {
        mp::ZZ r(1);
        for (const Level& level : _levels)
            r *= mp::ZZ(level.orbit.size());
        return r;
    }

    bool PermutationGroup::contains(const Permutation& p) const
    {
        auto g = to_images(p);
        return g && sift(*g, 0) == _levels.size() &&
               first_moved(*g) == g->size();
    }

    // nothing if p moves other points than the generators
    std::optional<PermutationGroup::Images>
    PermutationGroup::to_images(const Permutation& p) const
    {
        Images images = identity(_points.size());
        for (const Points& cycle : p.cycles()) {
            Points numbers;
            for (Point x : cycle) {
                const auto i = std::ranges::lower_bound(_points, x);
                if (i == _points.end() || *i != x)
                    return std::nullopt;
                numbers.push_back(static_cast<Index>(i - _points.begin()));
            }
            Index from = numbers.back();
            for (Index to : numbers) {
                images[from] = to;
                from = to;
            }
        }
        return images;
    }

    void PermutationGroup::add_level(Index base)
    {
        Level level;
        level.base = base;
        level.orbit.push_back({base, 0, 0});
        level.to_base.resize(_points.size());
        level.to_base[base] = identity(_points.size());
        _levels.push_back(std::move(level));
    }

    // The elements in to_base stay as they are when the orbit grows. So a
    // Schreier generator, which depends on them, has to be checked only once.
    void PermutationGroup::extend_orbit(Level& level)
    {
        for (std::size_t i = 0; i < level.orbit.size(); ++i) {
            const Index from = level.orbit[i].point;
            for (std::size_t k = level.orbit[i].extended;
                 k < level.generators.size();
                 ++k) {
                const Generator& g = _strong[level.generators[k]];
                const Index to = g.images[from];
                if (level.to_base[to].empty()) {
                    level.to_base[to] = product(g.inverse, level.to_base[from]);
                    level.orbit.push_back({to, 0, 0});
                }
            }
            level.orbit[i].extended = level.generators.size();
        }
    }

    void
    PermutationGroup::add_generator(Images g, std::size_t from, std::size_t to)
    {
        if (to == _levels.size())
            add_level(static_cast<Index>(first_moved(g)));

        const std::size_t index = _strong.size();
        Images g_inverse = inverse(g);
        _strong.push_back({std::move(g), std::move(g_inverse)});

        for (std::size_t i = from; i <= to; ++i) {
            _levels[i].generators.push_back(index);
            extend_orbit(_levels[i]);
        }
    }

    std::size_t PermutationGroup::sift(Images& g, std::size_t from) const
    {
        for (std::size_t i = from; i < _levels.size(); ++i) {
            const Level& level = _levels[i];
            const Index to = g[level.base];
            if (to == level.base)
                continue;
            const Images& back = level.to_base[to];
            if (back.empty())
                return i;
            for (Index& x : g)
                x = back[x];
        }
        return _levels.size();
    }

    std::optional<std::size_t>
    PermutationGroup::complete_level(std::size_t n,
                                     const Checkpoint& checkpoint)
    {
        Level& level = _levels[n];

        // the orbit doesn't change here: only later levels get generators
        for (auto& [point, extended, checked] : level.orbit) {
            if (checked == level.generators.size())
                continue;

            const Images from_base = inverse(level.to_base[point]);
            while (checked < level.generators.size()) {
                checkpoint();

                // from the base to the point, on by the generator, and back
                const Images& g = _strong[level.generators[checked]].images;
                const Images& back = level.to_base[g[point]];
                ++checked;

                Images schreier(from_base);
                for (Index& x : schreier)
                    x = back[g[x]];
                if (first_moved(schreier) == schreier.size())
                    continue;

                const std::size_t last = sift(schreier, n + 1);
                if (last == _levels.size() &&
                    first_moved(schreier) == schreier.size())
                    continue;

                // can move the levels in memory: nothing of this one is used
                // any more
                add_generator(std::move(schreier), n + 1, last);
                return last;
            }
        }
        return std::nullopt;
    }
}
