#include "yacas/stabilizerchain.h"

#include <algorithm>
#include <numeric>
#include <utility>

namespace yacas {

    namespace {
        using Point = StabilizerChain::Point;
        using Images = StabilizerChain::Images;

        Images identity(std::size_t n)
        {
            Images r(n);
            std::iota(r.begin(), r.end(), 0);
            return r;
        }

        // the first point which p moves, p.size() if there is none
        std::size_t first_moved(const Images& p)
        {
            std::size_t i = 0;
            while (i < p.size() && p[i] == i)
                ++i;
            return i;
        }

        bool is_identity(const Images& p)
        {
            return first_moved(p) == p.size();
        }
    }

    Images product(const Images& p, const Images& q)
    {
        Images r(p.size());
        std::ranges::transform(p, r.begin(), [&q](Point x) { return q[x]; });
        return r;
    }

    Images inverse(const Images& p)
    {
        Images r(p.size());
        for (std::size_t i = 0; i < p.size(); ++i)
            r[p[i]] = static_cast<Point>(i);
        return r;
    }

    Images conjugate(const Images& p, const Images& q)
    {
        Images r(p.size());
        for (std::size_t i = 0; i < p.size(); ++i)
            r[q[i]] = q[p[i]];
        return r;
    }

    StabilizerChain::StabilizerChain(std::size_t n, const Images& base) : _n(n)
    {
        for (Point x : base)
            add_level(x);
    }

    StabilizerChain StabilizerChain::with_all_points(std::size_t n)
    {
        return StabilizerChain(n, identity(n));
    }

    void StabilizerChain::add(const std::vector<Images>& generators,
                              const Checkpoint& checkpoint)
    {
        for (const Images& g : generators)
            if (!contains(g))
                add_generator(g, 0);

        // Schreier's lemma: a level is complete if it contains the Schreier
        // generators of the level before it
        std::size_t unchecked = _levels.size();
        while (unchecked > 0) {
            if (const auto changed = complete_level(unchecked - 1, checkpoint))
                unchecked = *changed + 1;
            else
                --unchecked;
        }
    }

    bool StabilizerChain::contains(Images g) const
    {
        sift(g, 0);
        return is_identity(g);
    }

    std::vector<std::size_t> StabilizerChain::orbit_sizes() const
    {
        std::vector<std::size_t> sizes;
        for (const Level& level : _levels)
            sizes.push_back(level.orbit.size());
        return sizes;
    }

    mp::ZZ StabilizerChain::order() const
    {
        mp::ZZ r(1);
        for (const Level& level : _levels)
            r *= mp::ZZ(level.orbit.size());
        return r;
    }

    Images StabilizerChain::base() const
    {
        Images r;
        for (const Level& level : _levels)
            r.push_back(level.base);
        return r;
    }

    Images
    StabilizerChain::element(const std::vector<std::size_t>& numbers) const
    {
        // the inverses of all products of one element for each level, the last
        // level first
        Images g = identity(_n);
        for (std::size_t i = 0; i < _levels.size(); ++i) {
            const Level& level = _levels[i];
            // the first point of an orbit is the base point
            if (numbers.at(i) > 0)
                g = product(g, level.to_base[level.orbit.at(numbers[i]).point]);
        }
        return g;
    }

    std::vector<Images> StabilizerChain::elements() const
    {
        std::vector<Images> all;
        for_each([&all](const Images& g) { all.push_back(g); });
        std::ranges::sort(all);
        return all;
    }

    void
    StabilizerChain::for_each(const std::function<void(const Images&)>& f) const
    {
        // Counts through the numbers for element(). products[i] is the product
        // of the elements for the levels before i.
        std::vector<std::size_t> numbers(_levels.size());
        std::vector<Images> products(_levels.size() + 1, identity(_n));
        std::size_t changed = 0;
        for (;;) {
            for (std::size_t i = changed; i < _levels.size(); ++i) {
                if (numbers[i] == 0) {
                    products[i + 1] = products[i];
                    continue;
                }
                const Level& level = _levels[i];
                const Images& g = level.to_base[level.orbit[numbers[i]].point];
                std::ranges::transform(products[i],
                                       products[i + 1].begin(),
                                       [&g](Point x) { return g[x]; });
            }
            f(products.back());

            changed = _levels.size();
            while (changed > 0 && numbers[changed - 1] + 1 ==
                                      _levels[changed - 1].orbit.size())
                numbers[--changed] = 0;
            if (changed == 0)
                return;
            ++numbers[--changed];
        }
    }

    std::vector<Images> StabilizerChain::generators(std::size_t k) const
    {
        std::vector<Images> r;
        if (k < _levels.size())
            for (std::size_t i : _levels[k].generators)
                r.push_back(_strong[i].images);
        return r;
    }

    std::vector<Images>
    StabilizerChain::smallest_generators(const Checkpoint& checkpoint) const
    {
        // The elements of a level come before the other elements of the level
        // before it, and those come in the order of the images of its base
        // point. If the group found so far contains one element with some
        // image, it contains all of them.
        std::vector<Images> smallest;
        StabilizerChain found = with_all_points(_n);
        for (std::size_t i = _levels.size(); i-- > 0;) {
            if (_levels[i].orbit.size() == 1)
                continue;
            Images points;
            for (const OrbitPoint& x : _levels[i].orbit)
                points.push_back(x.point);
            std::ranges::sort(points);

            for (Point to : points) {
                checkpoint();
                Images g = smallest_element(i, to);
                if (found.contains(g))
                    continue;
                found.add({g}, checkpoint);
                smallest.push_back(std::move(g));
            }
        }
        return smallest;
    }

    Images StabilizerChain::smallest_element(std::size_t level, Point to) const
    {
        Images g = inverse(_levels[level].to_base[to]);
        for (std::size_t i = level + 1; i < _levels.size(); ++i) {
            if (_levels[i].orbit.size() == 1)
                continue;
            // of the points to which the base point can be moved before g, the
            // one with the smallest image under g
            const auto best = std::ranges::min_element(
                _levels[i].orbit, {}, [&g](const OrbitPoint& x) {
                    return g[x.point];
                });
            g = product(inverse(_levels[i].to_base[best->point]), g);
        }
        return g;
    }

    void StabilizerChain::add_level(Point base)
    {
        Level level;
        level.base = base;
        level.orbit.emplace_back(base);
        _levels.push_back(std::move(level));
    }

    // The elements in to_base stay as they are when the orbit grows. So a
    // Schreier generator, which depends on them, has to be checked only once.
    void StabilizerChain::extend_orbit(Level& level) const
    {
        std::size_t next = 0;
        while (next < level.orbit.size()) {
            const Point from = level.orbit[next].point;
            const std::size_t extended = std::exchange(
                level.orbit[next].extended, level.generators.size());
            ++next;

            for (std::size_t k = extended; k < level.generators.size(); ++k) {
                const Generator& g = _strong[level.generators[k]];
                const Point to = g.images[from];
                if (to == level.base)
                    continue;
                if (level.to_base.empty()) {
                    level.to_base.resize(_n);
                    level.to_base[level.base] = identity(_n);
                }
                if (level.to_base[to].empty()) {
                    level.to_base[to] = product(g.inverse, level.to_base[from]);
                    level.orbit.emplace_back(to);
                }
            }
        }
    }

    std::size_t StabilizerChain::add_generator(Images g, std::size_t from)
    {
        std::size_t last = from;
        while (last < _levels.size() &&
               g[_levels[last].base] == _levels[last].base)
            ++last;
        if (last == _levels.size())
            add_level(static_cast<Point>(first_moved(g)));

        const std::size_t index = _strong.size();
        Images back = inverse(g);
        _strong.push_back(Generator{std::move(g), std::move(back)});

        for (std::size_t i = from; i <= last; ++i) {
            _levels[i].generators.push_back(index);
            extend_orbit(_levels[i]);
        }
        return last;
    }

    void StabilizerChain::sift(Images& g, std::size_t from) const
    {
        for (std::size_t i = from; i < _levels.size(); ++i) {
            const Level& level = _levels[i];
            const Point to = g[level.base];
            if (to == level.base)
                continue;
            if (level.to_base.empty() || level.to_base[to].empty())
                return;
            const Images& back = level.to_base[to];
            for (Point& x : g)
                x = back[x];
        }
    }

    std::optional<std::size_t>
    StabilizerChain::complete_level(std::size_t n, const Checkpoint& checkpoint)
    {
        // neither the orbit nor the generators of this level change here
        Level& level = _levels[n];
        for (OrbitPoint& x : level.orbit) {
            if (x.checked == level.generators.size())
                continue;

            const bool only_base = level.orbit.size() == 1;
            const Images from_base =
                only_base ? Images() : inverse(level.to_base[x.point]);
            while (x.checked < level.generators.size()) {
                checkpoint();

                // from the base point to x, on by the generator, and back
                const Images& g = _strong[level.generators[x.checked]].images;
                ++x.checked;
                Images schreier = only_base
                                      ? g
                                      : product(product(from_base, g),
                                                level.to_base[g[x.point]]);
                sift(schreier, n + 1);
                // this can move the levels in memory
                if (!is_identity(schreier))
                    return add_generator(std::move(schreier), n + 1);
            }
        }
        return std::nullopt;
    }
}
