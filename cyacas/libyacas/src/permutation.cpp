#include "yacas/permutation.h"

#include <algorithm>
#include <numeric>
#include <stdexcept>
#include <string>

namespace yacas {

    namespace {
        mp::ZZ to_zz(std::size_t n)
        {
            return mp::ZZ(std::to_string(n));
        }
    }

    Permutation::Permutation(std::vector<Points> cycles) :
        _cycles(std::move(cycles))
    {
        std::erase_if(_cycles, [](const Points& c) { return c.size() < 2; });
        for (Points& c : _cycles)
            std::ranges::rotate(c, std::ranges::min_element(c));
        std::ranges::sort(_cycles, {}, [](const Points& c) { return c[0]; });
    }

    Permutation Permutation::from_cycles(std::vector<Points> cycles)
    {
        Points points;
        for (const Points& c : cycles)
            points.insert(points.end(), c.begin(), c.end());
        std::ranges::sort(points);

        if (!points.empty() && points[0] == 0)
            throw std::invalid_argument("0 is not a point");
        const auto twice = std::ranges::adjacent_find(points);
        if (twice != points.end())
            throw std::invalid_argument("the point " + std::to_string(*twice) +
                                        " occurs twice");

        return Permutation(std::move(cycles));
    }

    Permutation Permutation::from_images(const Points& images)
    {
        const std::size_t n = images.size();

        std::vector<bool> seen(n);
        for (Point x : images) {
            if (x == 0 || x > n)
                throw std::invalid_argument(std::to_string(x) +
                                            " is not between 1 and " +
                                            std::to_string(n));
            if (seen[x - 1])
                throw std::invalid_argument("the image " + std::to_string(x) +
                                            " occurs twice");
            seen[x - 1] = true;
        }

        std::vector<Points> cycles;
        for (std::size_t i = 0; i < n; ++i) {
            if (!seen[i])
                continue;
            Points c;
            for (std::size_t j = i; seen[j]; j = images[j] - 1) {
                seen[j] = false;
                c.push_back(static_cast<Point>(j + 1));
            }
            cycles.push_back(std::move(c));
        }
        return Permutation(std::move(cycles));
    }

    Permutation Permutation::product(const std::vector<Permutation>& factors)
    {
        // the points moved by any factor are numbered 1, 2, ..., so that
        // large points cost nothing
        Points points;
        for (const Permutation& p : factors)
            for (const Points& c : p._cycles)
                points.insert(points.end(), c.begin(), c.end());
        std::ranges::sort(points);
        const auto [first, last] = std::ranges::unique(points);
        points.erase(first, last);

        const auto number = [&](Point x) {
            return static_cast<Point>(std::ranges::lower_bound(points, x) -
                                      points.begin() + 1);
        };

        Points images(points.size());
        std::iota(images.begin(), images.end(), 1);

        Points next(points.size());
        for (const Permutation& p : factors) {
            std::iota(next.begin(), next.end(), 1);
            for (const Points& c : p._cycles) {
                Point from = number(c.back());
                for (Point x : c) {
                    const Point to = number(x);
                    next[from - 1] = to;
                    from = to;
                }
            }
            for (Point& x : images)
                x = next[x - 1];
        }

        // the numbers have the order of the points: the form stays normal
        Permutation r = from_images(images);
        for (Points& c : r._cycles)
            for (Point& x : c)
                x = points[x - 1];
        return r;
    }

    Permutation Permutation::inverse() const
    {
        Permutation r(*this);
        for (Points& c : r._cycles)
            std::reverse(c.begin() + 1, c.end());
        return r;
    }

    Permutation Permutation::power(const mp::ZZ& n) const
    {
        std::vector<Points> cycles;
        for (const Points& c : _cycles) {
            const std::size_t length = c.size();

            // the step, n modulo the length
            mp::ZZ m(n);
            m %= to_zz(length);
            if (m.is_negative())
                m += to_zz(length);
            const std::size_t step = std::stoull(m.to_string());

            // the cycle falls apart into gcd(length, step) shorter ones
            const std::size_t parts = std::gcd(length, step);
            for (std::size_t i = 0; i < parts; ++i) {
                Points part;
                for (std::size_t j = 0; j < length / parts; ++j)
                    part.push_back(c[(i + j * step) % length]);
                cycles.push_back(std::move(part));
            }
        }
        return Permutation(std::move(cycles));
    }

    mp::ZZ Permutation::order() const
    {
        mp::ZZ r(1);
        for (const Points& c : _cycles) {
            mp::ZZ length = to_zz(c.size());
            length /= gcd(r, length);
            r *= length;
        }
        return r;
    }

    int Permutation::sign() const
    {
        const auto even = std::ranges::count_if(
            _cycles, [](const Points& c) { return c.size() % 2 == 0; });
        return even % 2 == 0 ? 1 : -1;
    }

    Permutation::Points Permutation::support() const
    {
        Points points;
        for (const Points& c : _cycles)
            points.insert(points.end(), c.begin(), c.end());
        std::ranges::sort(points);
        return points;
    }

    Permutation::Point Permutation::largest() const
    {
        Point r = 0;
        for (const Points& c : _cycles)
            r = std::max(r, std::ranges::max(c));
        return r;
    }

    Permutation::Point Permutation::image(Point point) const
    {
        for (const Points& c : _cycles) {
            // the cycles after this one start with larger points, too
            if (c[0] > point)
                break;
            const auto i = std::ranges::find(c, point);
            if (i != c.end())
                return i + 1 == c.end() ? c[0] : *(i + 1);
        }
        return point;
    }
}
