#include "xeus-yacas/plot/surface.hpp"

#include <algorithm>
#include <cmath>
#include <map>
#include <optional>
#include <utility>

using namespace plotting;

namespace {
    // Plot3DS computes the function at the corners of a grid of squares, at the
    // middle of their sides and at their centers. Where the function changes
    // too fast, it divides the square into four and repeats this for each part.
    // It returns only a list of the points, so the squares have to be
    // reconstructed from their coordinates.
    class SurfaceBuilder {
    public:
        explicit SurfaceBuilder(const std::vector<Point>& points) :
            m_xs(coordinates(points, 0)), m_ys(coordinates(points, 1))
        {
            for (const Point& p : points) {
                if (!std::isfinite(p[0]) || !std::isfinite(p[1]))
                    continue;

                auto& vertex =
                    m_nodes[{nearest(m_xs, p[0]), nearest(m_ys, p[1])}];

                if (std::isfinite(p[2])) {
                    vertex = m_surface.vertices.size();
                    m_surface.vertices.push_back(p);
                }
            }
        }

        Surface build(int x_squares, int y_squares) &&
        {
            const auto xs = grid(m_xs, x_squares);
            const auto ys = grid(m_ys, y_squares);

            for (std::size_t i = 1; i < xs.size(); ++i)
                for (std::size_t j = 1; j < ys.size(); ++j)
                    add_square(xs[i - 1], xs[i], ys[j - 1], ys[j]);

            return std::move(m_surface);
        }

    private:
        // Indices of the x and y coordinates in m_xs and m_ys. Unlike the
        // coordinates, which are rounded, they can be compared.
        using Node = std::pair<std::size_t, std::size_t>;

        // sorted distinct coordinates of the points
        static std::vector<double> coordinates(const std::vector<Point>& points,
                                               std::size_t k)
        {
            std::vector<double> v;
            for (const Point& p : points)
                if (std::isfinite(p[k]))
                    v.push_back(p[k]);

            if (v.empty())
                return v;

            std::ranges::sort(v);

            const double tolerance = 1e-7 * (v.back() - v.front());
            const auto repeated =
                std::ranges::unique(v, [tolerance](double a, double b) {
                    return b - a <= tolerance;
                });
            v.erase(repeated.begin(), repeated.end());

            return v;
        }

        // index of the element of v closest to x
        static std::size_t nearest(const std::vector<double>& v, double x)
        {
            const std::size_t i = std::ranges::lower_bound(v, x) - v.begin();

            if (i == 0)
                return 0;
            if (i == v.size() || x - v[i - 1] <= v[i] - x)
                return i - 1;
            return i;
        }

        // indices of the coordinates which divide v into equal parts
        static std::vector<std::size_t> grid(const std::vector<double>& v,
                                             int squares)
        {
            if (v.empty())
                return {};

            std::vector<std::size_t> result{0};
            for (int i = 1; i <= squares; ++i) {
                const std::size_t n = nearest(
                    v, v.front() + (v.back() - v.front()) * i / squares);
                if (n != result.back())
                    result.push_back(n);
            }
            return result;
        }

        void add_square(std::size_t x1,
                        std::size_t x2,
                        std::size_t y1,
                        std::size_t y2)
        {
            const std::size_t x = nearest(m_xs, (m_xs[x1] + m_xs[x2]) / 2);
            const std::size_t y = nearest(m_ys, (m_ys[y1] + m_ys[y2]) / 2);

            const bool is_divided = x1 < x && x < x2 && y1 < y && y < y2 &&
                                    m_nodes.contains({x, y});

            if (is_divided) {
                add_square(x1, x, y1, y);
                add_square(x, x2, y1, y);
                add_square(x1, x, y, y2);
                add_square(x, x2, y, y2);
            } else {
                add_cell(sides(x1, x2, y1, y2));
            }
        }

        // Nodes on the sides of a square, counterclockwise. A side has nodes
        // inside if the square next to it is divided. The cell has to use them,
        // or there would be a crack between the two.
        static std::vector<Node>
        sides(std::size_t x1, std::size_t x2, std::size_t y1, std::size_t y2)
        {
            std::vector<Node> result;

            for (std::size_t x = x1; x < x2; ++x)
                result.emplace_back(x, y1);
            for (std::size_t y = y1; y < y2; ++y)
                result.emplace_back(x2, y);
            for (std::size_t x = x2; x > x1; --x)
                result.emplace_back(x, y2);
            for (std::size_t y = y2; y > y1; --y)
                result.emplace_back(x1, y);

            return result;
        }

        void add_cell(const std::vector<Node>& nodes)
        {
            std::vector<std::size_t> cell;

            for (const Node& node : nodes) {
                const auto i = m_nodes.find(node);
                // there is no point here
                if (i == m_nodes.end())
                    continue;
                // the function has no value here, leave a hole
                if (!i->second.has_value())
                    return;
                cell.push_back(*i->second);
            }

            if (cell.size() >= 3)
                m_surface.cells.push_back(std::move(cell));
        }

        std::vector<double> m_xs;
        std::vector<double> m_ys;
        // vertices, or nothing where the function is infinite or undefined
        std::map<Node, std::optional<std::size_t>> m_nodes;
        Surface m_surface;
    };

    // twice the area of a triangle, seen from above
    double area(const std::vector<Point>& vertices, const Triangle& t)
    {
        const Point& a = vertices[t[0]];
        const Point& b = vertices[t[1]];
        const Point& c = vertices[t[2]];

        return (b[0] - a[0]) * (c[1] - a[1]) - (c[0] - a[0]) * (b[1] - a[1]);
    }

    // Cut the corners off a cell, one by one. Starting from the smallest one
    // guarantees that the rest never becomes a line.
    void divide(const std::vector<Point>& vertices,
                std::vector<std::size_t> cell,
                std::vector<Triangle>& result)
    {
        const auto corner = [&cell](std::size_t i) {
            const std::size_t n = cell.size();
            return Triangle{cell[(i + n - 1) % n], cell[i], cell[(i + 1) % n]};
        };

        double biggest = 0;
        for (std::size_t i = 0; i < cell.size(); ++i)
            biggest = std::max(biggest, area(vertices, corner(i)));

        // a vertex in the middle of a side is not a corner, up to rounding
        const double flat = 1e-6 * biggest;

        while (cell.size() >= 3) {
            std::optional<std::size_t> smallest;
            double smallest_area = 0;

            for (std::size_t i = 0; i < cell.size(); ++i) {
                const double a = area(vertices, corner(i));
                if (a > flat && (!smallest.has_value() || a < smallest_area)) {
                    smallest = i;
                    smallest_area = a;
                }
            }

            if (!smallest.has_value())
                return;

            result.push_back(corner(*smallest));
            cell.erase(cell.begin() + *smallest);
        }
    }
}

Surface plotting::build_surface(const std::vector<Point>& points,
                                int x_squares,
                                int y_squares)
{
    return SurfaceBuilder(points).build(x_squares, y_squares);
}

std::vector<Triangle> plotting::triangles(const Surface& surface)
{
    std::vector<Triangle> result;
    for (const auto& cell : surface.cells)
        divide(surface.vertices, cell, result);
    return result;
}
