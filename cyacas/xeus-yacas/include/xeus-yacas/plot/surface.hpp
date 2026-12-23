#ifndef XEUS_YACAS_PLOT_SURFACE_HPP
#define XEUS_YACAS_PLOT_SURFACE_HPP

#include <array>
#include <cstddef>
#include <vector>

#include "xeus-yacas/plot/data.hpp"

namespace plotting {
    /// Surface made of polygons which are convex when seen from above.
    struct Surface {
        std::vector<Point> vertices;
        /// Each cell lists the indices of its vertices, counterclockwise when
        /// seen from above.
        std::vector<std::vector<std::size_t>> cells;
    };

    /// Indices of three vertices.
    using Triangle = std::array<std::size_t, 3>;

    /// Connect the points computed by Plot3DS into a surface, with holes where
    /// the function is infinite or undefined.
    Surface build_surface(const std::vector<Point>& points,
                          int x_squares,
                          int y_squares);

    /// Divide the cells of a surface into triangles.
    std::vector<Triangle> triangles(const Surface& surface);
}

#endif
