#ifndef XEUS_YACAS_PLOT_SVG_HPP
#define XEUS_YACAS_PLOT_SVG_HPP

#include <string>
#include <vector>

#include "xeus-yacas/plot/data.hpp"
#include "xeus-yacas/plot/surface.hpp"

namespace plotting {
    /// SVG image of a plot made by Plot2D.
    std::string svg_curves(const Plot& plot);

    /// SVG image of a plot made by Plot3DS. \p surfaces are its functions.
    std::string svg_surfaces(const Plot& plot,
                             const std::vector<Surface>& surfaces);
}

#endif
