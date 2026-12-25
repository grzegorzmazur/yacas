#ifndef XEUS_YACAS_PLOT_PLOTLY_HPP
#define XEUS_YACAS_PLOT_PLOTLY_HPP

#include <vector>

#include <xeus/xjson.hpp>

#include "xeus-yacas/plot/data.hpp"
#include "xeus-yacas/plot/surface.hpp"

namespace plotting {
    /// Plotly figure of a plot made by Plot2D.
    nlohmann::json plotly_curves(const Plot& plot);

    /// Plotly figure of a plot made by Plot3DS. \p surfaces are its functions.
    nlohmann::json plotly_surfaces(const Plot& plot,
                                   const std::vector<Surface>& surfaces);
}

#endif
