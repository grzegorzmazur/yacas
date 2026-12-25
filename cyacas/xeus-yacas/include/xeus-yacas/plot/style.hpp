#ifndef XEUS_YACAS_PLOT_STYLE_HPP
#define XEUS_YACAS_PLOT_STYLE_HPP

#include <array>
#include <cmath>
#include <cstddef>
#include <format>
#include <numbers>
#include <string>

#include "xeus-yacas/plot/data.hpp"

/// The look shared by the interactive figure and the static image.
namespace plotting {
    /// Components are between 0 and 255.
    struct Color {
        double red;
        double green;
        double blue;
    };

    inline std::string hex(const Color& c)
    {
        return std::format("#{:02x}{:02x}{:02x}",
                           std::lround(c.red),
                           std::lround(c.green),
                           std::lround(c.blue));
    }

    inline constexpr const char* TEXT_COLOR = "#191919";
    inline constexpr const char* LABEL_COLOR = "#666666";
    inline constexpr const char* AXIS_COLOR = "#b0b0b0";
    inline constexpr const char* GRID_COLOR = "#e4e4e4";

    /// Colors of the lowest, the middle and the highest points of a surface.
    inline constexpr std::array<Color, 3> HEIGHT_COLORS{
        {{0xcc, 0xe3, 0xfd}, {0x33, 0x8c, 0xed}, {0x0e, 0x3d, 0x7e}}};

    /// Colors of consecutive functions, which people with color vision
    /// deficiency can tell apart too.
    inline constexpr std::array<Color, 8> FUNCTION_COLORS{{{0x25, 0x7d, 0xe0},
                                                           {0xf4, 0x72, 0x30},
                                                           {0x00, 0xb8, 0x94},
                                                           {0xf2, 0xa6, 0x00},
                                                           {0xee, 0x7f, 0xac},
                                                           {0x00, 0x8a, 0x17},
                                                           {0x6a, 0x4c, 0xe2},
                                                           {0xec, 0x46, 0x47}}};

    inline Color function_color(std::size_t n)
    {
        return FUNCTION_COLORS[n % FUNCTION_COLORS.size()];
    }

    /// A line style, as named by Plotly and as written in SVG.
    struct Dash {
        const char* plotly;
        const char* svg;
    };

    inline constexpr std::array<Dash, 3> DASHES{
        {{"solid", "none"}, {"dash", "9,5"}, {"dot", "2,4"}}};

    /// The line style changes each time the colors start to repeat.
    inline Dash function_dash(std::size_t n)
    {
        return DASHES[n / FUNCTION_COLORS.size() % DASHES.size()];
    }

    /// Unit vector pointing from a surface to the observer.
    inline Point view_direction()
    {
        // Not along a diagonal of the xy plane, from where a surface such as
        // x+y would look like a line.
        const double azimuth = -60 * std::numbers::pi / 180;
        const double elevation = 30 * std::numbers::pi / 180;

        return {std::cos(azimuth) * std::cos(elevation),
                std::sin(azimuth) * std::cos(elevation),
                std::sin(elevation)};
    }
}

#endif
