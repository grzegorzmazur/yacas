#ifndef XEUS_YACAS_PLOT_CANVAS_HPP
#define XEUS_YACAS_PLOT_CANVAS_HPP

#include <cstddef>
#include <format>
#include <iterator>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "xeus-yacas/plot/data.hpp"

/// The parts common to the static images of curves and of surfaces.
namespace plotting {
    /// Width of the images. The height depends on the size of the legend.
    inline constexpr double IMAGE_WIDTH = 640;

    struct Pixel {
        double x;
        double y;
    };

    /// Builds an SVG image, one element after another.
    class Canvas {
    public:
        /// Add an element, or any other piece of SVG.
        template <typename... Args>
        void add(std::format_string<Args...> format, Args&&... args)
        {
            std::format_to(std::back_inserter(m_content),
                           format,
                           std::forward<Args>(args)...);
            m_content += '\n';
        }

        void line(Pixel from, Pixel to, std::string_view color);

        /// \p anchor is the part of the text placed at \p position: "start",
        /// "middle" or "end".
        void text(Pixel position,
                  std::string_view anchor,
                  std::string_view color,
                  const std::string& text);

        /// The whole image.
        std::string svg(double height) const;

    private:
        std::string m_content;
    };

    /// The first \p max_length characters of \p s, with "..." if it is longer.
    std::string shortened(const std::string& s, std::size_t max_length);

    /// How the legend shows the color of a function.
    enum class LegendKey { line, box };

    /// Draw the title of a plot, or a legend if it has many functions. Returns
    /// the height it takes.
    double draw_header(Canvas& canvas, const Plot& plot, LegendKey key);

    /// The range of an axis: the one given by the user or, if there is none,
    /// the smallest one with all the finite \p values, extended on both sides
    /// by the given part of its length.
    Range axis_range(const Range& given,
                     const std::vector<double>& values,
                     double margin);

    struct Tick {
        double value;
        std::string label;
    };

    /// Round numbers which divide \p range into a few parts.
    std::vector<Tick> ticks(const Range& range);
}

#endif
