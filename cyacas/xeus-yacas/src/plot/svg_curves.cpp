#include "xeus-yacas/plot/svg.hpp"

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <format>

#include "xeus-yacas/plot/canvas.hpp"
#include "xeus-yacas/plot/style.hpp"

using namespace plotting;

namespace {
    // viewers do not handle enormous coordinates well
    double cut(double v)
    {
        return std::clamp(v, -1e6, 1e6);
    }

    // the rectangle with the curves
    struct Frame {
        double left;
        double top;
        double width;
        double height;
        Range x_range;
        Range y_range;

        double right() const { return left + width; }
        double bottom() const { return top + height; }

        // distance from the left side
        double x(double v) const { return cut(x_range.position(v) * width); }

        // distance from the top
        double y(double v) const
        {
            return cut((1 - y_range.position(v)) * height);
        }
    };

    // the k-th coordinates of all the points
    std::vector<double> coordinates(const Plot& plot, std::size_t k)
    {
        std::vector<double> result;
        for (const Function& f : plot.functions)
            for (const Point& p : f.points)
                result.push_back(p[k]);
        return result;
    }

    // the frame below a header of the given height
    Frame make_frame(const Plot& plot, double top)
    {
        const Range x_range = axis_range(plot.x_range, coordinates(plot, 0), 0);
        const Range y_range =
            axis_range(plot.value_range, coordinates(plot, 1), 0.05);

        std::size_t label_length = 0;
        for (const Tick& t : ticks(y_range))
            label_length = std::max(label_length, t.label.size());

        const double left = 24 + 7.5 * label_length;
        const double width = IMAGE_WIDTH - left - 24;
        // a long legend makes the image higher
        const double height = std::max(364 - top, 200.);

        return {left, top, width, height, x_range, y_range};
    }

    void
    draw_axes(Canvas& canvas, const Frame& frame, const std::string& x_name)
    {
        for (const Tick& t : ticks(frame.x_range)) {
            const double x = frame.left + frame.x(t.value);
            canvas.line({x, frame.top}, {x, frame.bottom()}, GRID_COLOR);
            canvas.text(
                {x, frame.bottom() + 18}, "middle", LABEL_COLOR, t.label);
        }

        for (const Tick& t : ticks(frame.y_range)) {
            const double y = frame.top + frame.y(t.value);
            canvas.line({frame.left, y}, {frame.right(), y}, GRID_COLOR);
            canvas.text({frame.left - 8, y + 4}, "end", LABEL_COLOR, t.label);
        }

        const Pixel origin{frame.left, frame.bottom()};
        canvas.line(origin, {frame.right(), frame.bottom()}, AXIS_COLOR);
        canvas.line({frame.left, frame.top}, origin, AXIS_COLOR);
        canvas.text({frame.left + frame.width / 2, frame.bottom() + 40},
                    "middle",
                    TEXT_COLOR,
                    shortened(x_name, 80));
    }

    // SVG path through the points, broken where the function has no value
    std::string path(const std::vector<Point>& points, const Frame& frame)
    {
        std::string result;
        bool is_drawing = false;

        for (const Point& p : points) {
            const bool has_value = std::isfinite(p[1]);
            if (has_value)
                result += std::format("{}{:.2f},{:.2f}",
                                      is_drawing ? 'L' : 'M',
                                      frame.x(p[0]),
                                      frame.y(p[1]));
            is_drawing = has_value;
        }

        return result;
    }

    void draw_curves(Canvas& canvas,
                     const Frame& frame,
                     const std::vector<Function>& functions)
    {
        // a nested image, so that nothing is drawn outside of the frame
        canvas.add(R"(<svg x="{:.1f}" y="{:.1f}" width="{:.1f}" )"
                   R"(height="{:.1f}" overflow="hidden" fill="none" )"
                   R"(stroke-width="2" stroke-linejoin="round">)",
                   frame.left,
                   frame.top,
                   frame.width,
                   frame.height);

        for (std::size_t n = 0; n < functions.size(); ++n)
            canvas.add(R"(<path stroke="{}" stroke-dasharray="{}" d="{}"/>)",
                       hex(function_color(n)),
                       function_dash(n).svg,
                       path(functions[n].points, frame));

        canvas.add("</svg>");
    }
}

std::string plotting::svg_curves(const Plot& plot)
{
    Canvas canvas;

    const double top = draw_header(canvas, plot, LegendKey::line);
    const Frame frame = make_frame(plot, top);

    draw_axes(canvas, frame, plot.x_name);
    draw_curves(canvas, frame, plot.functions);

    return canvas.svg(frame.bottom() + 56);
}
