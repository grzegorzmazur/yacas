#include "xeus-yacas/plot/canvas.hpp"

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <limits>

#include "xeus-yacas/plot/style.hpp"
#include "xeus-yacas/plot/text.hpp"

using namespace plotting;

namespace {
    double draw_title(Canvas& canvas, const std::string& label)
    {
        canvas.text({16, 24}, "start", TEXT_COLOR, shortened(label, 85));
        return 40;
    }

    double draw_legend(Canvas& canvas,
                       const std::vector<Function>& functions,
                       LegendKey key)
    {
        const double left = 16;

        double x = left;
        double y = 24;

        for (std::size_t n = 0; n < functions.size(); ++n) {
            const std::string label = shortened(functions[n].label, 75);
            // the real width of the text is not known, assume wide letters
            const double width = 48 + 7.5 * label.size();

            if (x > left && x + width > IMAGE_WIDTH) {
                x = left;
                y += 20;
            }

            const std::string color = hex(function_color(n));

            if (key == LegendKey::line)
                canvas.add(R"(<line x1="{:.1f}" y1="{:.1f}" x2="{:.1f}" )"
                           R"(y2="{:.1f}" stroke="{}" stroke-width="2" )"
                           R"(stroke-dasharray="{}"/>)",
                           x,
                           y - 4,
                           x + 24,
                           y - 4,
                           color,
                           function_dash(n).svg);
            else
                canvas.add(R"(<rect x="{:.1f}" y="{:.1f}" )"
                           R"(width="12" height="12" fill="{}"/>)",
                           x + 12,
                           y - 10,
                           color);

            canvas.text({x + 30, y}, "start", TEXT_COLOR, label);

            x += width;
        }

        return y + 16;
    }

    // the nearest number not less than x which is 1, 2 or 5 times a power of 10
    double rounded_up(double x)
    {
        const double magnitude = std::pow(10, std::floor(std::log10(x)));

        for (const double m : {1., 2., 5.})
            if (x / magnitude <= m)
                return m * magnitude;

        return 10 * magnitude;
    }

    // Number of digits needed to tell consecutive ticks apart, if the biggest
    // of them is n times the distance between them. More than 6 only for narrow
    // ranges far from 0.
    int precision(double n)
    {
        const double digits = std::ceil(std::log10(n)) + 1;
        return static_cast<int>(std::clamp(digits, 6., 15.));
    }
}

void Canvas::line(Pixel from, Pixel to, std::string_view color)
{
    add(R"(<line x1="{:.1f}" y1="{:.1f}" x2="{:.1f}" y2="{:.1f}" )"
        R"(stroke="{}"/>)",
        from.x,
        from.y,
        to.x,
        to.y,
        color);
}

void Canvas::text(Pixel position,
                  std::string_view anchor,
                  std::string_view color,
                  const std::string& text)
{
    add(R"(<text x="{:.1f}" y="{:.1f}" text-anchor="{}" fill="{}">{}</text>)",
        position.x,
        position.y,
        anchor,
        color,
        escaped(text));
}

std::string Canvas::svg(double height) const
{
    return std::format(
        R"(<svg xmlns="http://www.w3.org/2000/svg" width="{0}" height="{1}" )"
        R"(viewBox="0 0 {0} {1}" font-family="sans-serif" font-size="12">)"
        "\n"
        R"(<rect width="{0}" height="{1}" fill="#ffffff"/>)"
        "\n{2}</svg>\n",
        IMAGE_WIDTH,
        height,
        m_content);
}

std::string plotting::shortened(const std::string& s, std::size_t max_length)
{
    std::size_t length = 0;

    for (std::size_t i = 0; i < s.size(); ++i) {
        // these are never the first byte of a character in UTF-8
        if (const auto byte = static_cast<unsigned char>(s[i]);
            byte >= 0x80 && byte < 0xC0)
            continue;
        if (length == max_length)
            return s.substr(0, i) + "...";
        ++length;
    }

    return s;
}

double plotting::draw_header(Canvas& canvas, const Plot& plot, LegendKey key)
{
    if (plot.functions.size() == 1)
        return draw_title(canvas, plot.functions.front().label);

    return draw_legend(canvas, plot.functions, key);
}

Range plotting::axis_range(const Range& given,
                           const std::vector<double>& values,
                           double margin)
{
    if (given.is_valid())
        return given;

    double low = std::numeric_limits<double>::infinity();
    double high = -low;

    for (const double v : values)
        if (std::isfinite(v)) {
            low = std::min(low, v);
            high = std::max(high, v);
        }

    // there is nothing to show
    if (low > high)
        return {0, 1};

    if (low == high) {
        const double d = low == 0 ? 1 : std::abs(low) / 10;
        return {low - d, high + d};
    }

    // halved, because the difference of huge numbers could overflow
    const double d = 2 * margin * (high / 2 - low / 2);
    const Range extended{low - d, high + d};
    return extended.is_valid() ? extended : Range{low, high};
}

std::vector<Tick> plotting::ticks(const Range& range)
{
    const double low = std::min(range.begin, range.end);
    const double high = std::max(range.begin, range.end);
    const double smallest_step = high / 6 - low / 6;

    // the range is too narrow for calculations
    if (!std::isnormal(smallest_step))
        return {{low, std::format("{:g}", low)},
                {high, std::format("{:g}", high)}};

    const double step = rounded_up(smallest_step);
    // the ends of the range are often ticks themselves, up to rounding
    const double first = std::ceil(low / step - 1e-6);
    const double last = std::floor(high / step + 1e-6);
    const int digits = precision(std::max(std::abs(first), std::abs(last)));

    std::vector<Tick> result;
    for (int i = 0; i <= last - first; ++i) {
        // adding zero turns -0 into 0
        const double value = (first + i) * step + 0.;
        result.emplace_back(value, std::format("{:.{}g}", value, digits));
    }
    return result;
}
