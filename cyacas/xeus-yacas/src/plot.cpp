#include "xeus-yacas/plot.hpp"

#include <algorithm>
#include <array>
#include <cmath>
#include <cstdint>
#include <format>
#include <limits>
#include <map>
#include <numbers>
#include <string_view>
#include <utility>
#include <vector>

#include <xeus/xguid.hpp>
#include <xtl/xbase64.hpp>

#include "yacas/lispatom.h"

namespace nl = nlohmann;

const char* const plotly_backend_definition = R"ys([
    Plot2D'outputs();
    Plot3DS'outputs();

    // the ends of a range given as an option may be expressions, such as Pi
    10 # Xeus'Plot'Range(range_IsFunction)_(Length(range) = 2) <--
        N(Eval({range[1], range[2]}));
    20 # Xeus'Plot'Range(_range) <-- {};

    Plot2D'plotly(values_IsList, _options'hash) <--
    [
        options'hash["yrange"] := Xeus'Plot'Range(options'hash["yrange"]);
        Xeus'Plot2D'Data(values, options'hash);
    ];

    Plot3DS'plotly(values_IsList, _options'hash) <--
    [
        options'hash["zrange"] := Xeus'Plot'Range(options'hash["zrange"]);
        Xeus'Plot3DS'Data(values, options'hash);
    ];

    Local(outputs);

    outputs := Plot2D'outputs();
    outputs["plotly"] := "Plot2D'plotly";
    outputs["default"] := "plotly";
    UnProtect(Plot2D'outputs);
    Plot2D'outputs() := Eval(outputs);
    Protect(Plot2D'outputs);

    outputs := Plot3DS'outputs();
    outputs["plotly"] := "Plot3DS'plotly";
    outputs["default"] := "plotly";
    UnProtect(Plot3DS'outputs);
    Plot3DS'outputs() := Eval(outputs);
    Protect(Plot3DS'outputs);
];)ys";

namespace {
    // The version used by yacas-gui, which is kept in third_party. The hash is
    // the one of that file, it makes browsers refuse anything else.
    const std::string PLOTLY_URL = "https://cdn.plot.ly/plotly-1.49.0.min.js";
    const std::string PLOTLY_INTEGRITY =
        "sha384-pADiyCW7GWDF6JYO+q8b+UTqY7/0I/F7KW9npbYl9XgfsJxikWxzMnQOXVAfuAVW";

    // colors of the consecutive functions, chosen to be told apart also by
    // people with color vision deficiency
    const std::array<std::string, 8> COLORS{"#257de0",
                                            "#f47230",
                                            "#00b894",
                                            "#f2a600",
                                            "#ee7fac",
                                            "#008a17",
                                            "#6a4ce2",
                                            "#ec4647"};

    // when the colors run out they are used again with another line style
    const std::array<std::string, 3> DASHES{"solid", "dash", "dot"};
    const std::array<std::string, 3> SVG_DASHES{"none", "9,5", "2,4"};

    // colors of the lowest, the middle and the highest point of a surface
    const std::array<std::string, 3> HEIGHT_COLORS{
        "#cce3fd", "#338ced", "#0e3d7e"};

    const std::string TEXT_COLOR = "#191919";
    const std::string LABEL_COLOR = "#666666";
    const std::string AXIS_COLOR = "#b0b0b0";
    const std::string GRID_COLOR = "#e4e4e4";

    // The direction surfaces are looked at from, in degrees. Not along
    // a diagonal of the xy plane, from where e.g. x+y looks like a line.
    const double AZIMUTH = -60;
    const double ELEVATION = 30;

    // a coordinate which is not a finite number is stored as NaN
    using Point = std::array<double, 3>;

    struct Function {
        std::string label;
        // the third coordinate is not used by Plot2D
        std::vector<Point> points;
    };

    struct Range {
        double begin;
        double end;

        bool is_valid() const
        {
            return std::isfinite(begin) && std::isfinite(end) && begin != end;
        }

        // position in the range, 0 at the beginning and 1 at the end; halved to
        // avoid overflow
        double position(double v) const
        {
            return (v / 2 - begin / 2) / (end / 2 - begin / 2);
        }
    };

    struct Plot {
        std::vector<Function> functions;
        std::string x_name;
        std::string y_name;
        Range x_range;
        // the range of the values, invalid if not specified
        Range value_range;
        // the number of squares Plot3DS started from
        int x_squares;
        int y_squares;
    };

    //
    // reading the expression
    //

    // elements of a list or a function call, including its head
    std::vector<LispObject*> elements(LispObject* expression)
    {
        std::vector<LispObject*> result;

        if (expression && expression->SubList())
            for (LispIterator i(*expression->SubList()); i.getObj(); ++i)
                result.push_back(i.getObj());

        return result;
    }

    double number(LispObject* expression, int precision)
    {
        const double nan = std::numeric_limits<double>::quiet_NaN();

        const BigNumber* n = expression->Number(precision);

        if (!n)
            return nan;

        const double d = n->Double();

        // this is also what numbers too big for double are converted to
        return std::abs(d) < std::numeric_limits<double>::max() ? d : nan;
    }

    // Contents of a string, without the space which Write() may put in front.
    std::string text(LispObject* expression)
    {
        const LispString* string = expression->String();

        if (!string)
            return "";

        std::string_view s = *string;

        if (s.size() >= 2 && s.front() == '"' && s.back() == '"')
            s = s.substr(1, s.size() - 2);

        return std::string{s.substr(std::min(s.find_first_not_of(' '), s.size()))};
    }

    Plot read_plot(LispObject* values,
                   LispObject* options,
                   std::size_t dimension,
                   int precision)
    {
        std::map<std::string, LispObject*> hash;
        for (LispObject* option : elements(options)) {
            const auto key_value = elements(option);
            if (key_value.size() == 3)
                hash[text(key_value[1])] = key_value[2];
        }

        const auto name = [&](const std::string& key, const char* fallback) {
            const auto i = hash.find(key);
            const std::string s = i != hash.end() ? text(i->second) : "";
            // $ starts the names yacas makes up for constant functions
            return s.empty() || s.front() == '$' ? fallback : s;
        };

        const auto range = [&](const std::string& key) {
            const auto i = hash.find(key);
            const auto ends = elements(i != hash.end() ? i->second : nullptr);
            if (ends.size() != 3)
                return Range{0, 0};
            return Range{number(ends[1], precision),
                         number(ends[2], precision)};
        };

        const auto squares = [&](const std::string& key) {
            const auto i = hash.find(key);
            const double n =
                i != hash.end() ? number(i->second, precision) : 1;
            return n >= 1 && n < 1e6 ? static_cast<int>(n) : 1;
        };

        Plot plot;

        plot.x_name = name("xname", "x");
        plot.y_name = name("yname", "y");
        plot.x_range = range("xrange");
        plot.value_range = range(dimension == 2 ? "yrange" : "zrange");
        plot.x_squares = squares("xpoints");
        plot.y_squares = squares("ypoints");

        const auto labels = hash.find(dimension == 2 ? "yname" : "zname");
        const auto label_list =
            elements(labels != hash.end() ? labels->second : nullptr);

        const auto functions = elements(values);

        for (std::size_t i = 1; i < functions.size(); ++i) {
            Function f;

            if (i < label_list.size())
                f.label = text(label_list[i]);

            const auto points = elements(functions[i]);

            for (std::size_t j = 1; j < points.size(); ++j) {
                const auto coordinates = elements(points[j]);

                if (coordinates.size() != dimension + 1)
                    continue;

                Point p{};
                for (std::size_t k = 0; k < dimension; ++k)
                    p[k] = number(coordinates[k + 1], precision);

                f.points.push_back(p);
            }

            plot.functions.push_back(std::move(f));
        }

        return plot;
    }

    //
    // surfaces
    //

    // A surface made of convex polygons, with vertices ordered
    // counterclockwise when seen from above.
    struct Surface {
        std::vector<Point> vertices;
        std::vector<std::vector<std::size_t>> cells;
    };

    // The surface has to be rebuilt from the bare list of points returned by
    // Plot3DS. It starts from a grid of squares, computes also the middle of
    // each square and of its sides, and does the same with the quarters of the
    // square where the function changes too fast.
    class SurfaceBuilder {
    public:
        SurfaceBuilder(const std::vector<Point>& points,
                       int x_squares,
                       int y_squares) :
            m_xs(coordinates(points, 0)),
            m_ys(coordinates(points, 1))
        {
            if (m_xs.size() < 2 || m_ys.size() < 2)
                return;

            for (const Point& p : points) {
                if (!std::isfinite(p[0]) || !std::isfinite(p[1]))
                    continue;

                std::size_t vertex = GAP;
                if (std::isfinite(p[2])) {
                    vertex = m_surface.vertices.size();
                    m_surface.vertices.push_back(p);
                }

                m_index[{nearest(m_xs, p[0]), nearest(m_ys, p[1])}] = vertex;
            }

            const auto xs = grid(m_xs, x_squares);
            const auto ys = grid(m_ys, y_squares);

            for (std::size_t i = 1; i < xs.size(); ++i)
                for (std::size_t j = 1; j < ys.size(); ++j)
                    add_square(xs[i - 1], xs[i], ys[j - 1], ys[j]);
        }

        Surface surface() && { return std::move(m_surface); }

    private:
        static constexpr std::size_t GAP = -1;

        // sorted coordinates of the points, without repetitions
        static std::vector<double> coordinates(const std::vector<Point>& points,
                                               std::size_t k)
        {
            std::vector<double> v;
            for (const Point& p : points)
                if (std::isfinite(p[k]))
                    v.push_back(p[k]);

            std::sort(v.begin(), v.end());

            if (!v.empty()) {
                // the numbers are rounded
                const double tolerance = 1e-7 * (v.back() - v.front());
                v.erase(std::unique(v.begin(),
                                    v.end(),
                                    [=](double a, double b) {
                                        return b - a <= tolerance;
                                    }),
                        v.end());
            }

            return v;
        }

        static std::size_t nearest(const std::vector<double>& v, double x)
        {
            const auto i = std::lower_bound(v.begin(), v.end(), x);

            if (i == v.begin())
                return 0;
            if (i == v.end() || x - *(i - 1) <= *i - x)
                return i - v.begin() - 1;
            return i - v.begin();
        }

        static std::vector<std::size_t> grid(const std::vector<double>& v,
                                             int squares)
        {
            std::vector<std::size_t> result{0};
            for (int i = 1; i <= squares; ++i) {
                const double x =
                    v.front() + (v.back() - v.front()) * i / squares;
                const std::size_t n = nearest(v, x);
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

            if (x1 < x && x < x2 && y1 < y && y < y2 &&
                m_index.contains({x, y})) {
                add_square(x1, x, y1, y);
                add_square(x, x2, y1, y);
                add_square(x1, x, y, y2);
                add_square(x, x2, y, y2);
                return;
            }

            // Take also the points on the sides, which are there if the
            // neighbor was divided further, to leave no cracks.
            std::vector<std::size_t> cell;
            bool is_gap = false;

            const auto add = [&](std::size_t i, std::size_t j) {
                const auto p = m_index.find({i, j});
                if (p == m_index.end())
                    return;
                if (p->second == GAP)
                    is_gap = true;
                cell.push_back(p->second);
            };

            for (std::size_t i = x1; i < x2; ++i)
                add(i, y1);
            for (std::size_t j = y1; j < y2; ++j)
                add(x2, j);
            for (std::size_t i = x2; i > x1; --i)
                add(i, y2);
            for (std::size_t j = y2; j > y1; --j)
                add(x1, j);

            if (!is_gap && cell.size() >= 3)
                m_surface.cells.push_back(std::move(cell));
        }

        std::vector<double> m_xs;
        std::vector<double> m_ys;
        // numbers of the vertices with the given numbers of coordinates
        std::map<std::pair<std::size_t, std::size_t>, std::size_t> m_index;
        Surface m_surface;
    };

    // Divide a convex polygon, possibly with vertices in the middle of its
    // sides. Cutting off the smallest corner first guarantees that what is left
    // never becomes a line.
    std::vector<std::array<std::size_t, 3>>
    triangles(const Surface& surface, std::vector<std::size_t> cell)
    {
        const auto area = [&](std::size_t i) {
            const std::size_t n = cell.size();
            const Point& a = surface.vertices[cell[(i + n - 1) % n]];
            const Point& b = surface.vertices[cell[i]];
            const Point& c = surface.vertices[cell[(i + 1) % n]];
            return (b[0] - a[0]) * (c[1] - a[1]) -
                   (c[0] - a[0]) * (b[1] - a[1]);
        };

        std::vector<std::array<std::size_t, 3>> result;

        double total = 0;
        for (std::size_t i = 0; i < cell.size(); ++i)
            total = std::max(total, area(i));

        while (cell.size() >= 3) {
            const std::size_t n = cell.size();
            std::size_t best = n;
            double best_area = 0;

            for (std::size_t i = 0; i < n; ++i) {
                const double a = area(i);
                // the vertices on the sides are there up to rounding
                if (a > 1e-6 * total && (best == n || a < best_area)) {
                    best = i;
                    best_area = a;
                }
            }

            if (best == n)
                break;

            result.push_back({cell[(best + n - 1) % n],
                              cell[best],
                              cell[(best + 1) % n]});
            cell.erase(cell.begin() + best);
        }

        return result;
    }

    // unit vector pointing to the observer
    Point view_direction()
    {
        const double a = AZIMUTH * std::numbers::pi / 180;
        const double e = ELEVATION * std::numbers::pi / 180;
        return {std::cos(a) * std::cos(e),
                std::sin(a) * std::cos(e),
                std::sin(e)};
    }

    //
    // Plotly
    //

    // Plotly interprets some HTML tags and entities
    std::string escaped(std::string_view s)
    {
        std::string result;
        for (const char c : s) {
            switch (c) {
            case '&':
                result += "&amp;";
                break;
            case '<':
                result += "&lt;";
                break;
            case '>':
                result += "&gt;";
                break;
            case '"':
                result += "&quot;";
                break;
            default:
                result += c;
            }
        }
        return result;
    }

    std::string plotly_text(std::string s)
    {
        s = escaped(s);
        // the only one of the entities Plotly does not know
        for (std::size_t i = 0; (i = s.find("&quot;", i)) != s.npos;)
            s.replace(i, 6, "\"");
        return s;
    }

    nl::json plotly_layout(const Plot& plot)
    {
        nl::json layout{{"autosize", true},
                        {"margin", {{"l", 16}, {"r", 16}, {"b", 16}, {"t", 48}}},
                        {"paper_bgcolor", "#ffffff"},
                        {"plot_bgcolor", "#ffffff"},
                        {"font", {{"color", TEXT_COLOR}}}};

        // a single function is named by the title, many by the legend
        if (plot.functions.size() == 1) {
            layout["title"] = {
                {"text", plotly_text(plot.functions.front().label)},
                {"font", {{"size", 14}}},
                // the buttons are on the right
                {"x", 0},
                {"xanchor", "left"},
                {"pad", {{"l", 16}}}};
            layout["showlegend"] = false;
        } else {
            layout["showlegend"] = true;
            layout["legend"] = {{"orientation", "h"},
                                {"x", 0},
                                {"y", 1.02},
                                {"yanchor", "bottom"}};
        }

        return layout;
    }

    nl::json plotly_axis(const std::string& title, const Range& range)
    {
        nl::json axis{{"title", {{"text", plotly_text(title)}}},
                      {"gridcolor", GRID_COLOR},
                      {"zerolinecolor", AXIS_COLOR}};
        if (range.is_valid())
            axis["range"] = {range.begin, range.end};
        return axis;
    }

    nl::json plotly_figure(nl::json data, nl::json layout)
    {
        return {{"data", std::move(data)},
                {"layout", std::move(layout)},
                {"config", {{"responsive", true}}}};
    }

    nl::json plotly_figure_2d(const Plot& plot)
    {
        nl::json data = nl::json::array();

        for (std::size_t i = 0; i < plot.functions.size(); ++i) {
            const Function& f = plot.functions[i];

            nl::json x = nl::json::array();
            nl::json y = nl::json::array();

            for (const Point& p : f.points) {
                x.push_back(p[0]);
                // null makes a gap in the line
                y.push_back(std::isfinite(p[1]) ? nl::json(p[1]) : nl::json());
            }

            data.push_back(
                {{"type", "scatter"},
                 {"mode", "lines"},
                 {"name", plotly_text(f.label)},
                 {"line",
                  {{"color", COLORS[i % COLORS.size()]},
                   {"width", 2},
                   {"dash", DASHES[i / COLORS.size() % DASHES.size()]}}},
                 {"x", std::move(x)},
                 {"y", std::move(y)}});
        }

        nl::json layout = plotly_layout(plot);
        layout["hovermode"] = "x";
        layout["xaxis"] = plotly_axis(plot.x_name, plot.x_range);
        layout["xaxis"]["automargin"] = true;
        layout["yaxis"] = plotly_axis("", plot.value_range);
        layout["yaxis"]["automargin"] = true;

        return plotly_figure(std::move(data), std::move(layout));
    }

    nl::json plotly_figure_3d(const Plot& plot,
                              const std::vector<Surface>& surfaces)
    {
        nl::json data = nl::json::array();

        for (std::size_t n = 0; n < surfaces.size(); ++n) {
            const Surface& s = surfaces[n];
            const std::string label = plotly_text(plot.functions[n].label);
            const std::string& color = COLORS[n % COLORS.size()];

            nl::json x = nl::json::array();
            nl::json y = nl::json::array();
            nl::json z = nl::json::array();

            for (const Point& p : s.vertices) {
                x.push_back(p[0]);
                y.push_back(p[1]);
                z.push_back(p[2]);
            }

            // without these Plotly would span the surface over the gaps
            nl::json i = nl::json::array();
            nl::json j = nl::json::array();
            nl::json k = nl::json::array();

            for (const auto& cell : s.cells)
                for (const auto& t : triangles(s, cell)) {
                    i.push_back(t[0]);
                    j.push_back(t[1]);
                    k.push_back(t[2]);
                }

            // Opaque, because Plotly does not check which of the translucent
            // surfaces is in front.
            nl::json trace{{"type", "mesh3d"},
                           {"name", label},
                           {"lighting",
                            {{"ambient", 0.9},
                             {"diffuse", 0.6},
                             {"specular", 0.05},
                             {"fresnel", 0}}}};

            if (surfaces.size() == 1) {
                trace["intensity"] = z;
                trace["colorscale"] = {{0, HEIGHT_COLORS[0]},
                                       {0.5, HEIGHT_COLORS[1]},
                                       {1, HEIGHT_COLORS[2]}};
                trace["showscale"] = false;
                if (plot.value_range.is_valid()) {
                    trace["cmin"] = std::min(plot.value_range.begin,
                                             plot.value_range.end);
                    trace["cmax"] = std::max(plot.value_range.begin,
                                             plot.value_range.end);
                }
            } else {
                trace["color"] = color;
            }

            trace["x"] = std::move(x);
            trace["y"] = std::move(y);
            trace["z"] = std::move(z);
            trace["i"] = std::move(i);
            trace["j"] = std::move(j);
            trace["k"] = std::move(k);

            data.push_back(std::move(trace));

            // surfaces have no legend of their own in Plotly 1
            if (surfaces.size() > 1)
                data.push_back({{"type", "scatter3d"},
                                {"mode", "markers"},
                                {"name", label},
                                {"marker", {{"color", color}, {"size", 8}}},
                                {"x", nl::json::array({nullptr})},
                                {"y", nl::json::array({nullptr})},
                                {"z", nl::json::array({nullptr})}});
        }

        // far enough to have the labels of the axes in the picture
        const double distance = 2.4;
        const Point eye = view_direction();

        nl::json layout = plotly_layout(plot);
        layout["scene"] = {
            {"aspectmode", "cube"},
            {"camera",
             {{"eye",
               {{"x", distance * eye[0]},
                {"y", distance * eye[1]},
                {"z", distance * eye[2]}}},
              {"center", {{"x", 0}, {"y", 0}, {"z", -0.1}}}}},
            {"xaxis", plotly_axis(plot.x_name, plot.x_range)},
            {"yaxis", plotly_axis(plot.y_name, Range{0, 0})},
            {"zaxis", plotly_axis("", plot.value_range)}};

        return plotly_figure(std::move(data), std::move(layout));
    }

    //
    // SVG
    //

    const double SVG_WIDTH = 640;
    const double SVG_HEIGHT = 420;

    std::vector<double> ticks(const Range& range)
    {
        const double low = std::min(range.begin, range.end);
        const double high = std::max(range.begin, range.end);
        const double raw_step = high / 6 - low / 6;

        if (!std::isnormal(raw_step))
            return {low, high};

        const double magnitude = std::pow(10, std::floor(std::log10(raw_step)));
        const double m = raw_step / magnitude;
        const double step = (m <= 1 ? 1 : m <= 2 ? 2 : m <= 5 ? 5 : 10) *
                            magnitude;

        std::vector<double> result;
        const double first = std::ceil(low / step - 1e-6);
        for (int i = 0; i < 20; ++i) {
            // adding zero turns -0 into 0
            const double t = (first + i) * step + 0.0;
            if (t > high + 1e-6 * step)
                break;
            result.push_back(t);
        }
        return result;
    }

    // enough digits to tell apart also the ticks of a narrow range far from 0
    std::string tick_label(double t, const std::vector<double>& ticks)
    {
        int digits = 6;

        if (ticks.size() > 1) {
            const double biggest = std::max(std::abs(ticks.front()),
                                            std::abs(ticks.back()));
            const double step = ticks[1] - ticks[0];
            digits = std::clamp(
                static_cast<int>(std::ceil(std::log10(biggest / step))) + 1,
                6,
                15);
        }

        return std::format("{:.{}g}", t, digits);
    }

    // does not split UTF-8 sequences
    std::string shortened(const std::string& s, std::size_t max_length)
    {
        std::size_t length = 0;
        for (std::size_t i = 0; i < s.size(); ++i)
            if ((s[i] & 0xC0) != 0x80 && ++length > max_length)
                return s.substr(0, i) + "…";
        return s;
    }

    std::string svg_line(double x1, double y1, double x2, double y2,
                         const std::string& color)
    {
        return std::format("<line x1=\"{:.1f}\" y1=\"{:.1f}\" x2=\"{:.1f}\" "
                           "y2=\"{:.1f}\" stroke=\"{}\"/>\n",
                           x1, y1, x2, y2, color);
    }

    std::string svg_text(double x, double y,
                         const std::string& anchor,
                         const std::string& color,
                         const std::string& text)
    {
        return std::format("<text x=\"{:.1f}\" y=\"{:.1f}\" text-anchor=\"{}\" "
                           "fill=\"{}\">{}</text>\n",
                           x, y, anchor, color, escaped(text));
    }

    std::string svg_document(const std::string& content, double height)
    {
        return std::format(
                   "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"{0}\" "
                   "height=\"{1}\" viewBox=\"0 0 {0} {1}\" "
                   "font-family=\"sans-serif\" font-size=\"12\">\n"
                   "<rect width=\"{0}\" height=\"{1}\" fill=\"#ffffff\"/>\n",
                   SVG_WIDTH, height) +
               content + "</svg>\n";
    }

    // The title, or the legend if there are many functions; returns the height
    // it takes.
    double svg_header(const Plot& plot, bool lines, std::string& svg)
    {
        if (plot.functions.size() == 1) {
            const std::string label =
                shortened(plot.functions.front().label, 85);
            svg += svg_text(16, 24, "start", TEXT_COLOR, label);
            return 40;
        }

        double x = 16;
        double y = 24;

        for (std::size_t i = 0; i < plot.functions.size(); ++i) {
            const std::string label = shortened(plot.functions[i].label, 75);
            // the width of the text is not known, assume wide letters
            const double width = 32 + 7.5 * label.size() + 16;

            if (x > 16 && x + width > SVG_WIDTH) {
                x = 16;
                y += 20;
            }

            const std::string& color = COLORS[i % COLORS.size()];

            if (lines)
                svg += std::format(
                    "<line x1=\"{:.1f}\" y1=\"{:.1f}\" x2=\"{:.1f}\" "
                    "y2=\"{:.1f}\" stroke=\"{}\" stroke-width=\"2\" "
                    "stroke-dasharray=\"{}\"/>\n",
                    x, y - 4, x + 24, y - 4, color,
                    SVG_DASHES[i / COLORS.size() % SVG_DASHES.size()]);
            else
                svg += std::format("<rect x=\"{:.1f}\" y=\"{:.1f}\" "
                                   "width=\"12\" height=\"12\" fill=\"{}\"/>\n",
                                   x + 12, y - 10, color);

            svg += svg_text(x + 30, y, "start", TEXT_COLOR, label);

            x += width;
        }

        return y + 16;
    }

    // the smallest range containing all the values, with some margin
    Range automatic_range(double low, double high, double margin)
    {
        // there are no values at all
        if (low > high)
            return {0, 1};

        if (low == high) {
            const double d = low != 0 ? std::abs(low) / 10 : 1;
            return {low - d, high + d};
        }

        const double d = margin * (high / 2 - low / 2) * 2;
        return std::isfinite(d) ? Range{low - d, high + d} : Range{low, high};
    }

    std::string svg_plot_2d(const Plot& plot)
    {
        const double infinity = std::numeric_limits<double>::infinity();

        Range x_range = plot.x_range;
        if (!x_range.is_valid())
            x_range = automatic_range(x_range.begin, x_range.begin, 0);

        Range y_range = plot.value_range;
        if (!y_range.is_valid()) {
            double low = infinity;
            double high = -infinity;
            for (const Function& f : plot.functions)
                for (const Point& p : f.points)
                    if (std::isfinite(p[1])) {
                        low = std::min(low, p[1]);
                        high = std::max(high, p[1]);
                    }
            y_range = automatic_range(low, high, 0.05);
        }

        const auto x_ticks = ticks(x_range);
        const auto y_ticks = ticks(y_range);

        std::size_t label_length = 0;
        for (const double t : y_ticks)
            label_length =
                std::max(label_length, tick_label(t, y_ticks).size());

        std::string svg;

        const double top = svg_header(plot, true, svg);
        const double left = 24 + 7.5 * label_length;
        const double width = SVG_WIDTH - left - 24;
        // many functions need a high legend
        const double height = std::max(SVG_HEIGHT - 56 - top, 200.);
        const double bottom = top + height;

        // enormous values are cut, as they are not handled well by viewers
        const auto pixel = [](double v) { return std::clamp(v, -1e6, 1e6); };
        const auto to_x = [&](double x) {
            return pixel(x_range.position(x) * width);
        };
        const auto to_y = [&](double y) {
            return pixel((1 - y_range.position(y)) * height);
        };

        for (const double t : x_ticks) {
            const double x = left + to_x(t);
            svg += svg_line(x, top, x, bottom, GRID_COLOR);
            svg += svg_text(
                x, bottom + 18, "middle", LABEL_COLOR, tick_label(t, x_ticks));
        }

        for (const double t : y_ticks) {
            const double y = top + to_y(t);
            svg += svg_line(left, y, left + width, y, GRID_COLOR);
            svg += svg_text(
                left - 8, y + 4, "end", LABEL_COLOR, tick_label(t, y_ticks));
        }

        svg += svg_line(left, bottom, left + width, bottom, AXIS_COLOR);
        svg += svg_line(left, top, left, bottom, AXIS_COLOR);
        svg += svg_text(left + width / 2,
                        bottom + 40,
                        "middle",
                        TEXT_COLOR,
                        shortened(plot.x_name, 80));

        // nested, so that nothing is drawn outside
        svg += std::format("<svg x=\"{:.1f}\" y=\"{:.1f}\" width=\"{:.1f}\" "
                           "height=\"{:.1f}\" overflow=\"hidden\" "
                           "fill=\"none\" stroke-width=\"2\" "
                           "stroke-linejoin=\"round\">\n",
                           left, top, width, height);

        for (std::size_t i = 0; i < plot.functions.size(); ++i) {
            std::string path;
            bool is_drawing = false;

            for (const Point& p : plot.functions[i].points) {
                if (!std::isfinite(p[1])) {
                    is_drawing = false;
                    continue;
                }
                path += std::format("{}{:.2f},{:.2f}",
                                    is_drawing ? 'L' : 'M', to_x(p[0]),
                                    to_y(p[1]));
                is_drawing = true;
            }

            svg += std::format(
                "<path stroke=\"{}\" stroke-dasharray=\"{}\" d=\"{}\"/>\n",
                COLORS[i % COLORS.size()],
                SVG_DASHES[i / COLORS.size() % SVG_DASHES.size()], path);
        }

        svg += "</svg>\n";

        return svg_document(svg, bottom + 56);
    }

    using Color = std::array<double, 3>;

    Color parse_color(const std::string& s)
    {
        Color c;
        for (std::size_t i = 0; i < 3; ++i)
            c[i] = std::stoi(s.substr(1 + 2 * i, 2), nullptr, 16);
        return c;
    }

    Color height_color(double position)
    {
        const double p = 2 * std::clamp(position, 0., 1.);
        const std::size_t n = p < 1 ? 0 : 1;
        const Color a = parse_color(HEIGHT_COLORS[n]);
        const Color b = parse_color(HEIGHT_COLORS[n + 1]);

        Color c;
        for (std::size_t i = 0; i < 3; ++i)
            c[i] = a[i] + (b[i] - a[i]) * (p - n);
        return c;
    }

    // the part of the polygon with sign * z <= limit
    std::vector<Point> clipped(const std::vector<Point>& polygon,
                               double sign,
                               double limit)
    {
        std::vector<Point> result;

        for (std::size_t i = 0; i < polygon.size(); ++i) {
            const Point& p = polygon[i];
            const Point& q = polygon[(i + 1) % polygon.size()];
            const double dp = limit - sign * p[2];
            const double dq = limit - sign * q[2];

            if (dp >= 0)
                result.push_back(p);

            if ((dp >= 0) != (dq >= 0)) {
                const double t = dp / (dp - dq);
                Point r;
                for (std::size_t k = 0; k < 3; ++k)
                    r[k] = p[k] + t * (q[k] - p[k]);
                result.push_back(r);
            }
        }

        return result;
    }

    // The surfaces are put into a cube with the center in the origin and sides of
    // length 1. The code below assumes that the observer is above it, and that
    // the sides facing the observer are those with the greatest x and the
    // smallest y.
    std::string svg_plot_3d(const Plot& plot,
                            const std::vector<Surface>& surfaces)
    {
        const double infinity = std::numeric_limits<double>::infinity();
        const double h = 0.5;

        Point low{infinity, infinity, infinity};
        Point high{-infinity, -infinity, -infinity};
        for (const Surface& s : surfaces)
            for (const Point& p : s.vertices)
                for (std::size_t k = 0; k < 3; ++k) {
                    low[k] = std::min(low[k], p[k]);
                    high[k] = std::max(high[k], p[k]);
                }

        std::array<Range, 3> ranges{plot.x_range,
                                    Range{0, 0},
                                    plot.value_range};
        for (std::size_t k = 0; k < 3; ++k)
            if (!ranges[k].is_valid())
                ranges[k] = automatic_range(low[k], high[k], 0);

        std::string svg;
        const double top = svg_header(plot, false, svg);
        const double scale = 260;
        const double height = top + 420;

        const auto dot = [](const Point& p, const Point& q) {
            return p[0] * q[0] + p[1] * q[1] + p[2] * q[2];
        };

        const Point front = view_direction();
        const double r = std::hypot(front[0], front[1]);
        const Point right{-front[1] / r, front[0] / r, 0};
        const Point up{-front[2] * right[1], front[2] * right[0], r};

        const auto to_x = [&](const Point& p) {
            return SVG_WIDTH / 2 + scale * dot(p, right);
        };
        const auto to_y = [&](const Point& p) {
            return top + 190 - scale * dot(p, up);
        };
        const auto line = [&](const Point& p, const Point& q,
                              const std::string& color) {
            return svg_line(to_x(p), to_y(p), to_x(q), to_y(q), color);
        };

        // the floor and the two walls behind the surface
        std::string axes;
        for (std::size_t k = 0; k < 3; ++k) {
            const auto ts = ticks(ranges[k]);

            for (const double t : ts) {
                const double c = ranges[k].position(t) - h;
                const std::string label = tick_label(t, ts);

                if (k == 0) {
                    const Point corner{c, h, -h};
                    const Point end{c, -h, -h};
                    svg += line(corner, end, GRID_COLOR);
                    svg += line(corner, {c, h, h}, GRID_COLOR);
                    axes += svg_text(to_x(end) - 4, to_y(end) + 16,
                                     "end", LABEL_COLOR, label);
                } else if (k == 1) {
                    const Point corner{-h, c, -h};
                    const Point end{h, c, -h};
                    svg += line(corner, end, GRID_COLOR);
                    svg += line(corner, {-h, c, h}, GRID_COLOR);
                    axes += svg_text(to_x(end) + 8, to_y(end) + 10,
                                     "start", LABEL_COLOR, label);
                } else {
                    const Point corner{-h, h, c};
                    const Point end{-h, -h, c};
                    svg += line(corner, end, GRID_COLOR);
                    svg += line(corner, {h, h, c}, GRID_COLOR);
                    axes += svg_text(to_x(end) - 8, to_y(end) + 4,
                                     "end", LABEL_COLOR, label);
                }
            }
        }

        axes += line({-h, -h, -h}, {h, -h, -h}, AXIS_COLOR);
        axes += line({h, -h, -h}, {h, h, -h}, AXIS_COLOR);
        axes += line({-h, -h, -h}, {-h, -h, h}, AXIS_COLOR);

        const Point x_middle{0, -h, -h};
        const Point y_middle{h, 0, -h};
        axes += svg_text(to_x(x_middle) - 24, to_y(x_middle) + 44, "end",
                         TEXT_COLOR, shortened(plot.x_name, 20));
        axes += svg_text(to_x(y_middle) + 44, to_y(y_middle) + 36, "start",
                         TEXT_COLOR, shortened(plot.y_name, 20));

        // the faces, to be drawn starting from the farthest one
        std::vector<std::pair<double, std::string>> faces;

        for (std::size_t n = 0; n < surfaces.size(); ++n) {
            const Color base = parse_color(COLORS[n % COLORS.size()]);

            for (const auto& cell : surfaces[n].cells) {
                std::vector<Point> polygon;
                for (const std::size_t v : cell) {
                    const Point& p = surfaces[n].vertices[v];
                    Point q;
                    for (std::size_t k = 0; k < 3; ++k)
                        q[k] = ranges[k].position(p[k]) - h;
                    polygon.push_back(q);
                }

                polygon = clipped(clipped(polygon, 1, h), -1, h);

                if (polygon.size() < 3)
                    continue;

                Point center{};
                Point normal{};
                for (std::size_t i = 0; i < polygon.size(); ++i) {
                    const Point& p = polygon[i];
                    const Point& q = polygon[(i + 1) % polygon.size()];
                    for (std::size_t k = 0; k < 3; ++k) {
                        const std::size_t k1 = (k + 1) % 3;
                        const std::size_t k2 = (k + 2) % 3;
                        center[k] += p[k] / polygon.size();
                        normal[k] += (p[k1] - q[k1]) * (p[k2] + q[k2]);
                    }
                }

                Color color = base;
                if (surfaces.size() == 1) {
                    color = height_color(center[2] + h);
                } else {
                    // color tells which surface it is, so show the shape with
                    // light coming from above
                    const double length =
                        std::hypot(normal[0], normal[1], normal[2]);
                    const double light =
                        length > 0 ? std::abs(normal[2]) / length : 1;
                    for (double& c : color)
                        c *= 0.65 + 0.35 * light;
                }

                std::string points;
                for (const Point& p : polygon)
                    points += std::format("{:.1f},{:.1f} ", to_x(p), to_y(p));
                points.pop_back();

                faces.emplace_back(
                    dot(center, front),
                    std::format("<polygon fill=\"#{:02x}{:02x}{:02x}\" "
                                "points=\"{}\"/>\n",
                                std::lround(color[0]), std::lround(color[1]),
                                std::lround(color[2]), points));
            }
        }

        std::stable_sort(
            faces.begin(), faces.end(), [](const auto& a, const auto& b) {
                return a.first < b.first;
            });

        svg += "<g stroke=\"#ffffff\" stroke-width=\"0.5\" "
               "stroke-linejoin=\"round\">\n";
        for (const auto& face : faces)
            svg += face.second;
        svg += "</g>\n";

        svg += axes;

        return svg_document(svg, height);
    }

    //
    // HTML
    //

    // For frontends which can not show the Plotly MIME type. Shows the static
    // image until plotly.js is loaded, or forever if it can not be.
    std::string html_plot(const nl::json& figure,
                          const std::string& svg,
                          const std::string& description)
    {
        const std::string id = std::string("yacas-plot-") +
                               xeus::new_xguid().c_str();

        // nothing in the names of functions can end the script
        std::string json = figure.dump();
        for (std::size_t i = 0; (i = json.find('<', i)) != json.npos;)
            json.replace(i, 1, "\\u003c");

        return "<div id=\"" + id +
               "\" style=\"width: 100%; min-height: 420px\">"
               "<img alt=\"" +
               escaped(description) + "\" src=\"data:image/svg+xml;base64," +
               xtl::base64encode(svg) +
               "\"/></div>\n"
               "<script>\n"
               "(function () {\n"
               "    const id = \"" +
               id +
               "\";\n"
               "    const figure = " +
               json +
               ";\n"
               "    const url = \"" +
               PLOTLY_URL +
               "\";\n"
               "    const integrity = \"" +
               PLOTLY_INTEGRITY + "\";\n" + R"js(
    // loaded once, even if there are many plots
    window.yacasPlotly = window.yacasPlotly || new Promise(function (resolve, reject) {
        if (window.Plotly) {
            resolve(window.Plotly);
        } else if (typeof window.define === "function" && window.define.amd) {
            // with RequireJS, e.g. in the output of nbconvert, plotly.js
            // does not define window.Plotly
            window.require([url], resolve, reject);
        } else {
            const script = document.createElement("script");
            script.src = url;
            script.integrity = integrity;
            script.crossOrigin = "anonymous";
            script.onload = function () { resolve(window.Plotly); };
            script.onerror = reject;
            document.head.appendChild(script);
        }
    });

    // the output may be added to the page only after the script is run
    function show(Plotly, attempts) {
        const target = document.getElementById(id);
        if (target) {
            target.textContent = "";
            target.style.height = "420px";
            Plotly.newPlot(target, figure.data, figure.layout, figure.config);
        } else if (attempts > 0) {
            setTimeout(show, 100, Plotly, attempts - 1);
        }
    }

    window.yacasPlotly.then(function (Plotly) {
        show(Plotly, 50);
    }, function () {
        // leave the static image, let the next plot try again
        window.yacasPlotly = undefined;
    });
})();
</script>
)js";
    }
}

nl::json plot_mime_bundle(const LispPtr& result, LispEnvironment& env)
{
    const auto expression = elements(result);

    if (expression.size() != 3 || !expression[0]->String())
        return nullptr;

    const std::string& head = *expression[0]->String();
    const bool is_2d = head == "Xeus'Plot2D'Data";

    if (!is_2d && head != "Xeus'Plot3DS'Data")
        return nullptr;

    const Plot plot = read_plot(
        expression[1], expression[2], is_2d ? 2 : 3, env.Precision());

    std::string description = is_2d ? "Plot2D: " : "Plot3DS: ";
    for (const Function& f : plot.functions)
        description += (&f != &plot.functions.front() ? ", " : "") + f.label;

    nl::json figure;
    std::string svg;

    if (is_2d) {
        figure = plotly_figure_2d(plot);
        svg = svg_plot_2d(plot);
    } else {
        std::vector<Surface> surfaces;
        for (const Function& f : plot.functions)
            surfaces.push_back(
                SurfaceBuilder(f.points, plot.x_squares, plot.y_squares)
                    .surface());

        figure = plotly_figure_3d(plot, surfaces);
        svg = svg_plot_3d(plot, surfaces);
    }

    return {{"application/vnd.plotly.v1+json", figure},
            {"text/html", html_plot(figure, svg, description)},
            {"image/svg+xml", svg},
            {"text/plain", description}};
}
