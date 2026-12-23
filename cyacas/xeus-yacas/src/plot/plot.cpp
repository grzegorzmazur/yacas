#include "xeus-yacas/plot.hpp"

#include <cmath>
#include <cstddef>
#include <functional>
#include <limits>
#include <map>
#include <string_view>
#include <utility>
#include <vector>

#include "xeus-yacas/plot/data.hpp"
#include "xeus-yacas/plot/html.hpp"
#include "xeus-yacas/plot/plotly.hpp"
#include "xeus-yacas/plot/surface.hpp"
#include "xeus-yacas/plot/svg.hpp"

#include "yacas/lispatom.h"

namespace nl = nlohmann;

using namespace plotting;

const char* const plotly_backend_definition = R"ys([
    // the definitions are loaded at the first use, and only then can be changed
    Plot2D'outputs();
    Plot3DS'outputs();

    // the ends of a range given as an option can be expressions, such as Pi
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
    // Name of the called function, empty if the expression is not a call.
    std::string_view called_function(LispObject* expression)
    {
        if (!expression || !expression->SubList())
            return {};

        LispObject* head = LispIterator(*expression->SubList()).getObj();
        if (!head || !head->String())
            return {};

        return *head->String();
    }

    // Arguments of a function call. A list is a call of List, so these are also
    // the elements of a list.
    std::vector<LispObject*> arguments(LispObject* expression)
    {
        std::vector<LispObject*> result;

        if (!expression || !expression->SubList())
            return result;

        LispIterator i(*expression->SubList());
        if (!i.getObj())
            return result;

        for (++i; i.getObj(); ++i)
            result.push_back(i.getObj());

        return result;
    }

    // NaN if the expression is not a finite number
    double number(LispObject* expression, int precision)
    {
        const double nan = std::numeric_limits<double>::quiet_NaN();

        if (!expression)
            return nan;

        const BigNumber* n = expression->Number(precision);
        if (!n)
            return nan;

        // numbers too big for double are converted to the biggest one
        const double d = n->Double();
        return std::abs(d) < std::numeric_limits<double>::max() ? d : nan;
    }

    // contents of a string, empty if the expression is not one
    std::string text(LispObject* expression)
    {
        if (!expression || !expression->String())
            return "";

        std::string_view s = *expression->String();

        if (s.size() >= 2 && s.front() == '"' && s.back() == '"')
            s = s.substr(1, s.size() - 2);

        // Write(), which makes the labels, puts a space in front of some
        while (s.starts_with(' '))
            s.remove_prefix(1);

        return std::string(s);
    }

    // The options of Plot2D or Plot3DS, a list of pairs {name, value}.
    class Options {
    public:
        Options(LispObject* options, int precision) : m_precision(precision)
        {
            for (LispObject* option : arguments(options)) {
                const auto pair = arguments(option);
                if (pair.size() == 2)
                    m_values[text(pair[0])] = pair[1];
            }
        }

        // name of a variable
        std::string name(std::string_view option, const char* fallback) const
        {
            const std::string s = text(value(option));
            // yacas makes up a name starting with $ if there is no variable
            return s.empty() || s.starts_with('$') ? fallback : s;
        }

        std::vector<std::string> labels(std::string_view option) const
        {
            std::vector<std::string> result;
            for (LispObject* label : arguments(value(option)))
                result.push_back(text(label));
            return result;
        }

        Range range(std::string_view option) const
        {
            const auto ends = arguments(value(option));
            if (ends.size() != 2)
                return {};
            return {number(ends[0], m_precision), number(ends[1], m_precision)};
        }

        // size of the grid along one axis
        int squares(std::string_view option) const
        {
            const double n = number(value(option), m_precision);
            return n >= 1 && n < 1e6 ? static_cast<int>(n) : 1;
        }

    private:
        LispObject* value(std::string_view option) const
        {
            const auto i = m_values.find(option);
            return i != m_values.end() ? i->second : nullptr;
        }

        std::map<std::string, LispObject*, std::less<>> m_values;
        int m_precision;
    };

    // points is a list of lists of coordinates
    std::vector<Point>
    read_points(LispObject* points, std::size_t dimension, int precision)
    {
        std::vector<Point> result;

        for (LispObject* point : arguments(points)) {
            const auto coordinates = arguments(point);
            if (coordinates.size() != dimension)
                continue;

            Point p{};
            for (std::size_t k = 0; k < dimension; ++k)
                p[k] = number(coordinates[k], precision);
            result.push_back(p);
        }

        return result;
    }

    // values is a list with a list of points for each function
    Plot read_plot(LispObject* values,
                   const Options& options,
                   std::size_t dimension,
                   int precision)
    {
        Plot plot;

        plot.x_name = options.name("xname", "x");
        plot.y_name = options.name("yname", "y");
        plot.x_range = options.range("xrange");
        plot.value_range = options.range(dimension == 2 ? "yrange" : "zrange");
        plot.x_squares = options.squares("xpoints");
        plot.y_squares = options.squares("ypoints");

        for (LispObject* points : arguments(values))
            plot.functions.emplace_back(
                "", read_points(points, dimension, precision));

        const auto labels = options.labels(dimension == 2 ? "yname" : "zname");
        for (std::size_t n = 0; n < plot.functions.size() && n < labels.size();
             ++n)
            plot.functions[n].label = labels[n];

        return plot;
    }

    // the plot as text
    std::string description(const Plot& plot, const std::string& command)
    {
        std::string labels;
        for (const Function& f : plot.functions)
            labels += (labels.empty() ? "" : ", ") + f.label;
        return command + ": " + labels;
    }

    nl::json mime_bundle(const nl::json& figure,
                         const std::string& svg,
                         const std::string& description)
    {
        return {{"application/vnd.plotly.v1+json", figure},
                {"text/html", html_figure(figure, svg, description)},
                {"image/svg+xml", svg},
                {"text/plain", description}};
    }
}

nl::json plot_mime_bundle(const LispPtr& result, LispEnvironment& env)
{
    const std::string_view function = called_function(result);
    const bool is_2d = function == "Xeus'Plot2D'Data";
    const bool is_3d = function == "Xeus'Plot3DS'Data";
    const auto args = arguments(result);

    if ((!is_2d && !is_3d) || args.size() != 2)
        return nullptr;

    const int precision = env.Precision();
    const Plot plot = read_plot(
        args[0], Options(args[1], precision), is_2d ? 2 : 3, precision);

    if (is_2d)
        return mime_bundle(
            plotly_curves(plot), svg_curves(plot), description(plot, "Plot2D"));

    std::vector<Surface> surfaces;
    for (const Function& f : plot.functions)
        surfaces.push_back(
            build_surface(f.points, plot.x_squares, plot.y_squares));

    return mime_bundle(plotly_surfaces(plot, surfaces),
                       svg_surfaces(plot, surfaces),
                       description(plot, "Plot3DS"));
}
