#include "xeus-yacas/plot/plotly.hpp"

#include <algorithm>
#include <cstddef>
#include <string>

#include "xeus-yacas/plot/style.hpp"
#include "xeus-yacas/plot/text.hpp"

namespace nl = nlohmann;

using namespace plotting;

namespace {
    nl::json layout(const Plot& plot)
    {
        nl::json result{
            {"autosize", true},
            {"margin", {{"l", 16}, {"r", 16}, {"b", 16}, {"t", 48}}},
            {"paper_bgcolor", "#ffffff"},
            {"plot_bgcolor", "#ffffff"},
            {"font", {{"color", TEXT_COLOR}}}};

        const bool has_legend = plot.functions.size() != 1;
        result["showlegend"] = has_legend;

        if (has_legend)
            result["legend"] = {{"orientation", "h"},
                                {"x", 0},
                                {"y", 1.02},
                                {"yanchor", "bottom"}};
        else
            // on the left, because the buttons of Plotly are on the right
            result["title"] = {{"text", escaped(plot.functions.front().label)},
                               {"font", {{"size", 14}}},
                               {"x", 0},
                               {"xanchor", "left"},
                               {"pad", {{"l", 16}}}};

        return result;
    }

    nl::json axis(const std::string& title, const Range& range)
    {
        nl::json result{{"title", {{"text", escaped(title)}}},
                        {"gridcolor", GRID_COLOR},
                        {"zerolinecolor", AXIS_COLOR}};
        if (range.is_valid())
            result["range"] = {range.begin, range.end};
        return result;
    }

    nl::json figure(const nl::json& data, const nl::json& layout)
    {
        return {{"data", data},
                {"layout", layout},
                {"config", {{"responsive", true}}}};
    }

    // The k-th elements of points or triangles. NaN becomes null in JSON, which
    // makes a gap in a line.
    template <typename T>
    nl::json column(const std::vector<T>& rows, std::size_t k)
    {
        nl::json result = nl::json::array();
        for (const T& row : rows)
            result.push_back(row[k]);
        return result;
    }

    nl::json mesh(const Surface& surface, const std::string& label)
    {
        // without them Plotly would also cover the holes
        const auto ts = triangles(surface);

        // The surface is opaque, because Plotly may draw translucent ones in
        // a wrong order.
        return {{"type", "mesh3d"},
                {"name", escaped(label)},
                {"x", column(surface.vertices, 0)},
                {"y", column(surface.vertices, 1)},
                {"z", column(surface.vertices, 2)},
                {"i", column(ts, 0)},
                {"j", column(ts, 1)},
                {"k", column(ts, 2)},
                {"lighting",
                 {{"ambient", 0.9},
                  {"diffuse", 0.6},
                  {"specular", 0.05},
                  {"fresnel", 0}}}};
    }

    // color the surface by height
    void add_colorscale(nl::json& mesh, const Range& range)
    {
        mesh["intensity"] = mesh["z"];
        mesh["colorscale"] = {{0, hex(HEIGHT_COLORS[0])},
                              {0.5, hex(HEIGHT_COLORS[1])},
                              {1, hex(HEIGHT_COLORS[2])}};
        mesh["showscale"] = false;

        if (range.is_valid()) {
            mesh["cmin"] = std::min(range.begin, range.end);
            mesh["cmax"] = std::max(range.begin, range.end);
        }
    }

    // Plotly 1 does not show surfaces in the legend. An invisible point with
    // the same color and label takes the place of each.
    nl::json legend_entry(const std::string& label, const std::string& color)
    {
        const nl::json nothing = nl::json::array({nullptr});

        return {{"type", "scatter3d"},
                {"mode", "markers"},
                {"name", escaped(label)},
                {"marker", {{"color", color}, {"size", 8}}},
                {"x", nothing},
                {"y", nothing},
                {"z", nothing}};
    }

    nl::json camera()
    {
        // far enough for the names of the axes to fit
        const double distance = 2.4;
        const Point direction = view_direction();

        return {{"eye",
                 {{"x", distance * direction[0]},
                  {"y", distance * direction[1]},
                  {"z", distance * direction[2]}}},
                {"center", {{"x", 0}, {"y", 0}, {"z", -0.1}}}};
    }
}

nl::json plotting::plotly_curves(const Plot& plot)
{
    nl::json data = nl::json::array();

    for (std::size_t n = 0; n < plot.functions.size(); ++n) {
        const Function& f = plot.functions[n];

        data.push_back({{"type", "scatter"},
                        {"mode", "lines"},
                        {"name", escaped(f.label)},
                        {"line",
                         {{"color", hex(function_color(n))},
                          {"width", 2},
                          {"dash", function_dash(n).plotly}}},
                        {"x", column(f.points, 0)},
                        {"y", column(f.points, 1)}});
    }

    nl::json x_axis = axis(plot.x_name, plot.x_range);
    x_axis["automargin"] = true;
    nl::json y_axis = axis("", plot.value_range);
    y_axis["automargin"] = true;

    nl::json plot_layout = layout(plot);
    plot_layout["hovermode"] = "x";
    plot_layout["xaxis"] = x_axis;
    plot_layout["yaxis"] = y_axis;

    return figure(data, plot_layout);
}

nl::json plotting::plotly_surfaces(const Plot& plot,
                                   const std::vector<Surface>& surfaces)
{
    nl::json data = nl::json::array();

    for (std::size_t n = 0; n < surfaces.size(); ++n) {
        const std::string& label = plot.functions[n].label;
        nl::json trace = mesh(surfaces[n], label);

        if (surfaces.size() == 1) {
            add_colorscale(trace, plot.value_range);
            data.push_back(trace);
        } else {
            const std::string color = hex(function_color(n));
            trace["color"] = color;
            data.push_back(trace);
            data.push_back(legend_entry(label, color));
        }
    }

    nl::json plot_layout = layout(plot);
    plot_layout["scene"] = {{"aspectmode", "cube"},
                            {"camera", camera()},
                            {"xaxis", axis(plot.x_name, plot.x_range)},
                            {"yaxis", axis(plot.y_name, {})},
                            {"zaxis", axis("", plot.value_range)}};

    return figure(data, plot_layout);
}
