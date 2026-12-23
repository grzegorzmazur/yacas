#include "xeus-yacas/plot/svg.hpp"

#include <algorithm>
#include <array>
#include <cmath>
#include <cstddef>
#include <format>

#include "xeus-yacas/plot/canvas.hpp"
#include "xeus-yacas/plot/style.hpp"

using namespace plotting;

// The plot is scaled to a cube with sides of length 1 and the center in the
// origin. It is seen from above, from the side of the greatest x and the
// smallest y. The grid is drawn on the floor of the cube and on the two walls
// behind the surfaces.

namespace {
    // half of the side of the cube
    const double H = 0.5;

    using Polygon = std::vector<Point>;

    double dot(const Point& p, const Point& q)
    {
        return p[0] * q[0] + p[1] * q[1] + p[2] * q[2];
    }

    // projects the cube on the image
    class Camera {
    public:
        // center is where the center of the cube is drawn
        explicit Camera(Pixel center) :
            m_center(center), m_front(view_direction())
        {
            const double r = std::hypot(m_front[0], m_front[1]);
            m_right = {-m_front[1] / r, m_front[0] / r, 0};
            m_up = {-m_front[2] * m_right[1], m_front[2] * m_right[0], r};
        }

        Pixel pixel(const Point& p) const
        {
            const double scale = 260;
            return {m_center.x + scale * dot(p, m_right),
                    m_center.y - scale * dot(p, m_up)};
        }

        // greater for the points closer to the observer
        double closeness(const Point& p) const { return dot(p, m_front); }

    private:
        Pixel m_center;
        // directions to the observer, to the right and up on the image
        Point m_front;
        Point m_right;
        Point m_up;
    };

    // Draws points given in the coordinates of the cube.
    struct Scene {
        Canvas& canvas;
        Camera camera;
        std::array<Range, 3> ranges;

        void line(const Point& p, const Point& q, const char* color) const
        {
            canvas.line(camera.pixel(p), camera.pixel(q), color);
        }

        void text(const Point& p,
                  Pixel offset,
                  const char* anchor,
                  const char* color,
                  const std::string& text) const
        {
            const Pixel q = camera.pixel(p);
            canvas.text({q.x + offset.x, q.y + offset.y}, anchor, color, text);
        }
    };

    // How the ticks of an axis are drawn. Each has a grid line, which starts at
    // the label, bends where it reaches a wall and goes on to the other side of
    // the cube. The coordinate along the axis is set for each tick by at().
    struct TickStyle {
        Point label;
        Point bend;
        Point end;
        // position of the text of the label relative to the point
        Pixel offset;
        const char* anchor;
    };

    const std::array<TickStyle, 3> TICK_STYLES{
        {{{0, -H, -H}, {0, H, -H}, {0, H, H}, {-4, 16}, "end"},
         {{H, 0, -H}, {-H, 0, -H}, {-H, 0, H}, {8, 10}, "start"},
         {{-H, -H, 0}, {-H, H, 0}, {H, H, 0}, {-8, 4}, "end"}}};

    // p moved along the k-th axis to the value v
    Point at(Point p, std::size_t k, double v, const Scene& scene)
    {
        p[k] = scene.ranges[k].position(v) - H;
        return p;
    }

    void draw_grid(const Scene& scene)
    {
        for (std::size_t k = 0; k < 3; ++k) {
            const TickStyle& style = TICK_STYLES[k];

            for (const Tick& t : ticks(scene.ranges[k])) {
                const Point bend = at(style.bend, k, t.value, scene);
                scene.line(
                    bend, at(style.label, k, t.value, scene), GRID_COLOR);
                scene.line(bend, at(style.end, k, t.value, scene), GRID_COLOR);
            }
        }
    }

    void draw_axes(const Scene& scene, const Plot& plot)
    {
        for (std::size_t k = 0; k < 3; ++k) {
            const TickStyle& style = TICK_STYLES[k];

            for (const Tick& t : ticks(scene.ranges[k]))
                scene.text(at(style.label, k, t.value, scene),
                           style.offset,
                           style.anchor,
                           LABEL_COLOR,
                           t.label);
        }

        scene.line({-H, -H, -H}, {H, -H, -H}, AXIS_COLOR);
        scene.line({H, -H, -H}, {H, H, -H}, AXIS_COLOR);
        scene.line({-H, -H, -H}, {-H, -H, H}, AXIS_COLOR);

        scene.text({0, -H, -H},
                   {-24, 44},
                   "end",
                   TEXT_COLOR,
                   shortened(plot.x_name, 20));
        scene.text({H, 0, -H},
                   {44, 36},
                   "start",
                   TEXT_COLOR,
                   shortened(plot.y_name, 20));
    }

    // a cell of the surface, scaled to the cube
    Polygon scaled(const Surface& surface,
                   const std::vector<std::size_t>& cell,
                   const std::array<Range, 3>& ranges)
    {
        Polygon result;
        for (const std::size_t vertex : cell) {
            Point p = surface.vertices[vertex];
            for (std::size_t k = 0; k < 3; ++k)
                p[k] = ranges[k].position(p[k]) - H;
            result.push_back(p);
        }
        return result;
    }

    Point between(const Point& p, const Point& q, double t)
    {
        Point result;
        for (std::size_t k = 0; k < 3; ++k)
            result[k] = p[k] + t * (q[k] - p[k]);
        return result;
    }

    // The part of the polygon which is below the top of the cube if side is 1,
    // or above its bottom if side is -1.
    Polygon clipped(const Polygon& polygon, int side)
    {
        Polygon result;

        for (std::size_t i = 0; i < polygon.size(); ++i) {
            const Point& p = polygon[i];
            const Point& q = polygon[(i + 1) % polygon.size()];
            // distances from the top or the bottom, negative outside
            const double dp = H - side * p[2];
            const double dq = H - side * q[2];

            if (dp >= 0)
                result.push_back(p);
            if ((dp >= 0) != (dq >= 0))
                result.push_back(between(p, q, dp / (dp - dq)));
        }

        return result;
    }

    Point center(const Polygon& polygon)
    {
        Point result{};
        for (const Point& p : polygon)
            for (std::size_t k = 0; k < 3; ++k)
                result[k] += p[k] / polygon.size();
        return result;
    }

    // Newell's method, which works also if the polygon is not flat
    Point normal(const Polygon& polygon)
    {
        Point result{};
        for (std::size_t i = 0; i < polygon.size(); ++i) {
            const Point& p = polygon[i];
            const Point& q = polygon[(i + 1) % polygon.size()];
            result[0] += (p[1] - q[1]) * (p[2] + q[2]);
            result[1] += (p[2] - q[2]) * (p[0] + q[0]);
            result[2] += (p[0] - q[0]) * (p[1] + q[1]);
        }
        return result;
    }

    // position is 0 at the bottom of the plot and 1 at the top
    Color height_color(double position)
    {
        const double p = 2 * std::clamp(position, 0., 1.);
        const std::size_t n = p < 1 ? 0 : 1;
        const Color& a = HEIGHT_COLORS[n];
        const Color& b = HEIGHT_COLORS[n + 1];
        const double t = p - n;

        return {a.red + (b.red - a.red) * t,
                a.green + (b.green - a.green) * t,
                a.blue + (b.blue - a.blue) * t};
    }

    // the color of a polygon lit from above
    Color shaded(const Color& color, const Polygon& polygon)
    {
        const Point n = normal(polygon);
        const double length = std::hypot(n[0], n[1], n[2]);
        const double light = length > 0 ? std::abs(n[2]) / length : 1;
        const double brightness = 0.65 + 0.35 * light;

        return {brightness * color.red,
                brightness * color.green,
                brightness * color.blue};
    }

    struct Face {
        Polygon polygon;
        Color color;
        double closeness;
    };

    // the visible parts of the surfaces, starting with the farthest ones
    std::vector<Face> faces(const std::vector<Surface>& surfaces,
                            const Scene& scene)
    {
        std::vector<Face> result;

        for (std::size_t n = 0; n < surfaces.size(); ++n)
            for (const auto& cell : surfaces[n].cells) {
                const Polygon polygon = clipped(
                    clipped(scaled(surfaces[n], cell, scene.ranges), 1), -1);

                if (polygon.size() < 3)
                    continue;

                const Point c = center(polygon);
                // many surfaces are told apart by colors, so shading has to
                // show their shape
                const Color color = surfaces.size() == 1
                                        ? height_color(c[2] + H)
                                        : shaded(function_color(n), polygon);

                result.push_back({polygon, color, scene.camera.closeness(c)});
            }

        std::ranges::stable_sort(result, {}, &Face::closeness);

        return result;
    }

    void draw_surfaces(const Scene& scene, const std::vector<Surface>& surfaces)
    {
        scene.canvas.add(R"(<g stroke="#ffffff" stroke-width="0.5" )"
                         R"(stroke-linejoin="round">)");

        for (const Face& face : faces(surfaces, scene)) {
            std::string points;
            for (const Point& p : face.polygon) {
                const Pixel q = scene.camera.pixel(p);
                points += std::format(
                    "{}{:.1f},{:.1f}", points.empty() ? "" : " ", q.x, q.y);
            }

            scene.canvas.add(
                R"(<polygon fill="{}" points="{}"/>)", hex(face.color), points);
        }

        scene.canvas.add("</g>");
    }

    // the range of the k-th axis
    Range scene_range(const Range& given,
                      const std::vector<Surface>& surfaces,
                      std::size_t k)
    {
        std::vector<double> values;
        for (const Surface& s : surfaces)
            for (const Point& p : s.vertices)
                values.push_back(p[k]);
        return axis_range(given, values, 0);
    }
}

std::string plotting::svg_surfaces(const Plot& plot,
                                   const std::vector<Surface>& surfaces)
{
    Canvas canvas;

    const double top = draw_header(canvas, plot, LegendKey::box);
    const Scene scene{canvas,
                      Camera({IMAGE_WIDTH / 2, top + 190}),
                      {scene_range(plot.x_range, surfaces, 0),
                       scene_range({}, surfaces, 1),
                       scene_range(plot.value_range, surfaces, 2)}};

    draw_grid(scene);
    draw_surfaces(scene, surfaces);
    draw_axes(scene, plot);

    return canvas.svg(top + 420);
}
