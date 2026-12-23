#ifndef XEUS_YACAS_PLOT_DATA_HPP
#define XEUS_YACAS_PLOT_DATA_HPP

#include <array>
#include <cmath>
#include <string>
#include <vector>

namespace plotting {
    /// Point of a curve (x, y, 0) or of a surface (x, y, z). A coordinate which
    /// is infinite or undefined is stored as NaN.
    using Point = std::array<double, 3>;

    struct Function {
        std::string label;
        std::vector<Point> points;
    };

    /// Range of an axis. May be reversed, with begin > end.
    struct Range {
        double begin = 0;
        double end = 0;

        /// False for an empty range, which means that the user gave none.
        bool is_valid() const
        {
            return std::isfinite(begin) && std::isfinite(end) && begin != end;
        }

        /// Position of \p v in the range: 0 at the beginning, 1 at the end.
        double position(double v) const
        {
            // halved, because the difference of huge numbers could overflow
            return (v / 2 - begin / 2) / (end / 2 - begin / 2);
        }
    };

    /// Everything Plot2D or Plot3DS passes to its backend.
    struct Plot {
        std::vector<Function> functions;
        std::string x_name;
        std::string y_name;
        Range x_range;
        /// yrange of Plot2D, zrange of Plot3DS
        Range value_range;
        /// size of the grid Plot3DS starts from, before it adds more points
        int x_squares = 1;
        int y_squares = 1;
    };
}

#endif
