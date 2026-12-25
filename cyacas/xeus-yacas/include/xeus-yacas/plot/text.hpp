#ifndef XEUS_YACAS_PLOT_TEXT_HPP
#define XEUS_YACAS_PLOT_TEXT_HPP

#include <string>
#include <string_view>

namespace plotting {
    /// \p s with each \p from replaced with \p to.
    std::string
    replaced(std::string s, std::string_view from, std::string_view to);

    /// \p s as text of an SVG or HTML element. Labels in Plotly need it too, as
    /// it interprets some HTML tags and entities.
    std::string escaped(std::string s);
}

#endif
