#ifndef XEUS_YACAS_PLOT_HTML_HPP
#define XEUS_YACAS_PLOT_HTML_HPP

#include <string>

#include <xeus/xjson.hpp>

namespace plotting {
    /// HTML which shows a Plotly figure in frontends without support for
    /// Plotly. It shows \p svg until plotly.js is loaded, or permanently if
    /// that is not possible. \p description is the alternative text.
    std::string html_figure(const nlohmann::json& figure,
                            const std::string& svg,
                            const std::string& description);
}

#endif
