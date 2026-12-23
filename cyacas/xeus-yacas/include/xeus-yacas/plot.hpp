#ifndef XEUS_YACAS_PLOT_HPP
#define XEUS_YACAS_PLOT_HPP

#include <string>

#include <xeus/xjson.hpp>

#include "yacas/lispenvironment.h"

/// Yacas code adding the backend "plotly" to Plot2D and Plot3DS and making it
/// the default one. The backend does not draw anything, it returns the points
/// and the options as Xeus'Plot2D'Data(values, options) or
/// Xeus'Plot3DS'Data(values, options).
extern const char* const plotly_backend_definition;

/// If \p result is a plot made by the backend "plotly", return a MIME bundle
/// showing it: an interactive Plotly figure, the same figure as HTML and
/// a static SVG image. Return null otherwise.
nlohmann::json plot_mime_bundle(const LispPtr& result, LispEnvironment& env);

#endif
