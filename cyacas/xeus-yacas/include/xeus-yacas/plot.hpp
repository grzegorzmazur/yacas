#ifndef XEUS_YACAS_PLOT_HPP
#define XEUS_YACAS_PLOT_HPP

#include <xeus/xjson.hpp>

#include "yacas/lispenvironment.h"

/// Yacas code which adds the backend "plotly" to Plot2D and Plot3DS and makes
/// it the default one. The backend only passes on the points and the options,
/// as Xeus'Plot2D'Data(values, options) or Xeus'Plot3DS'Data(values, options).
extern const char* const plotly_backend_definition;

/// If \p result comes from the backend "plotly", return a MIME bundle with
/// a Plotly figure, an HTML page showing the same figure and a static SVG
/// image. Otherwise return null.
nlohmann::json plot_mime_bundle(const LispPtr& result, LispEnvironment& env);

#endif
