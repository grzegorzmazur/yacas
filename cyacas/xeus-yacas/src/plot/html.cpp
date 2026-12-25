#include "xeus-yacas/plot/html.hpp"

#include <format>

#include <xeus/xguid.hpp>
#include <xtl/xbase64.hpp>

#include "xeus-yacas/plot/text.hpp"

namespace nl = nlohmann;

namespace {
    // Version 2.10 or newer is needed: older ones fail on pages with MathJax 3
    // or 4, like those of JupyterLab. The hash is computed from the file in the
    // npm package, browsers refuse to run a file which does not match it.
    const char* const PLOTLY_URL = "https://cdn.jsdelivr.net/npm/"
                                   "plotly.js-dist-min@4.4.0/plotly.min.js";
    const char* const PLOTLY_HASH = "sha384-HCN1rBd9gj6OWLTZyn64U/kdmyhsL543"
                                    "FvHq0tXwzZb4Hv2bMo9XesO2ugMBEzW5";

    // Uses the constants id, figure, url and integrity, defined in
    // html_figure().
    const char* const SHOW_FIGURE = R"js(
    // all the plots in a notebook share one copy of plotly.js
    window.yacasPlotly = window.yacasPlotly || new Promise(function (resolve, reject) {
        if (window.Plotly) {
            resolve(window.Plotly);
        } else {
            const script = document.createElement("script");
            script.src = url;
            script.integrity = integrity;
            script.crossOrigin = "anonymous";
            script.onload = function () {
                // it is missing if the script has failed
                if (window.Plotly)
                    resolve(window.Plotly);
                else
                    reject();
            };
            script.onerror = reject;
            document.head.appendChild(script);
        }
    });

    // some frontends run the script before they add the output to the page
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
        // keep the static image, the next plot will try to load it again
        window.yacasPlotly = undefined;
    });
)js";
}

std::string plotting::html_figure(const nl::json& figure,
                                  const std::string& svg,
                                  const std::string& description)
{
    const std::string id =
        std::format("yacas-plot-{}", xeus::new_xguid().c_str());
    const std::string alt = replaced(escaped(description), "\"", "&quot;");
    // a label with </script> must not end the script
    const std::string json = replaced(figure.dump(), "<", "\\u003c");

    return std::format(
        R"html(<div id="{0}" style="width: 100%; min-height: 420px">
<img alt="{1}" src="data:image/svg+xml;base64,{2}"/>
</div>
<script>
(function () {{
    const id = "{0}";
    const figure = {3};
    const url = "{4}";
    const integrity = "{5}";
{6}}})();
</script>
)html",
        id,
        alt,
        xtl::base64encode(svg),
        json,
        PLOTLY_URL,
        PLOTLY_HASH,
        SHOW_FIGURE);
}
