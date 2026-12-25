// The kernel for JupyterLite, which runs in the browser.

#include <emscripten/bind.h>

#include <xeus/xembind.hpp>

#include "xeus-yacas/xeus-yacas.hpp"

namespace {
    YacasInterpreter* make_interpreter(emscripten::val /*argv*/)
    {
        // embedded into the program, see CMakeLists.txt
        return new YacasInterpreter("/share/yacas/scripts/");
    }
}

EMSCRIPTEN_BINDINGS(yacas)
{
    xeus::export_core();
    xeus::export_kernel<YacasInterpreter, make_interpreter>("xkernel");
}
