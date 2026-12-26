// The kernel for JupyterLite, which runs in the browser.

#include <memory>

#include <emscripten/bind.h>

#include <xeus/xembind.hpp>

#include "xeus-yacas/xeus-yacas.hpp"

namespace {
    YacasInterpreter* make_interpreter(emscripten::val /*argv*/)
    {
        // The scripts are embedded into the program, see CMakeLists.txt. xeus
        // takes the ownership of the interpreter.
        return std::make_unique<YacasInterpreter>("/share/yacas/scripts/").release();
    }
}

EMSCRIPTEN_BINDINGS(yacas)
{
    xeus::export_core();
    xeus::export_kernel<YacasInterpreter, make_interpreter>("xkernel");
}
