#include <emscripten.h>
#include <emscripten/stack.h>
#include <exception>
#include <sstream>
#include <string>
#include "yacas/yacas.h"
#include "yacas/stackguard.h"
static std::ostringstream out;
static CYacas* y;
static std::uintptr_t segment = 0;

EM_ASYNC_JS(void, new_stack, (void* p), {
    await null;
    await wasmExports.run_on_new_stack(p);
});

namespace {
    struct Call {
        const std::function<void()>& f;
        std::exception_ptr error;
    };
}
extern "C" EMSCRIPTEN_KEEPALIVE void run_on_new_stack(void* p)
{
    Call& c = *static_cast<Call*>(p);
    const auto old = stackguard_detail::segment_limit;
    stackguard_detail::segment_limit = emscripten_stack_get_current() - segment;
    try { c.f(); } catch (...) { c.error = std::current_exception(); }
    stackguard_detail::segment_limit = old;
}
namespace stackguard_detail {
    std::uintptr_t segment_limit = 0;
    int switches = 0;
    void OnNewStack(const std::function<void()>& f)
    {
        ++switches;
        Call c{f, nullptr};
        new_stack(&c);
        if (c.error) std::rethrow_exception(c.error);
    }
}
extern "C" {
EMSCRIPTEN_KEEPALIVE void set_segment(int n, int limit) { segment = n; if (n) stackguard_detail::stack_limit = emscripten_stack_get_end() + limit; }
EMSCRIPTEN_KEEPALIVE int get_switches() { return stackguard_detail::switches; }
// these two are started on a new stack
EMSCRIPTEN_KEEPALIVE void start() {
    if (segment) stackguard_detail::segment_limit = emscripten_stack_get_current() - segment;
    y = new CYacas(out);
    y->Evaluate("DefaultDirectory(\"/scripts/\");");
    y->Evaluate("Load(\"yacasinit.ys\");");
    stackguard_detail::segment_limit = 0;
}
EMSCRIPTEN_KEEPALIVE const char* evaluate(const char* s) {
    static std::string r;
    if (segment) stackguard_detail::segment_limit = emscripten_stack_get_current() - segment;
    out.str("");
    y->Evaluate(s);
    r = y->IsError() ? "ERR " + y->Error() : out.str() + "|" + y->Result();
    stackguard_detail::segment_limit = 0;
    return r.c_str();
}
}
