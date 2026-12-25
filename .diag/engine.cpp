#include <emscripten.h>
#include <sstream>
#include <string>
#include "yacas/yacas.h"
#include "yacas/stackguard.h"
static std::ostringstream out;
static CYacas* y;
EM_JS(void, done, (const char* s), { Module.done(UTF8ToString(s)); });
extern "C" EMSCRIPTEN_KEEPALIVE void start() {
    CallLater([] {
        y = new CYacas(out);
        y->Evaluate("DefaultDirectory(\"/scripts/\");");
        y->Evaluate("Load(\"yacasinit.ys\");");
        done("started");
    });
}
extern "C" EMSCRIPTEN_KEEPALIVE void evaluate(const char* s) {
    CallLater([s] {
        out.str("");
        y->Evaluate(s);
        done((y->IsError() ? "ERR " + y->Error() : out.str() + "|" + y->Result()).c_str());
    });
}
