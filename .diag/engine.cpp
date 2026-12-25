#include <emscripten.h>
#include <sstream>
#include <string>
#include "yacas/yacas.h"
static std::ostringstream out;
static CYacas* y;
extern "C" {
EMSCRIPTEN_KEEPALIVE void start() {
    y = new CYacas(out);
    y->Evaluate("DefaultDirectory(\"/scripts/\");");
    y->Evaluate("Load(\"yacasinit.ys\");");
}
EMSCRIPTEN_KEEPALIVE const char* evaluate(const char* s) {
    static std::string r;
    out.str("");
    y->Evaluate(s);
    r = y->IsError() ? "ERR " + y->Error() : out.str() + "|" + y->Result();
    return r.c_str();
}
}
