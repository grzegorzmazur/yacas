#include "yacas/lispatom.h"
#include "yacas/lispenvironment.h"
#include "yacas/lispeval.h"
#include "yacas/yacas.h"

#include <gtest/gtest.h>

#include <sstream>
#include <string>

namespace {
    // what Ctrl-C and the stop button do, at a known place of a calculation
    void Interrupt(LispEnvironment& env, int top)
    {
        env.stop_evaluation = true;
        env.iStack[top] = env.iTrue->Copy();
    }

    struct Session {
        std::ostringstream output;
        CYacas yacas{output};

        Session()
        {
            yacas.getDefEnv().getEnv().SetCommand(
                Interrupt,
                "Interrupt",
                0,
                YacasEvaluator::Function | YacasEvaluator::Fixed);
            yacas.Evaluate("DefaultDirectory(\"" SCRIPTS_PATH "\");");
            yacas.Evaluate("Load(\"yacasinit.ys\");");
        }

        std::string operator()(const std::string& expression)
        {
            yacas.Evaluate(expression);
            return yacas.IsError() ? yacas.Error() : yacas.Result();
        }
    };
}

TEST(Interrupt, stops_the_calculation)
{
    Session s;
    EXPECT_NE(s("[Interrupt(); 1+1;];").find("interrupted"), std::string::npos);
    EXPECT_EQ(s("1+1;"), "2;");
}

// TrapError caught it like an error, and the calculation went on (#887)
TEST(Interrupt, is_not_trapped)
{
    Session s;
    EXPECT_NE(s("TrapError([Interrupt(); 1+1;], 5);").find("interrupted"),
              std::string::npos);
    // in the handler
    EXPECT_NE(s("TrapError(Check(False,\"a\"), [Interrupt(); 1+1;]);")
                  .find("interrupted"),
              std::string::npos);
    // errors still are
    EXPECT_EQ(s("TrapError(Check(False,\"a\"), 5);"), "5;");
    EXPECT_EQ(s("1+1;"), "2;");
}
