#include "yacas/yacas.h"

#include <gtest/gtest.h>

#include <sstream>
#include <string>

namespace {
    const std::string message =
        "Error: Solve'Fails: cannot find all solutions of equation "
        "(x-1)*(x^5-x-1) for x\n";

    struct Session {
        std::ostringstream output;
        CYacas yacas{output};

        Session()
        {
            yacas.Evaluate("DefaultDirectory(\"" SCRIPTS_PATH "\");");
            yacas.Evaluate("Load(\"yacasinit.ys\");");
        }

        // what a command prints, followed by its result
        std::string operator()(const std::string& expression)
        {
            output.str("");
            yacas.Evaluate(expression);
            yacas.ReportErrors();
            return output.str() + yacas.Result();
        }
    };
}

// the errors of Assert() are printed once (#941)
TEST(Errors, are_reported_once)
{
    Session s;
    EXPECT_EQ(s("Solve((x-1)*(x^5-x-1),x)"), message + "{x==1};");
    EXPECT_EQ(s("1+1"), "2;");
    EXPECT_EQ(s("Solve((x-1)*(x^5-x-1),x)"), message + "{x==1};");
}

TEST(Errors, are_kept)
{
    Session s;
    s("Solve((x-1)*(x^5-x-1),x)");
    // the result of the calculation is still there, too
    EXPECT_EQ(s("%"), "{x==1};");
    EXPECT_EQ(s("IsError(\"Solve'Fails\")"), "True;");
    EXPECT_EQ(s("DumpErrors()"), message + "True;");
    EXPECT_EQ(s("IsError()"), "False;");
}

TEST(Errors, are_reported_after_an_error_that_stops_the_calculation)
{
    Session s;
    EXPECT_EQ(s("[Assert(\"a\",\"b\") False; Check(False,\"c\");]"),
              "Error: a: b\n");
    EXPECT_TRUE(s.yacas.IsError());
    EXPECT_EQ(s("1+1"), "2;");
}

TEST(Errors, need_the_library)
{
    std::ostringstream output;
    CYacas yacas(output);
    yacas.Evaluate("x");
    yacas.ReportErrors();
    EXPECT_EQ(yacas.Result(), "x;");
    EXPECT_EQ(output.str(), "");
}
