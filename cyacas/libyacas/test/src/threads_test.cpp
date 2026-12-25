#include "yacas/yacas.h"

#include <gtest/gtest.h>

#include <memory>
#include <sstream>
#include <string>
#include <thread>
#include <vector>

namespace {
    struct Session {
        std::ostringstream output;
        CYacas yacas{output};

        Session()
        {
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

// The memory pool of the atoms and lists was shared by all sessions, without
// locking.
TEST(Threads, sessions_are_independent)
{
    const std::vector<std::string> expressions = {
        "TeXForm(Hold(Sin(x)^2/(1+x)));",
        "Expand((1+x)^20);",
        "D(x) Sin(x)^3*Exp(x^2)/x;",
        "Simplify((x^2-1)/(x-1));"};

    // Sessions are created here, used in other threads, and deleted in this
    // or in the other thread.
    for (int round = 0; round < 2; ++round) {
        std::vector<std::string> expected;
        std::vector<std::string> results(expressions.size());
        std::vector<std::unique_ptr<Session>> sessions;
        std::vector<std::thread> threads;

        for (const std::string& e : expressions) {
            expected.push_back(Session()(e));
            sessions.push_back(std::make_unique<Session>());
        }

        for (std::size_t i = 0; i < expressions.size(); ++i)
            threads.emplace_back([&, i] {
                for (int k = 0; k < 15; ++k)
                    results[i] = (*sessions[i])(expressions[i]);
                if (i % 2)
                    sessions[i].reset();
            });

        for (std::thread& t : threads)
            t.join();

        EXPECT_EQ(results, expected);
    }
}
