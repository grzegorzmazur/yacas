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

// The Rubi engine kept the state of each session (rules, remembered results,
// step tracking) in maps shared by all sessions, by the address of the
// session's environment, without locking (#783).
TEST(Threads, rubi_sessions_are_independent)
{
    const std::vector<std::string> expressions = {
        "Integrate(x) Sec(x)^3;", "Integrate(x) x*ArcTan(x);", "Integrate(x) 1/(1+x^4);",
        "Integrate(x) Sqrt(1+x)/x;"};
    const std::size_t n = expressions.size();

    std::vector<std::string> expected;
    for (const std::string& e : expressions)
        expected.push_back(Session()(e));

    std::vector<std::unique_ptr<Session>> sessions;
    for (std::size_t i = 0; i < n; ++i)
        sessions.push_back(std::make_unique<Session>());

    // each session integrates all of them, starting with a different one
    std::vector<std::vector<std::string>> results(n, std::vector<std::string>(n));
    std::vector<std::thread> threads;
    for (std::size_t i = 0; i < n; ++i)
        threads.emplace_back([&, i] {
            for (std::size_t k = 0; k < n; ++k) {
                const std::size_t j = (i + k) % n;
                results[i][j] = (*sessions[i])(expressions[j]);
            }
        });
    for (std::thread& t : threads)
        t.join();

    for (std::size_t i = 0; i < n; ++i)
        EXPECT_EQ(results[i], expected);
}

// The engine's state of a session that has ended doesn't reach a session
// made later at the same address (#783).
TEST(Threads, rubi_state_goes_with_the_session)
{
    for (int round = 0; round < 3; ++round) {
        Session s;
        EXPECT_EQ(s("RubiWork();"), "0;");
        EXPECT_EQ(s("RubiRuleCount(g);"), "0;");
        EXPECT_EQ(s("RubiDefineRules(\"RubiRule[1, \\\"g\\\", g[Pattern[x, Blank[]]], List[x, x]]\");"), "1;");
        EXPECT_EQ(s("RubiEvaluate(RubiFromFullForm(\"g[2]\"));"), "{2,2};");
        EXPECT_NE(s("RubiWork();"), "0;");
    }
}
