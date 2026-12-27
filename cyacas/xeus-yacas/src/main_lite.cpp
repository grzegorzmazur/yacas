// The kernel for JupyterLite, which runs in the browser.
//
// Workers in Safari have only 512 kB of stack, which is too little for ordinary
// calculations (#709). So when an evaluation has used a part of the stack, it is
// suspended (with JavaScript Promise Integration), which takes it off the stack,
// and the next one starts on the empty stack.

#include <algorithm>
#include <cstdint>
#include <exception>
#include <functional>
#include <memory>
#include <utility>

#include <emscripten.h>
#include <emscripten/bind.h>
#include <emscripten/stack.h>

#include <xeus/xembind.hpp>

#include "xeus-yacas/xeus-yacas.hpp"
#include "yacas/lispeval.h"
#include "yacas/stackguard.h"

// Suspends the caller until run_suspended(call) has finished.
EM_ASYNC_JS(void, suspend, (void* call), {
    await null;
    await _run_suspended(call);
});

// Calls run_queued(call) after the caller has returned to the browser and the
// calls before this one have finished.
EM_JS(void, enqueue, (void* call), {
    Module.queue = Promise.resolve(Module.queue)
        .then(() => _run_queued(call))
        .catch((error) => console.error(error));
});

namespace {
    // These sizes are for the stack seen by the program. The one of the browser
    // grows with it, but up to 16 times as fast in Safari.

    // How much evaluations use before the next one gets an empty stack. Safari
    // sometimes runs out of stack with 32 kB.
    constexpr std::uintptr_t evaluation_size = 16 * 1024;

    // How much can be used before CheckStack() gives up. This limits functions
    // which recurse without evaluating, like the printers. Safari runs out of
    // stack with 64 kB when it prints deeply nested expressions.
    constexpr std::uintptr_t recursion_size = 40 * 1024;

    // What is left unused of the memory for all the stacks (STACK_SIZE).
    constexpr std::uintptr_t margin = 32 * 1024;

    // where the stack was empty
    std::uintptr_t stack_start = 0;

    struct Call {
        std::function<void()> function;
        std::exception_ptr error;

        // Has to be called on an empty stack.
        void run()
        {
            using stackguard_detail::stack_limit;

            const auto sp = emscripten_stack_get_current();
            const auto previous_start = std::exchange(stack_start, sp);
            const auto previous_limit = std::exchange(
                stack_limit,
                std::max(sp - recursion_size, emscripten_stack_get_end() + margin));

            // exceptions don't pass from one stack to another by themselves
            try {
                function();
            } catch (...) {
                error = std::current_exception();
            }

            stack_start = previous_start;
            stack_limit = previous_limit;
        }
    };

    class Evaluator final : public BasicEvaluator {
    public:
        void Eval(LispEnvironment& env, LispPtr& result, LispPtr& expression) override
        {
            // atoms need no stack
            if (stack_start - emscripten_stack_get_current() < evaluation_size ||
                !expression->SubList()) {
                BasicEvaluator::Eval(env, result, expression);
                return;
            }

            Call call{[&] { BasicEvaluator::Eval(env, result, expression); }, nullptr};
            suspend(&call);
            if (call.error)
                std::rethrow_exception(call.error);
        }
    };

    // Only functions which are started with enqueue() can be suspended.
    class LiteInterpreter final : public YacasInterpreter {
    public:
        // the scripts are embedded into the program, see CMakeLists.txt
        LiteInterpreter() : YacasInterpreter("/share/yacas/scripts/")
        {
            LispEnvironment& env = yacas().getDefEnv().getEnv();
            delete std::exchange(env.iEvaluator, new Evaluator);
        }

    private:
        void configure_impl() override
        {
            start([this] { YacasInterpreter::configure_impl(); });
        }

        void execute_request_impl(send_reply_callback cb,
                                  int execution_counter,
                                  const std::string& code,
                                  xeus::execute_request_config config,
                                  nl::json user_expressions) override
        {
            start([=, this] {
                YacasInterpreter::execute_request_impl(
                    cb, execution_counter, code, config, user_expressions);
            });
        }

        static void start(std::function<void()> function)
        {
            enqueue(std::make_unique<Call>(std::move(function)).release());
        }
    };

    LiteInterpreter* make_interpreter(emscripten::val /*argv*/)
    {
        // xeus takes the ownership
        return std::make_unique<LiteInterpreter>().release();
    }
}

// These two have to be in JSPI_EXPORTS, see CMakeLists.txt.

extern "C" EMSCRIPTEN_KEEPALIVE void run_suspended(void* call)
{
    static_cast<Call*>(call)->run();
}

extern "C" EMSCRIPTEN_KEEPALIVE void run_queued(void* pointer)
{
    const std::unique_ptr<Call> call(static_cast<Call*>(pointer));
    call->run();
    if (call->error)
        std::rethrow_exception(call->error);
}

EMSCRIPTEN_BINDINGS(yacas)
{
    xeus::export_core();
    xeus::export_kernel<LiteInterpreter, make_interpreter>("xkernel");
}
