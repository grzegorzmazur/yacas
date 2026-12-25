#include "yacas/stackguard.h"
#include "yacas/lisperror.h"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <exception>
#include <functional>
#include <memory>
#include <utility>

#if defined(_WIN32)
#  ifndef WIN32_LEAN_AND_MEAN
#    define WIN32_LEAN_AND_MEAN
#  endif
#  ifndef NOMINMAX
#    define NOMINMAX
#  endif
#  include <windows.h>
#elif defined(__EMSCRIPTEN__)
#  include <emscripten.h>
#  include <emscripten/stack.h>
#elif defined(__APPLE__) || defined(__linux__) || defined(__FreeBSD__)
#  include <pthread.h>
#  if defined(__FreeBSD__)
#    include <pthread_np.h>
#  endif
#endif

#if defined(__EMSCRIPTEN__)
// Suspends the caller until yacas_run_suspended(call) has finished. It starts
// when the caller has left the stack of the browser.
EM_ASYNC_JS(void, yacas_suspend, (void* call), {
    await null;
    await _yacas_run_suspended(call);
});

EM_JS(void, yacas_add_to_queue, (void* call), {
    Module.yacasQueue = Promise.resolve(Module.yacasQueue)
        .then(() => _yacas_run_queued(call))
        .catch((error) => console.error(error));
});
#endif

namespace {
    // The part of the stack that is left unused: room for code that runs
    // between two checks, for unwinding and for handling the error. A
    // quarter of a megabyte, or an eighth of a smaller stack.
    constexpr std::size_t max_margin = 256 * 1024;

    // Returns the lowest address of the calling thread's stack, which grows
    // downwards on every supported platform, plus the margin, or 0 when the
    // bounds of the stack can't be found out.
    std::uintptr_t FindStackLimit([[maybe_unused]] std::uintptr_t aStackPointer)
    {
        std::uintptr_t low = 0;
        std::uintptr_t high = 0;

#if defined(_WIN32)
        MEMORY_BASIC_INFORMATION info;
        if (VirtualQuery(reinterpret_cast<LPCVOID>(aStackPointer), &info, sizeof info)) {
            low = reinterpret_cast<std::uintptr_t>(info.AllocationBase);
            high = reinterpret_cast<std::uintptr_t>(
                reinterpret_cast<NT_TIB*>(NtCurrentTeb())->StackBase);
        }
#elif defined(__EMSCRIPTEN__)
        low = emscripten_stack_get_end();
        high = emscripten_stack_get_base();
#elif defined(__APPLE__)
        const pthread_t self = pthread_self();
        high = reinterpret_cast<std::uintptr_t>(pthread_get_stackaddr_np(self));
        low = high - pthread_get_stacksize_np(self);
#elif defined(__linux__) || defined(__FreeBSD__)
        pthread_attr_t attr;
#  if defined(__FreeBSD__)
        const bool have_attr = pthread_attr_init(&attr) == 0 &&
                               pthread_attr_get_np(pthread_self(), &attr) == 0;
#  else
        const bool have_attr = pthread_getattr_np(pthread_self(), &attr) == 0;
#  endif
        if (have_attr) {
            void* addr = nullptr;
            std::size_t size = 0;
            if (pthread_attr_getstack(&attr, &addr, &size) == 0) {
                low = reinterpret_cast<std::uintptr_t>(addr);
                high = low + size;
            }
            pthread_attr_destroy(&attr);
        }
#endif

        if (low == 0 || high <= low)
            return 0;

        return low + std::min<std::uintptr_t>(max_margin, (high - low) / 8);
    }

#if defined(__EMSCRIPTEN__)
    // How much of the stack seen by the program is used before continuing on a
    // new stack of the browser. That one grows up to 16 times as fast in Safari,
    // where workers have only 512 kB: calculations failed in 2 of 12 runs with
    // 32 kB here, and in none with 24 kB.
    constexpr std::uintptr_t new_stack_size = 24 * 1024;

    // The limit for all the stacks of the browser together.
    std::uintptr_t last_limit = 0;

    struct SuspendedCall {
        const std::function<void()>& function;
        std::exception_ptr error;
    };

    // Calls aFunction, which has just got a new stack of the browser.
    void Run(const std::function<void()>& aFunction)
    {
        using stackguard_detail::stack_limit;

        const auto sp = emscripten_stack_get_current();
        if (last_limit == 0)
            last_limit = FindStackLimit(sp);

        const auto previous_limit = std::exchange(
            stack_limit, std::max(sp - new_stack_size, last_limit));
        try {
            aFunction();
        } catch (...) {
            stack_limit = previous_limit;
            throw;
        }
        stack_limit = previous_limit;
    }
#endif
}

namespace stackguard_detail {
    thread_local constinit std::uintptr_t stack_limit = UINTPTR_MAX;

#if defined(__EMSCRIPTEN__)
    bool Check(std::uintptr_t aStackPointer, std::uintptr_t aReserve)
    {
        // the first call in a program with main()
        if (stack_limit == UINTPTR_MAX) {
            last_limit = FindStackLimit(aStackPointer);
            stack_limit = std::max(aStackPointer - new_stack_size, last_limit);
            return false;
        }

        if (aStackPointer - aReserve < last_limit)
            throw LispErrStackExhausted();

        return true;
    }

    void CallOnNewStack(const std::function<void()>& aFunction)
    {
        SuspendedCall call{aFunction, nullptr};
        yacas_suspend(&call);
        if (call.error)
            std::rethrow_exception(call.error);
    }
#else
    bool Check(std::uintptr_t aStackPointer, std::uintptr_t)
    {
        if (stack_limit == UINTPTR_MAX) {
            stack_limit = FindStackLimit(aStackPointer);
            if (aStackPointer >= stack_limit)
                return false;
        }

        throw LispErrStackExhausted();
    }
#endif
}

#if defined(__EMSCRIPTEN__)
void CallLater(std::function<void()> aFunction)
{
    yacas_add_to_queue(
        std::make_unique<std::function<void()>>(std::move(aFunction)).release());
}

// The functions called from JavaScript above. They have to be in JSPI_EXPORTS
// in cyacas/CMakeLists.txt.
extern "C" EMSCRIPTEN_KEEPALIVE void yacas_run_suspended(void* aCall)
{
    auto& call = *static_cast<SuspendedCall*>(aCall);
    // exceptions don't pass from one stack to another by themselves
    try {
        Run(call.function);
    } catch (...) {
        call.error = std::current_exception();
    }
}

extern "C" EMSCRIPTEN_KEEPALIVE void yacas_run_queued(void* aFunction)
{
    const std::unique_ptr<std::function<void()>> function(
        static_cast<std::function<void()>*>(aFunction));
    Run(*function);
}
#endif
