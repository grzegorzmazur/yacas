#include "yacas/stackguard.h"
#include "yacas/lisperror.h"

#include <algorithm>
#include <cstddef>
#include <cstdint>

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
// How deeply a function of JavaScript can call itself before the browser runs
// out of its own stack. A function in WebAssembly must not be used for this:
// after such an overflow in Safari, the program which was waiting for the result
// doesn't work correctly any more.
EM_JS(int, yacas_measure_stack, (), {
    let depth = 0;
    const recurse = () => {
        ++depth;
        recurse();
    };
    try {
        recurse();
    } catch (e) {
        // out of stack, as expected
    }
    return depth;
});
#endif

namespace {
#if defined(__EMSCRIPTEN__)
    // The depth which yacas_measure_stack() has to reach for the whole stack seen
    // by the program (STACK_SIZE in cyacas/CMakeLists.txt) to be usable. The
    // deepest recursion of the tests needs 520 kB of the stack of V8. Workers in
    // Chrome have 500 kB, where the depth is about 6400.
    constexpr int enough_depth = 9500;

    // The size which is used in any case. yacas needs 80 kB for its tests, and
    // this much is still safe in workers in Safari, which have 512 kB. The depth
    // says too little there, because functions take much more of the stack before
    // they are optimized.
    constexpr std::uintptr_t least_size = 96 * 1024;
#endif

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

        // use less if the stack of the browser would be the first to overflow
#ifdef NO_PROBE
        const int depth = 4169;
#else
        const int depth = yacas_measure_stack();
#endif
        if (depth < enough_depth)
            low = high - std::max(least_size, (high - low) / enough_depth * depth);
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
}

namespace stackguard_detail {
    thread_local constinit std::uintptr_t stack_limit = UINTPTR_MAX;

    void Check(std::uintptr_t aStackPointer)
    {
        if (stack_limit == UINTPTR_MAX) {
            stack_limit = FindStackLimit(aStackPointer);
            if (aStackPointer >= stack_limit)
                return;
        }

        throw LispErrStackExhausted();
    }
}
