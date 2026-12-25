#ifndef YACAS_STACKGUARD_H
#define YACAS_STACKGUARD_H

#include <cstdint>

#if defined(_MSC_VER)
#  include <intrin.h>
#endif

namespace stackguard_detail {
    // The address below which the stack of the calling thread is considered
    // exhausted: UINTPTR_MAX until it is found out, 0 when the bounds of the
    // stack can't be found out.
    extern thread_local constinit std::uintptr_t stack_limit;

    void Check(std::uintptr_t aStackPointer);
}

// Throws LispErrStackExhausted when the stack of the calling thread is close
// to being used up. Code that recurses as deeply as the input it works on is
// nested (the evaluator, the parsers, the printers, comparing, substituting
// and matching expressions) calls it, so that deeply nested input results in
// an error rather than a crash.
inline void CheckStack()
{
#if defined(_MSC_VER)
    const auto sp = reinterpret_cast<std::uintptr_t>(_AddressOfReturnAddress());
#elif defined(__EMSCRIPTEN__)
    // Return addresses and most local variables are on a stack of the browser,
    // whose size and use can't be found out. The stack seen by the program holds
    // only variables which have an address, so a function without them could
    // recurse until the browser gives up. This variable, which becomes a part of
    // the caller's frame, makes both stacks grow together.
    volatile char frame[128];
    frame[0] = 0;
    const auto sp = reinterpret_cast<std::uintptr_t>(&frame[0]);
#else
    const auto sp = reinterpret_cast<std::uintptr_t>(__builtin_frame_address(0));
#endif
    if (sp < stackguard_detail::stack_limit) [[unlikely]]
        stackguard_detail::Check(sp);
}

#if defined(__EMSCRIPTEN__)
#include <functional>
namespace stackguard_detail {
    extern std::uintptr_t segment_limit; // 0: new stacks not available
    extern int switches;
    void OnNewStack(const std::function<void()>& f);
}
inline bool StackIsLow()
{
    volatile char frame[128];
    frame[0] = 0;
    const auto sp = reinterpret_cast<std::uintptr_t>(&frame[0]);
    return sp < stackguard_detail::segment_limit;
}
#endif

#endif
