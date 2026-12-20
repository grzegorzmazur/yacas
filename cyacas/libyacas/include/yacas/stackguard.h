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
#else
    const auto sp = reinterpret_cast<std::uintptr_t>(__builtin_frame_address(0));
#endif
    if (sp < stackguard_detail::stack_limit) [[unlikely]]
        stackguard_detail::Check(sp);
}

#endif
