#ifndef YACAS_STACKGUARD_H
#define YACAS_STACKGUARD_H

#include <cstdint>

#if defined(_MSC_VER)
#  include <intrin.h>
#elif defined(__EMSCRIPTEN__)
#  include <functional>
#  include <type_traits>
#endif

// Code that recurses as deeply as the input it works on is nested (the
// evaluator, the parsers, the printers, comparing, substituting and matching
// expressions) begins with
//
//     if (StackIsLow())
//         return OnNewStack([&] { return TheSameFunction(arguments); });
//
// so that deeply nested input results in an error rather than a crash.
//
// Only WebAssembly has new stacks. A program runs on the stack of the browser
// there, which can be too small even for ordinary calculations (#709), but it
// can continue on another one while the first one is suspended (JavaScript
// Promise Integration). On the other platforms StackIsLow() is never true.

namespace stackguard_detail {
    // The address below which Check() has to look at the stack of the calling
    // thread. UINTPTR_MAX until it is found out.
    extern thread_local constinit std::uintptr_t stack_limit;

    bool Check(std::uintptr_t aStackPointer, std::uintptr_t aReserve);

#if defined(__EMSCRIPTEN__)
    void CallOnNewStack(const std::function<void()>& aFunction);
#endif
}

// Whether the caller has to continue on a new stack, because less than aReserve
// bytes of this one are left. Throws LispErrStackExhausted when the memory for
// stacks is close to being used up.
inline bool StackIsLow([[maybe_unused]] std::uintptr_t aReserve = 0)
{
#if defined(__EMSCRIPTEN__)
    // Return addresses and most local variables are on the stack of the browser,
    // whose size and use can't be found out. The stack seen by the program holds
    // only variables which have an address, so a function without them could
    // recurse until the browser gives up. This variable, which becomes a part of
    // the caller's frame, makes both stacks grow together.
    volatile char frame[128];
    frame[0] = 0;
    const auto sp = reinterpret_cast<std::uintptr_t>(&frame[0]);
    return sp - aReserve < stackguard_detail::stack_limit &&
           stackguard_detail::Check(sp, aReserve);
#else
#  if defined(_MSC_VER)
    const auto sp = reinterpret_cast<std::uintptr_t>(_AddressOfReturnAddress());
#  else
    const auto sp = reinterpret_cast<std::uintptr_t>(__builtin_frame_address(0));
#  endif
    if (sp < stackguard_detail::stack_limit) [[unlikely]]
        stackguard_detail::Check(sp, 0);
    return false;
#endif
}

// Returns aFunction(), called on a new stack.
template <class Function>
auto OnNewStack(const Function& aFunction)
{
#if defined(__EMSCRIPTEN__)
    using Result = std::invoke_result_t<const Function&>;
    if constexpr (std::is_void_v<Result>) {
        stackguard_detail::CallOnNewStack(aFunction);
    } else {
        Result result{};
        stackguard_detail::CallOnNewStack([&] { result = aFunction(); });
        return result;
    }
#else
    return aFunction();
#endif
}

#if defined(__EMSCRIPTEN__)
// Calls aFunction on a new stack when the browser has nothing else on its stack,
// so after the caller has returned, and after the functions given earlier have
// finished. Functions called from JavaScript have to use it for calculations:
// only a function called in this way, or by main(), can use new stacks.
void CallLater(std::function<void()> aFunction);
#endif

#endif
