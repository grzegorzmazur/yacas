
if (APPLE)
  set(CMAKE_MACOSX_RPATH 1)
  set(CMAKE_INSTALL_FRAMEWORK_PREFIX "/Library/Frameworks" CACHE STRING "Directory to install frameworks to.")
  set(CMAKE_INSTALL_BUNDLE_PREFIX "/Applications" CACHE STRING "Directory to install application bundles to.")
endif()

if (EMSCRIPTEN)
    # Position independent code is only needed by libraries loaded at run time
    # and makes WebAssembly slower. Exceptions have to be on when compiling and
    # when linking.
    add_compile_options (-pedantic -Wall -fwasm-exceptions)
    # The size of the stack decides how deeply expressions can be nested. When it
    # is too big, the browser runs out of its own stack, which grows together
    # with this one, before CheckStack() can stop the calculation.
    add_link_options (-fwasm-exceptions -sALLOW_MEMORY_GROWTH=1 -sSTACK_SIZE=256KB)
elseif (CMAKE_CXX_COMPILER_ID STREQUAL GNU OR CMAKE_CXX_COMPILER_ID STREQUAL Clang OR CMAKE_CXX_COMPILER_ID STREQUAL AppleClang)
    set (CMAKE_CXX_FLAGS "${CMAKE_CXX_FLAGS} -pedantic -Wall -fPIC")
elseif (MSVC)
    set (CMAKE_CXX_FLAGS "${CMAKE_CXX_FLAGS} /wd4800")
    add_definitions(-DYACAS_NO_CONSTEXPR -DYACAS_NO_ATOMIC_TYPES -DYACAS_UINT32_T_IN_GLOBAL_NAMESPACE)
endif ()

if (DEFINED CMAKE_INTERPROCEDURAL_OPTIMIZATION)
    set (IPO_SUPPORTED ${CMAKE_INTERPROCEDURAL_OPTIMIZATION})
else ()
    include(CheckIPOSupported)
    check_ipo_supported(RESULT IPO_SUPPORTED)
endif ()

add_library(coverage_config INTERFACE)

if (ENABLE_CODE_COVERAGE AND CMAKE_CXX_COMPILER_ID MATCHES "GNU|Clang")
    # Add required flags (GCC & LLVM/Clang)
    target_compile_options(coverage_config INTERFACE
      -g         # generate debug info
      --coverage # sets all required flags
    )
    if (CMAKE_VERSION VERSION_GREATER_EQUAL 3.13)
        target_link_options(coverage_config INTERFACE --coverage)
    else ()
        target_link_libraries(coverage_config INTERFACE --coverage)
    endif ()
endif ()

add_subdirectory (libyacas_mp)
add_subdirectory (libyacas)

if (ENABLE_CYACAS_CONSOLE)
    add_subdirectory (yacas)
endif ()

if (ENABLE_CYACAS_GUI)
    add_subdirectory (yacas-gui)
endif ()

if (ENABLE_CYACAS_XEUS)
    add_subdirectory (xeus-yacas)
endif ()
