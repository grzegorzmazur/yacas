set (KERNEL_SOURCES
    src/interpreter.cpp
    src/plot/canvas.cpp
    src/plot/html.cpp
    src/plot/plot.cpp
    src/plot/plotly.cpp
    src/plot/surface.cpp
    src/plot/svg_curves.cpp
    src/plot/svg_surfaces.cpp
    src/plot/text.cpp)

if (EMSCRIPTEN)
    # The kernel for JupyterLite. lite/build.sh builds it and the web site.
    find_package (xeus-lite 5 REQUIRED)
    find_package (xtl REQUIRED)

    add_executable (xyacas src/main_lite.cpp ${KERNEL_SOURCES})
    target_include_directories (xyacas PRIVATE include)
    target_link_libraries (xyacas PRIVATE xeus-lite xtl libyacas)
    # JupyterLite needs the name of the module and the exported methods. The stack
    # can be bigger than elsewhere because of JSPI, see main_lite.cpp.
    target_link_options (xyacas PRIVATE
        -lembind
        -sJSPI
        -sJSPI_EXPORTS=run_suspended,run_queued
        -sSTACK_SIZE=1MB
        -sMODULARIZE
        -sEXPORT_NAME=createXeusModule
        -sENVIRONMENT=web,worker
        -sFORCE_FILESYSTEM
        -sEXPORTED_RUNTIME_METHODS=FS,ENV,PATH,ERRNO_CODES,getExceptionMessage,getCppExceptionTag
        "SHELL:--embed-file ${PROJECT_SOURCE_DIR}/scripts@/share/yacas/scripts")
    file (GLOB_RECURSE SCRIPTS CONFIGURE_DEPENDS ${PROJECT_SOURCE_DIR}/scripts/*)
    set_target_properties (xyacas PROPERTIES
        INTERPROCEDURAL_OPTIMIZATION ${IPO_SUPPORTED}
        LINK_DEPENDS "${SCRIPTS}")

    set (KERNEL_DIR share/jupyter/kernels/yacas)
    set (ICONS_DIR ${PROJECT_SOURCE_DIR}/cyacas/yacas-gui/resources/icons/hicolor)
    configure_file (lite/kernel.json.in kernel.json @ONLY)
    install (FILES ${CMAKE_CURRENT_BINARY_DIR}/kernel.json DESTINATION ${KERNEL_DIR} COMPONENT lite)
    install (FILES ${ICONS_DIR}/32x32/apps/yacas-gui.png DESTINATION ${KERNEL_DIR} RENAME logo-32x32.png COMPONENT lite)
    install (FILES ${ICONS_DIR}/64x64/apps/yacas-gui.png DESTINATION ${KERNEL_DIR} RENAME logo-64x64.png COMPONENT lite)
    install (FILES $<TARGET_FILE_DIR:xyacas>/xyacas.js $<TARGET_FILE_DIR:xyacas>/xyacas.wasm DESTINATION bin COMPONENT lite)
    return ()
endif ()

find_package(xeus 6 REQUIRED)
find_package(xeus-zmq 4 REQUIRED)
find_package(xtl REQUIRED)
find_package(Threads REQUIRED)

find_package (Boost REQUIRED)

if (TARGET xeus-zmq)
    set (XEUS_ZMQ xeus-zmq)
else ()
    # the packages have static libraries, see packaging/xeus.sh
    set (XEUS_ZMQ xeus-zmq-static)
    find_package (cppzmq REQUIRED)
endif ()

add_executable(xeus-yacas src/main.cpp ${KERNEL_SOURCES})
target_include_directories(xeus-yacas PRIVATE include)
target_compile_definitions(xeus-yacas PRIVATE BOOST_DLL_USE_STD_FS)
target_link_libraries(xeus-yacas PRIVATE ${XEUS_ZMQ} xtl Threads::Threads Boost::headers ${CMAKE_DL_LIBS} libyacas)

install (TARGETS xeus-yacas RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR} COMPONENT app)

if (NOT WIN32)
    # Jupyter finds the kernel here if yacas is installed in /usr, /usr/local or
    # the environment of Jupyter. Everywhere else "xeus-yacas install" is needed,
    # like in Windows.
    set (KERNEL_DIR ${CMAKE_INSTALL_DATADIR}/jupyter/kernels/yacas)
    set (ICONS_DIR ${PROJECT_SOURCE_DIR}/cyacas/yacas-gui/resources/icons/hicolor)
    configure_file (kernel.json.in kernel.json @ONLY)
    install (FILES ${CMAKE_CURRENT_BINARY_DIR}/kernel.json DESTINATION ${KERNEL_DIR} COMPONENT app)
    install (FILES ${ICONS_DIR}/32x32/apps/yacas-gui.png DESTINATION ${KERNEL_DIR} RENAME logo-32x32.png COMPONENT app)
    install (FILES ${ICONS_DIR}/64x64/apps/yacas-gui.png DESTINATION ${KERNEL_DIR} RENAME logo-64x64.png COMPONENT app)
endif ()
