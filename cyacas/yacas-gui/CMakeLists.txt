set (CMAKE_INCLUDE_CURRENT_DIR ON)
set (CMAKE_AUTOMOC ON)
set (CMAKE_AUTORCC ON)
set (CMAKE_AUTORCC_OPTIONS --compress 9)
set (CMAKE_AUTOUIC ON)
set (CMAKE_AUTOUIC_SEARCH_PATHS ui)

if (APPLE)
    set(OS_BUNDLE MACOSX_BUNDLE)
elseif(WIN32)
    set(OS_BUNDLE WIN32)
endif()

find_package (Qt6 6.4 REQUIRED COMPONENTS Core Widgets PrintSupport Svg WebChannel WebEngineWidgets)

set (SOURCES
    src/mainwindow.cpp
    src/pagebridge.cpp
    src/cellproxy.cpp
    src/yacasrequest.cpp
    src/yacasengine.cpp
    src/yacasserver.cpp
    src/preferences_dialog.cpp
    src/preferences.cpp
    src/yacastext.cpp
)

set (HEADERS
    include/cellproxy.h
    include/preferences_dialog.h
    include/yacasengine.h
    include/yacasserver.h
    include/mainwindow.h
    include/pagebridge.h
    include/preferences.h
    include/yacasrequest.h
    include/yacastext.h
)

# all but main(), shared with the tests
add_library (yacas-gui_objects OBJECT ${SOURCES} ${HEADERS} img.qrc)
set_target_properties (yacas-gui_objects PROPERTIES INTERPROCEDURAL_OPTIMIZATION ${IPO_SUPPORTED})
target_include_directories (yacas-gui_objects PUBLIC include)
target_link_libraries (yacas-gui_objects PUBLIC Qt6::Core Qt6::Widgets Qt6::PrintSupport Qt6::Svg Qt6::WebChannel Qt6::WebEngineWidgets libyacas)

if (WIN32)
    target_link_libraries (yacas-gui_objects PUBLIC shlwapi)
endif ()

set (MAIN_SOURCES src/main.cpp)

if (WIN32)
    set (MAIN_SOURCES ${MAIN_SOURCES} winres/yacas_gui.rc)
endif ()

if (APPLE)
    set(ICON_NAME yacas)

    set(OSX_ICON_FILES ${ICON_NAME}.icns)
    set_source_files_properties(${OSX_ICON_FILES} PROPERTIES MACOSX_PACKAGE_LOCATION Resources)
    set(MAIN_SOURCES ${MAIN_SOURCES} ${OSX_ICON_FILES})

    set(MACOSX_BUNDLE_ICON_FILE ${ICON_NAME})
    set(MACOSX_BUNDLE_GUI_IDENTIFIER org.yacas.yacas-gui)
    set(MACOSX_BUNDLE_SHORT_VERSION_STRING ${PROJECT_VERSION})
    set(MACOSX_BUNDLE_BUNDLE_VERSION ${PROJECT_VERSION})
endif ()

qt_add_executable (yacas-gui ${OS_BUNDLE} ${MAIN_SOURCES})
set_target_properties (yacas-gui PROPERTIES INTERPROCEDURAL_OPTIMIZATION ${IPO_SUPPORTED})

target_link_libraries (yacas-gui PRIVATE yacas-gui_objects)

# everything the notebook page loads, collected in one directory
set (YACAS_GUI_RESOURCES_DIR ${CMAKE_CURRENT_BINARY_DIR}/share/resources)

add_subdirectory (resources)

add_dependencies (yacas-gui yacas-gui_resources)

if (APPLE)
    include (DeployQt)

    add_custom_command (TARGET yacas-gui POST_BUILD COMMAND ${CMAKE_COMMAND} -E copy_directory ${PROJECT_SOURCE_DIR}/scripts $<TARGET_FILE_DIR:yacas-gui>/../Resources/scripts)
    add_custom_command (TARGET yacas-gui POST_BUILD COMMAND ${CMAKE_COMMAND} -E copy_directory ${YACAS_GUI_RESOURCES_DIR} $<TARGET_FILE_DIR:yacas-gui>/../Resources)
    add_custom_command (TARGET yacas-gui POST_BUILD COMMAND ${MACDEPLOYQT_EXECUTABLE} $<TARGET_FILE_DIR:yacas-gui>/../.. -always-overwrite -codesign=-)
endif ()

if (APPLE)
    install (TARGETS yacas-gui BUNDLE DESTINATION ${CMAKE_INSTALL_BUNDLE_PREFIX})
else ()
    install (TARGETS yacas-gui DESTINATION ${CMAKE_INSTALL_BINDIR})
endif ()

if (${CMAKE_SYSTEM_NAME} STREQUAL "Linux")
    install (PROGRAMS yacas-gui.desktop PERMISSIONS OWNER_WRITE OWNER_READ GROUP_READ WORLD_READ DESTINATION ${CMAKE_INSTALL_DATAROOTDIR}/applications)
endif ()

if (WIN32)
    include(DeployQt)
    windeployqt(yacas-gui)
endif ()

if (BUILD_TESTING)
    add_subdirectory (test)
endif ()
