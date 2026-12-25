include (ExternalProject)

# YACAS_GUI_RESOURCES_DIR gets a copy of everything the notebook page loads. It
# is installed as a whole, and the tests use it from there.

set (OWN_RESOURCES
    jquery/images/ui-icons_444444_256x240.png
    jquery/images/ui-icons_555555_256x240.png
    jquery/images/ui-icons_777620_256x240.png
    jquery/images/ui-icons_777777_256x240.png
    jquery/images/ui-icons_cc0000_256x240.png
    jquery/images/ui-icons_ffffff_256x240.png
    jquery/jquery-ui.min.css
    jquery/jquery-ui.min.js
    jquery/jquery.autosize.min.js
    jquery/jquery.jeditable.autogrow.js
    jquery/jquery.jeditable.js
    jquery/jquery.min.js
    jquery/jquery.ui-contextmenu.min.js
    mathbar/functions.json
    mathbar/functions_parser.js
    mathbar/images/MathBar_submit.png
    mathbar/images/MathBar_submit_dark.png
    mathbar/images/double_arrows_down.png
    mathbar/images/double_arrows_down_disabled.png
    mathbar/images/double_arrows_up.png
    mathbar/images/double_arrows_up_disabled.png
    mathbar/images/mathBar_combobox_triangle.png
    mathbar/images/mathBar_combobox_triangle_white.png
    mathbar/images/mathBar_submit_triangle_gradient.png
    mathbar/images/mathBar_submit_triangle_gradient_light.png
    mathbar/mathBar.js
    mathbar/mathbar.css
    yacas_gui.html
    yacas_gui/progressbar.indicator.gif
    yacas_gui/yacas_gui.css
    yacas_gui/yacas_gui.js
)

set (COPIED_RESOURCES)

function (copy_resource SRC DEST)
    add_custom_command (OUTPUT ${YACAS_GUI_RESOURCES_DIR}/${DEST}
        COMMAND ${CMAKE_COMMAND} -E copy ${SRC} ${YACAS_GUI_RESOURCES_DIR}/${DEST}
        DEPENDS ${SRC}
        VERBATIM)
    set (COPIED_RESOURCES ${COPIED_RESOURCES} ${YACAS_GUI_RESOURCES_DIR}/${DEST} PARENT_SCOPE)
endfunction ()

foreach (f ${OWN_RESOURCES})
    copy_resource (${CMAKE_CURRENT_SOURCE_DIR}/${f} ${f})
endforeach ()

copy_resource (${PROJECT_SOURCE_DIR}/third_party/plotly-1.49.0.min.js plotly-1.49.0.min.js)

add_custom_target (yacas-gui_resources ALL DEPENDS ${COPIED_RESOURCES})

# unpack an archive from third_party and copy the given files and directories
function (unpack_resource NAME ARCHIVE MD5)
    set (INSTALL_COMMANDS)
    foreach (p ${ARGN})
        string (REPLACE "=" ";" p ${p})
        list (GET p 0 SRC)
        list (GET p 1 DEST)
        if (SRC MATCHES "/$")
            list (APPEND INSTALL_COMMANDS COMMAND ${CMAKE_COMMAND} -E copy_directory <SOURCE_DIR>/${SRC} ${YACAS_GUI_RESOURCES_DIR}/${DEST})
        else ()
            get_filename_component (DEST_DIR ${DEST} DIRECTORY)
            list (APPEND INSTALL_COMMANDS
                COMMAND ${CMAKE_COMMAND} -E make_directory ${YACAS_GUI_RESOURCES_DIR}/${DEST_DIR}
                COMMAND ${CMAKE_COMMAND} -E copy <SOURCE_DIR>/${SRC} ${YACAS_GUI_RESOURCES_DIR}/${DEST})
        endif ()
    endforeach ()

    ExternalProject_Add (yacas-gui_${NAME}
        PREFIX external_packages
        URL ${PROJECT_SOURCE_DIR}/third_party/${ARCHIVE}
        URL_HASH MD5=${MD5}
        CONFIGURE_COMMAND ""
        BUILD_COMMAND ""
        INSTALL_COMMAND "" ${INSTALL_COMMANDS})

    add_dependencies (yacas-gui_resources yacas-gui_${NAME})
endfunction ()

# use a library installed in the system
function (link_resource NAME FILE)
    string (TOUPPER ${NAME} NAME_UPPER)
    find_file (${NAME_UPPER}_PATH ${FILE} PATHS /usr/share/javascript/${NAME} ENV ${NAME_UPPER}_PATH)
    if (NOT ${NAME_UPPER}_PATH)
        message (SEND_ERROR "${FILE} not found")
    else ()
        get_filename_component (DIR ${${NAME_UPPER}_PATH} DIRECTORY)
        file (MAKE_DIRECTORY ${YACAS_GUI_RESOURCES_DIR})
        file (REMOVE_RECURSE ${YACAS_GUI_RESOURCES_DIR}/${NAME})
        file (CREATE_LINK ${DIR} ${YACAS_GUI_RESOURCES_DIR}/${NAME} SYMBOLIC)
    endif ()
endfunction ()

unpack_resource (vis vis-4.21.0.zip 413939fa8b8c150e373ec5818b6db126
    dist/vis.min.css=vis/vis.min.css
    dist/vis.min.js=vis/vis.min.js)

if (ENABLE_CYACAS_GUI_PRIVATE_CODEMIRROR)
    unpack_resource (codemirror CodeMirror-minified-5.47.0.zip 2e15622d1f5d8f82884484b95cf631f5
        lib/=codemirror/lib
        mode/yacas/=codemirror/mode/yacas
        addon/edit/=codemirror/addon/edit
        addon/hint/=codemirror/addon/hint)
else ()
    link_resource (codemirror codemirror.js)
endif ()

if (ENABLE_CYACAS_GUI_PRIVATE_MATHJAX)
    unpack_resource (mathjax MathJax-2.7.3.zip 3d1a968f6af90097ef4453fe2b90b373
        fonts/HTML-CSS/STIX-Web/otf/=mathjax/fonts/HTML-CSS/STIX-Web/otf
        fonts/HTML-CSS/STIX-Web/woff/=mathjax/fonts/HTML-CSS/STIX-Web/woff
        fonts/HTML-CSS/TeX/otf/=mathjax/fonts/HTML-CSS/TeX/otf
        unpacked/=mathjax/unpacked)
else ()
    link_resource (mathjax MathJax.js)
endif ()

if (NOT APPLE)
    install (DIRECTORY ${YACAS_GUI_RESOURCES_DIR} DESTINATION ${CMAKE_INSTALL_DATAROOTDIR}/yacas)
    install (DIRECTORY pixmaps DESTINATION ${CMAKE_INSTALL_DATAROOTDIR})
    install (DIRECTORY icons DESTINATION ${CMAKE_INSTALL_DATAROOTDIR})
endif ()
