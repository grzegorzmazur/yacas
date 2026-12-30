# YACAS_GUI_RESOURCES_DIR gets a copy of everything the notebook page loads. It
# is installed as a whole, and the tests use it from there.

set (COPIED_RESOURCES)

# copy a directory, again if one of the files in it has changed
function (copy_resources SRC NAME)
    file (GLOB_RECURSE FILES CONFIGURE_DEPENDS ${SRC}/${NAME}/*)
    set (STAMP ${CMAKE_CURRENT_BINARY_DIR}/${NAME}.stamp)
    add_custom_command (OUTPUT ${STAMP}
        COMMAND ${CMAKE_COMMAND} -E copy_directory ${SRC}/${NAME} ${YACAS_GUI_RESOURCES_DIR}/${NAME}
        COMMAND ${CMAKE_COMMAND} -E touch ${STAMP}
        DEPENDS ${FILES}
        VERBATIM)
    set (COPIED_RESOURCES ${COPIED_RESOURCES} ${STAMP} PARENT_SCOPE)
endfunction ()

copy_resources (${CMAKE_CURRENT_SOURCE_DIR} mathbar)
copy_resources (${CMAKE_CURRENT_SOURCE_DIR} yacas_gui)

foreach (LIBRARY jquery jquery-ui mathjax plotly vis-network)
    copy_resources (${PROJECT_SOURCE_DIR}/third_party/js ${LIBRARY})
endforeach ()

if (ENABLE_CYACAS_GUI_PRIVATE_CODEMIRROR)
    copy_resources (${PROJECT_SOURCE_DIR}/third_party/js codemirror)
else ()
    find_file (CODEMIRROR_PATH codemirror.js PATHS /usr/share/javascript/codemirror ENV CODEMIRROR_PATH)
    if (NOT CODEMIRROR_PATH)
        message (SEND_ERROR "CodeMirror not found")
    else ()
        get_filename_component (CODEMIRROR_DIR ${CODEMIRROR_PATH} DIRECTORY)
        file (MAKE_DIRECTORY ${YACAS_GUI_RESOURCES_DIR})
        file (REMOVE_RECURSE ${YACAS_GUI_RESOURCES_DIR}/codemirror)
        file (CREATE_LINK ${CODEMIRROR_DIR} ${YACAS_GUI_RESOURCES_DIR}/codemirror SYMBOLIC)
    endif ()
endif ()

add_custom_command (OUTPUT ${YACAS_GUI_RESOURCES_DIR}/yacas_gui.html
    COMMAND ${CMAKE_COMMAND} -E copy ${CMAKE_CURRENT_SOURCE_DIR}/yacas_gui.html ${YACAS_GUI_RESOURCES_DIR}/yacas_gui.html
    DEPENDS yacas_gui.html
    VERBATIM)

add_custom_target (yacas-gui_resources ALL DEPENDS ${COPIED_RESOURCES} ${YACAS_GUI_RESOURCES_DIR}/yacas_gui.html)

if (NOT APPLE)
    install (DIRECTORY ${YACAS_GUI_RESOURCES_DIR} DESTINATION ${CMAKE_INSTALL_DATAROOTDIR}/yacas)
    install (DIRECTORY pixmaps DESTINATION ${CMAKE_INSTALL_DATAROOTDIR})
    install (DIRECTORY icons DESTINATION ${CMAKE_INSTALL_DATAROOTDIR})
endif ()
