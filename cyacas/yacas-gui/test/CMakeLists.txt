find_package (Qt6 REQUIRED COMPONENTS Test)

add_executable (yacas-gui_test gui_test.cpp)
target_link_libraries (yacas-gui_test PRIVATE yacas-gui_objects Qt6::Test)
target_compile_definitions (yacas-gui_test PRIVATE
    SCRIPTS_PATH="${PROJECT_SOURCE_DIR}/scripts/"
    RESOURCES_PATH="${YACAS_GUI_RESOURCES_DIR}")
add_dependencies (yacas-gui_test yacas-gui_resources)

# On Windows nothing arrives at the standard output.
add_test (NAME yacas-gui COMMAND yacas-gui_test -o yacas-gui_test.txt,txt -o -,txt)
set_tests_properties (yacas-gui PROPERTIES TIMEOUT 900)
