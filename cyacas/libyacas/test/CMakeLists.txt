find_package (GTest REQUIRED)
include (GoogleTest)

add_executable (yacas_test src/cycletypes_test.cpp src/errors_test.cpp src/groupstructure_test.cpp src/interrupt_test.cpp src/permutation_test.cpp src/permutationgroup_test.cpp src/threads_test.cpp)
target_link_libraries (yacas_test libyacas GTest::GTest GTest::Main)
target_compile_definitions (yacas_test PRIVATE SCRIPTS_PATH="${PROJECT_SOURCE_DIR}/scripts/")

gtest_add_tests (yacas_test "" AUTO)
