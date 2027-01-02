set (CTEST_PROJECT_NAME "yacas")

set (YACAS_TESTS
  arithmetic.yts
  association.yts
  assume.yts
  factors.yts
  branchcuts.yts
  bitops.yts
  c_tex_form.yts
  calculus.yts
  calendar.yts
  canprove.yts
  codegen.yts
  comments.yts
  complex.yts
  cse.yts
  cyclotomic.yts
  delayed.yts
  deriv.yts
  dimensions.yts
  dot.yts
  facts.yts
  GaussianIntegers.yts
  graphs.yts
  integrate.yts
  io.yts
  journal.yts
  linalg.yts
  lists.yts
  logic_simplify_test.yts
  macro.yts
  matrixpower.yts
  multivar.yts
  newly.yts
  nthroot.yts
  numbers.yts
  numericmode.yts
  numerics.yts
  nummethods.yts
  ode.yts
  openmath.yts
  options.yts
  orthopoly.yts
  outer.yts
  padic.yts
  parser.yts
  physics.yts
  plots.yts
  poly.yts
  predicates.yts
  probability.yts
  products.yts
  programming.yts
  radsimp.yts
  rational.yts
  regress.yts
  scopestack.yts
  simplify.yts
  solve.yts
  streams.yts
  sturm.yts
  sums.yts
  tensors.yts
  tr.yts
  trace.yts
  transforms.yts
  uservars.yts
  varnames.yts)

# tests of features that only cyacas has
set (YACAS_CYACAS_TESTS
  evaldepth.yts
  largenumbers.yts
  precision.yts
  permutations.yts
  rubicanonical.yts
  rubidriver.yts
  rubiutilities.yts
  rubieval.yts
  rubiform.yts
  rubilanguage.yts
  rubimatch.yts
  rubipolynomial.yts
  rubirules.yts
  tracestack.yts)


# the test runner: tests/test-yacas <yacas command> <test directory> <test>...
if (WIN32)
    set (TEST_YACAS_CMD ${CMAKE_CURRENT_SOURCE_DIR}/test-yacas.bat)
else ()
    set (TEST_YACAS_CMD ${CMAKE_CURRENT_SOURCE_DIR}/test-yacas)
endif ()

install (FILES ${YACAS_TESTS} ${YACAS_CYACAS_TESTS} DESTINATION ${CMAKE_INSTALL_DATAROOTDIR}/yacas/tests COMPONENT app)
install (PROGRAMS ${TEST_YACAS_CMD} DESTINATION ${CMAKE_INSTALL_DATAROOTDIR}/yacas/tests COMPONENT app)
# rule files rubirules.yts reads, as tests/rubi/... from the directory the tests run in
install (FILES rubi/test-rules-linear.m rubi/test-rules-sin.m rubi/test-rules-first.m DESTINATION ${CMAKE_INSTALL_DATAROOTDIR}/yacas/tests/rubi COMPONENT app)

if (ENABLE_CYACAS_CONSOLE)
    foreach (_test ${YACAS_TESTS} ${YACAS_CYACAS_TESTS})
        if (EMSCRIPTEN)
            # the emulator is Node.js
            add_test (NAME cyacas-${_test} WORKING_DIRECTORY ${PROJECT_SOURCE_DIR} COMMAND "tests/test-yacas" "'${CMAKE_CROSSCOMPILING_EMULATOR}' '$<TARGET_FILE:yacas>' -pc --rootdir scripts" "tests" "${_test}")
        elseif (WIN32)
            add_test (NAME cyacas-${_test} WORKING_DIRECTORY ${PROJECT_SOURCE_DIR} COMMAND "tests/test-yacas.bat" "$<TARGET_FILE:yacas> -pc --rootdir scripts" "tests" "${_test}")
        elseif (APPLE)
            add_test (NAME cyacas-${_test} WORKING_DIRECTORY ${PROJECT_SOURCE_DIR} COMMAND "tests/test-yacas" "$<TARGET_FILE:yacas> -pc --rootdir scripts" "tests" "${_test}")
        else ()
            add_test (NAME cyacas-${_test} WORKING_DIRECTORY ${PROJECT_SOURCE_DIR} COMMAND "tests/test-yacas" "'$<TARGET_FILE:yacas>' -pc --rootdir scripts" "tests" "${_test}")
        endif ()
    endforeach ()

    if (UNIX AND NOT EMSCRIPTEN)
        # the command line (#310, #336)
        add_test (NAME cyacas-help COMMAND yacas --help)
        set_tests_properties (cyacas-help PROPERTIES PASS_REGULAR_EXPRESSION "Usage: yacas" TIMEOUT 60)
        add_test (NAME cyacas-unknown-option COMMAND yacas --no-such-option)
        set_tests_properties (cyacas-unknown-option PROPERTIES PASS_REGULAR_EXPRESSION "unknown option --no-such-option" TIMEOUT 60)
        add_test (NAME cyacas-arguments COMMAND yacas -pc --rootdir "${PROJECT_SOURCE_DIR}/scripts" -i "Write(CommandLineArguments())" -- 12 -v "x y")
        set_tests_properties (cyacas-arguments PROPERTIES PASS_REGULAR_EXPRESSION "{\"12\",\"-v\",\"x y\"}" TIMEOUT 60)

        # reading standard input through the console (StdUserInput, #413)
        add_test (NAME cyacas-stdin COMMAND sh -c "printf 'Echo({1, Read()});\\nx+y;\\n' | '$<TARGET_FILE:yacas>' -pc --rootdir '${PROJECT_SOURCE_DIR}/scripts'")
        set_tests_properties (cyacas-stdin PROPERTIES PASS_REGULAR_EXPRESSION "1 x\\+y")

        # errors which don't stop a calculation are printed, but only once (#941)
        add_test (NAME cyacas-soft-errors COMMAND sh -c "printf 'Assert(\"a\",\"b\") False\n1+1\nIsError()\n' | '$<TARGET_FILE:yacas>' -pc --rootdir '${PROJECT_SOURCE_DIR}/scripts'")
        set_tests_properties (cyacas-soft-errors PROPERTIES PASS_REGULAR_EXPRESSION "Error: a: b\nFalse\n2\nTrue" TIMEOUT 60)

        # without the scripts yacas says so and doesn't start (#353)
        add_test (NAME cyacas-no-scripts COMMAND yacas -pc --rootdir "${CMAKE_CURRENT_SOURCE_DIR}/no-such-directory")
        set_tests_properties (cyacas-no-scripts PROPERTIES PASS_REGULAR_EXPRESSION "can't find the yacas library" TIMEOUT 60)
    endif ()
endif ()

if (ENABLE_JYACAS)
    foreach (_test ${YACAS_TESTS})
        add_test (NAME jyacas-${_test} WORKING_DIRECTORY ${PROJECT_SOURCE_DIR} COMMAND "${TEST_YACAS_CMD}" "${Java_JAVA_EXECUTABLE} -jar $<TARGET_PROPERTY:jyacas,JAR_FILE>" ${PROJECT_SOURCE_DIR}/tests ${_test})
    endforeach ()

    if (UNIX)
        # the output of a file and of -i is written out (#731): a failed check
        # must be seen by test-yacas
        add_test (NAME jyacas-file COMMAND sh -c "printf 'Verify(1+1,3);\\n' > jyacas-file.ys && '${Java_JAVA_EXECUTABLE}' -jar '$<TARGET_PROPERTY:jyacas,JAR_FILE>' jyacas-file.ys")
        set_tests_properties (jyacas-file PROPERTIES PASS_REGULAR_EXPRESSION "\\*\\*\\*\\*\\*\\*")
        add_test (NAME jyacas-expression COMMAND "${Java_JAVA_EXECUTABLE}" -jar $<TARGET_PROPERTY:jyacas,JAR_FILE> -i "Echo(1+2);")
        set_tests_properties (jyacas-expression PROPERTIES PASS_REGULAR_EXPRESSION "3")
        # every line of standard input is read, and the end of it ends the console
        add_test (NAME jyacas-stdin COMMAND sh -c "printf 'Echo(\"one\");\\nEcho(\"two\");\\n' | '${Java_JAVA_EXECUTABLE}' -jar '$<TARGET_PROPERTY:jyacas,JAR_FILE>'")
        set_tests_properties (jyacas-stdin PROPERTIES PASS_REGULAR_EXPRESSION "In> two" TIMEOUT 60)
        # errors which don't stop a calculation are printed, but only once (#941)
        add_test (NAME jyacas-soft-errors COMMAND sh -c "printf 'Assert(\"a\",\"b\") False\n1+1\nIsError()\n' | '${Java_JAVA_EXECUTABLE}' -jar '$<TARGET_PROPERTY:jyacas,JAR_FILE>'")
        set_tests_properties (jyacas-soft-errors PROPERTIES PASS_REGULAR_EXPRESSION "In> Error: a: b\nOut> False\nIn> Out> 2\nIn> Out> True" TIMEOUT 60)
    endif ()
endif ()
