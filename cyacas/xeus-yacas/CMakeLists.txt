find_package(xeus 6 REQUIRED)
find_package(xeus-zmq 4 REQUIRED)
find_package(xtl REQUIRED)
find_package(Threads REQUIRED)

find_package (Boost REQUIRED)

add_executable(xeus-yacas src/main.cpp src/interpreter.cpp src/plot.cpp)
target_include_directories(xeus-yacas PRIVATE include)
target_compile_definitions(xeus-yacas PRIVATE BOOST_DLL_USE_STD_FS)
target_link_libraries(xeus-yacas PRIVATE xeus-zmq xtl Threads::Threads Boost::headers ${CMAKE_DL_LIBS} libyacas)

install (TARGETS xeus-yacas RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR} COMPONENT app)
