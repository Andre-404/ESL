# Only builds standalone:
#   cmake -G Ninja -S src/Runtime/Objects/tests -B <dir> -DCMAKE_BUILD_TYPE=Debug
#     -DCMAKE_C_COMPILER=/usr/lib/llvm-23/bin/clang -DCMAKE_CXX_COMPILER=/usr/lib/llvm-23/bin/clang++
cmake_minimum_required(VERSION 3.25)
project(object_tests C CXX ASM)
list(APPEND CMAKE_MODULE_PATH "${CMAKE_CURRENT_SOURCE_DIR}/../../../../cmake")
include(ESLBuildOptions)
esl_use_mold()
esl_apply_sanitizer()

set(CMAKE_CXX_STANDARD 23)
set(CMAKE_CXX_STANDARD_REQUIRED ON)

# The objects read the tcb from r15 and the color from r14 (see platforms/x86-64.h). gtest keeps them too,
# so main sets them once for every test
add_compile_options($<$<COMPILE_LANGUAGE:CXX>:-ffixed-r15> $<$<COMPILE_LANGUAGE:CXX>:-ffixed-r14>)

find_package(Threads REQUIRED)
include(FetchContent)
FetchContent_Declare(googletest GIT_REPOSITORY https://github.com/google/googletest.git GIT_TAG v1.14.0)
FetchContent_MakeAvailable(googletest)

set(RUNTIME ${CMAKE_CURRENT_SOURCE_DIR}/../..)
include(${RUNTIME}/ConcurrentGC/platforms/abi/abi.cmake)
file(GLOB RUNTIME_SOURCES
        ${RUNTIME}/Objects/*.cpp
        ${RUNTIME}/value.cpp
        ${RUNTIME}/ConcurrentGC/*.cpp
        ${RUNTIME}/ConcurrentGC/os/*.cpp
        ${RUNTIME}/ConcurrentGC/allocator/*.cpp
)
add_executable(object_tests test-objects.cpp ${RUNTIME_SOURCES} ${GC_ABI_SOURCE}
        ${RUNTIME}/../Includes/format.cc ${RUNTIME}/../Includes/rpmalloc/rpmalloc.c)
# As in the top-level CMakeLists: no malloc override
set_source_files_properties(${RUNTIME}/../Includes/rpmalloc/rpmalloc.c PROPERTIES COMPILE_DEFINITIONS ENABLE_OVERRIDE=0)
target_link_libraries(object_tests PRIVATE gtest Threads::Threads)

enable_testing()
include(GoogleTest)
esl_sanitizer_test_launcher(object_tests)
gtest_discover_tests(object_tests)
