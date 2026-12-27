cmake_minimum_required(VERSION 3.25)
project(ESL CXX C ASM)

list(APPEND CMAKE_MODULE_PATH "${CMAKE_CURRENT_SOURCE_DIR}/cmake")
include(ESLBuildOptions)

option(ESL_LLVM_STATIC  "Link LLVM's static component libraries instead of libLLVM.so" OFF)
option(ESL_LTO          "Build the compiler with link time optimization" OFF)
option(ESL_BUILD_COMPILER "Build the ESL compiler executable" ON)
option(ESL_BUILD_TESTS  "Configure the concurrent GC test suite (built on demand, see below)" ON)

# Hardcoded llvm paths
if(WIN32)
    set(LLVM_DIR "C:/tools/llvm/lib/cmake/llvm" CACHE PATH "Location of LLVMConfig.cmake")
else()
    set(LLVM_DIR "/usr/lib/llvm-23/lib/cmake/llvm" CACHE PATH "Location of LLVMConfig.cmake")
    set(CMAKE_EXPORT_COMPILE_COMMANDS ON)
endif()

find_program(CCACHE_PROGRAM ccache)
if(CCACHE_PROGRAM)
    set(CMAKE_CXX_COMPILER_LAUNCHER "${CCACHE_PROGRAM}")
    set(CMAKE_C_COMPILER_LAUNCHER "${CCACHE_PROGRAM}")
endif()

add_compile_options(-march=native -fno-rtti)
if(NOT WIN32)
    add_link_options(-Wl,-no-as-needed -rdynamic)
endif()

esl_use_mold()
# Must run before any target (including googletest) is created.
esl_apply_sanitizer()

set(LLVM_ENABLE_ASSERTIONS OFF)
find_package(LLVM 23.1.6 REQUIRED CONFIG)

message(STATUS "Found LLVM ${LLVM_PACKAGE_VERSION}")
message(STATUS "Using LLVMConfig.cmake in: ${LLVM_DIR}")

include_directories(${LLVM_INCLUDE_DIRS})
add_definitions(${LLVM_DEFINITIONS})

if(ESL_LLVM_STATIC)
    # The component list the dylib would have covered. Kept explicit so a missing
    # component fails at configure time rather than as an undefined symbol.
    llvm_map_components_to_libnames(ESL_LLVM_LIBS
        support core irreader orcjit passes scalaropts ipo target option
        analysis transformutils instcombine bitreader object instrumentation
        x86codegen x86asmparser x86desc x86disassembler x86info
        jitlink executionengine debuginfodwarf orctargetprocess symbolize)
    message(STATUS "LLVM: static components")
else()
    set(ESL_LLVM_LIBS LLVM)
    message(STATUS "LLVM: shared libLLVM")
endif()

if(ESL_BUILD_COMPILER)

# rpmalloc 2 replaces the process's malloc unless told not to, and ESL only calls it directly
set_source_files_properties(src/Includes/rpmalloc/rpmalloc.c PROPERTIES COMPILE_DEFINITIONS ENABLE_OVERRIDE=0)
include(${CMAKE_CURRENT_SOURCE_DIR}/src/Runtime/ConcurrentGC/platforms/abi/abi.cmake)
add_executable(ESL
        src/main.cpp
        src/Codegen/compiler.cpp
        src/Codegen/checked-compiler.cpp
        src/ErrorHandling/error-handler.h
        src/ErrorHandling/error-handler.cpp
        src/Runtime/Objects/objects.h
        src/AST/ast-defs.h
        src/AST/ast-walker.h
        src/Preprocessing/scanner.h
        src/Preprocessing/scanner.cpp
        src/Includes/format.cc
        src/Includes/fmt/color.h
        src/Includes/fmt/ostream.h
        src/Includes/fmt/std.h
        src/Runtime/oldNativeFunctions.h
        src/Runtime/oldNativeFunctions.cpp
        src/Includes/unorderedDense.h
        src/SemanticAnalysis/semantic-analyzer.h
        src/SemanticAnalysis/semantic-analyzer.cpp
        src/Runtime/JIT/jit.h
        src/Runtime/llvm-helper-exports.h
        src/TypedAST/types.h
        src/TypedAST/typed-ast-defs.h
        src/TypedAST/type-rules.h
        src/TypedAST/type-rules.cpp
        src/TypedAST/type-table.cpp
        src/TypedAST/operations.h
        src/TypedAST/operations.cpp
        src/Codegen/Passes/TypedAST/build-modules.cpp
        src/Codegen/Passes/TypedAST/module-builder.cpp
        src/Codegen/Passes/TypedAST/classes.cpp
        src/Codegen/Passes/TypedAST/names.cpp
        src/Codegen/Passes/TypedAST/expressions.cpp
        src/Codegen/Passes/TypedAST/literals.cpp
        src/Codegen/Passes/TypedAST/statements.cpp
        src/Parsing/token-cursor.cpp
        src/Parsing/expressions.cpp
        src/Parsing/statements.cpp
        src/Parsing/macros.cpp
        src/Parsing/macro-expander.cpp
        src/Parsing/modules.cpp
        src/Includes/rpmalloc/rpmalloc.c
        src/Codegen/debug-emitter.cpp
        src/Runtime/JIT/jit.cpp
        src/Runtime/JIT/debug-info-plugin.cpp
        src/Codegen/Passes/AST/ast-verifier.cpp
        src/Codegen/Passes/CFG/infer-types.cpp
        src/Codegen/Passes/CFG/outside-code.cpp
        src/Codegen/Passes/CFG/type-errors.cpp
        src/Codegen/Passes/CFG/unused-functions.cpp
        src/Codegen/Passes/CFG/definite-assignment.cpp
        src/Codegen/CompilerParts/comptime-values.cpp
        src/Codegen/CompilerParts/runtime-typecheck.cpp
        src/Codegen/CompilerParts/type-helper.cpp
        src/Codegen/CompilerParts/inst-builder.cpp
        src/Codegen/CompilerParts/bridge-objects.cpp
        src/Codegen/CompilerParts/runtime-bridge.cpp
        src/Codegen/CompilerParts/optimizer.cpp
        src/Runtime/ConcurrentGC/os/os-memory.cpp
        src/Runtime/ConcurrentGC/os/os-time.cpp
        src/Runtime/ConcurrentGC/allocator/gc-bits.cpp
        src/Runtime/ConcurrentGC/allocator/span-allocator.cpp
        src/Runtime/ConcurrentGC/allocator/pg-allocator.cpp
        src/Runtime/ConcurrentGC/allocator/scavenger.cpp
        src/Runtime/ConcurrentGC/pg-manager.cpp
        src/Runtime/ConcurrentGC/copier.cpp
        src/Runtime/ConcurrentGC/ref-slot.cpp
        src/Runtime/ConcurrentGC/mark-buf.cpp
        src/Runtime/ConcurrentGC/marker.cpp
        src/Runtime/ConcurrentGC/collector.cpp
        src/Runtime/ConcurrentGC/cleanups.cpp
        src/Runtime/ConcurrentGC/heap-verifier.cpp
        src/Runtime/ConcurrentGC/gc-api.cpp
        ${GC_ABI_SOURCE}
        src/Runtime/value.cpp
        src/Runtime/Objects/gc-customization.cpp
        src/Runtime/Objects/rt-obj.cpp
        src/Runtime/Objects/rt-string.cpp
        src/Runtime/Objects/rt-arr-store.cpp
        src/Runtime/Objects/rt-arr.cpp
        src/Runtime/Objects/rt-buffer.cpp
        src/Runtime/Objects/rt-inst.cpp
        src/Runtime/Objects/rt-hashmap.cpp
        src/Runtime/stub.cpp
)
target_compile_features(ESL PRIVATE cxx_std_23)
# r15 holds the TCB pointer and r14 the good pointer color; see ConcurrentGC/platforms/x86-64.h.
target_compile_options(ESL PRIVATE -ffixed-r15 -ffixed-r14)
target_link_libraries(ESL ${ESL_LLVM_LIBS})

if(ESL_LTO)
    include(CheckIPOSupported)
    check_ipo_supported(RESULT _ipo_ok OUTPUT _ipo_why)
    if(_ipo_ok)
        set_property(TARGET ESL PROPERTY INTERPROCEDURAL_OPTIMIZATION TRUE)
        if(NOT WIN32)
            target_link_options(ESL PRIVATE -Wl,--thinlto-cache-dir=${CMAKE_BINARY_DIR}/thinlto-cache)
        endif()
        message(STATUS "LTO: enabled")
    else()
        message(WARNING "LTO requested but unsupported: ${_ipo_why}")
    endif()
endif()

endif() # ESL_BUILD_COMPILER

if(ESL_BUILD_TESTS)
    # Needed here, not just in the subdirectory, or ctest run from the top level
    # build directory finds no tests to descend into.
    enable_testing()
    # EXCLUDE_FROM_ALL so a plain build only produces the compiler. The property
    # is inherited by the directories FetchContent adds, so googletest is skipped
    # too. Build the suite explicitly when it is wanted:
    #   cmake --build <dir> --target run_tests
    add_subdirectory(src/Runtime/ConcurrentGC/tests EXCLUDE_FROM_ALL)
endif()

set(ESL_COMPILE_COMMANDS_COPY "${CMAKE_CURRENT_SOURCE_DIR}/build/compile_commands.json")
if(CMAKE_EXPORT_COMPILE_COMMANDS AND NOT CMAKE_BINARY_DIR STREQUAL "${CMAKE_CURRENT_SOURCE_DIR}/build")
    add_custom_target(esl_copy_compile_commands ALL
        COMMAND ${CMAKE_COMMAND} -E make_directory "${CMAKE_CURRENT_SOURCE_DIR}/build"
        COMMAND ${CMAKE_COMMAND} -E rm -f "${ESL_COMPILE_COMMANDS_COPY}"
        COMMAND ${CMAKE_COMMAND} -E copy
            "${CMAKE_BINARY_DIR}/compile_commands.json" "${ESL_COMPILE_COMMANDS_COPY}"
        COMMENT "Copying compile_commands.json from ${CMAKE_BINARY_DIR} to build/"
        VERBATIM)
    # The test suite is EXCLUDE_FROM_ALL, so test-only builds need the copy too.
    if(TARGET run_tests)
        add_dependencies(run_tests esl_copy_compile_commands)
    endif()
endif()
