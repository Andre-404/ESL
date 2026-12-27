#include <iostream>
#include <filesystem>
#include "ErrorHandling/error-handler.h"
#include "Parsing/modules.h"
#include "Codegen/checked-compiler.h"
#include "Runtime/JIT/jit.h"
#include "llvm/Support/TargetSelect.h"
#include "SemanticAnalysis/semantic-analyzer.h"
#include "Codegen/Passes/AST/ast-verifier.h"
#include "Codegen/Passes/TypedAST/build-modules.h"
#include "TypedAST/type-rules.h"
#include "Codegen/Passes/CFG/infer-types.h"
#include "Codegen/Passes/CFG/type-errors.h"
#include "Codegen/Passes/CFG/unused-functions.h"
#include "Codegen/Passes/CFG/cfg-printer.h"

#if defined(_WIN32) || defined(WIN32)
#include <windows.h>

static void windows_set_terminal_processing() {
    // Windows supports ANSI escape sequences, but they must be manually enabled
    HANDLE handle_out = GetStdHandle(STD_OUTPUT_HANDLE);
    DWORD console_mode;
    GetConsoleMode(handle_out, &console_mode);
    console_mode |= ENABLE_VIRTUAL_TERMINAL_PROCESSING;
    console_mode |= ENABLE_PROCESSED_OUTPUT;
    SetConsoleMode(handle_out, console_mode);
}
#endif

template<class compiler>
static auto compile(const vector<CFG::typed_module_ptr>& modules) {
    return compiler(*modules.back()->file, types::native_functions(), esl_jit::get_jit().DL()).compile(modules, "func.main");
}

int main(int argc, char* argv[]) {
    string path;
    string flag;
    // For ease of use during development
#ifdef DEBUG_MODE
#if defined(_WIN32) || defined(WIN32)
    path = "C:\\Temp\\ESL-prez\\main.esl";
#else
    path = string(argv[1]);
#endif
    flag = argc > 2 ? argv[2] : "-jit";
#else
    if (argc == 2) {
        path = string(argv[1]);
        flag = "-jit";
    }
    else if (argc == 3) {
        path = string(argv[1]);
        flag = string(argv[2]);
    }
    else {
        std::cout << "No filepath entered.\n";
        return 1;
    }
#endif
#if defined(_WIN32) || defined(WIN32)
    windows_set_terminal_processing();
#endif
    error_handling::error_handler handler;
    vector<AST::ast_module_ptr> asts = AST::parse_modules(path, handler);
    AST::verify(asts, handler);
    if (handler.has_errors()) {
        handler.display_errors();
        exit(64);
    }

    auto modules = CFG::build_modules(asts, handler);
    if (handler.has_errors()) {
        handler.display_errors();
        exit(64);
    }
    CFG::report_unused_functions(modules, handler);
    CFG::report_type_errors(asts, handler);
    handler.display_warnings();
    if (handler.has_errors()) {
        handler.display_errors();
        exit(64);
    }
    CFG::infer_types(modules);
    cfg_printer().run(modules);

    llvm::InitializeNativeTarget();
    llvm::InitializeNativeTargetAsmPrinter();
    llvm::InitializeNativeTargetAsmParser();
    llvm::InitializeNativeTargetDisassembler();
    esl_jit::create_jit();
    esl_jit::get_jit().add_ir_module(flag == "-check-types" ? compile<compile_core::checked_compiler>(modules)
        : compile<compile_core::compiler>(modules));
    main_fn main_func_ptr = esl_jit::get_jit().get_main_func();
    main_func_ptr(0, nullptr);
    return 0;
}
