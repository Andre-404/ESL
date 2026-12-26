#include <iostream>
#include <filesystem>
#include "ErrorHandling/errorHandler.h"
#include "Parsing/modules.h"
#include "Codegen/checked-compiler.h"
#include "Runtime/JIT/JIT.h"
#include "llvm/Support/TargetSelect.h"
#include "SemanticAnalysis/semanticAnalyzer.h"
#include "Codegen/Passes/AST/ast-verifier.h"
#include "Codegen/Passes/TypedAST/build-modules.h"
#include "TypedAST/type-rules.h"
#include "Codegen/Passes/CFG/infer-types.h"
#include "Codegen/Passes/CFG/type-errors.h"
#include "Codegen/Passes/CFG/unused-functions.h"
#include "Codegen/Passes/CFG/cfg-printer.h"

#if defined(_WIN32) || defined(WIN32)
#include <windows.h>

static void windowsSetTerminalProcessing(){
    // Windows supports ANSI escape sequences, but they must be manually enabled
    HANDLE handleOut = GetStdHandle(STD_OUTPUT_HANDLE);
    DWORD consoleMode;
    GetConsoleMode( handleOut , &consoleMode);
    consoleMode |= ENABLE_VIRTUAL_TERMINAL_PROCESSING;
    consoleMode |= ENABLE_PROCESSED_OUTPUT;
    SetConsoleMode( handleOut , consoleMode );
};
#endif

template<class compiler>
static auto compile(const vector<CFG::typed_module_ptr>& modules) {
    return compiler(*modules.back()->file, types::native_functions(), ESLJIT::getJIT().getDL()).compile(modules, "func.main");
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
    if(argc == 2) {
        path = string(argv[1]);
        flag = "-jit";
    }
    else if(argc == 3){
        path = string(argv[1]);
        flag = string(argv[2]);
    }
    else{
        std::cout<<"No filepath entered.\n";
        return 1;
    }
#endif
#if defined(_WIN32) || defined(WIN32)
    windowsSetTerminalProcessing();
#endif
    errorHandler::ErrorHandler handler;
    vector<AST::ast_module_ptr> ASTmodules = AST::parse_modules(path, handler);
    AST::verify(ASTmodules, handler);
    if(handler.hasErrors()){
        handler.displayErrors();
        exit(64);
    }

    auto modules = CFG::build_modules(ASTmodules, handler);
    if(handler.hasErrors()){
        handler.displayErrors();
        exit(64);
    }
    CFG::report_unused_functions(modules, handler);
    CFG::report_type_errors(ASTmodules, handler);
    handler.displayWarnings();
    if(handler.hasErrors()){
        handler.displayErrors();
        exit(64);
    }
    CFG::infer_types(modules);
    CFGPrinter().run(modules);

    llvm::InitializeNativeTarget();
    llvm::InitializeNativeTargetAsmPrinter();
    llvm::InitializeNativeTargetAsmParser();
    llvm::InitializeNativeTargetDisassembler();
    ESLJIT::createJIT();
    ESLJIT::getJIT().addIRModule(flag == "-check-types" ? compile<compileCore::checked_compiler>(modules)
                                                        : compile<compileCore::Compiler>(modules));
    MainFn mainFuncPtr = ESLJIT::getJIT().getMainFunc();
    mainFuncPtr(0, nullptr);
    return 0;
}
