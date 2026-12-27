#include "debug-emitter.h"
#include "llvm/IR/DebugInfo.h"
using namespace compile_core;

debug_emitter::debug_emitter(llvm::Module& module, source_file& file, bool is_opt) {
    _builder = std::make_unique<llvm::DIBuilder>(module);
    llvm::DIFile* dfile = llvm::DIFile::get(module.getContext(), llvm::MDString::get(module.getContext(), file.name + ".esl"),
        llvm::MDString::get(module.getContext(), file.path));
    _compile_unit = _builder->createCompileUnit(llvm::dwarf::DW_LANG_C, dfile, "ESL Compiler", is_opt,
        "", 0);
    _types["any"] = _builder->createBasicType("any", 64, llvm::dwarf::DW_ATE_float);
    _types["void"] = _builder->createUnspecifiedType("void");
    _types["ptr"] = _builder->createPointerType(_types["void"], 64);
    _types["int32"] = _builder->createBasicType("int32", 32, llvm::dwarf::DW_ATE_signed);
}

void debug_emitter::add_init_func(llvm::IRBuilder<>& b, llvm::Function* func, source_file& file) {
    // 0th index is for return type
    llvm::DITypeArray type_vec = _builder->getOrCreateTypeArray({ _types["void"], _types["ptr"] });
    llvm::DISubroutineType* fn_sig = _builder->createSubroutineType(type_vec);
    llvm::DIFile* di_file = get_file(file);
    llvm::DISubprogram* debug_func = _builder->createFunction(di_file, func->getName(), llvm::StringRef(),
        di_file, 0, fn_sig, 0, llvm::DINode::FlagPrototyped,
        llvm::DISubprogram::SPFlagDefinition);
    func->setSubprogram(debug_func);
    _scopes.push_back(debug_func);
    // Immediately set the debug location to avoid emitting debug info for wrong function
    b.SetCurrentDebugLocation(llvm::DILocation::get(debug_func->getContext(), 0, 0, debug_func));
}
void debug_emitter::add_new_func(llvm::IRBuilder<>& b, llvm::Function* func, types::function_type& fnty, Token& location) {
    // 0th index is for return type
    vector<llvm::Metadata*> type_vec = { _types["any"], _types["ptr"], _types["ptr"] };
    for (int i = 0; i < fnty.params.size(); i++) type_vec.push_back(_types["any"]);
    llvm::DISubroutineType* fn_sig = _builder->createSubroutineType(_builder->getOrCreateTypeArray(type_vec));

    // TODO: can a synthetic token be passed here?
    llvm::DIFile* file = get_file(*location.str.file);
    int64_t line = location.str.compute_line();
    int64_t col = location.str.compute_column();
    llvm::DISubprogram* debug_func = _builder->createFunction(file, func->getName(), llvm::StringRef(),
        file, line, fn_sig, line,
        llvm::DINode::FlagPrototyped, llvm::DISubprogram::SPFlagDefinition);
    func->setSubprogram(debug_func);
    _scopes.push_back(debug_func);
    // Immediately set the debug location to avoid emitting debug info for wrong function
    llvm::DILocation* loc = llvm::DILocation::get(_scopes.back()->getContext(), line, col, _scopes.back());
    b.SetCurrentDebugLocation(loc);
}
// Both add_scope and pop_scope immediately set debug location to not emit any code to a closed scope
void debug_emitter::add_scope(llvm::IRBuilder<>& b, Token& location) {
    llvm::DIFile* file = get_file(*location.str.file);
    int64_t line = location.str.compute_line();
    int64_t col = location.str.compute_column();
    _scopes.push_back(_builder->createLexicalBlock(_scopes.back(), file, line, col));

    llvm::DILocation* loc = llvm::DILocation::get(_scopes.back()->getContext(), line, col, _scopes.back());
    b.SetCurrentDebugLocation(loc);
}
void debug_emitter::pop_scope(llvm::IRBuilder<>& b, Token& location) {
    _scopes.pop_back();
    int64_t line = location.str.compute_line();
    int64_t col = location.str.compute_column();

    llvm::DILocation* loc = llvm::DILocation::get(_scopes.back()->getContext(), line, col, _scopes.back());
    b.SetCurrentDebugLocation(loc);
}
// We lose a bit of debug info by ignoring synthetic tokens, this should be fixed in the future
void debug_emitter::emit_new_location(llvm::IRBuilder<>& b, Token& location) {
    if (location.is_synthetic) return;
    int64_t line = location.str.compute_line();
    int64_t col = location.str.compute_column();
    llvm::DILocation* loc = llvm::DILocation::get(_scopes.back()->getContext(), line, col, _scopes.back());
    b.SetCurrentDebugLocation(loc);
}
void debug_emitter::add_local_var_decl(llvm::IRBuilder<>& b, llvm::Value* alloca, Token& token, bool is_param, int argnum) {
    if (token.is_synthetic) return;
    int64_t line = token.str.compute_line();
    int64_t col = token.str.compute_column();
    llvm::DIFile* file = get_file(*token.str.file);
    llvm::DILocalVariable* var;
    if (is_param) {
        var = _builder->createParameterVariable(_scopes.back(), token.get_lexeme(), argnum, file, line, _types["any"]);
    } else {
        var = _builder->createAutoVariable(_scopes.back(), token.get_lexeme(), file, line, _types["any"]);
    }
    llvm::DILocation* loc = llvm::DILocation::get(_scopes.back()->getContext(), line, col, _scopes.back());
    _builder->insertDeclare(alloca, var, _builder->createExpression(), loc, b.GetInsertBlock());
}
void debug_emitter::add_global_var(llvm::GlobalVariable* var, Token& token) {
    int64_t line = token.str.compute_line();
    llvm::DIFile* file = get_file(*token.str.file);
    llvm::DIGlobalVariableExpression* debug = _builder->createGlobalVariableExpression(_scopes.back(), token.get_lexeme(),
        llvm::StringRef(), file, line,
        _types["any"], false);
    var->setMetadata(llvm::Metadata::MetadataKind::DIGlobalVariableExpressionKind, debug);
}
void debug_emitter::finalize() {
    _builder->finalize();
}
// TODO: for some reason LLVM decided to crash when using the DIFile constructor that takes StringRefs
// or when using builder->createFile, this is the only solution i could find
llvm::DIFile* debug_emitter::get_file(source_file& file) {
    return llvm::DIFile::get(_compile_unit->getContext(), llvm::MDString::get(_compile_unit->getContext(), file.name + ".esl"), llvm::MDString::get(_compile_unit->getContext(), file.path));
}
