#pragma once
#include "llvm/IR/IRBuilder.h"
#include "llvm/IR/DIBuilder.h"
#include "llvm/IR/Module.h"
#include "../common.h"
#include "../Includes/unorderedDense.h"
#include "../module-defs.h"
#include "../TypedAST/types.h"

namespace llvm {
    class DIScope;
    class DIType;
    class DIFile;
    class DICompileUnit;
}

namespace compile_core {
    class debug_emitter {
    public:
        debug_emitter() = default;
        debug_emitter(llvm::Module& module, source_file& main_module, bool is_opt);
        void add_init_func(llvm::IRBuilder<>& b, llvm::Function* func, source_file& file);
        void add_new_func(llvm::IRBuilder<>& b, llvm::Function* func, types::function_type& fnty, Token& location);
        void add_scope(llvm::IRBuilder<>& b, Token& location);
        void pop_scope(llvm::IRBuilder<>& b, Token& location);
        void emit_new_location(llvm::IRBuilder<>& b, Token& location);
        void add_local_var_decl(llvm::IRBuilder<>& b, llvm::Value* inst, Token& var, bool is_param, int argnum = 0);
        void add_global_var(llvm::GlobalVariable* var, Token& token);
        void finalize();
    private:
        vector<llvm::DIScope*> _scopes;
        ankerl::unordered_dense::map<std::string_view, llvm::DIType*> _types;
        ankerl::unordered_dense::map<string, llvm::DIFile*> _files;
        std::unique_ptr<llvm::DIBuilder> _builder;
        llvm::DICompileUnit* _compile_unit;

        llvm::DIFile* get_file(source_file& file);
    };
}
