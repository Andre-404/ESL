#pragma once
#include "../Includes/unorderedDense.h"
#include "../TypedAST/typed-ast-defs.h"
#include "debug-emitter.h"
#include "CompilerParts/comptime-values.h"
#include "CompilerParts/runtime-typecheck.h"
#include "CompilerParts/inst-builder.h"

#include "llvm/IR/IRBuilder.h"
#include "llvm/ExecutionEngine/Orc/ThreadSafeModule.h"

#include <stack>

namespace llvm {
    class Type;
    class Function;
}

template<class T, class K>
using fast_map = ankerl::unordered_dense::map<T, K>;

namespace compile_core {
    struct compiled_class {
        llvm::Constant* class_ptr;
        // Nulled [N x Value] that create_inst copies into a fresh instance. Just the fields: the
        // header and class pointer are the runtime's job now.
        llvm::GlobalVariable* field_template_ptr;
        vector<llvm::Constant*> method_arr;
    };

    class compiler : public CFG::codegen_visitor {
    public:
        compiler(source_file& main_file, fast_map<string, std::shared_ptr<types::function_type>>& natives, const llvm::DataLayout& DL);
        llvm::orc::ThreadSafeModule compile(const vector<CFG::typed_module_ptr>& modules, string main_fn_name);

        #pragma region Visitor pattern
        llvm::Value* visit(CFG::var_decl& decl) override;
        llvm::Value* visit(CFG::var_read& expr) override;
        llvm::Value* visit(CFG::var_store& expr) override;
        llvm::Value* visit(CFG::var_read_native& expr) override;
        llvm::Value* visit(CFG::arithmetic_expr& expr) override;
        llvm::Value* visit(CFG::comparison_expr& expr) override;
        llvm::Value* visit(CFG::instanceof_expr& expr) override;
        llvm::Value* visit(CFG::unary_expr& expr) override;
        llvm::Value* visit(CFG::literal_expr& expr) override;
        llvm::Value* visit(CFG::hashmap_expr& expr) override;
        llvm::Value* visit(CFG::array_expr& expr) override;
        llvm::Value* visit(CFG::collection_get& expr) override;
        llvm::Value* visit(CFG::collection_set& expr) override;
        llvm::Value* visit(CFG::conditional_expr& expr) override;
        llvm::Value* visit(CFG::call_expr& expr) override;
        llvm::Value* visit(CFG::invoke_expr& expr) override;
        llvm::Value* visit(CFG::new_expr& expr) override;
        llvm::Value* visit(CFG::spawn_stmt& stmt) override;
        llvm::Value* visit(CFG::create_closure_expr& expr) override;
        llvm::Value* visit(CFG::func_decl& stmt) override;
        llvm::Value* visit(CFG::expr_stmt& stmt) override;
        llvm::Value* visit(CFG::return_stmt& stmt) override;
        llvm::Value* visit(CFG::uncond_jump& stmt) override;
        llvm::Value* visit(CFG::if_stmt& stmt) override;
        llvm::Value* visit(CFG::while_stmt& stmt) override;
        llvm::Value* visit(CFG::switch_stmt& stmt) override;
        llvm::Value* visit(CFG::class_decl& stmt) override;
        llvm::Value* visit(CFG::inst_get& expr) override;
        llvm::Value* visit(CFG::inst_set& expr) override;
        llvm::Value* visit(CFG::scope_edge& stmt) override;
        #pragma endregion
    protected:
        // Integers are uuids of var_decl instances
        fast_map<uint64_t, llvm::Value*> _variables;

        // Maps uuids of classes to global variable holding the class struct
        fast_map<string, compiled_class> _classes;
        fast_map<string, llvm::Value*> _native_functions;
        debug_emitter _debug_emitter;

        std::unique_ptr<llvm::LLVMContext> _ctx;
        llvm::IRBuilder<> _builder;
        std::unique_ptr<llvm::Module> _cur_module;

        std::stack<llvm::Function*> _in_progress_funcs;
        std::stack<llvm::BasicBlock*> _continue_jump_dest;
        // Both loops and switch statement push to _break_jump_dest
        std::stack<llvm::BasicBlock*> _break_jump_dest;
        std::stack<llvm::BasicBlock*> _advance_jump_dest;

        // Must stay first: it creates the layouts and function declarations everything else uses
        runtime_bridge _bridge;
        type_helper _tyhelp;
        comptime_values _ct;
        runtime_typecheck _rt;
        inst_builder _inst_builder;

        // LLVM stuff
        void setup_module(const llvm::DataLayout& DL);
        // Emits everything in the module, returns the function that runs its top-level statements
        llvm::Function* codegen_module(const CFG::typed_module& module);
        // Starts the runtime and calls inits
        void create_main_entrypoint(string entrypoint_name, const vector<llvm::Function*>& inits);
        void past_allocas(std::function<void(llvm::IRBuilder<>&)> func);

        #pragma region Helpers
        // Branching
        void create_if(llvm::Value* cond, std::function<void()> then, std::function<void()> _else);

        // Codegen functions(take in a CFG expression and transform into LLVM IR)
        // Made to avoid monolithic functions that contain a bunch of builder calls
        // A side typed number or string at compile time decides which addition it has to be
        llvm::Value* codegen_binary_add(llvm::Value* lhs, llvm::Value* rhs, Token op,
            const types::type& lhs_ty, const types::type& rhs_ty);
        // Returns the new value for `stored op= val`
        llvm::Value* codegen_compound(CFG::set_type op, llvm::Value* stored, llvm::Value* val, const types::type& stored_ty,
            const types::type& val_ty, const string& err, Token dbg);
        // i1 truthiness of val, a constant when its type decides it
        llvm::Value* codegen_truthy(llvm::Value* val, const types::type& ty);
        llvm::Value* codegen_logic_ops(const CFG::expr_ptr lhs, const CFG::expr_ptr rhs, const CFG::comparison_op op);
        llvm::Value* codegen_cmp(const CFG::expr_ptr expr1, const CFG::expr_ptr expr2, const bool neg);
        llvm::Value* codegen_neg(llvm::Value* rhs, const types::type& type, const CFG::unary_op op, const Token dbg);
        void codegen_block(const CFG::typed_block& block);
        llvm::Value* codegen_increment(const CFG::unary_op op, const CFG::expr_ptr expr, const Token dbg);
        llvm::Value* codegen_var_increment(const CFG::unary_op op, const std::shared_ptr<CFG::var_read> expr, Token dbg);
        llvm::Value* codegen_inst_increment(const CFG::unary_op op, const std::shared_ptr<CFG::inst_get> expr, Token dbg);
        llvm::Value* codegen_var_read(std::shared_ptr<CFG::var_decl> var, const types::type& ty);
        llvm::Value* codegen_var_store(std::shared_ptr<CFG::var_decl> var, llvm::Value* to_store, const types::type& ty);

        // Functions helpers
        llvm::Function* start_func_def(types::function_type& fn_ty, Token& loc);
        void declare_func_args(const vector<std::shared_ptr<CFG::var_decl>>& args);

        // Array optimization
        llvm::Value* decouple_set_operation(llvm::Value* stored_val, llvm::Value* new_val, CFG::set_type op_ty, Token dbg);
        llvm::Value* get_arr_element(llvm::Value* arr, llvm::Value* index, bool opt, const types::type& elem_ty, Token dbg);
        llvm::Value* get_map_element(llvm::Value* map, llvm::Value* field, bool opt, Token dbg);
        llvm::Value* set_arr_element(llvm::Value* arr, llvm::Value* index, llvm::Value* val, bool opt_idx, CFG::collection_set& expr);
        llvm::Value* set_map_element(llvm::Value* map, llvm::Value* field, llvm::Value* val, bool opt_idx, CFG::collection_set& expr);
        // Switch stmt stuff
        llvm::ConstantInt* create_switch_constant_int(std::variant<double, bool, void*, string>& constant);
        vector<llvm::BasicBlock*> create_n_case_blocks(int n);
        llvm::Value* create_seq_cmp(llvm::Value* comp_val, vector<std::pair<std::variant<double, bool, void*, string>, int>>& constants);

        // Class helpers
        // Generates a function that maps the name of a member to its slot, or to -1
        llvm::Function* create_str_to_idx_func(const string& fn_name, const auto& members);
        // Emits the class object and declares its methods, visit generates their code
        void declare_class(CFG::class_decl& decl);
        void codegen_method(string classname, CFG::class_method& method, llvm::Constant* subclass_idx_start,
            llvm::Constant* subclass_idx_end);

        // Multithreading
        // Unfortunately right now we need to create a thread wrapper for each spawn statement
        llvm::Function* create_thread_wrapper(llvm::FunctionType* func_type, int num_args);
        void setup_thread_creation(llvm::FunctionCallee callee, vector<llvm::Value*>& args);

        // Misc
        llvm::Function* safe_get_func(const string& name);
        void generate_native_funcs(fast_map<string, std::shared_ptr<types::function_type>>& natives);
        #pragma endregion
    };
}
