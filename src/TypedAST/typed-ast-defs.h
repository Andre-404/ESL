#pragma once
#include "types.h"
#include "../AST/ast-debug-info.h"
#include <variant>
#include <utility>

// Introduces types for all expressions to the AST
// Lowers some operations to make codegen easier(eg. for loops are transformed into while loops)
// Creates connections between variables reads/stores and variable declarations

namespace llvm {
    struct Value;
}

namespace CFG {
    using std::shared_ptr;
    enum class node_type {
        VAR_DECL,
        VAR_STORE,
        VAR_READ,
        VAR_NATIVE_READ,

        ARITHMETIC,
        COMPARISON, // Includes && and ||
        INSTANCEOF,
        UNARY,

        LITERAL,

        ARRAY,
        HASHMAP,
        COLLECTION_SET,
        COLLECTION_GET,

        CONDITIONAL,

        CALL,
        INVOKE,
        NEW,

        SPAWN,

        CLOSURE, // All local functions fall under this
        FUNC_DECL,
        EXPR_STMT,
        RETURN,

        UNCOND_JMP,

        IF,
        WHILE,
        SWITCH,

        CLASS_DECL,
        INST_SET,
        INST_GET,

        // Misc
        BLOCK_EDGE
    };

    struct var_decl;
    struct var_read;
    struct var_store;
    struct var_read_native;
    struct arithmetic_expr;
    struct comparison_expr;
    struct instanceof_expr;
    struct unary_expr;
    struct literal_expr;
    struct hashmap_expr;
    struct array_expr;
    struct collection_get;
    struct collection_set;
    struct conditional_expr;
    struct call_expr;
    struct invoke_expr;
    struct new_expr;
    struct spawn_stmt;
    struct create_closure_expr;
    struct func_decl;
    struct expr_stmt;
    struct return_stmt;
    struct uncond_jump;
    struct if_stmt;
    struct while_stmt;
    struct switch_stmt;
    struct class_decl;
    struct inst_get;
    struct inst_set;
    struct scope_edge;

    class visitor {
    public:
        virtual ~visitor() = default;

        virtual void visit(var_decl& decl) = 0;
        virtual void visit(var_read& expr) = 0;
        virtual void visit(var_store& expr) = 0;
        virtual void visit(var_read_native& expr) = 0;
        virtual void visit(arithmetic_expr& expr) = 0;
        virtual void visit(comparison_expr& expr) = 0;
        virtual void visit(instanceof_expr& expr) = 0;
        virtual void visit(unary_expr& expr) = 0;
        virtual void visit(literal_expr& expr) = 0;
        virtual void visit(hashmap_expr& expr) = 0;
        virtual void visit(array_expr& expr) = 0;
        virtual void visit(collection_get& expr) = 0;
        virtual void visit(collection_set& expr) = 0;
        virtual void visit(conditional_expr& expr) = 0;
        virtual void visit(call_expr& expr) = 0;
        virtual void visit(invoke_expr& expr) = 0;
        virtual void visit(new_expr& expr) = 0;
        virtual void visit(spawn_stmt& stmt) = 0;
        virtual void visit(create_closure_expr& expr) = 0;
        virtual void visit(func_decl& decl) = 0;
        virtual void visit(expr_stmt& stmt) = 0;
        virtual void visit(return_stmt& stmt) = 0;
        virtual void visit(uncond_jump& stmt) = 0;
        virtual void visit(if_stmt& stmt) = 0;
        virtual void visit(while_stmt& stmt) = 0;
        virtual void visit(switch_stmt& stmt) = 0;
        virtual void visit(class_decl& decl) = 0;
        virtual void visit(inst_get& expr) = 0;
        virtual void visit(inst_set& expr) = 0;
        virtual void visit(scope_edge& stmt) = 0;
    };

    class codegen_visitor {
    public:
        virtual ~codegen_visitor() = default;
        virtual llvm::Value* visit(var_decl& decl) = 0;
        virtual llvm::Value* visit(var_read& expr) = 0;
        virtual llvm::Value* visit(var_store& expr) = 0;
        virtual llvm::Value* visit(var_read_native& expr) = 0;
        virtual llvm::Value* visit(arithmetic_expr& expr) = 0;
        virtual llvm::Value* visit(comparison_expr& expr) = 0;
        virtual llvm::Value* visit(instanceof_expr& expr) = 0;
        virtual llvm::Value* visit(unary_expr& expr) = 0;
        virtual llvm::Value* visit(literal_expr& expr) = 0;
        virtual llvm::Value* visit(hashmap_expr& expr) = 0;
        virtual llvm::Value* visit(array_expr& expr) = 0;
        virtual llvm::Value* visit(collection_get& expr) = 0;
        virtual llvm::Value* visit(collection_set& expr) = 0;
        virtual llvm::Value* visit(conditional_expr& expr) = 0;
        virtual llvm::Value* visit(call_expr& expr) = 0;
        virtual llvm::Value* visit(invoke_expr& expr) = 0;
        virtual llvm::Value* visit(new_expr& expr) = 0;
        virtual llvm::Value* visit(spawn_stmt& stmt) = 0;
        virtual llvm::Value* visit(create_closure_expr& expr) = 0;
        virtual llvm::Value* visit(func_decl& decl) = 0;
        virtual llvm::Value* visit(expr_stmt& stmt) = 0;
        virtual llvm::Value* visit(return_stmt& stmt) = 0;
        virtual llvm::Value* visit(uncond_jump& stmt) = 0;
        virtual llvm::Value* visit(if_stmt& stmt) = 0;
        virtual llvm::Value* visit(while_stmt& stmt) = 0;
        virtual llvm::Value* visit(switch_stmt& stmt) = 0;
        virtual llvm::Value* visit(class_decl& decl) = 0;
        virtual llvm::Value* visit(inst_get& stmt) = 0;
        virtual llvm::Value* visit(inst_set& stmt) = 0;
        virtual llvm::Value* visit(scope_edge& stmt) = 0;
    };

    struct cfg_node {
        const node_type type;

        explicit cfg_node(node_type type) : type(type) {}
        virtual ~cfg_node() = default;
        virtual void accept(visitor& vis) = 0;
        virtual llvm::Value* codegen(codegen_visitor& vis) = 0;
    };
    using node_ptr = shared_ptr<cfg_node>;

    struct typed_expr : cfg_node {
        types::type expr_type;

        using cfg_node::cfg_node;
    };
    using expr_ptr = shared_ptr<typed_expr>;

    // Base of every node: Node is the node itself, Type its tag
    template<typename Node, node_type Type, typename Base = cfg_node>
    struct node_base : Base {
        node_base() : Base(Type) {}
        void accept(visitor& vis) override { vis.visit(static_cast<Node&>(*this)); }
        llvm::Value* codegen(codegen_visitor& vis) override { return vis.visit(static_cast<Node&>(*this)); }
    };

    enum class var_kind {
        LOCAL,
        GLOBAL,
        // To optimize calling functions/instantiating classes
        GLOBAL_FUNC
    };

    struct var_decl : node_base<var_decl, node_type::VAR_DECL> {
        var_kind kind;
        AST::var_decl_debug_info dbg_info;
        uint64_t uuid;
        // Only for globals, the type of a local changes from statement to statement
        types::type decl_type;
        static inline uint64_t instance_count = 0;

        explicit var_decl(var_kind kind) : kind(kind), uuid(instance_count++) {}
    };

    struct var_read : node_base<var_read, node_type::VAR_READ, typed_expr> {
        shared_ptr<var_decl> var;
        AST::var_read_debug_info dbg_info;

        var_read(shared_ptr<var_decl> var, AST::var_read_debug_info dbg_info)
            : var(std::move(var)), dbg_info(std::move(dbg_info)) { expr_type = this->var->decl_type; }
    };

    struct var_store : node_base<var_store, node_type::VAR_STORE, typed_expr> {
        shared_ptr<var_decl> var;
        expr_ptr to_store;
        AST::var_store_debug_info dbg_info;

        var_store(shared_ptr<var_decl> var, expr_ptr to_store, AST::var_store_debug_info dbg_info)
            : var(std::move(var)), to_store(std::move(to_store)), dbg_info(std::move(dbg_info)) {}
    };

    struct var_read_native : node_base<var_read_native, node_type::VAR_NATIVE_READ, typed_expr> {
        string native_name;
        AST::var_read_debug_info dbg_info;

        var_read_native(string name, types::function_type& native, AST::var_read_debug_info dbg_info)
            : native_name(std::move(name)), dbg_info(std::move(dbg_info)) { expr_type = native; }
    };

    enum class arithmetic_op {
        ADD,
        SUB,
        MUL,
        DIV,
        IDIV,
        MOD,
        AND,
        OR,
        XOR,
        BITSHIFT_L,
        BITSHIFT_R,
    };

    struct arithmetic_expr : node_base<arithmetic_expr, node_type::ARITHMETIC, typed_expr> {
        arithmetic_op op_type;
        expr_ptr lhs;
        expr_ptr rhs;
        AST::binary_expr_debug_info dbg_info;

        arithmetic_expr(expr_ptr lhs, expr_ptr rhs, arithmetic_op op_type, AST::binary_expr_debug_info dbg_info)
            : op_type(op_type), lhs(std::move(lhs)), rhs(std::move(rhs)), dbg_info(std::move(dbg_info)) {}
    };

    enum class comparison_op {
        LESS,
        LESSEQ,
        GREAT,
        GREATEQ,
        EQUAL,
        NOT_EQUAL,
        AND,
        OR
    };

    struct comparison_expr : node_base<comparison_expr, node_type::COMPARISON, typed_expr> {
        comparison_op op_type;
        expr_ptr lhs;
        expr_ptr rhs;
        AST::binary_expr_debug_info dbg_info;

        comparison_expr(expr_ptr lhs, expr_ptr rhs, comparison_op op_type, AST::binary_expr_debug_info dbg_info)
            : op_type(op_type), lhs(std::move(lhs)), rhs(std::move(rhs)), dbg_info(std::move(dbg_info)) {}
    };

    struct instanceof_expr : node_base<instanceof_expr, node_type::INSTANCEOF, typed_expr> {
        expr_ptr lhs;
        shared_ptr<types::class_type> class_type;
        AST::binary_expr_debug_info dbg_info;

        instanceof_expr(expr_ptr lhs, shared_ptr<types::class_type> class_type, AST::binary_expr_debug_info dbg_info)
            : lhs(std::move(lhs)), class_type(std::move(class_type)), dbg_info(std::move(dbg_info)) {}
    };

    enum class unary_op {
        INC_PRE,
        INC_POST,
        DEC_PRE,
        DEC_POST,
        NEG,
        FNEG,
        BIN_NEG,
    };

    struct unary_expr : node_base<unary_expr, node_type::UNARY, typed_expr> {
        unary_op op_type;
        expr_ptr rhs;
        AST::unary_expr_debug_info dbg_info;

        unary_expr(expr_ptr rhs, unary_op op_type, AST::unary_expr_debug_info dbg_info)
            : op_type(op_type), rhs(std::move(rhs)), dbg_info(std::move(dbg_info)) {}
    };

    // void* is used to signal a nil value
    using literal = std::variant<double, bool, void*, string>;
    inline types::kind_set literal_kind(const literal& value) {
        constexpr types::kind_set kinds[] = { types::NUMBER, types::BOOL, types::NIL, types::STRING };
        return kinds[value.index()];
    }

    struct literal_expr : node_base<literal_expr, node_type::LITERAL, typed_expr> {
        literal val;
        AST::literal_debug_info dbg_info;

        literal_expr(literal val, AST::literal_debug_info dbg_info)
            : val(std::move(val)), dbg_info(std::move(dbg_info)) { expr_type = literal_kind(this->val); }
    };

    struct hashmap_expr : node_base<hashmap_expr, node_type::HASHMAP, typed_expr> {
        // Fields sorted in the order they appear in, important to eval them in that order
        vector<std::pair<string, expr_ptr>> fields;
        types::collection_site site { { types::HASHMAP }, types::EMPTY };
        AST::struct_literal_debug_info dbg_info;

        hashmap_expr(vector<std::pair<string, expr_ptr>> fields, AST::struct_literal_debug_info dbg_info)
            : fields(std::move(fields)), dbg_info(std::move(dbg_info)) {}
    };

    struct array_expr : node_base<array_expr, node_type::ARRAY, typed_expr> {
        vector<expr_ptr> fields;
        types::collection_site site { { types::ARRAY }, types::EMPTY };
        AST::array_literal_debug_info dbg_info;

        array_expr(vector<expr_ptr> fields, AST::array_literal_debug_info dbg_info)
            : fields(std::move(fields)), dbg_info(std::move(dbg_info)) {}
    };

    struct collection_get : node_base<collection_get, node_type::COLLECTION_GET, typed_expr> {
        expr_ptr collection;
        expr_ptr field;
        AST::collection_access_debug_info dbg_info;

        collection_get(expr_ptr collection, expr_ptr field, AST::collection_access_debug_info dbg_info)
            : collection(std::move(collection)), field(std::move(field)), dbg_info(std::move(dbg_info)) {}
    };

    enum class set_type {
        SET,
        ADD_SET,
        SUB_SET,
        MUL_SET,
        DIV_SET,
        REM_SET,
        AND_SET,
        OR_SET,
        XOR_SET,
        INC_POST,
        DEC_POST,
    };

    struct collection_set : node_base<collection_set, node_type::COLLECTION_SET, typed_expr> {
        expr_ptr collection;
        expr_ptr field;
        expr_ptr to_store;
        set_type operation_type;
        AST::collection_set_debug_info dbg_info;

        collection_set(expr_ptr collection, expr_ptr field, expr_ptr to_store, set_type operation_type,
            AST::collection_set_debug_info dbg_info)
            : collection(std::move(collection)), field(std::move(field)), to_store(std::move(to_store)),
            operation_type(operation_type), dbg_info(std::move(dbg_info)) {}
    };

    struct conditional_expr : node_base<conditional_expr, node_type::CONDITIONAL, typed_expr> {
        expr_ptr cond;
        expr_ptr then_expr;
        expr_ptr else_expr;
        AST::conditional_expr_debug_info dbg_info;

        conditional_expr(expr_ptr cond, expr_ptr then_expr, expr_ptr else_expr, AST::conditional_expr_debug_info dbg_info)
            : cond(std::move(cond)), then_expr(std::move(then_expr)), else_expr(std::move(else_expr)),
            dbg_info(std::move(dbg_info)) {}
    };

    struct call_expr : node_base<call_expr, node_type::CALL, typed_expr> {
        expr_ptr callee;
        vector<expr_ptr> args;
        AST::call_expr_debug_info dbg_info;

        call_expr(expr_ptr callee, vector<expr_ptr> args, AST::call_expr_debug_info dbg_info)
            : callee(std::move(callee)), args(std::move(args)), dbg_info(std::move(dbg_info)) {}
    };

    struct invoke_expr : node_base<invoke_expr, node_type::INVOKE, typed_expr> {
        expr_ptr inst;
        vector<expr_ptr> args;
        string field;
        AST::invoke_expr_debug_info dbg_info;

        invoke_expr(expr_ptr inst, string field, vector<expr_ptr> args, AST::invoke_expr_debug_info dbg_info)
            : inst(std::move(inst)), args(std::move(args)), field(std::move(field)), dbg_info(std::move(dbg_info)) {}
    };

    struct new_expr : node_base<new_expr, node_type::NEW, typed_expr> {
        shared_ptr<types::class_type> klass;
        types::alloc_site site;
        vector<expr_ptr> args;
        AST::new_expr_debug_info dbg_info;

        new_expr(shared_ptr<types::class_type> klass, vector<expr_ptr> args, AST::new_expr_debug_info dbg_info)
            : klass(std::move(klass)), site(types::INSTANCE, this->klass.get()), args(std::move(args)),
            dbg_info(std::move(dbg_info)) {}
    };

    struct typed_block {
        vector<node_ptr> stmts;
        // If this block terminates no need to put a br instruction at the end of it when emitting IR
        bool terminates = false;
    };

    struct typed_function {
        typed_block block;
        vector<shared_ptr<var_decl>> args;
        // First is the variable of an outer function to store in the closure (can be a local or a freevar),
        // second is the variable used inside this function
        vector<std::pair<shared_ptr<var_decl>, shared_ptr<var_decl>>> freevars;
        shared_ptr<types::function_type> fn_ty;

        explicit typed_function(shared_ptr<types::function_type> fn_ty) : fn_ty(std::move(fn_ty)) {}
    };

    struct create_closure_expr : node_base<create_closure_expr, node_type::CLOSURE, typed_expr> {
        shared_ptr<typed_function> fn;
        AST::func_literal_debug_info dbg_info;

        create_closure_expr(shared_ptr<typed_function> fn, AST::func_literal_debug_info dbg_info)
            : fn(std::move(fn)), dbg_info(std::move(dbg_info)) { expr_type = *this->fn->fn_ty; }
    };

    struct func_decl : node_base<func_decl, node_type::FUNC_DECL> {
        shared_ptr<typed_function> fn;
        AST::func_decl_debug_info dbg_info;
        // To store the function object to a variable
        uint64_t global_var_uuid;

        func_decl(shared_ptr<typed_function> fn, AST::func_decl_debug_info dbg_info, uint64_t global_var_uuid)
            : fn(std::move(fn)), dbg_info(std::move(dbg_info)), global_var_uuid(global_var_uuid) {}
    };

    struct expr_stmt : node_base<expr_stmt, node_type::EXPR_STMT> {
        expr_ptr expr;

        explicit expr_stmt(expr_ptr expr) : expr(std::move(expr)) {}
    };

    struct spawn_stmt : node_base<spawn_stmt, node_type::SPAWN> {
        bool is_invoke;
        expr_ptr call;
        AST::spawn_stmt_debug_info dbg_info;

        spawn_stmt(expr_ptr call, bool is_invoke, AST::spawn_stmt_debug_info dbg_info)
            : is_invoke(is_invoke), call(std::move(call)), dbg_info(std::move(dbg_info)) {}
    };

    struct return_stmt : node_base<return_stmt, node_type::RETURN> {
        expr_ptr expr;
        AST::return_stmt_debug_info dbg_info;

        return_stmt(expr_ptr expr, AST::return_stmt_debug_info dbg_info)
            : expr(std::move(expr)), dbg_info(std::move(dbg_info)) {}
    };

    enum class jump_type {
        BREAK,
        CONTINUE,
        ADVANCE
    };

    struct uncond_jump : node_base<uncond_jump, node_type::UNCOND_JMP> {
        jump_type jmp_type;
        AST::uncond_jmp_debug_info dbg_info;

        uncond_jump(jump_type jmp_type, AST::uncond_jmp_debug_info dbg_info)
            : jmp_type(jmp_type), dbg_info(std::move(dbg_info)) {}
    };

    struct if_stmt : node_base<if_stmt, node_type::IF> {
        expr_ptr cond;
        typed_block then_block;
        typed_block else_block;
        AST::if_stmt_debug_info dbg_info;

        if_stmt(expr_ptr cond, AST::if_stmt_debug_info dbg_info)
            : cond(std::move(cond)), dbg_info(std::move(dbg_info)) {}
    };

    struct while_stmt : node_base<while_stmt, node_type::WHILE> {
        expr_ptr cond;
        typed_block loop_body;
        // Used to implement for loop
        expr_ptr after_loop_expr;
        AST::while_stmt_debug_info dbg_info;

        while_stmt(expr_ptr cond, AST::while_stmt_debug_info dbg_info, expr_ptr after_loop_expr = nullptr)
            : cond(std::move(cond)), after_loop_expr(std::move(after_loop_expr)), dbg_info(std::move(dbg_info)) {}
    };

    struct switch_stmt : node_base<switch_stmt, node_type::SWITCH> {
        expr_ptr cond;
        // Each constant has a literal and the index of the case it leads to
        // No constant leads to the default case
        vector<std::pair<literal, int>> constants;
        // -1 without a default case
        int default_case_block_num = -1;
        vector<typed_block> cases;
        AST::switch_stmt_debug_info dbg_info;
        bool contains_strings = false;

        switch_stmt(expr_ptr cond, AST::switch_stmt_debug_info dbg_info)
            : cond(std::move(cond)), dbg_info(std::move(dbg_info)) {}
    };

    struct class_method {
        shared_ptr<typed_function> code;
        AST::method_debug_info dbg;
    };

    struct class_decl : node_base<class_decl, node_type::CLASS_DECL> {
        // Privates are prefixed with "priv."
        // The int is the method's index in the method array of the class
        std::unordered_map<string, std::pair<class_method, int>> methods;
        shared_ptr<types::class_type> class_type;
        string parent_class_name; // Used for chaining classes to implement 'instanceof' operator
        // To store the class object to a variable
        string full_name;

        // Name is contained in dbg_info
        AST::class_decl_debug_info dbg_info;

        class_decl(shared_ptr<types::class_type> class_type, AST::class_decl_debug_info dbg_info,
            std::unordered_map<string, std::pair<class_method, int>> methods)
            : methods(std::move(methods)), class_type(std::move(class_type)), dbg_info(std::move(dbg_info)) {
            full_name = this->class_type->name;
            if (auto& parent = this->class_type->parent) parent_class_name = parent->name;
        }
    };

    struct inst_get : node_base<inst_get, node_type::INST_GET, typed_expr> {
        expr_ptr instance;
        string field;
        AST::inst_get_debug_info dbg_info;

        inst_get(expr_ptr instance, string field, AST::inst_get_debug_info dbg_info)
            : instance(std::move(instance)), field(std::move(field)), dbg_info(std::move(dbg_info)) {}
    };

    struct inst_set : node_base<inst_set, node_type::INST_SET, typed_expr> {
        expr_ptr instance;
        string field;
        expr_ptr to_store;
        set_type operation_type;
        AST::inst_set_debug_info dbg_info;

        inst_set(expr_ptr instance, string field, expr_ptr to_store, set_type operation_type, AST::inst_set_debug_info dbg_info)
            : instance(std::move(instance)), field(std::move(field)), to_store(std::move(to_store)),
            operation_type(operation_type), dbg_info(std::move(dbg_info)) {}
    };

    // Misc
    enum class scope_edge_type {
        START,
        END
    };

    // Used for better debug info and to know which variables to remove when exiting scope and for generating runtime debug info
    struct scope_edge : node_base<scope_edge, node_type::BLOCK_EDGE> {
        scope_edge_type edge_type;
        Token location;
        // Variables to pop from the variable map
        vector<uint64_t> to_pop;

        scope_edge(scope_edge_type edge_type, Token location, vector<uint64_t> to_pop)
            : edge_type(edge_type), location(std::move(location)), to_pop(std::move(to_pop)) {}
    };

    // What a top-level name refers to, functions are variables
    using symbol = std::variant<shared_ptr<var_decl>, shared_ptr<types::class_type>>;

    // Typed AST of one ast_module
    struct typed_module {
        source_file* file;
        // Dotted module name
        string name;
        // One for each function too
        vector<shared_ptr<var_decl>> globals;
        // Functions and classes, each one only uses itself and the ones before it
        vector<node_ptr> declarations;
        // Top-level statements
        shared_ptr<typed_function> init;
        // The `pub` names
        std::unordered_map<string, symbol> exports;
    };
    using typed_module_ptr = std::unique_ptr<typed_module>;
}
