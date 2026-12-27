#include "definite-assignment.h"
#include "../../../TypedAST/typed-ast-walker.h"
#include <set>
#include <utility>

using namespace CFG;
using field_set = std::set<string>;

static bool is_this(const var_decl& var) { return var.dbg_info.var_name.get_lexeme() == "this"; }
static bool is_this(const expr_ptr& expr) {
    return expr->type == node_type::VAR_READ && is_this(*static_cast<var_read&>(*expr).var);
}

namespace {
    class constructor_walker : typed_ast_walker {
        field_set _maybe_unassigned;
        // At the end of the constructor these never need a nil
        field_set _definitely_assigned;

        void read_field(const string& name) {
            if (_maybe_unassigned.contains(name)) _definitely_assigned.erase(name);
        }
        // For code that gets `this`, it can read any field
        void read_all_fields() { for (auto& name : _maybe_unassigned) _definitely_assigned.erase(name); }

        // For code that may not run, the fields it assigns still count as unassigned after it
        void walk_optional(const auto& code) {
            auto before = _maybe_unassigned;
            walk(code);
            _maybe_unassigned = std::move(before);
        }
        // Only one of them runs, a field is assigned after it if both assign it
        void walk_either(const auto& first, const auto& second) {
            auto other = _maybe_unassigned;
            walk(first);
            std::swap(_maybe_unassigned, other);
            walk(second);
            _maybe_unassigned.insert(other.begin(), other.end());
        }

        void visit(var_read& expr) override { if (is_this(*expr.var)) read_all_fields(); }
        void visit(create_closure_expr& expr) override {
            for (auto& [outer, inner] : expr.fn->freevars) if (is_this(*outer)) read_all_fields();
        }
        // Whoever called `new` gets the instance
        void visit(return_stmt&) override { read_all_fields(); }
        void visit(inst_get& expr) override {
            if (is_this(expr.instance)) read_field(expr.field);
            else walk(expr.instance);
        }
        void visit(inst_set& expr) override {
            if (!is_this(expr.instance)) return typed_ast_walker::visit(expr);
            // this.x += 1 reads x too
            if (expr.operation_type != set_type::SET) read_field(expr.field);
            walk(expr.to_store);
            _maybe_unassigned.erase(expr.field);
        }

        void visit(comparison_expr& expr) override {
            walk(expr.lhs);
            if (expr.op_type == comparison_op::AND || expr.op_type == comparison_op::OR) walk_optional(expr.rhs);
            else walk(expr.rhs);
        }
        void visit(conditional_expr& expr) override {
            walk(expr.cond);
            walk_either(expr.then_expr, expr.else_expr);
        }
        void visit(if_stmt& stmt) override {
            walk(stmt.cond);
            walk_either(stmt.then_block, stmt.else_block);
        }
        void visit(while_stmt& stmt) override {
            walk(stmt.cond);
            walk_optional(stmt.loop_body);
            // Also runs after a `continue`, which skips the rest of the body
            walk_optional(stmt.after_loop_expr);
        }
        void visit(switch_stmt& stmt) override {
            walk(stmt.cond);
            for (auto& body : stmt.cases) walk_optional(body);
        }
    public:
        constructor_walker(const typed_function& constructor, const types::class_type& klass) {
            for (auto& name : klass.fields | std::views::keys) _maybe_unassigned.insert(name);
            _definitely_assigned = _maybe_unassigned;
            walk(constructor.block);
        }
        const field_set& definitely_assigned() const { return _definitely_assigned; }
    };
}

void CFG::add_nil_to_unassigned_fields(const vector<typed_module_ptr>& modules) {
    // A class without a constructor inherits from its parent
    unordered_map<const types::function_type*, field_set> definitely_assigned;
    for (auto& module : modules) {
        for (auto& decl : module->declarations) {
            if (decl->type != node_type::CLASS_DECL) continue;
            auto& methods = static_cast<class_decl&>(*decl).methods;
            auto& klass = *static_cast<class_decl&>(*decl).class_type;
            auto constructor = klass.constructor();
            for (auto& [method, slot] : methods | std::views::values)
                if (method.code->fn_ty.get() == constructor)
                    definitely_assigned[constructor] = constructor_walker(*method.code, klass).definitely_assigned();
            for (auto& [name, field] : klass.fields)
                if (!definitely_assigned[constructor].contains(name)) field.values.unite(types::NIL);
        }
    }
}
