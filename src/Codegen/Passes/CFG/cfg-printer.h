#pragma once
#include "../../../Includes/fmt/core.h"
#include "../../../TypedAST/typed-ast-defs.h"
#include "../../../TypedAST/type-rules.h"

class cfg_printer : CFG::visitor {
    string _indent;

    // Collections can contain themselves, so only the elements of the outer one are shown
    static string ty_to_str(const types::type& ty, bool show_elements = true) {
        using namespace types;
        if (ty.empty()) return "nothing";
        string result;
        for (int i = 0; i < KIND_COUNT; i++) {
            auto kind = types::kind(i);
            if (!(ty.kinds() & kind)) continue;
            result += (result.empty() ? "" : "|") + to_string(kind);
            string details;
            auto add = [&](const string& detail) { details += (details.empty() ? "" : ", ") + detail; };
            if (kind == FUNCTION) for (auto func : functions(ty)) add(func->name);
            if (kind == INSTANCE) for (auto klass : classes(ty)) add(klass->name);
            if (kind == ARRAY || kind == HASHMAP) add(show_elements ? ty_to_str(element_type(ty.intersection(kind)), false) : "...");
            if (!details.empty()) result += "<" + details + ">";
        }
        return result;
    }
public:
    void run(const vector<CFG::typed_module_ptr>& modules) {
        for (auto& module : modules) {
            for (auto& var : module->globals) var->accept(*this);
            for (auto& decl : module->declarations) decl->accept(*this);
            for (auto& stmt : module->init->block.stmts) stmt->accept(*this);
        }
    }
    void visit(CFG::var_decl& decl) override {
        fmt::print("{}Decl for var {}\n", _indent, decl.dbg_info.var_name.get_lexeme());
    }
    void visit(CFG::var_read& expr) override {
        fmt::print("{}Var read {} of type {}\n", _indent, expr.dbg_info.var_name.get_lexeme(), ty_to_str(expr.expr_type));
    }
    void visit(CFG::var_store& expr) override {
        fmt::print("{}Var store {} of type {}\n", _indent, expr.dbg_info.var_name.get_lexeme(), ty_to_str(expr.expr_type));
        _indent.push_back(' ');
        expr.to_store->accept(*this);
        _indent.pop_back();
    }
    void visit(CFG::var_read_native& expr) override {
        fmt::print("{}Var native read {} of type {}\n", _indent, expr.dbg_info.var_name.get_lexeme(), ty_to_str(expr.expr_type));
    }
    void visit(CFG::arithmetic_expr& expr) override {
        fmt::print("{}Arithmetic expr with op {} of type {}\n", _indent, expr.dbg_info.op.get_lexeme(), ty_to_str(expr.expr_type));
        _indent.push_back(' ');
        expr.lhs->accept(*this);
        expr.rhs->accept(*this);
        _indent.pop_back();
    }
    void visit(CFG::comparison_expr& expr) override {
        fmt::print("{}Comparison expr with op {} of type {}\n", _indent, expr.dbg_info.op.get_lexeme(), ty_to_str(expr.expr_type));
        _indent.push_back(' ');
        expr.lhs->accept(*this);
        expr.rhs->accept(*this);
        _indent.pop_back();
    }
    void visit(CFG::instanceof_expr& expr) override {
        fmt::print("{}Instanceof expr {} of type {}\n", _indent, expr.dbg_info.op.get_lexeme(), ty_to_str(expr.expr_type));
        _indent.push_back(' ');
        expr.lhs->accept(*this);
        _indent.pop_back();
    }
    void visit(CFG::unary_expr& expr) override {
        fmt::print("{}Unary expr with op {} of type {}\n", _indent, expr.dbg_info.op.get_lexeme(), ty_to_str(expr.expr_type));
        _indent.push_back(' ');
        expr.rhs->accept(*this);
        _indent.pop_back();
    }
    void visit(CFG::literal_expr& expr) override {
        fmt::print("{}Literal expr {} of type {}\n", _indent, expr.dbg_info.literal.get_lexeme(), ty_to_str(expr.expr_type));
    }
    void visit(CFG::hashmap_expr& expr) override {
        fmt::print("{}Hashmap expr of type {}\n", _indent, ty_to_str(expr.expr_type));

        _indent.push_back(' ');
        for (auto& [field, value] : expr.fields) {
            fmt::print("{} {} :\n", _indent, field);
            _indent.push_back(' ');
            value->accept(*this);
            _indent.pop_back();
        }
        _indent.pop_back();
    }
    void visit(CFG::array_expr& expr) override {
        fmt::print("{}Array expr of type {}\n", _indent, ty_to_str(expr.expr_type));

        _indent.push_back(' ');
        int i = 0;
        for (auto& field : expr.fields) {
            fmt::print("{} [{}] :\n", _indent, i);
            _indent.push_back(' ');
            field->accept(*this);
            _indent.pop_back();
            i++;
        }
        _indent.pop_back();
    }
    void visit(CFG::collection_get& expr) override {
        fmt::print("{}Collection get expr of type {}\n", _indent, ty_to_str(expr.expr_type));
        _indent.push_back(' ');
        expr.field->accept(*this);
        expr.collection->accept(*this);
        _indent.pop_back();
    }
    void visit(CFG::collection_set& expr) override {
        fmt::print("{}Collection set expr of type {}\n", _indent, ty_to_str(expr.expr_type));
        _indent.push_back(' ');
        expr.field->accept(*this);
        expr.collection->accept(*this);
        expr.to_store->accept(*this);
        _indent.pop_back();
    }
    void visit(CFG::conditional_expr& expr) override {
        fmt::print("{}Conditional expr of type {}\n", _indent, ty_to_str(expr.expr_type));
        _indent.push_back(' ');
        expr.cond->accept(*this);
        expr.then_expr->accept(*this);
        expr.else_expr->accept(*this);
        _indent.pop_back();
    }
    void visit(CFG::call_expr& expr) override {
        fmt::print("{}Call expr of type {}\n", _indent, ty_to_str(expr.expr_type));

        _indent.push_back(' ');
        expr.callee->accept(*this);
        for (auto& field : expr.args) {
            field->accept(*this);
        }
        _indent.pop_back();
    }
    void visit(CFG::invoke_expr& expr) override {
        fmt::print("{}Invoke expr on field {} of type {}\n", _indent, expr.field, ty_to_str(expr.expr_type));

        _indent.push_back(' ');
        expr.inst->accept(*this);
        for (auto& field : expr.args) {
            field->accept(*this);
        }
        _indent.pop_back();
    }
    void visit(CFG::new_expr& expr) override {
        fmt::print("{}New expr of type {}\n", _indent, ty_to_str(expr.expr_type));

        _indent.push_back(' ');
        for (auto& field : expr.args) {
            field->accept(*this);
        }
        _indent.pop_back();
    }
    void visit(CFG::spawn_stmt& stmt) override {
        fmt::print("{}Spawn stmt\n", _indent);
        _indent.push_back(' ');
        stmt.call->accept(*this);
        _indent.pop_back();
    }
    void visit(CFG::create_closure_expr& expr) override {
        fmt::print("{}Closure expr of type {}\n", _indent, ty_to_str(expr.expr_type));

        _indent.append("  ");
        for (auto& stmt : expr.fn->block.stmts) stmt->accept(*this);
        _indent.pop_back();
        _indent.pop_back();
    }
    void visit(CFG::func_decl& decl) override {
        fmt::print("{}Func decl {}\n", _indent, decl.dbg_info.name.get_lexeme());

        _indent.append("  ");
        for (auto& stmt : decl.fn->block.stmts) stmt->accept(*this);
        _indent.pop_back();
        _indent.pop_back();
    }
    void visit(CFG::expr_stmt& stmt) override {
        fmt::print("{}Expr stmt\n", _indent);
        _indent.push_back(' ');
        stmt.expr->accept(*this);
        _indent.pop_back();
    }
    void visit(CFG::return_stmt& stmt) override {
        fmt::print("{}Return stmt\n", _indent);
        _indent.push_back(' ');
        if (stmt.expr) stmt.expr->accept(*this);
        _indent.pop_back();
    }
    void visit(CFG::uncond_jump& stmt) override {
        fmt::print("{}Unconditional jump stmt\n", _indent);
    }
    void visit(CFG::if_stmt& stmt) override {
        fmt::print("{}If stmt\n", _indent);
        _indent.push_back(' ');
        stmt.cond->accept(*this);
        for (auto& inner : stmt.then_block.stmts) inner->accept(*this);
        for (auto& inner : stmt.else_block.stmts) inner->accept(*this);
        _indent.pop_back();
    }
    void visit(CFG::while_stmt& stmt) override {
        fmt::print("{}While stmt\n", _indent);
        _indent.push_back(' ');
        if (stmt.cond) stmt.cond->accept(*this);
        for (auto& inner : stmt.loop_body.stmts) inner->accept(*this);
        if (stmt.after_loop_expr) stmt.after_loop_expr->accept(*this);
        _indent.pop_back();
    }
    void visit(CFG::switch_stmt& stmt) override {
        fmt::print("{}Switch stmt\n", _indent);
        _indent.push_back(' ');
        stmt.cond->accept(*this);
        for (auto& _case : stmt.cases) {
            fmt::print("{}Case\n", _indent);
            _indent.push_back(' ');
            for (auto& inner : _case.stmts) inner->accept(*this);
            _indent.pop_back();
        }
        _indent.pop_back();
    }
    void visit(CFG::class_decl& decl) override {
        fmt::print("{}Class decl {} with parent {}\n", _indent, decl.full_name, decl.parent_class_name);
        _indent.push_back(' ');
        for (auto& [name, method] : decl.methods) {
            fmt::print("{}Method {}\n", _indent, name);
            _indent.push_back(' ');
            for (auto& stmt : method.first.code->block.stmts) stmt->accept(*this);
            _indent.pop_back();
        }
        _indent.pop_back();
    }
    void visit(CFG::inst_get& expr) override {
        fmt::print("{}Inst get expr of type {}\n", _indent, ty_to_str(expr.expr_type));
        _indent.push_back(' ');
        expr.instance->accept(*this);
        _indent.pop_back();
    }
    void visit(CFG::inst_set& expr) override {
        fmt::print("{}Inst set expr of type {}\n", _indent, ty_to_str(expr.expr_type));
        _indent.push_back(' ');
        expr.instance->accept(*this);
        expr.to_store->accept(*this);
        _indent.pop_back();
    }
    void visit(CFG::scope_edge& stmt) override {
        fmt::print("{}Scope {}\n", _indent, stmt.edge_type == CFG::scope_edge_type::START ? "start" : "end");
    }
};
