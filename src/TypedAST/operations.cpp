#include "operations.h"
#include "typed-ast-walker.h"

using namespace CFG;
using namespace types;

vector<type> operation::operand_types() const {
    return operands | std::views::transform(&typed_expr::expr_type) | std::ranges::to<vector>();
}

namespace {
    struct operation_finder : typed_ast_walker {
        vector<operation> found;

        void add(vector<rule> rules, vector<typed_expr*> operands, const Token& token) {
            found.emplace_back(std::move(rules), std::move(operands), token);
        }
        void add_call(vector<rule> rules, typed_expr* first, const vector<expr_ptr>& args, const Token& token) {
            add(std::move(rules), { first }, token);
            for (auto& arg : args) found.back().operands.push_back(arg.get());
        }
        void add_literal(auto& expr, const auto& values, const Token& token) {
            add(table::make(expr.site), {}, token);
            for (auto& value : values) add(table::insert, { &expr, value.get() }, token);
        }
        // target = value, target += value, ...
        void add_store(auto& expr, vector<typed_expr*> target, const Token& token, const vector<rule>& read_rules, const vector<rule>& store_rules) {
            if (expr.operation_type == set_type::SET) target.push_back(expr.to_store.get());
            else {
                add(read_rules, target, token);
                add(expr.operation_type == set_type::ADD_SET ? table::add : table::arithmetic, { &expr, expr.to_store.get() }, expr.dbg_info.op);
                target.push_back(&expr);
            }
            add(store_rules, std::move(target), token);
        }

        void visit(arithmetic_expr& expr) override {
            add(expr.op_type == arithmetic_op::ADD ? table::add : table::arithmetic, { expr.lhs.get(), expr.rhs.get() }, expr.dbg_info.op);
        }
        void visit(comparison_expr& expr) override {
            using enum comparison_op;
            // The right side of && and || doesn't always run
            if (expr.op_type == AND || expr.op_type == OR) return;
            add(expr.op_type == EQUAL ? table::equal : expr.op_type == NOT_EQUAL ? table::not_equal : table::order,
                { expr.lhs.get(), expr.rhs.get() }, expr.dbg_info.op);
        }
        void visit(instanceof_expr& expr) override {
            add(table::is(*expr.class_type), { expr.lhs.get() }, expr.dbg_info.op);
        }
        void visit(unary_expr& expr) override {
            add(expr.op_type == unary_op::NEG ? table::logical_not : table::negate, { expr.rhs.get() }, expr.dbg_info.op);
        }

        void visit(collection_get& expr) override {
            add(table::index, { expr.collection.get(), expr.field.get() }, expr.dbg_info.accessor);
        }
        void visit(collection_set& expr) override {
            add_store(expr, { expr.collection.get(), expr.field.get() }, expr.dbg_info.accessor, table::index, table::set_index);
        }
        void visit(inst_get& expr) override {
            add(table::member(expr.field), { expr.instance.get() }, expr.dbg_info.field);
        }
        void visit(inst_set& expr) override {
            add_store(expr, { expr.instance.get() }, expr.dbg_info.field, table::member(expr.field), table::set_member(expr.field));
        }

        void visit(call_expr& expr) override { add_call(table::call, expr.callee.get(), expr.args, expr.dbg_info.paren1); }
        void visit(invoke_expr& expr) override {
            add(table::member(expr.field), { expr.inst.get() }, expr.dbg_info.method);
            add_call(table::call_method(expr.field), expr.inst.get(), expr.args, expr.dbg_info.paren1);
        }
        void visit(new_expr& expr) override {
            auto& token = expr.dbg_info.paren1;
            add(table::make(expr.site), {}, token);
            if (!expr.klass->constructor()) return;
            add_call(table::call_method(expr.klass->ctor), &expr, expr.args, token);
            // The value is the instance, no matter what the constructor returns
            add(table::make(expr.site), {}, token);
        }
        void visit(array_expr& expr) override {
            add_literal(expr, expr.fields, expr.dbg_info.bracket1);
        }
        void visit(hashmap_expr& expr) override {
            add_literal(expr, expr.fields | std::views::values, expr.dbg_info.brace1);
        }

        // These have no operations. Without an override the walker would add the operations of the expressions in them
        void visit(var_store&) override {}
        void visit(conditional_expr&) override {}
        void visit(create_closure_expr&) override {}
    };
}

vector<operation> CFG::operations(typed_expr& expr) {
    operation_finder finder;
    expr.accept(finder);
    return std::move(finder.found);
}
