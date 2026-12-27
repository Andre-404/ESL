#include "infer-types.h"
#include "definite-assignment.h"
#include "../../../TypedAST/operations.h"
#include "../../../TypedAST/typed-ast-walker.h"
#include <optional>
#include <ranges>
#include <utility>

using namespace CFG;
using namespace types;

using local_types = unordered_map<const var_decl*, type>;
// Types of the locals at one point in the code, UNREACHABLE if no path gets there, e.g. after a return
using locals_state = std::optional<local_types>;
static constexpr auto UNREACHABLE = std::nullopt;

struct condition_locals { locals_state if_true, if_false; };

static bool join(locals_state& into, const locals_state& other_path) {
    if (other_path == UNREACHABLE) return false;
    if (into == UNREACHABLE) {
        into = other_path;
        return true;
    }
    // Locals declared on only one of the paths are out of scope
    bool changed = std::erase_if(*into, [&](auto& local) { return !other_path->contains(local.first); });
    for (auto& [var, type] : *into) changed |= type.unite(other_path->at(var));
    return changed;
}

// Returns null if expr isn't && or ||
static comparison_expr* as_logic(typed_expr& expr) {
    if (expr.type != node_type::COMPARISON) return nullptr;
    auto& comparison = static_cast<comparison_expr&>(expr);
    return comparison.op_type == comparison_op::AND || comparison.op_type == comparison_op::OR ? &comparison : nullptr;
}

// Returns null if expr isn't !x
static expr_ptr negated(typed_expr& expr) {
    if (expr.type != node_type::UNARY) return nullptr;
    auto& unary = static_cast<unary_expr&>(expr);
    return unary.op_type == unary_op::NEG ? unary.rhs : nullptr;
}

namespace {
    // Walks one function, or the top-level code of a module. Functions inside of that get their own walker
    class function_walker : typed_ast_walker {
        // Every shared type that this function and the closures in it use
        shared_reads& _reads;
        // At the point that the walker is at
        locals_state _locals;
        // Joined from all break, continue and advance statements in the innermost loop or switch
        locals_state _at_break, _at_continue, _at_advance;
        // Everything that the function returns
        type _return_type;
        // Nothing is narrowed after the current statement has assigned a local
        // In `x - (x = 1)` the - uses the old x, so it says nothing about the new one
        bool _statement_assigned_local = false;

        type type_of(const var_decl* var);
        // Replaces the type of a local, adds to the type of a global
        void assign(var_decl* var, const type& value);

        // If expr is a local, removes all values from its type that aren't possible
        // Fields and globals aren't narrowed, another thread can change them at any time
        void narrow(locals_state& locals, const typed_expr& expr, const type& possible);
        // Narrows the locals among the operands of op to the operand types that apply left
        void narrow_operands(locals_state& locals, const operation& op, const vector<type>& operand_types);
        // The locals for the code that runs if cond has one of the expected values, UNREACHABLE if it can't have one
        // E.g. for `x == null` and TRUE, x is null
        locals_state assume(locals_state locals, typed_expr& cond, const type& expected);
        condition_locals walk_condition(const expr_ptr& cond);
        // Walks && or ||
        condition_locals walk_logic(comparison_expr& logic);
        // Walks cond, then each branch with the locals for it. The code after that can be reached from both
        void walk_branches(const expr_ptr& cond, const auto& then_branch, const auto& else_branch);

        void visit(var_decl& decl) override { assign(&decl, NIL); }
        void visit(var_read& expr) override { expr.expr_type = type_of(expr.var.get()); }
        void visit(var_store& expr) override;
        void visit(comparison_expr& expr) override;
        void visit(conditional_expr& expr) override;
        void visit(create_closure_expr& expr) override;

        void visit(return_stmt& stmt) override;
        void visit(uncond_jump& stmt) override;
        void visit(if_stmt& stmt) override;
        void visit(while_stmt& stmt) override;
        void visit(switch_stmt& stmt) override;
        void walk(const typed_block& block) override;
        // Walks the operands of an expression, then infers its type
        void walk(const expr_ptr& expr) override;

        function_walker(shared_reads& reads, local_types locals) : _reads(reads), _locals(std::move(locals)) {}
    public:
        // klass is null if func isn't a method. Everything that func reads is added to reads
        static void infer_function(typed_function& func, const class_type* klass, shared_reads& reads, local_types captured = {});
    };
}

void function_walker::walk(const typed_block& block) {
    for (auto& stmt : block.stmts) {
        _statement_assigned_local = false;
        stmt->accept(*this);
    }
}

void function_walker::walk(const expr_ptr& expr) {
    if (!expr) return;
    expr->accept(*this);
    for (auto& op : operations(*expr)) {
        auto operand_types = op.operand_types();
        // Code that can't be reached doesn't modify global state
        auto result = apply(op.rules, operand_types, ANY, _locals != UNREACHABLE, &_reads);
        // apply only leaves the values that the operation works for, so the locals among the operands are narrowed to those
        // E.g. for `a.x += b`: reading a.x narrows a to instances that have x. If x is a number, the + narrows b to a number
        narrow_operands(_locals, op, operand_types);
        expr->expr_type = std::move(result);
    }
}

void function_walker::infer_function(typed_function& func, const class_type* klass, shared_reads& reads, local_types captured) {
    auto& signature = *func.fn_ty;
    auto locals = std::move(captured);
    for (size_t i = 0; i < func.args.size(); i++)
        locals[func.args[i].get()] = reads.read(signature.params[i]);
    // A method can be called with any `this`, but it's a runtime error if that isn't an instance of its class
    if (klass) {
        auto& self = locals[func.args[0].get()];
        self = self.intersection(klass->instances);
    }
    function_walker walker(reads, std::move(locals));
    walker.walk(func.block);
    signature.result.unite(walker._return_type);
}

void CFG::infer_types(const vector<typed_module_ptr>& modules) {
    // A function, a method or the top-level code of a module. Closures are part of the code they are in
    struct code {
        typed_function* func;
        const class_type* klass = nullptr;
        // Empty if it wasn't walked yet
        std::optional<shared_reads> reads = {};
    };
    vector<code> program;
    for (auto& module : modules) {
        for (auto& decl : module->declarations) {
            if (decl->type == node_type::FUNC_DECL) program.emplace_back(static_cast<func_decl&>(*decl).fn.get());
            else {
                auto& klass = static_cast<class_decl&>(*decl);
                for (auto& [method, slot] : klass.methods | std::views::values) program.emplace_back(method.code.get(), klass.class_type.get());
            }
        }
        program.emplace_back(module->init.get());
    }

    add_nil_to_unassigned_fields(modules);
    // Code that was already walked can have read a shared type that grew later, then it's walked again
    bool walked = true;
    while (std::exchange(walked, false)) {
        for (auto& [func, klass, reads] : program) {
            if (reads && !reads->changed()) continue;
            function_walker::infer_function(*func, klass, reads.emplace());
            walked = true;
        }
    }
}

#pragma region Variables

type function_walker::type_of(const var_decl* var) {
    if (_locals == UNREACHABLE) return EMPTY;
    if (var->kind != var_kind::LOCAL) return _reads.read(var->decl_type);
    auto local = _locals->find(var);
    return local == _locals->end() ? EMPTY : local->second;
}

void function_walker::assign(var_decl* var, const type& value) {
    if (_locals == UNREACHABLE) return;
    if (var->kind != var_kind::LOCAL) var->decl_type.unite(value);
    else {
        (*_locals)[var] = value;
        _statement_assigned_local = true;
    }
}

void function_walker::narrow(locals_state& locals, const typed_expr& expr, const type& possible) {
    if (expr.type != node_type::VAR_READ || locals == UNREACHABLE || _statement_assigned_local) return;
    auto var = static_cast<const var_read&>(expr).var.get();
    if (auto local = locals->find(var); local != locals->end())
        local->second = local->second.intersection(possible);
}

void function_walker::narrow_operands(locals_state& locals, const operation& op, const vector<type>& operand_types) {
    for (auto [operand, possible] : std::views::zip(op.operands, operand_types))
        narrow(locals, *operand, possible);
}

void function_walker::visit(var_store& expr) {
    walk(expr.to_store);
    expr.expr_type = expr.to_store->expr_type;
    assign(expr.var.get(), expr.expr_type);
}

void function_walker::visit(create_closure_expr& expr) {
    // A closure copies the variables it captures, so later assignments don't change them
    local_types captured;
    for (auto& [outer, inner] : expr.fn->freevars)
        captured[inner.get()] = type_of(outer.get());
    infer_function(*expr.fn, nullptr, _reads, std::move(captured));
}

#pragma endregion

#pragma region Conditions and jumps

locals_state function_walker::assume(locals_state locals, typed_expr& cond, const type& expected) {
    auto possible = cond.expr_type.intersection(expected);
    if (possible.empty()) return UNREACHABLE;
    // E.g. `if (x)`
    narrow(locals, cond, possible);
    // E.g. `if (x == null)`: infers == again, but only with the rules that can give an expected value
    if (auto all_operations = operations(cond); !all_operations.empty()) {
        auto& last = all_operations.back();
        auto operand_types = last.operand_types();
        apply(last.rules, operand_types, possible.kinds());
        narrow_operands(locals, last, operand_types);
    }
    return locals;
}

condition_locals function_walker::walk_condition(const expr_ptr& cond) {
    // If there is no condition expression where one is expected its converted to "true"
    if (!cond) return { _locals, UNREACHABLE };
    if (auto logic = as_logic(*cond)) return walk_logic(*logic);
    // ! is true where its operand is false
    if (auto operand = negated(*cond)) {
        auto [if_true, if_false] = walk_condition(operand);
        vector<type> operand_types { operand->expr_type };
        cond->expr_type = apply(table::logical_not, operand_types);
        // Also removes the values that ! doesn't work for
        return { assume(std::move(if_false), *cond, TRUTHY), assume(std::move(if_true), *cond, FALSY) };
    }
    walk(cond);
    return { assume(_locals, *cond, TRUTHY), assume(_locals, *cond, FALSY) };
}

condition_locals function_walker::walk_logic(comparison_expr& logic) {
    bool is_and = logic.op_type == comparison_op::AND;
    auto lhs = walk_condition(logic.lhs);
    // The right side of && only runs if the left one is true, for || only if it's false
    _locals = is_and ? lhs.if_true : lhs.if_false;
    auto result = walk_condition(logic.rhs);
    // `a && b` is also false if a is false, `a || b` is also true if a is true
    if (is_and) join(result.if_false, lhs.if_false);
    else join(result.if_true, lhs.if_true);
    logic.expr_type = BOOL;
    return result;
}

void function_walker::walk_branches(const expr_ptr& cond, const auto& then_branch, const auto& else_branch) {
    auto [if_true, if_false] = walk_condition(cond);
    _locals = std::move(if_true);
    walk(then_branch);
    auto after_then = std::exchange(_locals, std::move(if_false));
    walk(else_branch);
    join(_locals, after_then);
}

void function_walker::visit(comparison_expr& expr) {
    if (!as_logic(expr)) return typed_ast_walker::visit(expr);
    // The code after it runs for both values
    auto [if_true, if_false] = walk_logic(expr);
    _locals = std::move(if_true);
    join(_locals, if_false);
}

void function_walker::visit(conditional_expr& expr) {
    walk_branches(expr.cond, expr.then_expr, expr.else_expr);
    expr.expr_type = expr.then_expr->expr_type;
    expr.expr_type.unite(expr.else_expr->expr_type);
}

void function_walker::visit(if_stmt& stmt) {
    walk_branches(stmt.cond, stmt.then_block, stmt.else_block);
}

void function_walker::visit(while_stmt& stmt) {
    auto outer_break = std::exchange(_at_break, UNREACHABLE), outer_continue = std::exchange(_at_continue, UNREACHABLE);
    // An iteration starts with the types from before the loop, and from the end of every other iteration
    // The body is walked again until the end of it adds nothing to these
    locals_state iteration_start = _locals, after_loop;
    do {
        _locals = iteration_start;
        _statement_assigned_local = false;
        auto [if_true, if_false] = walk_condition(stmt.cond);
        _locals = std::move(if_true);
        after_loop = std::move(if_false);
        walk(stmt.loop_body);
        join(_locals, std::exchange(_at_continue, UNREACHABLE));
        walk(stmt.after_loop_expr);
    } while (join(iteration_start, _locals));
    join(after_loop, _at_break);
    _locals = std::move(after_loop);
    _at_break = std::move(outer_break);
    _at_continue = std::move(outer_continue);
}

void function_walker::visit(switch_stmt& stmt) {
    walk(stmt.cond);
    // `case c:` runs if cond == c, and default if cond isn't equal to any of the constants
    vector<locals_state> case_starts(stmt.cases.size());
    auto no_match = _locals;
    for (auto& [constant, index] : stmt.constants) {
        vector<type> if_equal { stmt.cond->expr_type, literal_kind(constant) }, if_not_equal = if_equal;
        apply(table::equal, if_equal, TRUE);
        apply(table::equal, if_not_equal, FALSE);
        join(case_starts[index], assume(_locals, *stmt.cond, if_equal[0]));
        no_match = assume(std::move(no_match), *stmt.cond, if_not_equal[0]);
    }
    bool has_default = stmt.default_case_block_num != -1;
    if (has_default) case_starts[stmt.default_case_block_num] = no_match;

    auto outer_break = std::exchange(_at_break, UNREACHABLE), outer_advance = std::exchange(_at_advance, UNREACHABLE);
    for (size_t i = 0; i < stmt.cases.size(); i++) {
        // An advance in the previous case also gets here
        _locals = std::move(case_starts[i]);
        join(_locals, std::exchange(_at_advance, UNREACHABLE));
        walk(stmt.cases[i]);
        // The end of a case leaves the switch like a break
        join(_at_break, _locals);
    }
    _locals = std::move(_at_break);
    join(_locals, _at_advance);
    if (!has_default) join(_locals, no_match);
    _at_break = std::move(outer_break);
    _at_advance = std::move(outer_advance);
}

void function_walker::visit(uncond_jump& stmt) {
    auto& at_jump = stmt.jmp_type == jump_type::BREAK ? _at_break : stmt.jmp_type == jump_type::CONTINUE ? _at_continue : _at_advance;
    join(at_jump, _locals);
    _locals = UNREACHABLE;
}

void function_walker::visit(return_stmt& stmt) {
    walk(stmt.expr);
    if (_locals != UNREACHABLE) _return_type.unite(stmt.expr->expr_type);
    _locals = UNREACHABLE;
}

#pragma endregion
