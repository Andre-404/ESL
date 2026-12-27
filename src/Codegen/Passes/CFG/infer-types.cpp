#include "infer-types.h"
#include "definite-assignment.h"
#include "../../../TypedAST/operations.h"
#include "../../../TypedAST/typed-ast-walker.h"
#include <optional>
#include <ranges>
#include <utility>

using namespace CFG;
using namespace types;

using local_types = unordered_map<const VarDecl*, type>;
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
static ComparisonExpr* as_logic(TypedExpr& expr) {
    if (expr.type != NodeType::COMPARISON) return nullptr;
    auto& comparison = static_cast<ComparisonExpr&>(expr);
    return comparison.opType == ComparisonOp::AND || comparison.opType == ComparisonOp::OR ? &comparison : nullptr;
}

// Returns null if expr isn't !x
static exprPtr negated(TypedExpr& expr) {
    if (expr.type != NodeType::UNARY) return nullptr;
    auto& unary = static_cast<UnaryExpr&>(expr);
    return unary.opType == UnaryOp::NEG ? unary.rhs : nullptr;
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

        type type_of(const VarDecl* var);
        // Replaces the type of a local, adds to the type of a global
        void assign(VarDecl* var, const type& value);

        // If expr is a local, removes all values from its type that aren't possible
        // Fields and globals aren't narrowed, another thread can change them at any time
        void narrow(locals_state& locals, const TypedExpr& expr, const type& possible);
        // Narrows the locals among the operands of op to the operand types that apply left
        void narrow_operands(locals_state& locals, const operation& op, const vector<type>& operand_types);
        // The locals for the code that runs if cond has one of the expected values, UNREACHABLE if it can't have one
        // E.g. for `x == null` and TRUE, x is null
        locals_state assume(locals_state locals, TypedExpr& cond, const type& expected);
        condition_locals walk_condition(const exprPtr& cond);
        // Walks && or ||
        condition_locals walk_logic(ComparisonExpr& logic);
        // Walks cond, then each branch with the locals for it. The code after that can be reached from both
        void walk_branches(const exprPtr& cond, const auto& then_branch, const auto& else_branch);

        void visitVarDecl(VarDecl* decl) override { assign(decl, NIL); }
        void visitVarRead(VarRead* expr) override { expr->exprType = type_of(expr->varPtr.get()); }
        void visitVarStore(VarStore* expr) override;
        void visitComparisonExpr(ComparisonExpr* expr) override;
        void visitConditionalExpr(ConditionalExpr* expr) override;
        void visitCreateClosureExpr(CreateClosureExpr* expr) override;

        void visitReturnStmt(ReturnStmt* stmt) override;
        void visitUncondJump(UncondJump* stmt) override;
        void visitIfStmt(IfStmt* stmt) override;
        void visitWhileStmt(WhileStmt* stmt) override;
        void visitSwitchStmt(SwitchStmt* stmt) override;
        void walk(const Block& block) override;
        // Walks the operands of an expression, then infers its type
        void walk(const exprPtr& expr) override;

        function_walker(shared_reads& reads, local_types locals) : _reads(reads), _locals(std::move(locals)) {}
    public:
        // klass is null if func isn't a method. Everything that func reads is added to reads
        static void infer_function(Function& func, const ClassType* klass, shared_reads& reads, local_types captured = {});
    };
}

void function_walker::walk(const Block& block) {
    for (auto& stmt : block.stmts) {
        _statement_assigned_local = false;
        stmt->accept(this);
    }
}

void function_walker::walk(const exprPtr& expr) {
    if (!expr) return;
    expr->accept(this);
    for (auto& op : operations(*expr)) {
        auto operand_types = op.operand_types();
        // Code that can't be reached doesn't modify global state
        auto result = apply(op.rules, operand_types, ANY, _locals != UNREACHABLE, &_reads);
        // apply only leaves the values that the operation works for, so the locals among the operands are narrowed to those
        // E.g. for `a.x += b`: reading a.x narrows a to instances that have x. If x is a number, the + narrows b to a number
        narrow_operands(_locals, op, operand_types);
        expr->exprType = std::move(result);
    }
}

void function_walker::infer_function(Function& func, const ClassType* klass, shared_reads& reads, local_types captured) {
    auto& signature = *func.fnTy;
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
        Function* func;
        const ClassType* klass = nullptr;
        // Empty if it wasn't walked yet
        std::optional<shared_reads> reads = {};
    };
    vector<code> program;
    for (auto& module : modules) {
        for (auto& decl : module->declarations) {
            if (decl->type == NodeType::FUNC_DECL) program.emplace_back(static_cast<FuncDecl&>(*decl).fn.get());
            else {
                auto& klass = static_cast<ClassDecl&>(*decl);
                for (auto& [method, slot] : klass.methods | std::views::values) program.emplace_back(method.code.get(), klass.classType.get());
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

type function_walker::type_of(const VarDecl* var) {
    if (_locals == UNREACHABLE) return EMPTY;
    if (var->varType != VarType::LOCAL) return _reads.read(var->declType);
    auto local = _locals->find(var);
    return local == _locals->end() ? EMPTY : local->second;
}

void function_walker::assign(VarDecl* var, const type& value) {
    if (_locals == UNREACHABLE) return;
    if (var->varType != VarType::LOCAL) var->declType.unite(value);
    else {
        (*_locals)[var] = value;
        _statement_assigned_local = true;
    }
}

void function_walker::narrow(locals_state& locals, const TypedExpr& expr, const type& possible) {
    if (expr.type != NodeType::VAR_READ || locals == UNREACHABLE || _statement_assigned_local) return;
    auto var = static_cast<const VarRead&>(expr).varPtr.get();
    if (auto local = locals->find(var); local != locals->end())
        local->second = local->second.intersection(possible);
}

void function_walker::narrow_operands(locals_state& locals, const operation& op, const vector<type>& operand_types) {
    for (auto [operand, possible] : std::views::zip(op.operands, operand_types))
        narrow(locals, *operand, possible);
}

void function_walker::visitVarStore(VarStore* expr) {
    walk(expr->toStore);
    expr->exprType = expr->toStore->exprType;
    assign(expr->varPtr.get(), expr->exprType);
}

void function_walker::visitCreateClosureExpr(CreateClosureExpr* expr) {
    // A closure copies the variables it captures, so later assignments don't change them
    local_types captured;
    for (auto& [outer, inner] : expr->fn->freevars)
        captured[inner.get()] = type_of(outer.get());
    infer_function(*expr->fn, nullptr, _reads, std::move(captured));
}

#pragma endregion

#pragma region Conditions and jumps

locals_state function_walker::assume(locals_state locals, TypedExpr& cond, const type& expected) {
    auto possible = cond.exprType.intersection(expected);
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

condition_locals function_walker::walk_condition(const exprPtr& cond) {
    // If there is no condition expression where one is expected its converted to "true"
    if (!cond) return { _locals, UNREACHABLE };
    if (auto logic = as_logic(*cond)) return walk_logic(*logic);
    // ! is true where its operand is false
    if (auto operand = negated(*cond)) {
        auto [if_true, if_false] = walk_condition(operand);
        vector<type> operand_types { operand->exprType };
        cond->exprType = apply(table::logical_not, operand_types);
        // Also removes the values that ! doesn't work for
        return { assume(std::move(if_false), *cond, TRUTHY), assume(std::move(if_true), *cond, FALSY) };
    }
    walk(cond);
    return { assume(_locals, *cond, TRUTHY), assume(_locals, *cond, FALSY) };
}

condition_locals function_walker::walk_logic(ComparisonExpr& logic) {
    bool is_and = logic.opType == ComparisonOp::AND;
    auto lhs = walk_condition(logic.lhs);
    // The right side of && only runs if the left one is true, for || only if it's false
    _locals = is_and ? lhs.if_true : lhs.if_false;
    auto result = walk_condition(logic.rhs);
    // `a && b` is also false if a is false, `a || b` is also true if a is true
    if (is_and) join(result.if_false, lhs.if_false);
    else join(result.if_true, lhs.if_true);
    logic.exprType = BOOL;
    return result;
}

void function_walker::walk_branches(const exprPtr& cond, const auto& then_branch, const auto& else_branch) {
    auto [if_true, if_false] = walk_condition(cond);
    _locals = std::move(if_true);
    walk(then_branch);
    auto after_then = std::exchange(_locals, std::move(if_false));
    walk(else_branch);
    join(_locals, after_then);
}

void function_walker::visitComparisonExpr(ComparisonExpr* expr) {
    if (!as_logic(*expr)) return typed_ast_walker::visitComparisonExpr(expr);
    // The code after it runs for both values
    auto [if_true, if_false] = walk_logic(*expr);
    _locals = std::move(if_true);
    join(_locals, if_false);
}

void function_walker::visitConditionalExpr(ConditionalExpr* expr) {
    walk_branches(expr->cond, expr->thenExpr, expr->elseExpr);
    expr->exprType = expr->thenExpr->exprType;
    expr->exprType.unite(expr->elseExpr->exprType);
}

void function_walker::visitIfStmt(IfStmt* stmt) {
    walk_branches(stmt->cond, stmt->thenBlock, stmt->elseBlock);
}

void function_walker::visitWhileStmt(WhileStmt* stmt) {
    auto outer_break = std::exchange(_at_break, UNREACHABLE), outer_continue = std::exchange(_at_continue, UNREACHABLE);
    // An iteration starts with the types from before the loop, and from the end of every other iteration
    // The body is walked again until the end of it adds nothing to these
    locals_state iteration_start = _locals, after_loop;
    do {
        _locals = iteration_start;
        _statement_assigned_local = false;
        auto [if_true, if_false] = walk_condition(stmt->cond);
        _locals = std::move(if_true);
        after_loop = std::move(if_false);
        walk(stmt->loopBody);
        join(_locals, std::exchange(_at_continue, UNREACHABLE));
        walk(stmt->afterLoopExpr);
    } while (join(iteration_start, _locals));
    join(after_loop, _at_break);
    _locals = std::move(after_loop);
    _at_break = std::move(outer_break);
    _at_continue = std::move(outer_continue);
}

void function_walker::visitSwitchStmt(SwitchStmt* stmt) {
    walk(stmt->cond);
    // `case c:` runs if cond == c, and default if cond isn't equal to any of the constants
    vector<locals_state> case_starts(stmt->cases.size());
    auto no_match = _locals;
    for (auto& [constant, index] : stmt->constants) {
        vector<type> if_equal { stmt->cond->exprType, literal_kind(constant) }, if_not_equal = if_equal;
        apply(table::equal, if_equal, TRUE);
        apply(table::equal, if_not_equal, FALSE);
        join(case_starts[index], assume(_locals, *stmt->cond, if_equal[0]));
        no_match = assume(std::move(no_match), *stmt->cond, if_not_equal[0]);
    }
    bool has_default = stmt->defaultCaseBlockNum != -1;
    if (has_default) case_starts[stmt->defaultCaseBlockNum] = no_match;

    auto outer_break = std::exchange(_at_break, UNREACHABLE), outer_advance = std::exchange(_at_advance, UNREACHABLE);
    for (size_t i = 0; i < stmt->cases.size(); i++) {
        // An advance in the previous case also gets here
        _locals = std::move(case_starts[i]);
        join(_locals, std::exchange(_at_advance, UNREACHABLE));
        walk(stmt->cases[i]);
        // The end of a case leaves the switch like a break
        join(_at_break, _locals);
    }
    _locals = std::move(_at_break);
    join(_locals, _at_advance);
    if (!has_default) join(_locals, no_match);
    _at_break = std::move(outer_break);
    _at_advance = std::move(outer_advance);
}

void function_walker::visitUncondJump(UncondJump* stmt) {
    auto& at_jump = stmt->jmpType == JumpType::BREAK ? _at_break : stmt->jmpType == JumpType::CONTINUE ? _at_continue : _at_advance;
    join(at_jump, _locals);
    _locals = UNREACHABLE;
}

void function_walker::visitReturnStmt(ReturnStmt* stmt) {
    walk(stmt->expr);
    if (_locals != UNREACHABLE) _return_type.unite(stmt->expr->exprType);
    _locals = UNREACHABLE;
}

#pragma endregion
