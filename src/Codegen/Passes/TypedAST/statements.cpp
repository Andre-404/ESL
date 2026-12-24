#include "module-builder.h"
#include "literals.h"
#include "../../../ErrorHandling/errorHandler.h"
#include <cmath>
#include <utility>

using namespace AST;
using namespace CFG;
using std::make_shared;
using enum TokenType;

#pragma region Declarations

void module_builder::visit(var_decl& decl) {
    bool is_global = is_top_level();
    declare(decl.name);
    auto value = decl.value ? build_expr(decl.value) : nil_literal();
    auto var = define(decl.keyword, decl.name, is_global ? VarType::GLOBAL : VarType::LOCAL);
    if (!is_global) add(var);
    add(make_shared<ExprStmt>(make_shared<VarStore>(var, value, VarStoreDebugInfo(decl.name, decl.op))));
}

void module_builder::visit(func_decl& decl) {
    // Defined before the body to allow for recursion
    auto var = define(decl.keyword, decl.name, VarType::GLOBAL_FUNC);
    auto type = make_shared<types::FunctionType>("func." + full_name(decl.name), decl.args.size());
    var->declType = *type;
    auto func = build_function(type, decl.args, *decl.body);
    _module->declarations.push_back(make_shared<FuncDecl>(func, FuncDeclDebugInfo(decl.keyword, decl.name, decl.args),
        var->uuid));
}

#pragma endregion

#pragma region Statements

void module_builder::visit(expr_stmt& stmt) {
    add(make_shared<ExprStmt>(build_expr(stmt.expr)));
}

void module_builder::visit(spawn_stmt& stmt) {
    auto call = build_expr(stmt.call);
    add(make_shared<SpawnStmt>(call, call->type == NodeType::INVOKE, SpawnStmtDebugInfo(stmt.keyword)));
}

void module_builder::visit(block_stmt& stmt) {
    begin_scope(stmt.start);
    build_stmts(stmt.statements);
    end_scope(stmt.end);
}

void module_builder::visit(if_stmt& stmt) {
    auto node = make_shared<IfStmt>(build_expr(stmt.condition), IfStmtDebugInfo(stmt.keyword));
    node->thenBlock = build_block(*stmt.then_branch);
    if (stmt.else_branch) node->elseBlock = build_block(*stmt.else_branch);
    add(node);
}

void module_builder::visit(while_stmt& stmt) {
    auto node = make_shared<WhileStmt>(build_expr(stmt.condition), WhileStmtDebugInfo(stmt.keyword));
    node->loopBody = build_block(*stmt.body);
    add(node);
}

void module_builder::visit(for_stmt& stmt) {
    begin_scope(stmt.keyword);
    if (stmt.init) stmt.init->accept(*this);
    auto condition = stmt.condition ? build_expr(stmt.condition) : nullptr;
    auto increment = stmt.increment ? build_expr(stmt.increment) : nullptr;
    auto node = make_shared<WhileStmt>(condition, WhileStmtDebugInfo(stmt.keyword), increment);
    node->loopBody = build_block(*stmt.body);
    add(node);
    end_scope(stmt.keyword);
}

void module_builder::visit(jump_stmt& stmt) {
    auto type = stmt.keyword.type == BREAK ? JumpType::BREAK
        : stmt.keyword.type == CONTINUE ? JumpType::CONTINUE : JumpType::ADVANCE;
    add(make_shared<UncondJump>(type, UncondJmpDebugInfo(stmt.keyword)));
    _func->block->terminates = true;
}

void module_builder::visit(return_stmt& stmt) {
    add(make_shared<ReturnStmt>(stmt.expr ? build_expr(stmt.expr) : nil_literal(), ReturnStmtDebugInfo(stmt.keyword)));
    _func->block->terminates = true;
}

void module_builder::visit(switch_stmt& stmt) {
    vector<Token> case_tokens;
    for (auto& _case : stmt.cases) case_tokens.push_back(_case->case_type);
    auto node = make_shared<SwitchStmt>(build_expr(stmt.expr), SwitchStmtDebugInfo(stmt.keyword, case_tokens));

    for (auto& _case : stmt.cases) {
        int index = node->cases.size();
        if (_case->case_type.type == DEFAULT) node->defaultCaseBlockNum = index;
        for (auto& constant : _case->constants) {
            auto value = literal_value(constant);
            if (constant.type == STRING) node->containsStrings = true;
            if (auto number = std::get_if<double>(&value)) {
                if (std::trunc(*number) != *number)
                    _errors.reportError("Case literal can't be a floating point.", constant);
                else if (*number > (1ull << 32))
                    _errors.reportError("Integer constants in switch must be contained in 32bit integers.", constant);
            }
            node->constants.emplace_back(value, index);
        }
        node->cases.push_back(build_block(*_case));
    }
    add(node);
}

void module_builder::visit(case_stmt& _case) {
    begin_scope(_case.case_type);
    build_stmts(_case.stmts);
    end_scope(_case.case_type);
}

#pragma endregion
