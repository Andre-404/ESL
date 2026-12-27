#include "module-builder.h"
#include "literals.h"
#include "../../../ErrorHandling/error-handler.h"
#include <cmath>
#include <utility>

using namespace AST;
using namespace CFG;
using std::make_shared;
using enum token_type;

#pragma region Declarations

void module_builder::visit(AST::var_decl& decl) {
    bool is_global = is_top_level();
    declare(decl.name);
    auto value = decl.value ? build_expr(decl.value) : nil_literal();
    auto var = define(decl.keyword, decl.name, is_global ? var_kind::GLOBAL : var_kind::LOCAL);
    if (!is_global) add(var);
    add(make_shared<CFG::expr_stmt>(make_shared<var_store>(var, value, var_store_debug_info(decl.name, decl.op))));
}

void module_builder::visit(AST::func_decl& decl) {
    // Defined before the body to allow for recursion
    auto var = define(decl.keyword, decl.name, var_kind::GLOBAL_FUNC);
    auto type = make_shared<types::function_type>("func." + full_name(decl.name), decl.args.size());
    var->decl_type = *type;
    auto func = build_function(type, decl.args, *decl.body);
    _module->declarations.push_back(make_shared<CFG::func_decl>(func, func_decl_debug_info(decl.keyword, decl.name, decl.args),
        var->uuid));
}

#pragma endregion

#pragma region Statements

void module_builder::visit(AST::expr_stmt& stmt) {
    add(make_shared<CFG::expr_stmt>(build_expr(stmt.expr)));
}

void module_builder::visit(AST::spawn_stmt& stmt) {
    auto call = build_expr(stmt.call);
    add(make_shared<CFG::spawn_stmt>(call, call->type == node_type::INVOKE, spawn_stmt_debug_info(stmt.keyword)));
}

void module_builder::visit(AST::block_stmt& stmt) {
    begin_scope(stmt.start);
    build_stmts(stmt.statements);
    end_scope(stmt.end);
}

void module_builder::visit(AST::if_stmt& stmt) {
    auto node = make_shared<CFG::if_stmt>(build_expr(stmt.condition), if_stmt_debug_info(stmt.keyword));
    node->then_block = build_block(*stmt.then_branch);
    if (stmt.else_branch) node->else_block = build_block(*stmt.else_branch);
    add(node);
}

void module_builder::visit(AST::while_stmt& stmt) {
    auto node = make_shared<CFG::while_stmt>(build_expr(stmt.condition), while_stmt_debug_info(stmt.keyword));
    node->loop_body = build_block(*stmt.body);
    add(node);
}

void module_builder::visit(AST::for_stmt& stmt) {
    begin_scope(stmt.keyword);
    if (stmt.init) stmt.init->accept(*this);
    auto condition = stmt.condition ? build_expr(stmt.condition) : nullptr;
    auto increment = stmt.increment ? build_expr(stmt.increment) : nullptr;
    auto node = make_shared<CFG::while_stmt>(condition, while_stmt_debug_info(stmt.keyword), increment);
    node->loop_body = build_block(*stmt.body);
    add(node);
    end_scope(stmt.keyword);
}

void module_builder::visit(AST::jump_stmt& stmt) {
    auto type = stmt.keyword.type == BREAK ? jump_type::BREAK
        : stmt.keyword.type == CONTINUE ? jump_type::CONTINUE : jump_type::ADVANCE;
    add(make_shared<uncond_jump>(type, uncond_jmp_debug_info(stmt.keyword)));
    _func->block->terminates = true;
}

void module_builder::visit(AST::return_stmt& stmt) {
    add(make_shared<CFG::return_stmt>(stmt.expr ? build_expr(stmt.expr) : nil_literal(), return_stmt_debug_info(stmt.keyword)));
    _func->block->terminates = true;
}

void module_builder::visit(AST::switch_stmt& stmt) {
    vector<Token> case_tokens;
    for (auto& _case : stmt.cases) case_tokens.push_back(_case->case_type);
    auto node = make_shared<CFG::switch_stmt>(build_expr(stmt.expr), switch_stmt_debug_info(stmt.keyword, case_tokens));

    for (auto& _case : stmt.cases) {
        int index = node->cases.size();
        if (_case->case_type.type == DEFAULT) node->default_case_block_num = index;
        for (auto& constant : _case->constants) {
            auto value = literal_value(constant);
            if (constant.type == STRING) node->contains_strings = true;
            if (auto number = std::get_if<double>(&value)) {
                if (std::trunc(*number) != *number)
                    _errors.report_error("Case literal can't be a floating point.", constant);
                else if (*number > (1ull << 32))
                    _errors.report_error("Integer constants in switch must be contained in 32bit integers.", constant);
            }
            node->constants.emplace_back(value, index);
        }
        node->cases.push_back(build_block(*_case));
    }
    add(node);
}

void module_builder::visit(AST::case_stmt& _case) {
    begin_scope(_case.case_type);
    build_stmts(_case.stmts);
    end_scope(_case.case_type);
}

#pragma endregion
