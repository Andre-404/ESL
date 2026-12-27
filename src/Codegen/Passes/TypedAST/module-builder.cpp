#include "module-builder.h"
#include "literals.h"
#include "../../../ErrorHandling/error-handler.h"
#include <utility>

using namespace AST;
using namespace CFG;
using std::make_shared;

typed_module_ptr module_builder::build() {
    function init { nullptr, make_shared<typed_function>(make_shared<types::function_type>("init." + _ast.name, 0)) };
    _func = &init;
    build_stmts(_ast.stmts);
    _module->init = init.code;

    for (auto decl : _ast.exports) {
        string name = decl->get_name().get_lexeme();
        _module->exports.emplace(name, _symbols.at(name));
    }
    return std::move(_module);
}

void module_builder::begin_scope(const Token& location) {
    _func->scopes.emplace_back();
    add(make_shared<scope_edge>(scope_edge_type::START, location, vector<uint64_t>()));
}

void module_builder::end_scope(const Token& location) {
    vector<uint64_t> ended;
    for (auto& [name, var] : _func->scopes.back()) ended.push_back(var->uuid);
    _func->scopes.pop_back();
    add(make_shared<scope_edge>(scope_edge_type::END, location, ended));
}

void module_builder::build_stmts(std::span<const ast_node_ptr> stmts) {
    for (auto& stmt : stmts) {
        if (_func->block->terminates) return;
        stmt->accept(*this);
    }
}

typed_block module_builder::build_block(ast_node& stmt) {
    typed_block block;
    auto outer = std::exchange(_func->block, &block);
    stmt.accept(*this);
    _func->block = outer;
    return block;
}

shared_ptr<typed_function> module_builder::build_function(shared_ptr<types::function_type> type, const vector<Token>& params,
    block_stmt& body, class_ptr klass) {
    function func { _func, make_shared<typed_function>(type), klass ? klass : _func->klass };
    _func = &func;

    begin_scope(body.start);
    for (auto& param : params) {
        declare(param);
        func.code->args.push_back(define({}, param, var_kind::LOCAL));
    }
    build_stmts(body.statements);
    if (!func.block->terminates) add(make_shared<CFG::return_stmt>(nil_literal(), return_stmt_debug_info(Token())));
    end_scope(body.end);

    _func = func.enclosing;
    return func.code;
}
