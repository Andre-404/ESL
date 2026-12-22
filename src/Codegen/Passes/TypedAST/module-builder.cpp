#include "module-builder.h"
#include "../../../ErrorHandling/errorHandler.h"
#include <utility>

using namespace AST;
using namespace CFG;
using std::make_shared;

vector<typed_module_ptr> CFG::build_modules(const vector<ast_module_ptr>& asts, errorHandler::ErrorHandler& errors) {
    vector<typed_module_ptr> modules;
    finished_modules finished;
    for (auto& ast : asts) {
        modules.push_back(module_builder(*ast, finished, errors).build());
        finished.emplace(ast.get(), modules.back().get());
    }
    return modules;
}

typed_module_ptr module_builder::build() {
    function init;
    init.code->name = "init." + _ast.name;
    _func = &init;
    build_stmts(_ast.stmts);
    link_statements(*init.code);
    _module->init = init.code;

    for (auto decl : _ast.exports) {
        string name = decl->get_name().getLexeme();
        _module->exports.emplace(name, _symbols.at(name));
    }
    return std::move(_module);
}

void module_builder::begin_scope(const Token& location) {
    _func->scopes.emplace_back();
    add(make_shared<ScopeEdge>(ScopeEdgeType::START, location, vector<uInt64>()));
}

void module_builder::end_scope(const Token& location) {
    vector<uInt64> ended;
    for (auto& [name, var] : _func->scopes.back()) ended.push_back(var->uuid);
    _func->scopes.pop_back();
    add(make_shared<ScopeEdge>(ScopeEdgeType::END, location, ended));
}

void module_builder::build_stmts(std::span<const ast_node_ptr> stmts) {
    for (auto& stmt : stmts) {
        if (_func->block->terminates) return;
        stmt->accept(*this);
    }
}

Block module_builder::build_block(std::span<const ast_node_ptr> stmts) {
    Block block;
    auto outer = std::exchange(_func->block, &block);
    build_stmts(stmts);
    _func->block = outer;
    return block;
}

shared_ptr<Function> module_builder::build_function(string name, const vector<Token>& params, block_stmt& body,
    function_kind kind) {
    function func { _func, kind };
    func.code->name = std::move(name);
    func.code->fnTy = function_type(params.size());
    _func = &func;

    begin_scope(body.start);
    for (auto& param : params) {
        declare(param);
        func.code->args.push_back(define({}, param, VarType::LOCAL));
    }
    build_stmts(body.statements);
    if (!func.block->terminates) {
        // new gives what the constructor returns, its first parameter is this
        exprPtr value = kind == function_kind::constructor
            ? make_shared<VarRead>(func.code->args[0], VarReadDebugInfo(params[0])) : nil_literal();
        add(make_shared<ReturnStmt>(value, ReturnStmtDebugInfo(Token())));
    }
    end_scope(body.end);
    link_statements(*func.code);

    _func = func.enclosing;
    return func.code;
}
