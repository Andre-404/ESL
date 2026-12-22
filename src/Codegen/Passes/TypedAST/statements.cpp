#include "module-builder.h"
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
    auto func = build_function("func." + full_name(decl.name), decl.args, *decl.body);
    _module->declarations.push_back(make_shared<FuncDecl>(func, FuncDeclDebugInfo(decl.keyword, decl.name, decl.args),
        var->uuid));
}

void module_builder::declare_class(class_decl& decl) {
    string class_name = decl.name.getLexeme();
    _class = make_shared<types::ClassType>();
    _class->name = full_name(decl.name);
    _symbols.insert_or_assign(class_name, _class);
    if (decl.superclass) _class->inherit(find_class(*decl.superclass));

    auto has_member = [](auto& members, const string& name) {
        return members.contains(member_key(name, true)) || members.contains(member_key(name, false));
    };
    constexpr string_view duplicate_field = "Duplicate symbol found. Fields are inherited from parents.";

    for (auto& [is_public, token] : decl.fields) {
        string name = token.getLexeme();
        if (has_member(_class->fields, name)) _errors.reportError(duplicate_field, token);
        _class->fields.insert_or_assign(member_key(name, is_public),
            std::make_pair(types::getBasicType(types::TypeFlag::ANY), _class->fields.size()));
    }
    for (auto& [is_public, override, method, overrides] : decl.methods) {
        string name = method->name.getLexeme();
        bool is_inherited = has_member(_class->methods, name);
        if (is_inherited && !overrides) _errors.reportError(
            "Duplicate symbol found. Methods that override need to be explicitly marked with 'override'.", method->name);
        else if (!is_inherited && overrides) _errors.reportError(
            "Method marked as 'override' but there is no parent method with matching name.", method->name);
        else if (has_member(_class->fields, name)) _errors.reportError(duplicate_field, method->name);

        string key = member_key(name, is_public);
        size_t slot = _class->methods.size();
        // An override takes the inherited method's slot
        if (auto inherited = _class->methods.find(key); inherited != _class->methods.end()) {
            slot = inherited->second.second;
            for (auto parent = _class->parent; parent; parent = parent->parent) parent->overridden.insert(key);
        }
        _class->methods.insert_or_assign(key, std::make_pair(function_type(method->args.size()), slot));
    }
    if (_class->methods.contains(class_name)) _class->ctor = class_name;
    else if (_class->parent) _class->ctor = _class->parent->ctor;
}

void module_builder::visit(class_decl& decl) {
    // The type is complete before the methods are built, they can use every member
    declare_class(decl);
    unordered_map<string, std::pair<ClassMethod, int>> methods;
    for (auto& [is_public, override, method, overrides] : decl.methods) {
        string name = method->name.getLexeme();
        auto func = build_function(_class->name + ".method." + name, method->args, *method->body,
            name == decl.name.getLexeme() ? function_kind::constructor : function_kind::method);
        string key = member_key(name, is_public);
        auto& [type, slot] = _class->methods.at(key);
        func->fnTy = std::static_pointer_cast<types::FunctionType>(type);
        MethodDebugInfo dbg(override, method->keyword, method->name, method->args);
        methods.insert_or_assign(key, std::make_pair(ClassMethod(func, dbg), slot));
    }
    ClassDeclDebugInfo dbg(decl.keyword, decl.name);
    dbg.colon = decl.colon;
    _module->declarations.push_back(make_shared<ClassDecl>(_class, dbg, methods));
    _class = nullptr;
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
    node->thenBlock = build_block({ &stmt.then_branch, 1 });
    if (stmt.else_branch) node->elseBlock = build_block({ &stmt.else_branch, 1 });
    add(node);
}

void module_builder::visit(while_stmt& stmt) {
    auto node = make_shared<WhileStmt>(build_expr(stmt.condition), WhileStmtDebugInfo(stmt.keyword));
    node->loopBody = build_block({ &stmt.body, 1 });
    add(node);
}

void module_builder::visit(for_stmt& stmt) {
    begin_scope(stmt.keyword);
    if (stmt.init) stmt.init->accept(*this);
    auto condition = stmt.condition ? build_expr(stmt.condition) : nullptr;
    auto increment = stmt.increment ? build_expr(stmt.increment) : nullptr;
    auto node = make_shared<WhileStmt>(condition, WhileStmtDebugInfo(stmt.keyword), increment);
    node->loopBody = build_block({ &stmt.body, 1 });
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
        node->cases.push_back(build_block(_case->stmts));
    }
    add(node);
}

#pragma endregion
