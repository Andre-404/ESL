#include "module-builder.h"
#include "literals.h"
#include "../../../ErrorHandling/error-handler.h"
#include "../../../Includes/fmt/format.h"
#include "../../../TypedAST/type-rules.h"

using namespace AST;
using namespace CFG;
using std::make_shared;
using types::class_type;

#pragma region Variables

void module_builder::declare(const Token& name) {
    // The verifier has already checked top-level names for duplicates
    if (is_top_level()) _symbols.insert_or_assign(name.get_lexeme(), var_ptr());
    else if (!_func->scopes.back().emplace(name.get_lexeme(), nullptr).second)
        _errors.report_error("Already a variable with this name in this scope.", name);
}

var_ptr module_builder::define(const Token& keyword, const Token& name, var_kind type) {
    auto var = make_shared<CFG::var_decl>(type);
    var->dbg_info = var_decl_debug_info(keyword, name);
    if (type == var_kind::LOCAL) _func->scopes.back().insert_or_assign(name.get_lexeme(), var);
    else {
        _symbols.insert_or_assign(name.get_lexeme(), var);
        _module->globals.push_back(var);
    }
    return var;
}

// Stands for a variable that an error was reported for
static var_ptr placeholder() {
    return make_shared<CFG::var_decl>(var_kind::LOCAL);
}

var_ptr module_builder::check_initialized(const var_ptr& var, const Token& name) {
    if (var) return var;
    _errors.report_error(fmt::format("Trying to access variable '{}' before it's initialized.", name.get_lexeme()), name);
    return placeholder();
}

var_ptr module_builder::find_local(function& func, const Token& name) {
    string str = name.get_lexeme();
    for (auto scope = func.scopes.rbegin(); scope != func.scopes.rend(); ++scope)
        if (auto it = scope->find(str); it != scope->end()) return check_initialized(it->second, name);

    var_ptr outer = func.enclosing ? find_local(*func.enclosing, name) : nullptr;
    if (!outer) return nullptr;
    auto inner = make_shared<CFG::var_decl>(var_kind::LOCAL);
    func.code->freevars.emplace_back(outer, inner);
    func.scopes.front().emplace(str, inner);
    return inner;
}

var_ptr module_builder::find_global(const qualified_name& name) {
    auto found = find_symbol(name);
    if (!found) return name.module ? placeholder() : nullptr;
    if (auto var = std::get_if<var_ptr>(found)) return check_initialized(*var, name.ident);
    _errors.report_error("Classes aren't first class values.", name.ident);
    return placeholder();
}

// Locals hide members of the class, which hide top-level names, which hide native functions
expr_ptr module_builder::read_var(const qualified_name& name) {
    auto& [module, ident] = name;
    var_read_debug_info dbg(ident);
    if (!module) {
        if (auto var = find_local(*_func, ident)) return make_shared<var_read>(var, dbg);
        if (string key = find_member(ident, false); !key.empty())
            return make_shared<inst_get>(implicit_this(ident), key, inst_get_debug_info(ident, Token()));
    }
    if (auto var = find_global(name)) return make_shared<var_read>(var, dbg);

    string str = ident.get_lexeme();
    auto native = types::native_functions().find(str);
    if (native != types::native_functions().end()) return make_shared<var_read_native>(str, *native->second, dbg);
    _errors.report_error(fmt::format("'{}' doesn't match any declared variable name or native function name.", str), ident);
    return nil_literal();
}

#pragma endregion

#pragma region Top-level names

const symbol* module_builder::find_symbol(const qualified_name& name) {
    string str = name.ident.get_lexeme();
    auto find = [&](auto& table) {
        auto it = table.find(str);
        return it == table.end() ? nullptr : &it->second;
    };
    if (!name.module) {
        if (auto found = find(_symbols)) return found;
        auto it = _ast.imported_names.find(str);
        return it == _ast.imported_names.end() ? nullptr : find(_finished.at(it->second)->exports);
    }
    auto it = _ast.aliases.find(name.module->get_lexeme());
    if (it == _ast.aliases.end()) {
        _errors.report_error("Module alias doesn't exist.", *name.module);
        return nullptr;
    }
    auto found = find(_finished.at(it->second)->exports);
    if (!found) _errors.report_error(fmt::format("Module '{}' doesn't export '{}'.", it->second->name, str), name.ident);
    return found;
}

class_ptr module_builder::find_class(const qualified_name& name) {
    auto found = find_symbol(name);
    if (auto klass = found ? std::get_if<class_ptr>(found) : nullptr) return *klass;
    // find_symbol reports a missing name only if it has a module
    if (found || !name.module) _errors.report_error("Class doesn't exist.", name.ident);
    return make_shared<class_type>();
}

#pragma endregion

#pragma region Class members

string module_builder::find_member(const Token& name, bool is_store) {
    auto& klass = _func->klass;
    if (!klass) return "";
    string keys[] = { class_type::member_key(name.get_lexeme(), true), class_type::member_key(name.get_lexeme(), false) };
    for (auto& key : keys) if (klass->fields.contains(key)) return key;
    for (auto& key : keys) {
        if (!klass->methods.contains(key)) continue;
        if (is_store) _errors.report_error("Tried assigning to a method, which is forbidden.", name);
        return key;
    }
    return "";
}

string module_builder::field_key(const ast_node_ptr& object, const Token& field, bool is_store) {
    if (!is_this(object)) return field.get_lexeme();
    string key = find_member(field, is_store);
    if (key.empty()) {
        auto& name = _func->klass->name;
        string class_name = name.substr(name.rfind('.') + 1);
        _errors.report_error(fmt::format("Class '{}' doesn't contain this symbol", class_name), field);
    }
    return key;
}

expr_ptr module_builder::implicit_this(const Token& member) {
    // Methods are built inside of the top-level code, which has no class
    if (_func->enclosing->klass) _errors.report_error(
        fmt::format("Cannot access fields without 'this' within a closure, use this.{}", member.get_lexeme()), member);
    return read_var({ {}, Token(token_type::IDENTIFIER, "this") });
}

#pragma endregion
