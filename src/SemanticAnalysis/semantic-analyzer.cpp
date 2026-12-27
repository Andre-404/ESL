#include "semantic-analyzer.h"
#include <iostream>
#include <algorithm>
#include <unordered_set>
#include "../Includes/fmt/format.h"
#include "../ErrorHandling/error-handler.h"

using namespace semantic_analysis;

// Semantic token type of a declared name
static string decl_token_type(AST::ast_type type) {
    switch (type) {
        case AST::ast_type::FUNC: return "function";
        case AST::ast_type::CLASS: return "class";
        default: return "variable";
    }
}

current_chunk_info::current_chunk_info(current_chunk_info* enclosing, func_type type) : enclosing(enclosing), type(type) {
    upvalues = std::array<upvalue, UPVAL_MAX>();
    has_captured_locals = false;
    local_count = 0;
    scope_depth = 0;
    // If a constructor or a method is being compiled, it implicitly declares "this" as the first slot
    if (!(type == func_type::TYPE_CONSTRUCTOR || type == func_type::TYPE_METHOD)) {
        // First slot is claimed for function name
        local_var* local = &locals[local_count++];
        local->depth = 0;
        local->name = "";
    }
}

semantic_analyzer::semantic_analyzer() {
    current = new current_chunk_info(nullptr, func_type::TYPE_SCRIPT);
    _current_class = nullptr;
    _cur_unit = nullptr;
    _cur_global_index = 0;
    _generate_semantic_tokens = false;
}

string semantic_analyzer::highlight(vector<AST::ast_module_ptr>& units, AST::ast_module* unit_to_highlight, const AST::macro_table& macros) {
    _units = units;
    for (auto& unit : _units) {
        if (unit.get() == unit_to_highlight) _generate_semantic_tokens = true;
        _cur_unit = unit.get();

        for (auto& decl : unit->top_declarations) {
            _globals.emplace_back(decl->get_name(), decl->type);
        }
        for (int i = 0; i < unit->stmts.size(); i++) {
            // An error only ends the current statement, the ones after it can have errors too
            try {
                unit->stmts[i]->accept(*this);
            } catch (semantic_analyzer_exception e) {}
        }
        _cur_global_index = _globals.size();
    }
    for (auto& [_, macro] : macros) {
        create_semantic_token(macro.name, "macro", { "declaration" });
        for (auto& rule : macro.rules) {
            auto& transcriber = rule.body;
            auto& pattern = rule.pattern.tokens();
            std::unordered_set<string> params;

            for (int j = 0; j < pattern.size(); j++) {
                if (pattern[j].type == token_type::DOLLAR && j + 1 < pattern.size() && pattern[++j].type == token_type::IDENTIFIER) {
                    params.insert(pattern[j].get_lexeme());
                    create_semantic_token(pattern[j], "parameter", { "declaration" });
                }
            }
            for (int j = 0; j < transcriber.size(); j++) {
                if (transcriber[j].type == token_type::DOLLAR && j + 1 < transcriber.size() && transcriber[++j].type == token_type::IDENTIFIER && params.contains(transcriber[j].get_lexeme())) {
                    create_semantic_token(transcriber[j], "parameter", { "declaration" });
                }
            }
        }
    }
    string final = "[";
    for (auto token : _semantic_tokens) {
        final += token.to_json() + ",";
    }
    if (_semantic_tokens.size() > 0) final.pop_back();
    final += "]";
    return final;
}

string semantic_analyzer::generate_diagnostics(vector<AST::ast_module_ptr>& units) {
    _units = units;
    vector<string> previous_errors;
    for (auto& unit : _units) {
        _cur_unit = unit.get();
        for (auto& decl : unit->top_declarations) {
            _globals.emplace_back(decl->get_name(), decl->type);
        }
        for (int i = 0; i < unit->stmts.size(); i++) {
            // An error only ends the current statement, the ones after it can have errors too
            try {
                unit->stmts[i]->accept(*this);
            } catch (semantic_analyzer_exception e) {}
        }
        _cur_global_index = _globals.size();
    }
    string final = "[";
    for (auto& str : previous_errors) final += str + ",";
    if (_diagnostics.empty() && !previous_errors.empty()) final.pop_back();
    for (auto& diagnostic : _diagnostics) {
        final += diagnostic.to_json() + ",";
    }
    if (!_diagnostics.empty()) final.pop_back();
    final += "]";
    return final;
}

void semantic_analyzer::visit(AST::assignment_expr& expr) {
    expr.value->accept(*this);
    named_var(expr.name, true);
}

void semantic_analyzer::visit(AST::set_field_expr& expr) {
    if (resolve_this(expr)) return;
    expr.value->accept(*this);
    expr.callee->accept(*this);
    create_semantic_token(expr.field, "property");
}

void semantic_analyzer::visit(AST::set_index_expr& expr) {
    expr.value->accept(*this);
    expr.callee->accept(*this);
    expr.index->accept(*this);
}

void semantic_analyzer::visit(AST::conditional_expr& expr) {
    expr.condition->accept(*this);
    expr.mhs->accept(*this);
    if (expr.rhs) expr.rhs->accept(*this);
}

void semantic_analyzer::visit(AST::binary_expr& expr) {
    expr.left->accept(*this);
    uint8_t op = 0;
    switch (expr.op.type) {
        case token_type::OR:
        case token_type::AND:
        case token_type::PLUS:
        case token_type::MINUS:
        case token_type::SLASH:
        case token_type::STAR:
        case token_type::PERCENTAGE:
        case token_type::BITSHIFT_LEFT:
        case token_type::BITSHIFT_RIGHT:
        case token_type::BITWISE_AND:
        case token_type::BITWISE_OR:
        case token_type::BITWISE_XOR:
        case token_type::EQUAL_EQUAL:
        case token_type::BANG_EQUAL:
        case token_type::GREATER:
        case token_type::GREATER_EQUAL:
        case token_type::LESS:
        case token_type::LESS_EQUAL:
        default: error(expr.op, "Unrecognized token in binary expression.");
    }
    expr.right->accept(*this);
}

void semantic_analyzer::visit(AST::instanceof_expr& expr) {
    expr.value->accept(*this);
    get_class(expr.class_name);
}

void semantic_analyzer::visit(AST::unary_expr& expr) {
    if (expr.op.type == token_type::INCREMENT || expr.op.type == token_type::DECREMENT) {
        int arg = -1;
        if (auto name = AST::as<AST::name_expr>(expr.right); name && !name->name.module) {
            Token token = name->name.ident;
            arg = resolve_local(token);
            if (arg != -1) {
                create_semantic_token(token, "variable", { "local" });
            }
            else if ((arg = resolve_upvalue(current, token)) != -1) create_semantic_token(token, "variable", { "local" });
            else if (resolve_class_field(token, true) != "") {
                if (current->type == func_type::TYPE_FUNC) error(token, fmt::format("Cannot access fields without 'this' within a closure, use this.{}", token.get_lexeme()));
                create_semantic_token(token, "property", {});
            }
            else if ((arg = resolve_global(token, true)) != -1) {
                if (arg == -2) error(token, fmt::format("Trying to access variable '{}' before it's initialized.", token.get_lexeme()));
                else create_semantic_token(token, decl_token_type(_globals[arg].type), {});
            }
            else error(token, fmt::format("Variable '{}' isn't declared.", token.get_lexeme()));
        }
        else if (auto left = AST::as<AST::field_access_expr>(expr.right)) {
            left->callee->accept(*this);
            // Members of `this` can be private
            if (AST::is_this(left->callee)) {
                string res = resolve_class_field(left->field, true);
                if (res != "") {
                    create_semantic_token(left->field, _current_class->fields[res] ? "method" : "property", {});
                }
            }
            else create_semantic_token(left->field, "property", {});
        }
        else if (AST::as<AST::index_expr>(expr.right)) expr.right->accept(*this);
        else error(expr.op, "Left side is not incrementable.");
        return;
    }
    expr.right->accept(*this);
}

void semantic_analyzer::visit(AST::array_literal_expr& expr) {
    for (auto& mem : expr.members) {
        mem->accept(*this);
    }
}

void semantic_analyzer::visit(AST::call_expr& expr) {
    if (invoke(expr)) return;
    if (auto name = AST::as<AST::name_expr>(expr.callee); name && !name->name.module) {
        create_semantic_token(name->name.ident, "function");
    } else expr.callee->accept(*this);
    for (auto& arg : expr.args) {
        arg->accept(*this);
    }
}

void semantic_analyzer::visit(AST::new_expr& expr) {
    get_class(expr.class_name);

    for (auto& arg : expr.args) {
        arg->accept(*this);
    }
}

void semantic_analyzer::visit(AST::field_access_expr& expr) {
    if (resolve_this(expr)) return;
    expr.callee->accept(*this);
    create_semantic_token(expr.field, "property");
}

void semantic_analyzer::visit(AST::index_expr& expr) {
    expr.callee->accept(*this);
    expr.index->accept(*this);
}

void semantic_analyzer::visit(AST::struct_literal& expr) {
    for (auto& entry : expr.fields) {
        entry.expr->accept(*this);
    }
}

void semantic_analyzer::visit(AST::literal_expr& expr) {}

void semantic_analyzer::visit(AST::name_expr& expr) {
    auto& [module, ident] = expr.name;
    if (module) resolve_module_variable(*module, ident);
    else if (ident.type != token_type::THIS) named_var(ident, false);
    else if (_current_class == nullptr) error(ident, "Can't use keyword 'this' outside of a class.");
}

void semantic_analyzer::visit(AST::func_literal& expr) {
    current = new current_chunk_info(current, func_type::TYPE_FUNC);
    // The scope ends together with the function, its locals are deleted with it
    begin_scope();
    for (Token& arg : expr.args) {
        declare_local_var(arg, true);
        define_local_var();
    }
    for (auto& stmt : expr.body->statements) {
        try {
            stmt->accept(*this);
        } catch (semantic_analyzer_exception e) {}
    }
    current_chunk_info* temp = current->enclosing;
    delete current;
    current = temp;
}

void semantic_analyzer::visit(AST::macro_expr& expr) {
    create_semantic_token(expr.macro_name, "macro");
}

void semantic_analyzer::visit(AST::var_decl& decl) {
    uint16_t global;
    if (current->scope_depth == 0) {
        global = declare_global_var(decl.name);
    } else declare_local_var(decl.name, false);
    if (decl.value != nullptr) decl.value->accept(*this);
    if (current->scope_depth == 0) {
        define_global_var(global, decl.name);
    } else define_local_var();
}

void semantic_analyzer::visit(AST::func_decl& decl) {
    uint16_t index = declare_global_var(decl.get_name());
    // Defining the function here to allow for recursion
    define_global_var(index, decl.get_name());
    current = new current_chunk_info(current, func_type::TYPE_FUNC);
    // The scope ends together with the function, its locals are deleted with it
    begin_scope();
    for (Token& arg : decl.args) {
        declare_local_var(arg, true);
        define_local_var();
    }
    for (auto& stmt : decl.body->statements) {
        try {
            stmt->accept(*this);
        } catch (semantic_analyzer_exception e) {}
    }
    current_chunk_info* temp = current->enclosing;
    delete current;
    current = temp;
}

void semantic_analyzer::visit(AST::class_decl& decl) {
    Token class_name = decl.get_name();
    uint16_t index = declare_global_var(class_name);

    _current_class = std::make_shared<class_chunk_info>(class_name);

    if (decl.superclass) {
        // If the superclass has an error, the class itself is still analyzed
        try {
            auto superclass = get_class(*decl.superclass);
            if (superclass) _current_class->fields = superclass->fields;
            _current_class->superclass = superclass;
        } catch (semantic_analyzer_exception& e) {}
    }

    // Put field and method names into the class
    for (auto& field : decl.fields) {
        _current_class->fields.insert_or_assign((field.is_public ? "" : "!") + field.field.get_lexeme(), false);
        create_semantic_token(field.field, "property");
    }
    // The names of all methods are known before their bodies are analyzed, since they can call each other
    for (auto& method : decl.methods) {
        _current_class->fields.insert_or_assign((method.is_public ? "" : "!") + method.method->get_name().get_lexeme(), true);
        create_semantic_token(method.method->get_name(), "method");
    }

    // Define the class here, so that it can be called inside its own methods
    // Defining after inheriting so that a class can't be used as its own parent
    define_global_var(index, class_name);
    // For get_class
    _globals[index].ptr = _current_class;

    for (auto& _method : decl.methods) method(*_method.method, class_name);
    _current_class = nullptr;
}

void semantic_analyzer::visit(AST::expr_stmt& stmt) {
    stmt.expr->accept(*this);
}

void semantic_analyzer::visit(AST::spawn_stmt& stmt) {}

void semantic_analyzer::visit(AST::block_stmt& stmt) {
    begin_scope();
    for (auto& node : stmt.statements) {
        try {
            node->accept(*this);
        } catch (semantic_analyzer_exception e) {}
    }
    end_scope();
}

void semantic_analyzer::visit(AST::if_stmt& stmt) {
    stmt.condition->accept(*this);
    stmt.then_branch->accept(*this);
    if (stmt.else_branch != nullptr) stmt.else_branch->accept(*this);
}

void semantic_analyzer::visit(AST::while_stmt& stmt) {
    stmt.condition->accept(*this);
    begin_scope();
    stmt.body->accept(*this);
    end_scope();
}

void semantic_analyzer::visit(AST::for_stmt& stmt) {
    // Wrap this in a scope so if there is a var declaration in the initialization it's scoped to the loop
    begin_scope();
    if (stmt.init != nullptr) stmt.init->accept(*this);
    if (stmt.condition != nullptr) stmt.condition->accept(*this);
    begin_scope();
    stmt.body->accept(*this);
    end_scope();
    if (stmt.increment != nullptr) stmt.increment->accept(*this);
    end_scope();
}

void semantic_analyzer::visit(AST::jump_stmt& stmt) {}

void semantic_analyzer::visit(AST::switch_stmt& stmt) {
    stmt.expr->accept(*this);
    for (auto& _case : stmt.cases) {
        for (const Token& constant : _case->constants) {
            switch (constant.type) {
                case token_type::NUMBER:
                case token_type::TRUE:
                case token_type::FALSE:
                case token_type::NIL:
                case token_type::STRING: break;
                default: {
                    error(constant, "Case expression can only be a constant.");
                }
            }
        }
        begin_scope();
        _case->accept(*this);
        end_scope();
    }
}

void semantic_analyzer::visit(AST::case_stmt& stmt) {
    for (auto& case_stmt : stmt.stmts) {
        try {
            case_stmt->accept(*this);
        } catch (semantic_analyzer_exception e) {}
    }
}

void semantic_analyzer::visit(AST::return_stmt& stmt) {
    if (current->type == func_type::TYPE_SCRIPT) {
        error(stmt.keyword, "Can't return from top-level code.");
    }
    else if (current->type == func_type::TYPE_CONSTRUCTOR) {
        error(stmt.keyword, "Can't return a value from a constructor.");
    }
    stmt.expr->accept(*this);
}

#pragma region Helpers

#pragma region Variables

void semantic_analyzer::define_global_var(uint16_t index, Token token) {
    create_semantic_token(token, decl_token_type(_globals[index].type), { "declaration" });
}

void semantic_analyzer::named_var(Token token, bool can_assign) {
    string type;
    vector<string> modifiers;
    int arg = resolve_local(token);
    if (arg != -1) {
        type = current->locals[arg].is_function_parameter ? "parameter" : "variable";
        if (!current->locals[arg].is_function_parameter) modifiers.push_back("local");
    }
    else if ((arg = resolve_upvalue(current, token)) != -1) {
        type = "variable";
        modifiers.push_back("local");
    }
    else if (resolve_class_field(token, can_assign) != "") {
        if (current->type == func_type::TYPE_FUNC) {
            error(token, fmt::format("Cannot access fields without 'this' within a closure, use this.{}", token.get_lexeme()));
        }
        type = _current_class->fields[resolve_class_field(token, can_assign)] ? "method" : "property";
    }
    else {
        type = "variable";
    }
    create_semantic_token(token, type, modifiers);
}

uint16_t semantic_analyzer::declare_global_var(Token name) {
    // Searches for the index of the global variable in the current file
    int index = _cur_global_index;
    for (int i = _cur_global_index; i < _globals.size(); i++) {
        if (name.get_lexeme() == _globals[i].name.get_lexeme()) return i;
    }
    // Should never be hit, but here just in case
    error(name, "Couldn't find variable.");
    return 0;
}

void semantic_analyzer::declare_local_var(const Token& name, bool is_param) {
    for (int i = current->local_count - 1; i >= 0; i--) {
        local_var* local = &current->locals[i];
        if (local->depth != -1 && local->depth < current->scope_depth) {
            break;
        }
        string str = name.get_lexeme();
        if (str.compare(local->name) == 0) {
            error(name, "Already a variable with this name in this scope.");
        }
    }
    add_local(name, is_param);
}

void semantic_analyzer::add_local(const Token& name, bool is_param) {
    if (current->local_count == LOCAL_MAX) {
        error(name, "Too many local variables in function.");
        return;
    }
    local_var* local = &current->locals[current->local_count++];
    local->name = name.get_lexeme();
    local->depth = -1;
    local->is_local_upvalue = false;
    local->is_function_parameter = is_param;
    create_semantic_token(name, is_param ? "parameter" : "variable", { "declaration", "local" });
}

void semantic_analyzer::begin_scope() {
    current->scope_depth++;
}

void semantic_analyzer::end_scope() {
    current->scope_depth--;
    // Pop every variable that was declared in this scope
    while (current->local_count > 0 && current->locals[current->local_count - 1].depth > current->scope_depth) {
        current->local_count--;
    }
}

int semantic_analyzer::resolve_local(current_chunk_info* func, Token name) {
    for (int i = func->local_count - 1; i >= 0; i--) {
        local_var* local = &func->locals[i];
        string str = name.get_lexeme();
        if (str.compare(local->name) == 0) {
            if (local->depth == -1) {
                error(name, "Can't read local variable in its own initializer.");
            }
            return i;
        }
    }

    return -1;
}

int semantic_analyzer::resolve_local(Token name) {
    return resolve_local(current, name);
}

// Returns -1 if name isn't a local of an enclosing function, otherwise the value has no meaning
int semantic_analyzer::resolve_upvalue(current_chunk_info* func, Token name) {
    if (func->enclosing == nullptr) return -1;

    int local = resolve_local(func->enclosing, name);
    if (local != -1) {
        func->enclosing->has_captured_locals = true;
        return 0;
    }
    int upvalue = resolve_upvalue(func->enclosing, name);
    if (upvalue != -1) {
        return 0;
    }

    return -1;
}

// Marks the local at the top of the stack as ready to use
void semantic_analyzer::define_local_var() {
    current->locals[current->local_count - 1].depth = current->scope_depth;
}

#pragma endregion

#pragma region Classes and methods

void semantic_analyzer::method(AST::func_decl& method, Token class_name) {
    func_type type = func_type::TYPE_METHOD;
    // Constructors are treated separately, but are still methods
    if (method.get_name().equals(class_name)) type = func_type::TYPE_CONSTRUCTOR;
    current = new current_chunk_info(current, type);
    begin_scope();
    for (Token& arg : method.args) {
        declare_local_var(arg, true);
        define_local_var();
    }
    for (auto& stmt : method.body->statements) {
        try {
            stmt->accept(*this);
        } catch (semantic_analyzer_exception e) {}
    }

    current_chunk_info* temp = current->enclosing;
    delete current;
    current = temp;
}

bool semantic_analyzer::invoke(AST::call_expr& expr) {
    if (auto call = AST::as<AST::field_access_expr>(expr.callee)) {
        call->callee->accept(*this);
        uint16_t constant;
        Token name = call->field;
        // Members of `this` can be private
        if (AST::is_this(call->callee)) {
            string res = resolve_class_field(name, false);
            if (res == "") error(name, fmt::format("Field {}, doesn't exist in class {}.", name.get_lexeme(),
                                                   _current_class->name.get_lexeme()));
            create_semantic_token(name, _current_class->fields[res] ? "method" : "property");
        } else create_semantic_token(name, "method");

        for (auto& arg : expr.args) {
            arg->accept(*this);
        }
        return true;
    }
    // Class methods can be accessed without 'this' keyword inside of methods and called
    return resolve_implicit_object_field(expr);
}

// First bool in pair is if the search was successful, second is if the field found was public or private
static std::pair<bool, bool> class_contains_field(string& public_field, std::unordered_map<string, bool>& map) {
    string private_field = "!" + public_field;
    for (auto it : map) {
        if (public_field == it.first && !it.second) return std::pair(true, true);
        else if (private_field == it.first && !it.second) return std::pair(true, false);
    }
    return std::pair(false, false);
}
static std::pair<bool, bool> class_contains_method(string& public_field, std::unordered_map<string, bool>& map) {
    string private_field = "!" + public_field;
    if (map.contains(public_field) && map[public_field]) return std::pair(true, true);
    else if (map.contains(private_field) && map[private_field]) return std::pair(true, false);
    return std::pair(false, false);
}

string semantic_analyzer::resolve_class_field(Token name, bool can_assign) {
    if (!_current_class) return "";
    string field_name = name.get_lexeme();
    auto res = class_contains_field(field_name, _current_class->fields);
    if (res.first) {
        return (res.second ? "" : "!") + field_name;
    }

    res = class_contains_method(field_name, _current_class->fields);
    if (res.first) {
        if (can_assign) error(name, "Tried assigning to a method, which is forbidden.");
        return (res.second ? "" : "!") + field_name;
    }
    return "";
}

// Only called if a superclass exists
void semantic_analyzer::resolve_super_class_field(Token name) {
    string field_name = name.get_lexeme();
    auto res = class_contains_method(field_name, _current_class->superclass->fields);
    if (!res.first) {
        error(name, fmt::format("Superclass '{}' doesn't contain method '{}'.", _current_class->superclass->name.get_lexeme(), name.get_lexeme()));
    }
}

// Makes sure the correct prefix is used when accessing private fields
// this.private_field -> this.!private_field
bool semantic_analyzer::resolve_this(AST::set_field_expr& expr) {
    if (!AST::is_this(expr.callee)) return false;
    Token name = expr.field;
    string res = resolve_class_field(name, true);
    if (res == "") {
        error(name, fmt::format("Field '{}' doesn't exist in class '{}'.", name.get_lexeme(), _current_class->name.get_lexeme()));
        return true;
    }
    create_semantic_token(name, _current_class->fields[res] ? "method" : "property");
    expr.value->accept(*this);
    return true;
}
bool semantic_analyzer::resolve_this(AST::field_access_expr& expr) {
    if (!AST::is_this(expr.callee)) return false;
    Token name = expr.field;
    string res = resolve_class_field(name, false);
    if (res == "") {
        error(name, fmt::format("Field {} doesn't exist in class '{}'.", name.get_lexeme(), _current_class->name.get_lexeme()));
        return true;
    }
    create_semantic_token(name, _current_class->fields[res] ? "method" : "property");
    return true;
}
// Recognizes object_field() as an invoke operation
// If object_field() is encountered inside a closure which is inside a method, throw an error since only this.object_field() is allowed in closures
bool semantic_analyzer::resolve_implicit_object_field(AST::call_expr& expr) {
    auto callee = AST::as<AST::name_expr>(expr.callee);
    if (!callee || callee->name.module) return false;
    Token name = callee->name.ident;
    string res = resolve_class_field(name, false);
    if (res == "") return false;
    if (current->type == func_type::TYPE_FUNC) error(name, fmt::format("Cannot access fields without 'this' within a closure, use this.{}", name.get_lexeme()));
    create_semantic_token(name, _current_class->fields[res] ? "method" : "property");
    for (auto& arg : expr.args) {
        arg->accept(*this);
    }

    return true;
}

std::shared_ptr<class_chunk_info> semantic_analyzer::get_class(const AST::qualified_name& name) {
    uint16_t class_index = 0;
    Token token = name.ident;
    if (!name.module) {
        // Gets the index into globals in which the superclass is stored
        int arg = resolve_global(token, false);
        if (arg == -1) error(token, "Class doesn't exist.");
        else if (arg == -2) {
            error(token, fmt::format("Trying to access variable '{}' before it's initialized.", token.get_lexeme()));
        }
        class_index = arg;
        create_semantic_token(token, "class");
    }
    else class_index = resolve_module_variable(*name.module, token);
    if (_globals[class_index].type != AST::ast_type::CLASS) error(token, "Variable isn't a class.");
    return _globals[class_index].ptr;
}

#pragma endregion

semantic_analyzer_exception semantic_analyzer::error(Token token, const string& msg) noexcept(false) {
    _diagnostics.emplace_back(token, msg, 0);
    throw semantic_analyzer_exception();
}

// Index in globals of 'symbol' if the module exports it, -1 if it doesn't
int semantic_analyzer::resolve_export(const AST::ast_module& module, Token symbol) {
    int index = 0;
    for (auto& unit : _units) {
        if (unit.get() == &module) break;
        index += unit->top_declarations.size();
    }
    for (auto& decl : module.top_declarations) {
        if (decl->get_name().equals(symbol) && std::ranges::contains(module.exports, decl)) {
            create_semantic_token(symbol, decl_token_type(decl->type), { "readonly" });
            return index;
        }
        index++;
    }
    return -1;
}

// Returns -1 if 'symbol' isn't imported by name
int semantic_analyzer::check_symbol(Token symbol) {
    auto it = _cur_unit->imported_names.find(symbol.get_lexeme());
    return it == _cur_unit->imported_names.end() ? -1 : resolve_export(*it->second, symbol);
}

int semantic_analyzer::resolve_global(Token symbol, bool can_assign) {
    bool in_this_file = false;
    int index = _cur_global_index;
    AST::ast_decl* ptr = nullptr;
    for (auto& decl : _cur_unit->top_declarations) {
        if (symbol.equals(decl->get_name())) {
            // It's an error to read from a variable during its initialization
            if (_globals[index].is_defined) return -2;
            in_this_file = true;
            ptr = decl;
            break;
        }
        index++;
    }
    if (can_assign) {
        if (in_this_file) {
            if (ptr->type == AST::ast_type::FUNC) error(symbol, "Cannot assign to a function.");
            else if (ptr->type == AST::ast_type::CLASS) error(symbol, "Cannot assign to a class.");

            create_semantic_token(symbol, "variable", { "readonly" });
            return index;
        }
        throw error(symbol, "Cannot assign to a variable not declared in this module.");
    }
    else {
        if (in_this_file) {
            create_semantic_token(symbol, decl_token_type(ptr->type), { "readonly" });
            return index;
        }
        else {
            // Global variables defined in an imported file are guaranteed to be already defined
            return check_symbol(symbol);
        }
    }
    // Never hit, check_symbol returns -1 upon failure
    return -1;
}

// Checks if 'variable' exists in a module which was imported with the alias 'module_alias',
// If it exists return the index of the 'variable' in globals array
uint32_t semantic_analyzer::resolve_module_variable(Token module_alias, Token variable) {
    auto it = _cur_unit->aliases.find(module_alias.get_lexeme());
    if (it == _cur_unit->aliases.end()) throw error(module_alias, "Module alias doesn't exist.");
    create_semantic_token(module_alias, "namespace");

    int index = resolve_export(*it->second, variable);
    if (index == -1) throw error(variable, fmt::format("Module {} doesn't export this symbol.", module_alias.get_lexeme()));
    return index;
}

void semantic_analyzer::create_semantic_token(Token token, string type, std::vector<string> modifiers) {
    if (!_generate_semantic_tokens || token.is_synthetic) return;
    _semantic_tokens.emplace_back(token, type, modifiers);
}
#pragma endregion

// Only used when debugging _LONG versions of op codes
#undef SHORT_CONSTANT_LIMIT

#undef CHECK_SCOPE_FOR_LOOP
#undef CHECK_SCOPE_FOR_SWITCH
