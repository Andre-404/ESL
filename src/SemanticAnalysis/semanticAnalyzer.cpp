#include "semanticAnalyzer.h"
#include <iostream>
#include <algorithm>
#include <unordered_set>
#include "../Includes/fmt/format.h"
#include "../ErrorHandling/errorHandler.h"

using namespace SemanticAnalysis;

// Semantic token type of a declared name
static string declTokenType(AST::ast_type type) {
    switch(type){
        case AST::ast_type::FUNC: return "function";
        case AST::ast_type::CLASS: return "class";
        default: return "variable";
    }
}


CurrentChunkInfo::CurrentChunkInfo(CurrentChunkInfo* _enclosing, FuncType _type) : enclosing(_enclosing), type(_type) {
    upvalues = std::array<Upvalue, UPVAL_MAX>();
    hasCapturedLocals = false;
    localCount = 0;
    scopeDepth = 0;
    // If a constructor or a method is being compiled, it implicitly declares "this" as the first slot
    if (!(type == FuncType::TYPE_CONSTRUCTOR || type == FuncType::TYPE_METHOD)) {
        // First slot is claimed for function name
        Local* local = &locals[localCount++];
        local->depth = 0;
        local->name = "";
    }
}

SemanticAnalyzer::SemanticAnalyzer() {
    current = new CurrentChunkInfo(nullptr, FuncType::TYPE_SCRIPT);
    currentClass = nullptr;
    curUnit = nullptr;
    curGlobalIndex = 0;
    generateSemanticTokens = false;
}

string SemanticAnalyzer::highlight(vector<AST::ast_module_ptr> &_units, AST::ast_module* unitToHighlight, const AST::macro_table& macros){
    units = _units;
    for (auto& unit : units) {
        if(unit.get() == unitToHighlight) generateSemanticTokens = true;
        curUnit = unit.get();

        for (auto& decl : unit->top_declarations) {
            globals.emplace_back(decl->get_name(), decl->type);
        }
        for (int i = 0; i < unit->stmts.size(); i++) {
            //doing this here so that even if a error is detected, we go on and possibly catch other(valid) errors
            try {
                unit->stmts[i]->accept(*this);
            }
            catch (SemanticAnalyzerException e) {
                // Do nothing, only used for unwinding the stack
            }
        }
        curGlobalIndex = globals.size();
    }
    for(auto& [_, macro] : macros){
        createSemanticToken(macro.name, "macro", {"declaration"});
        for(auto& rule : macro.rules){
            auto& transcriber = rule.body;
            auto& pattern = rule.pattern.tokens();
            std::unordered_set<string> params;

            for(int j = 0; j < pattern.size(); j++){
                if(pattern[j].type == TokenType::DOLLAR && j+1 < pattern.size() && pattern[++j].type == TokenType::IDENTIFIER){
                    params.insert(pattern[j].getLexeme());
                    createSemanticToken(pattern[j], "parameter", {"declaration"});
                }
            }
            for(int j = 0; j < transcriber.size(); j++){
                if(transcriber[j].type == TokenType::DOLLAR && j+1 < transcriber.size() && transcriber[++j].type == TokenType::IDENTIFIER && params.contains(transcriber[j].getLexeme())){
                    createSemanticToken(transcriber[j], "parameter", {"declaration"});
                }
            }
        }
    }
    string final = "[";
    for(auto token : semanticTokens){
        final += token.toJSON() + ",";
    }
    if(semanticTokens.size() > 0) final.pop_back();
    final += "]";
    return final;
}

string SemanticAnalyzer::generateDiagnostics(vector<AST::ast_module_ptr> &_units){
    units = _units;
    vector<string> previousErrors;
    for (auto& unit : units) {
        curUnit = unit.get();
        for (auto& decl : unit->top_declarations) {
            globals.emplace_back(decl->get_name(), decl->type);
        }
        for (int i = 0; i < unit->stmts.size(); i++) {
            //doing this here so that even if a error is detected, we go on and possibly catch other(valid) errors
            try {
                unit->stmts[i]->accept(*this);
            }
            catch (SemanticAnalyzerException e) {
                // Do nothing, only used for unwinding the stack
            }
        }
        curGlobalIndex = globals.size();
    }
    string final = "[";
    for(auto& str : previousErrors) final += str + ",";
    if(diagnostics.empty() && !previousErrors.empty()) final.pop_back();
    for(auto& diagnostic : diagnostics){
        final += diagnostic.toJSON() + ",";
    }
    if(!diagnostics.empty()) final.pop_back();
    final += "]";
    return final;
}

void SemanticAnalyzer::visit(AST::assignment_expr& expr) {
    //rhs of the expression is on the top of the stack and stays there, since assignment is an expression
    expr.value->accept(*this);
    namedVar(expr.name, true);
}

void SemanticAnalyzer::visit(AST::set_field_expr& expr) {
    if(resolveThis(expr)) return;
    expr.value->accept(*this);
    expr.callee->accept(*this);
    createSemanticToken(expr.field, "property");
}

void SemanticAnalyzer::visit(AST::set_index_expr& expr) {
    // Allows for things like object["field" + "name"]
    expr.value->accept(*this);
    expr.callee->accept(*this);
    expr.index->accept(*this);
}

void SemanticAnalyzer::visit(AST::conditional_expr& expr) {
    //compile condition and emit a jump over then branch if the condition is false
    expr.condition->accept(*this);
    expr.mhs->accept(*this);
    if (expr.rhs) expr.rhs->accept(*this);
}

void SemanticAnalyzer::visit(AST::binary_expr& expr) {
    expr.left->accept(*this);
    uint8_t op = 0;
    switch (expr.op.type) {
        case TokenType::OR:
        case TokenType::AND:
        //take in double or string(in case of add)
        case TokenType::PLUS:
        case TokenType::MINUS:
        case TokenType::SLASH:
        case TokenType::STAR:
        //for these operators, a cbers are integers, not decimals
        case TokenType::PERCENTAGE:
        case TokenType::BITSHIFT_LEFT:
        case TokenType::BITSHIFT_RIGHT:
        case TokenType::BITWISE_AND:
        case TokenType::BITWISE_OR:
        case TokenType::BITWISE_XOR:
        //these return bools and use an epsilon value when comparing
        case TokenType::EQUAL_EQUAL:
        case TokenType::BANG_EQUAL:
        case TokenType::GREATER:
        case TokenType::GREATER_EQUAL:
        case TokenType::LESS:
        case TokenType::LESS_EQUAL:
        default: error(expr.op, "Unrecognized token in binary expression.");
    }
    expr.right->accept(*this);
}

void SemanticAnalyzer::visit(AST::instanceof_expr& expr) {
    expr.value->accept(*this);
    getClass(expr.class_name);
}

void SemanticAnalyzer::visit(AST::unary_expr& expr) {
    if (expr.op.type == TokenType::INCREMENT || expr.op.type == TokenType::DECREMENT) {
        int arg = -1;
        if (auto name = AST::as<AST::name_expr>(expr.right); name && !name->name.module) {
            Token token = name->name.ident;
            arg = resolveLocal(token);
            if (arg != -1) {
                createSemanticToken(token, "variable", {"local"});
            }
            else if ((arg = resolveUpvalue(current, token)) != -1)  createSemanticToken(token, "variable", {"local"});
            else if(resolveClassField(token, true) != ""){
                if(current->type == FuncType::TYPE_FUNC) error(token, fmt::format("Cannot access fields without 'this' within a closure, use this.{}", token.getLexeme()));
                createSemanticToken(token, "property", {});
            }
            else if((arg = resolveGlobal(token, true)) != -1){
                if(arg == -2) error(token, fmt::format("Trying to access variable '{}' before it's initialized.", token.getLexeme()));
                else createSemanticToken(token, declTokenType(globals[arg].type), {});
            }
            else error(token, fmt::format("Variable '{}' isn't declared.", token.getLexeme()));
        }
        else if (auto left = AST::as<AST::field_access_expr>(expr.right)) {
            left->callee->accept(*this);
            // Little check to see if field access is to 'this', in which case the correct(public/private) name must be chosen
            if(AST::is_this(left->callee)){
                string res = resolveClassField(left->field, true);
                if(res != "") {
                    createSemanticToken(left->field, currentClass->fields[res] ? "method" : "property", {});
                }
            }
            else createSemanticToken(left->field, "property", {});
        }
        else if (AST::as<AST::index_expr>(expr.right)) expr.right->accept(*this);
        else error(expr.op, "Left side is not incrementable.");
        return;
    }
    expr.right->accept(*this);
}

void SemanticAnalyzer::visit(AST::array_literal_expr& expr) {
    for (auto& mem : expr.members){
        mem->accept(*this);
    }
}

void SemanticAnalyzer::visit(AST::call_expr& expr) {
    // Invoking is field access + call, when the compiler recognizes this pattern it optimizes
    if (invoke(expr)) return;
    if(auto name = AST::as<AST::name_expr>(expr.callee); name && !name->name.module){
        createSemanticToken(name->name.ident, "function");
    }else expr.callee->accept(*this);
    for (auto& arg : expr.args) {
        arg->accept(*this);
    }
}

void SemanticAnalyzer::visit(AST::new_expr& expr){
    getClass(expr.class_name);

    for (auto& arg : expr.args) {
        arg->accept(*this);
    }
}

void SemanticAnalyzer::visit(AST::field_access_expr& expr) {
    if(resolveThis(expr)) return;
    expr.callee->accept(*this);
    createSemanticToken(expr.field, "property");
}

void SemanticAnalyzer::visit(AST::index_expr& expr) {
    //array[index] or object["propertyAsString"]
    expr.callee->accept(*this);
    expr.index->accept(*this);
}

void SemanticAnalyzer::visit(AST::struct_literal& expr) {
    //for each field, compile it and get the constant of the field name
    for (auto& entry : expr.fields) {
        entry.expr->accept(*this);
    }
}

void SemanticAnalyzer::visit(AST::literal_expr& expr) {}

void SemanticAnalyzer::visit(AST::name_expr& expr) {
    auto& [module, ident] = expr.name;
    if (module) resolveModuleVariable(*module, ident);
    else if (ident.type != TokenType::THIS) namedVar(ident, false);
    else if (currentClass == nullptr) error(ident, "Can't use keyword 'this' outside of a class.");
}

void SemanticAnalyzer::visit(AST::func_literal& expr) {
    //creating a new compilerInfo sets us up with a clean slate for writing bytecode, the enclosing functions info
    //is stored in parserCurrent->enclosing
    current = new CurrentChunkInfo(current, FuncType::TYPE_FUNC);
    //no need for a endScope, since returning from the function discards the entire callstack
    beginScope();
    //we define the args as locals, when the function is called, the args will be sitting on the stack in order
    //we just assign those positions to each arg
    for (AST::ast_var& var : expr.args) {
        declareLocalVar(var, true);
        defineLocalVar();
    }
    for (auto& stmt : expr.body->statements){
        try {
            stmt->accept(*this);
        }catch(SemanticAnalyzerException e){

        }
    }
    CurrentChunkInfo* temp = current->enclosing;
    delete current;
    current = temp;
}

void SemanticAnalyzer::visit(AST::macro_expr& expr) {
    createSemanticToken(expr.macro_name, "macro");
}

void SemanticAnalyzer::visit(AST::var_decl& decl) {
    uint16_t global;
    if(current->scopeDepth == 0){
        global = declareGlobalVar(decl.var.name);
    }else declareLocalVar(decl.var, false);
    // Compile the right side of the declaration, if there is no right side, the variable is initialized as nil
    if (decl.value != nullptr) decl.value->accept(*this);
    if(current->scopeDepth == 0){
        defineGlobalVar(global, decl.var.name);
    }else defineLocalVar();
}

void SemanticAnalyzer::visit(AST::func_decl& decl) {
    uint16_t index = declareGlobalVar(decl.get_name());
    // Defining the function here to allow for recursion
    defineGlobalVar(index, decl.get_name());
    //creating a new compilerInfo sets us up with a clean slate for writing bytecode, the enclosing functions info
    //is stored in parserCurrent->enclosing
    current = new CurrentChunkInfo(current, FuncType::TYPE_FUNC);
    //no need for a endScope, since returning from the function discards the entire callstack
    beginScope();
    //we define the args as locals, when the function is called, the args will be sitting on the stack in order
    //we just assign those positions to each arg
    for (AST::ast_var& var : decl.args) {
        declareLocalVar(var, true);
        defineLocalVar();
    }
    for (auto& stmt : decl.body->statements){
        try {
            stmt->accept(*this);
        }catch(SemanticAnalyzerException e){

        }
    }
    CurrentChunkInfo* temp = current->enclosing;
    delete current;
    current = temp;
}

void SemanticAnalyzer::visit(AST::class_decl& decl) {
    Token className = decl.get_name();
    uInt16 index = declareGlobalVar(className);

    currentClass = std::make_shared<ClassChunkInfo>(className);

    if (decl.superclass) {
        // getClass returns the class chunk for this
        // Allows semantic analyzer to determine which variables are class properties
        // Use try block since this shouldn't throw out of the whole class definition
        try {
            auto superclass = getClass(*decl.superclass);
            if (superclass) currentClass->fields = superclass->fields;
            currentClass->superclass = superclass;
        }catch(SemanticAnalyzerException& e){

        }
    }

    // Put field and method names into the class
    for (auto& field : decl.fields){
        currentClass->fields.insert_or_assign((field.is_public ? "" : "!") + field.field.getLexeme(), false);
        createSemanticToken(field.field, "property");
    }
    // First put the method names into the class, then compiled the methods later to be able to correctly detect the methods when
    // resolveClassField is called
    for (auto& method : decl.methods){
        currentClass->fields.insert_or_assign((method.is_public ? "" : "!") + method.method->get_name().getLexeme(), true);
        createSemanticToken(method.method->get_name(), "method");
    }

    // Define the class here, so that it can be called inside its own methods
    // Defining after inheriting so that a class can't be used as its own parent
    defineGlobalVar(index, className);
    // Assigning at compile time to save on bytecode, also to get access to the class in getClass
    globals[index].ptr = currentClass;

    for (auto& _method : decl.methods) {
        //At this point the name is guaranteed to exist as a string, so createStr just returns the already created string
        method(*_method.method, className);
    }
    currentClass = nullptr;
}


void SemanticAnalyzer::visit(AST::expr_stmt& stmt) {
    stmt.expr->accept(*this);
}

void SemanticAnalyzer::visit(AST::spawn_stmt& stmt){

}

void SemanticAnalyzer::visit(AST::block_stmt& stmt) {
    beginScope();
    for (auto& node : stmt.statements) {
        try {
            node->accept(*this);
        }catch(SemanticAnalyzerException e){

        }
    }
    endScope();
}

void SemanticAnalyzer::visit(AST::if_stmt& stmt) {
    stmt.condition->accept(*this);
    stmt.then_branch->accept(*this);
    if (stmt.else_branch != nullptr) stmt.else_branch->accept(*this);

}

void SemanticAnalyzer::visit(AST::while_stmt& stmt) {
    stmt.condition->accept(*this);
    beginScope();
    stmt.body->accept(*this);
    endScope();
}

void SemanticAnalyzer::visit(AST::for_stmt& stmt) {
    // Wrap this in a scope so if there is a var declaration in the initialization it's scoped to the loop
    beginScope();
    if (stmt.init != nullptr) stmt.init->accept(*this);
    if (stmt.condition != nullptr) stmt.condition->accept(*this);
    beginScope();
    stmt.body->accept(*this);
    endScope();
    if (stmt.increment != nullptr) stmt.increment->accept(*this);
    endScope();
}

void SemanticAnalyzer::visit(AST::jump_stmt& stmt) {}

void SemanticAnalyzer::visit(AST::switch_stmt& stmt) {
    //compile the expression in parentheses
    stmt.expr->accept(*this);
    for (auto& _case : stmt.cases) {
        for (const Token& constant : _case->constants) {
            switch (constant.type) {
                case TokenType::NUMBER:
                case TokenType::TRUE:
                case TokenType::FALSE:
                case TokenType::NIL:
                case TokenType::STRING: break;
                default: {
                    error(constant, "Case expression can only be a constant.");
                }
            }
        }
        beginScope();
        _case->accept(*this);
        endScope();
    }
}

void SemanticAnalyzer::visit(AST::case_stmt& stmt) {
    //compile every statement in the case
    for (auto& caseStmt : stmt.stmts) {
        try {
            caseStmt->accept(*this);
        }catch(SemanticAnalyzerException e){

        }
    }
}

void SemanticAnalyzer::visit(AST::return_stmt& stmt) {
    if (current->type == FuncType::TYPE_SCRIPT) {
        error(stmt.keyword, "Can't return from top-level code.");
    }
    else if (current->type == FuncType::TYPE_CONSTRUCTOR) {
        error(stmt.keyword, "Can't return a value from a constructor.");
    }
    stmt.expr->accept(*this);
}

#pragma region helpers

#pragma region Variables

void SemanticAnalyzer::defineGlobalVar(uInt16 index, Token token) {
    createSemanticToken(token, declTokenType(globals[index].type), {"declaration"});
}

void SemanticAnalyzer::namedVar(Token token, bool canAssign) {
    string type;
    vector<string> modifiers;
    int arg = resolveLocal(token);
    if (arg != -1) {
        type = current->locals[arg].isFunctionParameter ? "parameter" : "variable";
        if(!current->locals[arg].isFunctionParameter) modifiers.push_back("local");
    }
    else if ((arg = resolveUpvalue(current, token)) != -1) {
        type = "variable";
        modifiers.push_back("local");
    }
    else if(resolveClassField(token, canAssign) != ""){
        if(current->type == FuncType::TYPE_FUNC){
            error(token, fmt::format("Cannot access fields without 'this' within a closure, use this.{}", token.getLexeme()));
        }
        type = currentClass->fields[resolveClassField(token, canAssign)] ? "method" : "property";
    }
    else{
        type = "variable";
    }
    createSemanticToken(token, type, modifiers);
}

uint16_t SemanticAnalyzer::declareGlobalVar(Token name) {
    // Searches for the index of the global variable in the current file
    // (globals.size() - curGlobalIndex = globals declared in current file)
    int index = curGlobalIndex;
    for (int i = curGlobalIndex; i < globals.size(); i++) {
        if (name.getLexeme() == globals[i].name.getLexeme()) return i;
    }
    // Should never be hit, but here just in case
    error(name, "Couldn't find variable.");
    return 0;
}

void SemanticAnalyzer::declareLocalVar(AST::ast_var& var, bool isParam) {
    for (int i = current->localCount - 1; i >= 0; i--) {
        Local* local = &current->locals[i];
        if (local->depth != -1 && local->depth < current->scopeDepth) {
            break;
        }
        string str = var.name.getLexeme();
        if (str.compare(local->name) == 0) {
            error(var.name, "Already a variable with this name in this scope.");
        }
    }
    addLocal(var, isParam);
}

void SemanticAnalyzer::addLocal(AST::ast_var var, bool isParam) {
    if (current->localCount == LOCAL_MAX) {
        error(var.name, "Too many local variables in function.");
        return;
    }
    Local* local = &current->locals[current->localCount++];
    local->name = var.name.getLexeme();
    local->depth = -1;
    local->isLocalUpvalue = false;
    local->isFunctionParameter = isParam;
    createSemanticToken(var.name, isParam ? "parameter" : "variable", {"declaration", "local"});
}

void SemanticAnalyzer::beginScope() {
    current->scopeDepth++;
}

void SemanticAnalyzer::endScope() {
    //Pop every variable that was declared in this scope
    current->scopeDepth--;//first lower the scope, the check for every var that is deeper than the parserCurrent scope
    while (current->localCount > 0 && current->locals[current->localCount - 1].depth > current->scopeDepth) {
        current->localCount--;
    }
}

int SemanticAnalyzer::resolveLocal(CurrentChunkInfo* func, Token name) {
    for (int i = func->localCount - 1; i >= 0; i--) {
        Local* local = &func->locals[i];
        string str = name.getLexeme();
        if (str.compare(local->name) == 0) {
            if (local->depth == -1) {
                error(name, "Can't read local variable in its own initializer.");
            }
            return i;
        }
    }

    return -1;
}

int SemanticAnalyzer::resolveLocal(Token name) {
    return resolveLocal(current, name);
}

// returns dummy value since it's never used, only important thing is to return -1 on failure
int SemanticAnalyzer::resolveUpvalue(CurrentChunkInfo* func, Token name) {
    if (func->enclosing == nullptr) return -1;

    int local = resolveLocal(func->enclosing, name);
    if (local != -1) {
        func->enclosing->hasCapturedLocals = true;
        return 0;
    }
    int upvalue = resolveUpvalue(func->enclosing, name);
    if (upvalue != -1) {
        return 0;
    }

    return -1;
}

// Marks the local at the top of the stack as ready to use
void SemanticAnalyzer::defineLocalVar() {
    current->locals[current->localCount - 1].depth = current->scopeDepth;
}

#pragma endregion

#pragma region Classes and methods
void SemanticAnalyzer::method(AST::func_decl& _method, Token className) {
    FuncType type = FuncType::TYPE_METHOD;
    // Constructors are treated separately, but are still methods
    if (_method.get_name().equals(className)) type = FuncType::TYPE_CONSTRUCTOR;
    // "this" gets implicitly defined as the first local in methods and the constructor
    current = new CurrentChunkInfo(current, type);
    beginScope();
    // Args defined as local in order they were passed to the function
    for (AST::ast_var& var : _method.args) {
        declareLocalVar(var, true);
        defineLocalVar();
    }
    for (auto& stmt : _method.body->statements){
        try {
            stmt->accept(*this);
        }catch(SemanticAnalyzerException e){

        }
    }

    CurrentChunkInfo* temp = current->enclosing;
    delete current;
    current = temp;
}

bool SemanticAnalyzer::invoke(AST::call_expr& expr) {
    //currently we only optimizes field invoking(struct.field())
    if (auto call = AST::as<AST::field_access_expr>(expr.callee)) {
        call->callee->accept(*this);
        uint16_t constant;
        Token name = call->field;
        // If invoking a method inside another method, make sure to get the right(public/private) name
        if (AST::is_this(call->callee)) {
            string res = resolveClassField(name, false);
            if (res == "") error(name, fmt::format("Field {}, doesn't exist in class {}.", name.getLexeme(),
                                                   currentClass->name.getLexeme()));
            createSemanticToken(name, currentClass->fields[res] ? "method" : "property");
        } else createSemanticToken(name, "method");

        for (auto& arg : expr.args) {
            arg->accept(*this);
        }
        return true;
    }
    // Class methods can be accessed without 'this' keyword inside of methods and called
    return resolveImplicitObjectField(expr);
}

// Turns a hash map lookup into an array linear search, but still faster than allocating memory using ObjString::createStr
// First bool in pair is if the search was successful, second is if the field found was public or private
static std::pair<bool, bool> classContainsField(string& publicField, std::unordered_map<string, bool>& map){
    string privateField = "!" + publicField;
    for(auto it : map){
        if(publicField == it.first && !it.second) return std::pair(true, true);
        else if(privateField == it.first && !it.second) return std::pair(true, false);
    }
    return std::pair(false, false);
}
static std::pair<bool, bool> classContainsMethod(string& publicField, std::unordered_map<string, bool>& map){
    string privateField = "!" + publicField;
    if(map.contains(publicField) && map[publicField]) return std::pair(true, true);
    else if(map.contains(privateField) && map[privateField]) return std::pair(true, false);
    return std::pair(false, false);
}

string SemanticAnalyzer::resolveClassField(Token name, bool canAssign){
    if(!currentClass) return "";
    string fieldName = name.getLexeme();
    auto res = classContainsField(fieldName, currentClass->fields);
    if(res.first){
        return (res.second ? "" : "!") + fieldName;
    }

    res = classContainsMethod(fieldName, currentClass->fields);
    if(res.first){
        if(canAssign) error(name, "Tried assigning to a method, which is forbidden.");
        return (res.second ? "" : "!") + fieldName;
    }
    return "";
}

// Only called if a superclass exists
void SemanticAnalyzer::resolveSuperClassField(Token name){
    string fieldName = name.getLexeme();
    auto res = classContainsMethod(fieldName, currentClass->superclass->fields);
    if(!res.first){
        error(name, fmt::format("Superclass '{}' doesn't contain method '{}'.", currentClass->superclass->name.getLexeme(), name.getLexeme()));
    }
}

// Makes sure the correct prefix is used when accessing private fields
// this.private_field -> this.!private_field
bool SemanticAnalyzer::resolveThis(AST::set_field_expr& expr) {
    if(!AST::is_this(expr.callee)) return false;
    Token name = expr.field;
    string res = resolveClassField(name, true);
    if(res == "") {
        error(name, fmt::format("Field '{}' doesn't exist in class '{}'.", name.getLexeme(), currentClass->name.getLexeme()));
        return true;
    }
    createSemanticToken(name, currentClass->fields[res] ? "method" : "property");
    expr.value->accept(*this);
    return true;
}
bool SemanticAnalyzer::resolveThis(AST::field_access_expr& expr) {
    if(!AST::is_this(expr.callee)) return false;
    Token name = expr.field;
    string res = resolveClassField(name, false);
    if(res == "") {
        error(name, fmt::format("Field {} doesn't exist in class '{}'.", name.getLexeme(), currentClass->name.getLexeme()));
        return true;
    }
    createSemanticToken(name, currentClass->fields[res] ? "method" : "property");
    return true;
}
// Recognizes object_field() as an invoke operation
// If object_field() is encountered inside a closure which is inside a method, throw an error since only this.object_field() is allowed in closures
bool SemanticAnalyzer::resolveImplicitObjectField(AST::call_expr& expr) {
    auto callee = AST::as<AST::name_expr>(expr.callee);
    if(!callee || callee->name.module) return false;
    Token name = callee->name.ident;
    string res = resolveClassField(name, false);
    if(res == "") return false;
    if(current->type == FuncType::TYPE_FUNC) error(name, fmt::format("Cannot access fields without 'this' within a closure, use this.{}", name.getLexeme()));
    createSemanticToken(name, currentClass->fields[res] ? "method" : "property");
    for (auto& arg : expr.args) {
        arg->accept(*this);
    }

    return true;
}

std::shared_ptr<ClassChunkInfo> SemanticAnalyzer::getClass(const AST::qualified_name& name){
    uint16_t classIndex = 0;
    Token token = name.ident;
    if (!name.module) {
        // Gets the index into globals in which the superclass is stored
        int arg = resolveGlobal(token, false);
        if(arg == -1) error(token, "Class doesn't exist.");
        else if(arg == -2) {
            error(token, fmt::format("Trying to access variable '{}' before it's initialized.", token.getLexeme()));
        }
        classIndex = arg;
        createSemanticToken(token, "class");
    }
    else classIndex = resolveModuleVariable(*name.module, token);
    if(globals[classIndex].type != AST::ast_type::CLASS) error(token, "Variable isn't a class.");
    return globals[classIndex].ptr;
}
#pragma endregion

SemanticAnalyzerException SemanticAnalyzer::error(Token token, const string& msg) noexcept(false) {
    diagnostics.emplace_back(token, msg, 0);
    throw SemanticAnalyzerException();
}

// Index in globals of 'symbol' if the module exports it, -1 if it doesn't
int SemanticAnalyzer::resolveExport(const AST::ast_module& module, Token symbol) {
    int index = 0;
    for (auto& unit : units) {
        if (unit.get() == &module) break;
        index += unit->top_declarations.size();
    }
    for (auto& decl : module.top_declarations) {
        if (decl->get_name().equals(symbol) && std::ranges::contains(module.exports, decl)) {
            createSemanticToken(symbol, declTokenType(decl->type), {"readonly"});
            return index;
        }
        index++;
    }
    return -1;
}

// Returns -1 if 'symbol' isn't imported by name
int SemanticAnalyzer::checkSymbol(Token symbol) {
    auto it = curUnit->imported_names.find(symbol.getLexeme());
    return it == curUnit->imported_names.end() ? -1 : resolveExport(*it->second, symbol);
}

int SemanticAnalyzer::resolveGlobal(Token symbol, bool canAssign) {
    bool inThisFile = false;
    int index = curGlobalIndex;
    AST::ast_decl* ptr = nullptr;
    for (auto& decl : curUnit->top_declarations) {
        if (symbol.equals(decl->get_name())) {
            // It's an error to read from a variable during its initialization
            if(globals[index].isDefined) return -2;
            inThisFile = true;
            ptr = decl;
            break;
        }
        index++;
    }
    if (canAssign) {
        if (inThisFile){
            if(ptr->type == AST::ast_type::FUNC) error(symbol, "Cannot assign to a function.");
            else if(ptr->type == AST::ast_type::CLASS) error(symbol, "Cannot assign to a class.");

            createSemanticToken(symbol, "variable", {"readonly"});
            return index;
        }
        throw error(symbol, "Cannot assign to a variable not declared in this module.");
    }
    else {
        if (inThisFile) {
            createSemanticToken(symbol, declTokenType(ptr->type), {"readonly"});
            return index;
        }
        else {
            // Global variables defined in an imported file are guaranteed to be already defined
            return checkSymbol(symbol);
        }
    }
    // Never hit, checkSymbol returns -1 upon failure
    return -1;
}

// Checks if 'variable' exists in a module which was imported with the alias 'moduleAlias',
// If it exists return the index of the 'variable' in globals array
uint32_t SemanticAnalyzer::resolveModuleVariable(Token moduleAlias, Token variable) {
    auto it = curUnit->aliases.find(moduleAlias.getLexeme());
    if (it == curUnit->aliases.end()) throw error(moduleAlias, "Module alias doesn't exist.");
    createSemanticToken(moduleAlias, "namespace");

    int index = resolveExport(*it->second, variable);
    if (index == -1) throw error(variable, fmt::format("Module {} doesn't export this symbol.", moduleAlias.getLexeme()));
    return index;
}

void SemanticAnalyzer::createSemanticToken(Token token, string type, std::vector<string> modifiers){
    if(!generateSemanticTokens || token.isSynthetic) return;
    semanticTokens.emplace_back(token, type, modifiers);
}
#pragma endregion

// Only used when debugging _LONG versions of op codes
#undef SHORT_CONSTANT_LIMIT

#undef CHECK_SCOPE_FOR_LOOP
#undef CHECK_SCOPE_FOR_SWITCH