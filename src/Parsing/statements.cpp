#include "parser.h"

using namespace AST;
using std::make_unique;
using enum TokenType;

#pragma region Declarations

void parser::top_level_decl(ast_module& module) {
    bool is_exported = match(PUB);
    unique_ptr<ast_decl> decl;
    if (match(LET)) decl = parse_var(previous());
    else if (match(CLASS)) decl = parse_class(previous());
    else if (match(FN)) decl = parse_func(previous());
    else if (is_exported) throw error(previous(), "Only declarations are allowed after keyword 'pub'");
    else {
        module.stmts.push_back(parse_statement());
        return;
    }
    module.top_declarations.push_back(decl.get());
    if (is_exported) module.exports.push_back(decl.get());
    module.stmts.push_back(std::move(decl));
}

ast_node_ptr parser::local_decl() {
    if (match(LET)) return parse_var(previous());
    return parse_statement();
}

unique_ptr<var_decl> parser::parse_var(const Token& keyword) {
    const Token& name = consume(IDENTIFIER, "Expected a variable identifier.");
    // Null without an initializer
    ast_node_ptr value;
    Token op;
    if (match(EQUAL)) {
        op = previous();
        value = expression();
    }
    consume(SEMICOLON, "Expected a ';' after variable declaration.");
    return make_unique<var_decl>(name, std::move(value), keyword, std::move(op));
}

unique_ptr<func_decl> parser::parse_func(const Token& keyword) {
    const Token& name = consume(IDENTIFIER, "Expected a function name.");
    consume(LEFT_PAREN, "Expect '(' after function name.");
    vector<ast_var> params = parse_params();
    return make_unique<func_decl>(name, std::move(params), parse_func_body(), keyword);
}

vector<ast_var> parser::parse_params() {
    vector<ast_var> params;
    if (!check(RIGHT_PAREN)) {
        do {
            const Token& name = consume(IDENTIFIER, "Expect argument name");
            params.emplace_back(name);
            if (params.size() > 127) throw error(name, "Functions can't have more than 127 arguments");
        } while (match(COMMA));
    }
    consume(RIGHT_PAREN, "Expect ')' after arguments");
    return params;
}

unique_ptr<block_stmt> parser::parse_func_body() {
    return parse_block(consume(LEFT_BRACE, "Expect '{' after arguments."));
}

unique_ptr<class_decl> parser::parse_class(const Token& keyword) {
    const Token& name = consume(IDENTIFIER, "Expected a class name.");
    // TODO: 3. Fix this when types are introduced
    std::optional<qualified_name> superclass;
    Token colon;
    if (match(COLON)) {
        colon = previous();
        superclass = parse_class_name(precedence::call);
        if (!superclass) error(colon, "Superclass can only be an identifier.");
    }
    consume(LEFT_BRACE, "Expect '{' before class body.");

    vector<class_method> methods;
    vector<class_field> fields;
    try {
        while (!check(RIGHT_BRACE) && !at_end()) {
            bool is_public = match(PUB);
            if (match(LET)) {
                do {
                    fields.emplace_back(is_public, consume(IDENTIFIER, "Expected a field identifier."));
                    if (match(SEMICOLON)) break;
                    consume(COMMA, "Expected ',' before next field or ';'.");
                } while (!check(RIGHT_BRACE) && !at_end());
                continue;
            }
            Token override = match(OVERRIDE) ? previous() : Token();
            if (!match(FN)) {
                if (override.type == NONE) throw error(override, "Expected a method definition after 'override'");
                throw error(peek(), "Expected field or method declaration.");
            }
            auto method = parse_func(previous());
            // TODO: 4. maybe add token source pos?
            method->args.emplace(method->args.begin(), Token(IDENTIFIER, "this"));
            methods.emplace_back(is_public, std::move(override), std::move(method));
        }
    }
    catch (const parse_error&) {
        while (!check(RIGHT_BRACE) && !at_end()) advance();
        match(RIGHT_BRACE);
    }
    consume(RIGHT_BRACE, "Expect '}' after class body.");
    return make_unique<class_decl>(name, keyword, std::move(colon), std::move(methods), std::move(fields),
        std::move(superclass));
}

#pragma endregion

#pragma region Statements

ast_node_ptr parser::parse_jump(const Token& keyword, const string& msg) {
    consume(SEMICOLON, msg);
    return make_unique<jump_stmt>(keyword);
}

ast_node_ptr parser::parse_statement() {
    switch (peek().type) {
        case LEFT_BRACE: return parse_block(advance());
        case IF: return parse_if(advance());
        case WHILE: return parse_while(advance());
        case FOR: return parse_for(advance());
        case SWITCH: return parse_switch(advance());
        case RETURN: return parse_return(advance());
        case SPAWN: return parse_spawn(advance());
        case BREAK: return parse_jump(advance(), "Expect ';' after break.");
        case CONTINUE: return parse_jump(advance(), "Expect ';' after continue.");
        case ADVANCE: return parse_jump(advance(), "Expect ';' after 'advance'.");
        default: return parse_expr_stmt();
    }
}

ast_node_ptr parser::parse_expr_stmt() {
    ast_node_ptr expr = expression();
    consume(SEMICOLON, "Expected ';' after expression.");
    return make_unique<expr_stmt>(std::move(expr));
}

ast_node_ptr parser::parse_spawn(const Token& keyword) {
    ast_node_ptr callee = expression(precedence::call);
    const Token& paren = consume(LEFT_PAREN, "Expected call after spawn");
    auto call = parse_call(std::move(callee), paren);
    consume(SEMICOLON, "Expected ';' after call.");
    return make_unique<spawn_stmt>(std::move(call), keyword);
}

vector<ast_node_ptr> parser::parse_statements(auto... ends) {
    vector<ast_node_ptr> stmts;
    while (!check(ends...) && !at_end()) {
        try {
            stmts.push_back(local_decl());
        }
        catch (const parse_error&) {
            sync();
        }
    }
    return stmts;
}

unique_ptr<block_stmt> parser::parse_block(const Token& brace) {
    vector<ast_node_ptr> stmts = parse_statements(RIGHT_BRACE);
    const Token& end = consume(RIGHT_BRACE, "Expect '}' after block.");
    return make_unique<block_stmt>(std::move(stmts), brace, end);
}

ast_node_ptr parser::parse_if(const Token& keyword) {
    consume(LEFT_PAREN, "Expect '(' after 'if'.");
    ast_node_ptr condition = expression();
    consume(RIGHT_PAREN, "Expect ')' after condition.");
    // Declarations aren't allowed directly in the body, only in a block
    ast_node_ptr then_branch = parse_statement();
    ast_node_ptr else_branch = match(ELSE) ? parse_statement() : nullptr;
    return make_unique<if_stmt>(std::move(then_branch), std::move(else_branch), std::move(condition), keyword);
}

ast_node_ptr parser::parse_while(const Token& keyword) {
    consume(LEFT_PAREN, "Expect '(' after 'while'.");
    ast_node_ptr condition = expression();
    consume(RIGHT_PAREN, "Expect ')' after condition.");
    ast_node_ptr body = parse_statement();
    return make_unique<while_stmt>(std::move(body), std::move(condition), keyword);
}

ast_node_ptr parser::parse_for(const Token& keyword) {
    consume(LEFT_PAREN, "Expect '(' after 'for'.");
    // Each clause is optional
    ast_node_ptr init;
    if (match(LET)) init = parse_var(previous());
    else if (!match(SEMICOLON)) init = parse_expr_stmt();

    ast_node_ptr condition = check(SEMICOLON) ? nullptr : expression();
    consume(SEMICOLON, "Expect ';' after loop condition");
    ast_node_ptr increment = check(RIGHT_PAREN) ? nullptr : expression();
    consume(RIGHT_PAREN, "Expect ')' after 'for' clauses.");
    // TODO: maybe make this local_decl? its dumb but it should be allowed i think
    ast_node_ptr body = parse_statement();
    return make_unique<for_stmt>(std::move(init), std::move(condition), std::move(increment), std::move(body), keyword);
}

// switch (expr) { case 1 | 2: stmts default: stmts }
ast_node_ptr parser::parse_switch(const Token& keyword) {
    consume(LEFT_PAREN, "Expect '(' after 'switch'.");
    ast_node_ptr expr = expression();
    consume(RIGHT_PAREN, "Expect ')' after expression.");
    consume(LEFT_BRACE, "Expect '{' after switch expression.");
    vector<unique_ptr<case_stmt>> cases;
    while (match(CASE, DEFAULT)) cases.push_back(parse_case(previous()));
    consume(RIGHT_BRACE, "Expect '}' after switch body.");
    return make_unique<switch_stmt>(std::move(expr), std::move(cases), keyword);
}

unique_ptr<case_stmt> parser::parse_case(const Token& keyword) {
    vector<Token> constants;
    if (keyword.type == CASE) {
        while (match(NIL, NUMBER, STRING, TRUE, FALSE)) {
            constants.push_back(previous());
            if (!match(BITWISE_OR)) break;
        }
        if (!match(NIL, NUMBER, STRING, TRUE, FALSE) && peek().type != COLON)
            throw error(peek(), "Expression must be a constant literal(string, number, boolean or nil).");
    }
    consume(COLON, "Expect ':' after 'case' or 'default'.");
    vector<ast_node_ptr> stmts = parse_statements(CASE, DEFAULT, RIGHT_BRACE);
    // Implicit break at the end of a case, gets erased if there is a control flow terminator in this block
    stmts.push_back(make_unique<jump_stmt>(Token(BREAK, "break")));
    return make_unique<case_stmt>(keyword, std::move(constants), std::move(stmts));
}

ast_node_ptr parser::parse_return(const Token& keyword) {
    ast_node_ptr expr = check(SEMICOLON) ? nullptr : expression();
    consume(SEMICOLON, "Expect ';' at the end of 'return'.");
    return make_unique<return_stmt>(std::move(expr), keyword);
}

#pragma endregion
