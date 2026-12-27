#include "parser.h"
#include "../Includes/fmt/format.h"

using namespace AST;
using std::make_unique;
using enum token_type;

static precedence infix_precedence(token_type type) {
    switch (type) {
        case EQUAL:
        case PLUS_EQUAL:
        case MINUS_EQUAL:
        case SLASH_EQUAL:
        case STAR_EQUAL:
        case PERCENTAGE_EQUAL:
        case BITWISE_XOR_EQUAL:
        case BITWISE_OR_EQUAL:
        case BITWISE_AND_EQUAL: return precedence::assignment;
        case QUESTIONMARK: return precedence::conditional;
        case OR: return precedence::logical_or;
        case AND: return precedence::logical_and;
        case EQUAL_EQUAL:
        case BANG_EQUAL: return precedence::equality;
        case LESS:
        case LESS_EQUAL:
        case GREATER:
        case GREATER_EQUAL: return precedence::relational;
        case BITWISE_OR: return precedence::bit_or;
        case BITWISE_XOR: return precedence::bit_xor;
        case BITWISE_AND: return precedence::bit_and;
        case BITSHIFT_LEFT:
        case BITSHIFT_RIGHT: return precedence::bitshift;
        case PLUS:
        case MINUS: return precedence::sum;
        case SLASH:
        case STAR:
        case PERCENTAGE: return precedence::factor;
        case IS: return precedence::is;
        case INCREMENT:
        case DECREMENT: return precedence::unary_postfix;
        case LEFT_PAREN:
        case LEFT_BRACKET:
        case DOT: return precedence::call;
        // Macro call and module access
        case BANG:
        case DOUBLE_COLON: return precedence::primary;
        default: return precedence::none;
    }
}

static const Token* as_identifier(const ast_node_ptr& node) {
    auto name = as<name_expr>(node);
    return name && !name->name.module && name->name.ident.type == IDENTIFIER ? &name->name.ident : nullptr;
}

static bool is_assignable(const ast_node_ptr& node) {
    return as_identifier(node) || as<field_access_expr>(node) || as<index_expr>(node);
}

ast_node_ptr parser::expression(precedence min) {
    ast_node_ptr left = parse_prefix(advance());
    while (min < infix_precedence(peek().type)) left = parse_infix(std::move(left), advance());
    return left;
}

ast_node_ptr parser::parse_prefix(const Token& token) {
    switch (token.type) {
        case STRING:
        case NUMBER:
        case TRUE:
        case FALSE:
        case NIL: return make_unique<literal_expr>(token);
        case IDENTIFIER:
        case THIS: return make_unique<name_expr>(qualified_name { .ident = token });
        case BANG:
        case MINUS:
        case TILDA: return make_unique<unary_expr>(token, expression(precedence::unary_prefix), true);
        case LEFT_PAREN: {
            ast_node_ptr expr = expression();
            consume(RIGHT_PAREN, "Expected ')' at the end of grouping expression.");
            return expr;
        }
        case LEFT_BRACKET: return parse_array(token);
        case LEFT_BRACE: return parse_struct(token);
        case FN: return parse_func_literal(token);
        case NEW: return parse_new(token);
        case DOLLAR: return parse_meta_var(token);
        case INCREMENT:
        case DECREMENT: throw error(token, "Prefix incrementing/decrementing is not supported.");
        case IMPORT:
        case FROM: throw error(token, "Imports are only allowed at the top level of a file.");
        default: throw error(token, "Expected expression.");
    }
}

ast_node_ptr parser::parse_infix(ast_node_ptr left, const Token& op) {
    const precedence prec = infix_precedence(op.type);
    if (prec == precedence::assignment) return parse_assignment(std::move(left), op);
    switch (op.type) {
        case QUESTIONMARK: return parse_conditional(std::move(left), op);
        case INCREMENT:
        case DECREMENT:
            if (!is_assignable(left)) throw error(op, "Left side is not assignable");
            return make_unique<unary_expr>(op, std::move(left), false);
        case LEFT_PAREN: return parse_call(std::move(left), op);
        case LEFT_BRACKET: {
            ast_node_ptr index = expression();
            consume(RIGHT_BRACKET, "Expect ']' after array/map access.");
            return make_unique<index_expr>(std::move(left), op, std::move(index));
        }
        case DOT: {
            const Token& field = consume(IDENTIFIER, "Expected a field identifier.");
            return make_unique<field_access_expr>(std::move(left), op, field);
        }
        case DOUBLE_COLON: return parse_module_access(left, op);
        case BANG: return parse_macro_call(left, op);
        // TODO: change this to type
        case IS: {
            auto class_name = parse_class_name(prec);
            if (!class_name) throw error(op, "Right side of the 'instanceof' operator can only be an identifier.");
            return make_unique<instanceof_expr>(std::move(left), op, std::move(*class_name));
        }
        default: return make_unique<binary_expr>(std::move(left), op, expression(prec));
    }
}

ast_node_ptr parser::parse_meta_var(const Token& dollar) {
    if (!_meta_vars) throw error(dollar, "Unexpected '$' found outside of macro transcriber.");
    const Token& name = consume(IDENTIFIER, "Expected identifier after '$'.");
    auto uses = _meta_vars->expr_uses.find(name.get_lexeme());
    if (uses == _meta_vars->expr_uses.end() || uses->second.empty())
        throw error(name, fmt::format("Meta variable {} doesn't appear in matcher pattern.", name.get_lexeme()));
    vector<Token> value = std::move(uses->second.front());
    uses->second.pop_front();
    // Every use gets its own nodes. Errors in the value were reported when it was matched
    return parser(value, _macros, nullptr).expression();
}

vector<ast_node_ptr> parser::parse_expr_list(token_type close, string_view msg) {
    vector<ast_node_ptr> exprs;
    if (!check(close)) {
        do exprs.push_back(expression());
            while (match(COMMA));
    }
    consume(close, msg);
    return exprs;
}

ast_node_ptr parser::parse_array(const Token& bracket) {
    vector<ast_node_ptr> members = parse_expr_list(RIGHT_BRACKET, "Expect ']' at the end of an array literal.");
    return make_unique<array_literal_expr>(std::move(members), bracket, previous());
}

// {"name1" : expr1, "name2" : expr2}
ast_node_ptr parser::parse_struct(const Token& brace) {
    vector<struct_entry> entries;
    if (!check(RIGHT_BRACE)) {
        do {
            const Token& name = consume(STRING, "Expected a string identifier.");
            const Token& colon = consume(COLON, "Expected a ':' after string identifier");
            entries.emplace_back(name, colon, expression());
        } while (match(COMMA));
    }
    const Token& end = consume(RIGHT_BRACE, "Expect '}' after struct literal.");
    return make_unique<struct_literal>(std::move(entries), brace, end);
}

ast_node_ptr parser::parse_func_literal(const Token& keyword) {
    consume(LEFT_PAREN, "Expect '(' for arguments.");
    vector<Token> params = parse_params();
    return make_unique<func_literal>(std::move(params), parse_func_body(), keyword);
}

// Takes only the class and one argument list, so `new C(x).m()` calls m on the new instance
ast_node_ptr parser::parse_new(const Token& keyword) {
    auto class_name = parse_class_name(precedence::call);
    if (!class_name) throw error(keyword, "Expected a class identifier or module access to class identifier.");
    const Token& paren = consume(LEFT_PAREN, "Expected a call to class.");
    vector<ast_node_ptr> args = parse_args();
    return make_unique<new_expr>(keyword, std::move(*class_name), std::move(args), paren, previous());
}

std::optional<qualified_name> parser::parse_class_name(precedence min) {
    // An expression, because an expr variable of a macro can name the class
    ast_node_ptr node = expression(min);
    auto name = as<name_expr>(node);
    if (!name || name->name.ident.type != IDENTIFIER) return std::nullopt;
    return std::move(name->name);
}

// Operator of a compound assignment, e.g. + for +=
static token_type compound_op(token_type type) {
    switch (type) {
        case PLUS_EQUAL: return PLUS;
        case MINUS_EQUAL: return MINUS;
        case SLASH_EQUAL: return SLASH;
        case STAR_EQUAL: return STAR;
        case PERCENTAGE_EQUAL: return PERCENTAGE;
        case BITWISE_XOR_EQUAL: return BITWISE_XOR;
        case BITWISE_AND_EQUAL: return BITWISE_AND;
        case BITWISE_OR_EQUAL: return BITWISE_OR;
        default: std::unreachable();
    }
}

ast_node_ptr parser::parse_assignment(ast_node_ptr left, const Token& op) {
    auto var = as_identifier(left);
    auto field = as<field_access_expr>(left);
    auto index = as<index_expr>(left);
    if (!is_assignable(left)) throw error(op, "Left side is not assignable");
    // Right to left, a = b = 2 is a = (b = 2)
    ast_node_ptr value = expression();
    // a.b += 2 can't become a.b = a.b + 2, evaluating a could have side effects
    if (field) return make_unique<set_field_expr>(std::move(field->callee), field->accessor, field->field, op,
        std::move(value));
    if (index) return make_unique<set_index_expr>(std::move(index->callee), index->bracket, std::move(index->index), op,
        std::move(value));
    Token name = *var;
    if (op.type != EQUAL) {
        Token binary_op = op;
        binary_op.type = compound_op(op.type);
        value = make_unique<binary_expr>(std::move(left), std::move(binary_op), std::move(value));
    }
    return make_unique<assignment_expr>(std::move(name), op, std::move(value));
}

ast_node_ptr parser::parse_conditional(ast_node_ptr condition, const Token& questionmark) {
    ast_node_ptr then_expr = expression();
    const Token& colon = consume(COLON, "Expected ':' after then branch.");
    // Right to left, a ? b : c ? d : e is a ? b : (c ? d : e)
    ast_node_ptr else_expr = expression(precedence::assignment);
    return make_unique<conditional_expr>(std::move(condition), std::move(then_expr), std::move(else_expr),
        questionmark, colon);
}

ast_node_ptr parser::parse_module_access(const ast_node_ptr& left, const Token& op) {
    auto module = as_identifier(left);
    if (!module) throw error(op, "Expected left side to be a module name.");
    return make_unique<name_expr>(qualified_name { *module, consume(IDENTIFIER, "Expected variable name.") });
}

ast_node_ptr parser::parse_macro_call(const ast_node_ptr& left, const Token& bang) {
    auto name = as_identifier(left);
    if (!name) throw error(bang, "Expected macro name to be an identifier.");
    if (!_macros.contains(name->get_lexeme())) throw error(*name, "Invoked macro isn't defined");
    return make_unique<macro_expr>(*name, token_tree());
}

unique_ptr<call_expr> parser::parse_call(ast_node_ptr callee, const Token& paren) {
    vector<ast_node_ptr> args = parse_args();
    return make_unique<call_expr>(std::move(callee), std::move(args), paren, previous());
}

vector<ast_node_ptr> parser::parse_args() {
    return parse_expr_list(RIGHT_PAREN, "Expect ')' after call expression.");
}
