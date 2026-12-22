#include "module-builder.h"
#include "../../../ErrorHandling/errorHandler.h"
#include "../../../Includes/fmt/format.h"
#include <utility>

using namespace AST;
using namespace CFG;
using std::make_shared;
using enum TokenType;

#pragma region Operators and constants

static SetType set_type(const Token& op) {
    switch (op.type) {
        case PLUS_EQUAL: return SetType::ADD_SET;
        case MINUS_EQUAL: return SetType::SUB_SET;
        case STAR_EQUAL: return SetType::MUL_SET;
        case SLASH_EQUAL: return SetType::DIV_SET;
        case PERCENTAGE_EQUAL: return SetType::REM_SET;
        case BITWISE_AND_EQUAL: return SetType::AND_SET;
        case BITWISE_OR_EQUAL: return SetType::OR_SET;
        case BITWISE_XOR_EQUAL: return SetType::XOR_SET;
        default: return SetType::SET;
    }
}

// Empty for a comparison
static std::optional<ArithmeticOp> arithmetic_op(const Token& op) {
    switch (op.type) {
        case MINUS: return ArithmeticOp::SUB;
        case PLUS: return ArithmeticOp::ADD;
        case SLASH: return ArithmeticOp::DIV;
        case STAR: return ArithmeticOp::MUL;
        case PERCENTAGE: return ArithmeticOp::MOD;
        case DIV: return ArithmeticOp::IDIV;
        case BITWISE_AND: return ArithmeticOp::AND;
        case BITWISE_OR: return ArithmeticOp::OR;
        case BITWISE_XOR: return ArithmeticOp::XOR;
        case BITSHIFT_LEFT: return ArithmeticOp::BITSHIFT_L;
        case BITSHIFT_RIGHT: return ArithmeticOp::BITSHIFT_R;
        default: return {};
    }
}

static ComparisonOp comparison_op(const Token& op) {
    switch (op.type) {
        case BANG_EQUAL: return ComparisonOp::NOT_EQUAL;
        case EQUAL_EQUAL: return ComparisonOp::EQUAL;
        case GREATER: return ComparisonOp::GREAT;
        case GREATER_EQUAL: return ComparisonOp::GREATEQ;
        case LESS: return ComparisonOp::LESS;
        case LESS_EQUAL: return ComparisonOp::LESSEQ;
        case AND: return ComparisonOp::AND;
        case OR: return ComparisonOp::OR;
        default: std::unreachable();
    }
}

static UnaryOp unary_op(const unary_expr& expr) {
    switch (expr.op.type) {
        case TILDA: return UnaryOp::BIN_NEG;
        case BANG: return UnaryOp::NEG;
        case MINUS: return UnaryOp::FNEG;
        case INCREMENT: return expr.is_prefix ? UnaryOp::INC_PRE : UnaryOp::INC_POST;
        case DECREMENT: return expr.is_prefix ? UnaryOp::DEC_PRE : UnaryOp::DEC_POST;
        default: std::unreachable();
    }
}

// Character that a letter after a backslash stands for
static std::optional<char> escape_value(char letter) {
    switch (letter) {
        case 'n': return '\n';
        case 'r': return '\r';
        case 't': return '\t';
        case 'a': return '\a';
        case 'b': return '\b';
        case 'f': return '\f';
        case 'v': return '\v';
        case '\\': return '\\';
        default: return {};
    }
}

// Without the quotes, and with escapes replaced
static string string_value(const Token& token) {
    string source = token.getLexeme();
    source = source.substr(1, source.size() - 2);
    string value;
    for (size_t i = 0; i < source.size(); i++) {
        auto escape = source[i] == '\\' && i + 1 < source.size() ? escape_value(source[i + 1]) : std::nullopt;
        if (escape) i++;
        value += escape.value_or(source[i]);
    }
    return value;
}

std::variant<double, bool, void*, string> CFG::literal_value(const Token& token) {
    switch (token.type) {
        case STRING: return string_value(token);
        case NUMBER: return std::stod(token.getLexeme());
        case NIL: return nullptr;
        default: return token.type == TRUE;
    }
}

exprPtr CFG::nil_literal() {
    return make_shared<LiteralExpr>(nullptr, LiteralDebugInfo(Token()));
}

shared_ptr<types::FunctionType> CFG::function_type(size_t param_count) {
    return make_shared<types::FunctionType>(param_count, types::getBasicType(types::TypeFlag::ANY));
}

#pragma endregion

exprPtr module_builder::build_expr(const ast_node_ptr& expr) {
    expr->accept(*this);
    return std::exchange(_result, nullptr);
}

vector<exprPtr> module_builder::build_exprs(const vector<ast_node_ptr>& exprs) {
    vector<exprPtr> built;
    for (auto& expr : exprs) built.push_back(build_expr(expr));
    return built;
}

#pragma region Reads and writes

void module_builder::visit(name_expr& expr) {
    _result = read_var(expr.name);
}

void module_builder::visit(assignment_expr& expr) {
    auto var = find_local(*_func, expr.name);
    string key = var ? "" : find_member(expr.name, true);
    if (!key.empty()) {
        // a += b is already a = a + b here
        auto instance = implicit_this(expr.name);
        _result = make_shared<InstSet>(instance, key, build_expr(expr.value), SetType::SET,
            InstSetDebugInfo(expr.name, Token(), expr.op));
        return;
    }
    if (!var && !_symbols.contains(expr.name.getLexeme())) {
        _errors.reportError("Cannot assign to a variable not declared in this module.", expr.name);
        _result = nil_literal();
        return;
    }
    if (!var) var = find_global({ {}, expr.name });
    if (var->varType == VarType::GLOBAL_FUNC) _errors.reportError("Cannot assign to a function.", expr.name);
    _result = make_shared<VarStore>(var, build_expr(expr.value), VarStoreDebugInfo(expr.name, expr.op));
}

void module_builder::visit(field_access_expr& expr) {
    string key = field_key(expr.callee, expr.field, false);
    _result = make_shared<InstGet>(build_expr(expr.callee), key, InstGetDebugInfo(expr.field, expr.accessor));
}

// a.b += c can't become a.b = a.b + c, evaluating a could have side effects
void module_builder::visit(set_field_expr& expr) {
    string key = field_key(expr.callee, expr.field, true);
    auto instance = build_expr(expr.callee);
    auto value = build_expr(expr.value);
    _result = make_shared<InstSet>(instance, key, value, set_type(expr.op),
        InstSetDebugInfo(expr.field, expr.accessor, expr.op));
}

void module_builder::visit(index_expr& expr) {
    auto collection = build_expr(expr.callee);
    auto index = build_expr(expr.index);
    _result = make_shared<CollectionGet>(collection, index, CollectionAccessDebugInfo(expr.bracket));
}

void module_builder::visit(set_index_expr& expr) {
    auto collection = build_expr(expr.callee);
    auto index = build_expr(expr.index);
    auto value = build_expr(expr.value);
    _result = make_shared<CollectionSet>(collection, index, value, set_type(expr.op),
        CollectionSetDebugInfo(expr.bracket, expr.op));
}

#pragma endregion

#pragma region Operators

void module_builder::visit(binary_expr& expr) {
    auto lhs = build_expr(expr.left);
    auto rhs = build_expr(expr.right);
    BinaryExprDebugInfo dbg(expr.op);
    if (auto op = arithmetic_op(expr.op)) _result = make_shared<ArithmeticExpr>(lhs, rhs, *op, dbg);
    else _result = make_shared<ComparisonExpr>(lhs, rhs, comparison_op(expr.op), dbg);
}

void module_builder::visit(unary_expr& expr) {
    auto value = build_expr(expr.right);
    if (!expr.is_prefix && value->type == NodeType::COLLECTION_GET) {
        // a[i]++ is a store that gives the old value
        auto get = std::static_pointer_cast<CollectionGet>(value);
        auto type = expr.op.type == INCREMENT ? SetType::INC_POST : SetType::DEC_POST;
        _result = make_shared<CollectionSet>(get->collection, get->field,
            make_shared<LiteralExpr>(1.0, LiteralDebugInfo(expr.op)), type,
            CollectionSetDebugInfo(get->dbgInfo.accessor, expr.op));
        return;
    }
    _result = make_shared<UnaryExpr>(value, unary_op(expr), UnaryExprDebugInfo(expr.op));
}

void module_builder::visit(conditional_expr& expr) {
    auto condition = build_expr(expr.condition);
    auto then_expr = build_expr(expr.mhs);
    auto else_expr = build_expr(expr.rhs);
    _result = make_shared<ConditionalExpr>(condition, then_expr, else_expr,
        ConditionalExprDebugInfo(expr.questionmark, expr.colon));
}

void module_builder::visit(instanceof_expr& expr) {
    auto value = build_expr(expr.value);
    auto klass = find_class(expr.class_name);
    _result = make_shared<InstanceofExpr>(value, klass->name, klass, BinaryExprDebugInfo(expr.op));
}

#pragma endregion

#pragma region Calls and literals

void module_builder::visit(call_expr& expr) {
    auto callee = build_expr(expr.callee);
    auto args = build_exprs(expr.args);
    if (callee->type == NodeType::INST_GET) {
        auto method = std::static_pointer_cast<InstGet>(callee);
        _result = make_shared<InvokeExpr>(method->instance, method->field, args,
            InvokeExprDebugInfo(method->dbgInfo.accessor, method->dbgInfo.field, expr.paren1, expr.paren2));
        return;
    }
    _result = make_shared<CallExpr>(callee, args, CallExprDebugInfo(expr.paren1, expr.paren2));
}

void module_builder::visit(new_expr& expr) {
    auto klass = find_class(expr.class_name);
    _result = make_shared<NewExpr>(klass->name, build_exprs(expr.args),
        NewExprDebugInfo(expr.keyword, expr.class_name.ident, expr.paren1, expr.paren2));
    _result->exprType = make_shared<types::InstanceType>(klass);
}

void module_builder::visit(func_literal& expr) {
    static int count = 0;
    auto func = build_function("anonfunc." + std::to_string(count++), expr.args, *expr.body);
    _result = make_shared<CreateClosureExpr>(func, FuncLiteralDebugInfo(expr.keyword, expr.args));
    _result->exprType = func->fnTy;
}

void module_builder::visit(array_literal_expr& expr) {
    _result = make_shared<ArrayExpr>(build_exprs(expr.members), ArrayLiteralDebugInfo(expr.bracket1, expr.bracket2));
}

void module_builder::visit(struct_literal& expr) {
    vector<std::pair<string, exprPtr>> fields;
    vector<StructDbgInfoField> tokens;
    for (auto& [name, colon, value] : expr.fields) {
        fields.emplace_back(string_value(name), build_expr(value));
        tokens.emplace_back(name, colon);
    }
    _result = make_shared<HashmapExpr>(fields, StructLiteralDebugInfo(expr.brace1, tokens, expr.brace2));
}

void module_builder::visit(literal_expr& expr) {
    _result = make_shared<LiteralExpr>(literal_value(expr.token), LiteralDebugInfo(expr.token));
}

// Macros are expanded after parsing, one that's left is a bug in the expander
void module_builder::visit(macro_expr&) {
    _errors.reportUnrecoverableError(fmt::format("System compile error in '{}': \n{}\n", _ast.file->name,
        "Non-expanded macro encountered during compilation."));
}

#pragma endregion
