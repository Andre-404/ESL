#include "module-builder.h"
#include "literals.h"
#include "../../../ErrorHandling/error-handler.h"
#include "../../../Includes/fmt/format.h"
#include <utility>

using namespace AST;
using namespace CFG;
using std::make_shared;
using enum token_type;

#pragma region Operator tokens

static set_type to_set_type(const Token& op) {
    switch (op.type) {
        case PLUS_EQUAL: return set_type::ADD_SET;
        case MINUS_EQUAL: return set_type::SUB_SET;
        case STAR_EQUAL: return set_type::MUL_SET;
        case SLASH_EQUAL: return set_type::DIV_SET;
        case PERCENTAGE_EQUAL: return set_type::REM_SET;
        case BITWISE_AND_EQUAL: return set_type::AND_SET;
        case BITWISE_OR_EQUAL: return set_type::OR_SET;
        case BITWISE_XOR_EQUAL: return set_type::XOR_SET;
        default: return set_type::SET;
    }
}

// Empty for a comparison
static std::optional<arithmetic_op> to_arithmetic_op(const Token& op) {
    switch (op.type) {
        case MINUS: return arithmetic_op::SUB;
        case PLUS: return arithmetic_op::ADD;
        case SLASH: return arithmetic_op::DIV;
        case STAR: return arithmetic_op::MUL;
        case PERCENTAGE: return arithmetic_op::MOD;
        case DIV: return arithmetic_op::IDIV;
        case BITWISE_AND: return arithmetic_op::AND;
        case BITWISE_OR: return arithmetic_op::OR;
        case BITWISE_XOR: return arithmetic_op::XOR;
        case BITSHIFT_LEFT: return arithmetic_op::BITSHIFT_L;
        case BITSHIFT_RIGHT: return arithmetic_op::BITSHIFT_R;
        default: return {};
    }
}

static comparison_op to_comparison_op(const Token& op) {
    switch (op.type) {
        case BANG_EQUAL: return comparison_op::NOT_EQUAL;
        case EQUAL_EQUAL: return comparison_op::EQUAL;
        case GREATER: return comparison_op::GREAT;
        case GREATER_EQUAL: return comparison_op::GREATEQ;
        case LESS: return comparison_op::LESS;
        case LESS_EQUAL: return comparison_op::LESSEQ;
        case AND: return comparison_op::AND;
        case OR: return comparison_op::OR;
        default: std::unreachable();
    }
}

static unary_op to_unary_op(const AST::unary_expr& expr) {
    switch (expr.op.type) {
        case TILDA: return unary_op::BIN_NEG;
        case BANG: return unary_op::NEG;
        case MINUS: return unary_op::FNEG;
        case INCREMENT: return expr.is_prefix ? unary_op::INC_PRE : unary_op::INC_POST;
        case DECREMENT: return expr.is_prefix ? unary_op::DEC_PRE : unary_op::DEC_POST;
        default: std::unreachable();
    }
}

#pragma endregion

expr_ptr module_builder::build_expr(const ast_node_ptr& expr) {
    expr->accept(*this);
    return std::exchange(_result, nullptr);
}

vector<expr_ptr> module_builder::build_exprs(const vector<ast_node_ptr>& exprs) {
    vector<expr_ptr> built;
    for (auto& expr : exprs) built.push_back(build_expr(expr));
    return built;
}

#pragma region Reads and writes

void module_builder::visit(AST::name_expr& expr) {
    _result = read_var(expr.name);
}

void module_builder::visit(AST::assignment_expr& expr) {
    auto var = find_local(*_func, expr.name);
    string key = var ? "" : find_member(expr.name, true);
    if (!key.empty()) {
        // a += b is already a = a + b here
        auto instance = implicit_this(expr.name);
        _result = make_shared<inst_set>(instance, key, build_expr(expr.value), set_type::SET,
            inst_set_debug_info(expr.name, Token(), expr.op));
        return;
    }
    if (!var && !_symbols.contains(expr.name.get_lexeme())) {
        _errors.report_error("Cannot assign to a variable not declared in this module.", expr.name);
        _result = nil_literal();
        return;
    }
    if (!var) var = find_global({ {}, expr.name });
    if (var->kind == var_kind::GLOBAL_FUNC) _errors.report_error("Cannot assign to a function.", expr.name);
    _result = make_shared<var_store>(var, build_expr(expr.value), var_store_debug_info(expr.name, expr.op));
}

void module_builder::visit(AST::field_access_expr& expr) {
    string key = field_key(expr.callee, expr.field, false);
    _result = make_shared<inst_get>(build_expr(expr.callee), key, inst_get_debug_info(expr.field, expr.accessor));
}

// a.b += c can't become a.b = a.b + c, evaluating a could have side effects
void module_builder::visit(AST::set_field_expr& expr) {
    string key = field_key(expr.callee, expr.field, true);
    auto instance = build_expr(expr.callee);
    auto value = build_expr(expr.value);
    _result = make_shared<inst_set>(instance, key, value, to_set_type(expr.op),
        inst_set_debug_info(expr.field, expr.accessor, expr.op));
}

void module_builder::visit(AST::index_expr& expr) {
    auto collection = build_expr(expr.callee);
    auto index = build_expr(expr.index);
    _result = make_shared<collection_get>(collection, index, collection_access_debug_info(expr.bracket));
}

void module_builder::visit(AST::set_index_expr& expr) {
    auto collection = build_expr(expr.callee);
    auto index = build_expr(expr.index);
    auto value = build_expr(expr.value);
    _result = make_shared<collection_set>(collection, index, value, to_set_type(expr.op),
        collection_set_debug_info(expr.bracket, expr.op));
}

#pragma endregion

#pragma region Operators

void module_builder::visit(AST::binary_expr& expr) {
    auto lhs = build_expr(expr.left);
    auto rhs = build_expr(expr.right);
    binary_expr_debug_info dbg(expr.op);
    if (auto op = to_arithmetic_op(expr.op)) _result = make_shared<arithmetic_expr>(lhs, rhs, *op, dbg);
    else _result = make_shared<comparison_expr>(lhs, rhs, to_comparison_op(expr.op), dbg);
}

void module_builder::visit(AST::unary_expr& expr) {
    auto value = build_expr(expr.right);
    if (!expr.is_prefix && value->type == node_type::COLLECTION_GET) {
        // a[i]++ is a store that gives the old value
        auto get = std::static_pointer_cast<collection_get>(value);
        auto type = expr.op.type == INCREMENT ? set_type::INC_POST : set_type::DEC_POST;
        _result = make_shared<collection_set>(get->collection, get->field,
            make_shared<CFG::literal_expr>(1.0, literal_debug_info(expr.op)), type,
            collection_set_debug_info(get->dbg_info.accessor, expr.op));
        return;
    }
    if (expr.op.type == INCREMENT || expr.op.type == DECREMENT) {
        bool is_function = value->type == node_type::VAR_READ
            && static_cast<var_read&>(*value).var->kind == var_kind::GLOBAL_FUNC;
        if (is_function || value->type == node_type::VAR_NATIVE_READ) _errors.report_error("Cannot assign to a function.", expr.op);
    }
    _result = make_shared<CFG::unary_expr>(value, to_unary_op(expr), unary_expr_debug_info(expr.op));
}

void module_builder::visit(AST::conditional_expr& expr) {
    auto condition = build_expr(expr.condition);
    auto then_expr = build_expr(expr.mhs);
    auto else_expr = build_expr(expr.rhs);
    _result = make_shared<CFG::conditional_expr>(condition, then_expr, else_expr,
        conditional_expr_debug_info(expr.questionmark, expr.colon));
}

void module_builder::visit(AST::instanceof_expr& expr) {
    auto value = build_expr(expr.value);
    auto klass = find_class(expr.class_name);
    _result = make_shared<CFG::instanceof_expr>(value, klass, binary_expr_debug_info(expr.op));
}

#pragma endregion

#pragma region Calls and literals

void module_builder::visit(AST::call_expr& expr) {
    auto callee = build_expr(expr.callee);
    auto args = build_exprs(expr.args);
    if (callee->type == node_type::INST_GET) {
        auto method = std::static_pointer_cast<inst_get>(callee);
        _result = make_shared<invoke_expr>(method->instance, method->field, args,
            invoke_expr_debug_info(method->dbg_info.accessor, method->dbg_info.field, expr.paren1, expr.paren2));
        return;
    }
    _result = make_shared<CFG::call_expr>(callee, args, call_expr_debug_info(expr.paren1, expr.paren2));
}

void module_builder::visit(AST::new_expr& expr) {
    auto klass = find_class(expr.class_name);
    auto constructor = klass->constructor();
    // Without `this`
    size_t params = constructor ? constructor->params.size() - 1 : 0;
    // The name is empty if the class wasn't found, that error is already reported
    if (params != expr.args.size() && !klass->name.empty()) _errors.report_error(
        fmt::format("Constructor expects {} parameters, got {} arguments.", params, expr.args.size()), expr.paren1);
    _result = make_shared<CFG::new_expr>(klass, build_exprs(expr.args),
        new_expr_debug_info(expr.keyword, expr.class_name.ident, expr.paren1, expr.paren2));
}

void module_builder::visit(AST::func_literal& expr) {
    static int count = 0;
    auto type = make_shared<types::function_type>("anonfunc." + std::to_string(count++), expr.args.size());
    _result = make_shared<create_closure_expr>(build_function(type, expr.args, *expr.body),
        func_literal_debug_info(expr.keyword, expr.args));
}

void module_builder::visit(AST::array_literal_expr& expr) {
    _result = make_shared<array_expr>(build_exprs(expr.members), array_literal_debug_info(expr.bracket1, expr.bracket2));
}

void module_builder::visit(AST::struct_literal& expr) {
    vector<std::pair<string, expr_ptr>> fields;
    vector<struct_dbg_info_field> tokens;
    for (auto& [name, colon, value] : expr.fields) {
        fields.emplace_back(string_value(name), build_expr(value));
        tokens.emplace_back(name, colon);
    }
    _result = make_shared<hashmap_expr>(fields, struct_literal_debug_info(expr.brace1, tokens, expr.brace2));
}

void module_builder::visit(AST::literal_expr& expr) {
    _result = make_shared<CFG::literal_expr>(literal_value(expr.token), literal_debug_info(expr.token));
}

// Macros are expanded after parsing, one that's left is a bug in the expander
void module_builder::visit(AST::macro_expr&) {
    _errors.report_unrecoverable_error(fmt::format("System compile error in '{}': \n{}\n", _ast.file->name,
        "Non-expanded macro encountered during compilation."));
}

#pragma endregion
