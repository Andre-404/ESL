#include "macros.h"
#include "parser.h"
#include "../ErrorHandling/error-handler.h"
#include "../Includes/fmt/format.h"
#include <algorithm>
#include <queue>
#include <ranges>
#include <unordered_set>

using namespace AST;
using enum token_type;

// The ';' that ends an expression, placed at its last token for error messages
static Token end_token(const Token& last) {
    Token end = last;
    end.type = SEMICOLON;
    return end;
}

#pragma region Matching

// Checks the loops and meta variables of the pattern
match_pattern::match_pattern(vector<Token> tokens, error_handling::error_handler& errors)
    : _tokens(std::move(tokens)), _kinds(_tokens.size(), token_kind::neutral), _jumps(_tokens.size(), -1) {
    const int size = _tokens.size();
    auto check = [&](int i, auto... types) { return i < size && ((_tokens[i].type == types) || ...); };

    // Moves that consume no argument, they must form a DAG
    vector<vector<int>> moves(size);
    vector<int> in_degree(size);
    auto add_move = [&](int from, int to) {
        moves[from].push_back(to);
        in_degree[to]++;
    };
    auto add_jump = [&](int from, int to) {
        _jumps[from] = to;
        add_move(from, to);
    };

    std::unordered_set<string> variables;
    // Position of each open bracket if it starts a loop, -1 if it doesn't
    vector<int> open_brackets;
    for (int i = 0; i < size; i++) {
        if (check(i, DOLLAR)) {
            if (check(i + 1, IDENTIFIER)) {
                if (!variables.insert(_tokens[i + 1].get_lexeme()).second)
                    throw report(&errors, _tokens[i + 1], "Meta variable should only appear once in matcher expression.");
                i += 2;
                if (!check(i, COLON)) throw report(&errors, _tokens[i], "Expected ':' after meta variable.");
                i++;
                if (!check(i, EXPR, TT))
                    throw report(&errors, _tokens[i], "Expected 'expr' or 'tt' type fragments for meta variable.");
            }
            else if (check(i + 1, LEFT_PAREN)) open_brackets.push_back(++i);
            else throw report(&errors, _tokens[i], "Expected '(' or identifier following '$'.");
        }
        else if (check(i, LEFT_PAREN, LEFT_BRACE, LEFT_BRACKET)) open_brackets.push_back(-1);
        else if (check(i, RIGHT_PAREN, RIGHT_BRACE, RIGHT_BRACKET)) {
            int open = open_brackets.back();
            open_brackets.pop_back();
            if (open == -1) continue;

            // $( ... ) with an optional delimiter, then '*', '+' or '?'
            int dollar = open - 1, close = i++;
            if (check(i, COMMA, ARROW, SEMICOLON)) i++;
            if (!check(i, STAR, PLUS, QUESTIONMARK))
                throw report(&errors, _tokens[i], "Expected '*', '+' or '?' after macro loop");

            // Enter the loop or skip it
            if (check(i, PLUS)) _kinds[dollar] = token_kind::ignore;
            else {
                _kinds[dollar] = token_kind::skippable;
                add_jump(dollar, i + 1);
            }
            add_move(dollar, open);
            _kinds[open] = token_kind::loop_begin;
            add_move(open, open + 1);
            // Start the next iteration
            if (!check(i, QUESTIONMARK)) {
                _kinds[i] = token_kind::iterate;
                add_jump(i, open + 1);
            }
            // Leave the loop or go on to the delimiter
            _kinds[close] = token_kind::loop_end;
            add_jump(close, i + 1);
            add_move(close, close + 1);
        }
    }

    // Kahn's algorithm
    std::queue<int> ready;
    for (int i = 0; i < size; i++)
        if (in_degree[i] == 0) ready.push(i);
    for (; !ready.empty(); ready.pop()) {
        _order.push_back(ready.front());
        for (int next : moves[ready.front()])
            if (--in_degree[next] == 0) ready.push(next);
    }
    // TODO: Make this better (highlight multiple tokens) and make the error more informative
    if (_order.size() != _tokens.size())
        throw report(&errors, _tokens.front(), "Pattern can be ambiguously interpreted.");
}

std::optional<meta_vars> match_pattern::match(std::span<const Token> args, const macro_table& macros,
    error_handling::error_handler& errors) const {
    const int arg_cnt = args.size(), token_cnt = _tokens.size();

    // For each argument, the ends of the expressions that start there
    vector<vector<int>> expr_ends(arg_cnt);
    for (int start = 0; start < arg_cnt; start++) {
        vector<Token> expr;
        for (int end = start + 1; end <= arg_cnt; end++) {
            expr.push_back(args[end - 1]);
            expr.push_back(end_token(args[end - 1]));
            try {
                parser attempt(expr, macros, nullptr);
                attempt.expression();
                if (attempt.pos() == expr.size() - 1) expr_ends[start].push_back(end);
            }
            catch (const parse_error&) {}
            expr.pop_back();
        }
    }

    enum class step_type { none, consume_expr, consume_tt, loop_begin, loop_iterate, loop_end };
    // Position in the arguments and in the pattern
    struct step { int arg = 0, token = 0; step_type type = step_type::none; };
    // Number of ways to reach each position, and the last step taken to it
    vector<vector<int>> ways(arg_cnt + 1, vector<int>(token_cnt + 1));
    vector<vector<step>> last_step(arg_cnt + 1, vector<step>(token_cnt + 1));
    ways[0][0] = 1;

    for (int i = 0; i < arg_cnt; i++) {
        for (int j : _order) {
            if (ways[i][j] == 0) continue;
            auto go = [&](int arg, int token, step_type type = step_type::none) {
                ways[arg][token] += ways[i][j];
                last_step[arg][token] = { i, j, type };
            };

            switch (_kinds[j]) {
                case token_kind::ignore: go(i, j + 1); continue;
                case token_kind::skippable: go(i, _jumps[j]); go(i, j + 1); continue;
                case token_kind::iterate: go(i, _jumps[j], step_type::loop_iterate); continue;
                case token_kind::loop_end: go(i, _jumps[j], step_type::loop_end); go(i, j + 1); continue;
                case token_kind::loop_begin: go(i, j + 1, step_type::loop_begin); continue;
                case token_kind::neutral: break;
            }
            // A meta variable is 4 tokens: $name:type
            if (_tokens[j].type != DOLLAR) {
                if (_tokens[j].equals(args[i])) go(i + 1, j + 1);
            }
            else if (_tokens[j + 3].type == TT) {
                try {
                    token_cursor cursor(args, nullptr, i);
                    cursor.token_or_tree();
                    go(cursor.pos(), j + 4, step_type::consume_tt);
                }
                catch (const parse_error&) {}
            }
            else for (int end : expr_ends[i]) go(end, j + 4, step_type::consume_expr);
        }
    }

    if (ways[arg_cnt][token_cnt] == 0) return std::nullopt;
    // TODO: Make this error better (again, highlight a list of tokens)
    if (ways[arg_cnt][token_cnt] > 1)
        throw report(&errors, args[0], "Multiple interpretations of macro arguments possible.");

    // Every step of the match and the position it leads to, last one first
    vector<step> path;
    for (step pos { arg_cnt, token_cnt }; pos.arg != 0 || pos.token != 0;) {
        step last = last_step[pos.arg][pos.token];
        path.push_back({ pos.arg, pos.token, last.type });
        pos = last;
    }

    meta_vars vars;
    vector<int> loop_indices;
    step from;
    for (const step& to : path | std::views::reverse) {
        auto bind = [&](auto& table, vector<Token> value) {
            auto& var = table[_tokens[from.token + 1].get_lexeme()];
            var.values[loop_indices] = std::move(value);
            var.loop_depth = loop_indices.size();
        };
        vector<Token> consumed(args.begin() + from.arg, args.begin() + to.arg);
        switch (to.type) {
            case step_type::none: break;
            case step_type::loop_begin: loop_indices.push_back(0); break;
            case step_type::loop_iterate: loop_indices.back()++; break;
            case step_type::loop_end: loop_indices.pop_back(); break;
            case step_type::consume_tt: bind(vars.token_trees, std::move(consumed)); break;
            case step_type::consume_expr:
                consumed.push_back(end_token(consumed.back()));
                // Reports errors that parsing recovers from, e.g. in the body of a function literal
                parser(consumed, macros, &errors).expression();
                bind(vars.exprs, std::move(consumed));
                break;
        }
        from = to;
    }
    return vars;
}

#pragma endregion

#pragma region Expansion

namespace {
    // Turns the body of a macro rule into the tokens of one expansion
    class transcriber {
        const vector<Token>& _body;
        meta_vars& _vars;
        error_handling::error_handler& _errors;
        vector<int> _loop_indices;
    public:
        transcriber(const vector<Token>& body, meta_vars& vars, error_handling::error_handler& errors)
            : _body(body), _vars(vars), _errors(errors) {}

        // Unrolls loops and replaces token tree variables in [begin, end), the parser replaces expr variables
        // Empty once the loop around the range has run out of values
        // TODO: This can be optimized (first check if all variables are good, then expand them and the loops)
        vector<Token> run(int begin, int end) {
            vector<Token> expansion;
            auto append = [&](const vector<Token>& tokens) {
                expansion.insert(expansion.end(), tokens.begin(), tokens.end());
            };
            auto check = [&](int i, auto... types) { return i < end && ((_body[i].type == types) || ...); };

            const int depth = _loop_indices.size();
            // Variables that change with the innermost loop
            int variables = 0;
            int loops = 0;
            bool out_of_values = false;
            // Value in the current iteration, null if there is none
            auto value_of = [&](auto& var, const Token& name) {
                if (var.loop_depth > depth) throw report(&_errors, name, "Macro variable is at incorrect loop depth.");
                if (var.loop_depth == depth) variables++;
                auto it = var.values.find(vector(_loop_indices.begin(), _loop_indices.begin() + var.loop_depth));
                out_of_values = it == var.values.end();
                return out_of_values ? nullptr : &it->second;
            };

            for (int i = begin; i < end && !out_of_values; i++) {
                if (!check(i, DOLLAR)) expansion.push_back(_body[i]);
                else if (check(i + 1, IDENTIFIER)) {
                    const Token& dollar = _body[i];
                    const Token& token = _body[++i];
                    string name = token.get_lexeme();
                    if (auto tree = _vars.token_trees.find(name); tree != _vars.token_trees.end()) {
                        if (auto value = value_of(tree->second, token)) append(*value);
                    }
                    else if (auto expr = _vars.exprs.find(name); expr != _vars.exprs.end()) {
                        if (auto value = value_of(expr->second, token)) {
                            append({ dollar, token });
                            _vars.expr_uses[name].push_back(*value);
                        }
                    }
                    else throw report(&_errors, token,
                        fmt::format("Meta variable {} doesn't appear in matcher pattern.", name));
                }
                else if (check(i + 1, LEFT_PAREN)) {
                    loops++;
                    int loop_begin = i + 2;
                    token_cursor cursor(_body, &_errors, i + 1);
                    cursor.token_tree();
                    int loop_end = cursor.pos() - 1;

                    i = cursor.pos();
                    bool has_delim = check(i, COMMA, SEMICOLON);
                    if (has_delim) i++;
                    if (!check(i, STAR))
                        throw report(&_errors, i < end ? _body[i] : _body[end - 1], "Expected '*' terminating macro loop.");

                    _loop_indices.push_back(0);
                    for (auto iter = run(loop_begin, loop_end); !iter.empty(); iter = run(loop_begin, loop_end)) {
                        if (has_delim && _loop_indices.back() > 0) expansion.push_back(_body[i - 1]);
                        append(iter);
                        _loop_indices.back()++;
                    }
                    _loop_indices.pop_back();
                }
                else throw report(&_errors, _body[i], "Expected '(' or identifier after '$' in macro transcriber");
            }

            // TODO: Improve these errors (highlight entire loop)
            if (out_of_values && variables != 1)
                throw report(&_errors, _body[begin],
                    "Macro loop should only contain meta variables which loop the same amount of times.");
            if (variables == 0 && loops == 0 && depth > 0)
                throw report(&_errors, _body[begin], "Macro loop must have meta variables.");
            if (out_of_values) return {};
            return expansion;
        }
    };
}

ast_node_ptr macro::expand(std::span<const Token> args, const Token& caller, const macro_table& macros,
    error_handling::error_handler& errors) const {
    for (auto& [pattern, body] : rules) {
        auto vars = pattern.match(args, macros, errors);
        if (!vars) continue;

        vector<Token> expansion = transcriber(body, *vars, errors).run(0, body.size());
        // An expansion with a ';' is a list of statements, one without is an expression
        bool is_expr = !std::ranges::contains(expansion, SEMICOLON, &Token::type);
        if (is_expr) expansion.push_back(end_token(expansion.empty() ? caller : expansion.back()));

        parser p(expansion, macros, &errors, &*vars);
        if (is_expr) return p.expression();
        vector<ast_node_ptr> stmts;
        while (!p.at_end()) stmts.push_back(p.local_decl());
        return std::make_unique<block_stmt>(std::move(stmts), caller, caller);
    }
    throw report(&errors, caller, "Couldn't find an appropriate matcher for the given macro arguments.");
}

#pragma endregion

// addMacro! name { (pattern) => { body }; ... }
void AST::define_macro(token_cursor& cursor, macro_table& macros, error_handling::error_handler& errors) {
    cursor.consume(BANG, "Expected '!' after 'addMacro' token.");
    const Token& name = cursor.consume(IDENTIFIER, "Expected macro name to be an identifier.");
    cursor.consume(LEFT_BRACE, "Expected '{' initiating macro definition.");

    auto& rules = macros.insert_or_assign(name.get_lexeme(), macro { name }).first->second.rules;
    while (!cursor.at_end() && !cursor.check(RIGHT_BRACE)) {
        match_pattern pattern(cursor.token_tree(), errors);
        cursor.consume(ARROW, "Expected '=>' after matcher expression.");
        if (!cursor.check(LEFT_BRACE)) throw cursor.error(cursor.peek(), "Expected '{' initiating transcriber expression.");
        vector<Token> body = cursor.token_tree();
        cursor.consume(SEMICOLON, "Expected ';' after transcriber expression.");
        // Without the braces
        rules.emplace_back(std::move(pattern), vector(body.begin() + 1, body.end() - 1));
    }
    cursor.consume(RIGHT_BRACE, "Unexpected incomplete macro definition.");
}
