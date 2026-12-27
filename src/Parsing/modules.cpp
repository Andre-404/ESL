#include "modules.h"
#include "macro-expander.h"
#include "parser.h"
#include "../ErrorHandling/error-handler.h"
#include "../Includes/fmt/format.h"
#include "../Preprocessing/scanner.h"
#include <algorithm>
#include <filesystem>
#include <fstream>
#include <iterator>

using namespace AST;
using enum token_type;
namespace fs = std::filesystem;

static string read_file(const fs::path& path) {
    std::ifstream file(path);
    return { std::istreambuf_iterator<char>(file), {} };
}

namespace {
    class module_loader {
        error_handling::error_handler& _errors;
        fs::path _root;
        // In the order they finished parsing
        vector<ast_module_ptr> _modules;
        // By name, null while the module is being parsed
        unordered_map<string, const ast_module*> _by_name;
        // Shared by all modules
        macro_table _macros;

        // import a.b [as c];
        // from a.b import *;
        // from a.b import f, g;
        void import_decl(parser& p, ast_module& module) {
            bool is_from = p.previous().type == FROM;
            Token last = p.consume(IDENTIFIER, "Expected a module name.");
            Token name_token = last;
            string name = last.get_lexeme();
            while (p.match(DOT)) {
                last = p.consume(IDENTIFIER, "Expected a module name after '.'.");
                name += "." + last.get_lexeme();
            }
            name_token.str.end = last.str.end;

            Token alias = last;
            vector<Token> symbols;
            if (is_from) {
                p.consume(IMPORT, "Expected 'import' after the module name.");
                if (!p.match(STAR)) {
                    do symbols.push_back(p.consume(IDENTIFIER, "Expected a name to import."));
                        while (p.match(COMMA));
                }
            }
            else if (p.match(AS)) alias = p.consume(IDENTIFIER, "Expected an alias after 'as'.");

            const ast_module& imported = import_module(name, name_token);
            p.consume(SEMICOLON, "Expected ';' after import.");
            if (!is_from) {
                auto [it, is_new] = module.aliases.try_emplace(alias.get_lexeme(), &imported);
                if (!is_new)
                    p.error(alias, fmt::format("Alias '{}' already refers to module '{}'.", it->first, it->second->name));
                return;
            }
            auto bind_name = [&](const string& symbol, const Token& token) {
                auto [it, is_new] = module.imported_names.try_emplace(symbol, &imported);
                // A name imported twice from the same module isn't ambiguous
                if (is_new || it->second == &imported) return;
                p.error(
                    token,
                    fmt::format(
                        "Ambiguous definition, symbol '{}' defined in '{}' and redefined in '{}', consider using an alias when importing.",
                        symbol, it->second->name, name
                    )
                );
            };
            if (symbols.empty()) {
                for (auto decl : imported.exports) bind_name(decl->get_name().get_lexeme(), name_token);
            }
            for (Token& symbol : symbols) {
                if (std::ranges::any_of(imported.exports, [&](auto decl) { return decl->get_name().equals(symbol); }))
                    bind_name(symbol.get_lexeme(), symbol);
                else p.error(symbol, fmt::format("Module '{}' doesn't export '{}'.", name, symbol.get_lexeme()));
            }
        }

        // Parses the module on its first import
        const ast_module& import_module(const string& name, const Token& name_token) {
            if (auto it = _by_name.find(name); it != _by_name.end()) {
                if (!it->second) throw report(&_errors, name_token, fmt::format("Cyclical import of module '{}'.", name));
                return *it->second;
            }
            string relative_path = name;
            std::ranges::replace(relative_path, '.', '/');
            fs::path path = _root / (relative_path + ".esl");
            if (!fs::is_regular_file(path))
                throw report(&_errors, name_token, fmt::format("No module named '{}', expected it at {}.", name, path.string()));
            return parse_module(name, path);
        }

        const ast_module& parse_module(const string& name, const fs::path& path) {
            _by_name[name] = nullptr;
            source_file* file = new source_file {
                .name = path.stem().string(),
                .source = read_file(path),
                .path = path.parent_path().generic_string()
            };
            auto module = std::make_unique<ast_module>(file, name);
            vector<Token> tokens = tokenize(file, _errors);

            parser p(tokens, _macros, &_errors);
            while (!p.at_end()) {
                try {
                    if (p.match(ADDMACRO)) define_macro(p, _macros, _errors);
                    else if (p.match(IMPORT, FROM)) import_decl(p, *module);
                    else p.top_level_decl(*module);
                }
                catch (const parse_error&) {
                    p.sync();
                }
            }
            expand_macros(*module, _macros, _errors);

            _modules.push_back(std::move(module));
            return *(_by_name[name] = _modules.back().get());
        }
    public:
        explicit module_loader(error_handling::error_handler& errors) : _errors(errors) {}

        vector<ast_module_ptr> load(const string& entry_path) {
            fs::path path = fs::absolute(entry_path).lexically_normal();
            if (path.extension() != ".esl" || !fs::is_regular_file(path))
                _errors.report_unrecoverable_error(fmt::format("Couldn't find {}.esl", path.stem().string()));
            _root = path.parent_path();
            parse_module(path.stem().string(), path);
            return std::move(_modules);
        }
    };
}

vector<ast_module_ptr> AST::parse_modules(const string& entry_path, error_handling::error_handler& errors) {
    return module_loader(errors).load(entry_path);
}
