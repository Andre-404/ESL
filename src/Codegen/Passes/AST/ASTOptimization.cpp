#include "ASTOptimization.h"
#include "../../../AST/ast-walker.h"
#include <algorithm>

using namespace AST;

namespace {
    class dead_code_remover : public ast_walker {
        // TODO: warning
        void walk_block(vector<ast_node_ptr>& stmts) {
            auto last = std::ranges::find_if(stmts, [](auto& stmt) {
                return stmt->type == ast_type::JUMP || stmt->type == ast_type::RETURN;
            });
            if (last != stmts.end()) stmts.erase(last + 1, stmts.end());
            walk(stmts);
        }
    public:
        void run(ast_module& module) { walk(module.stmts); }

        void visit(block_stmt& stmt) override { walk_block(stmt.statements); }
        void visit(case_stmt& _case) override { walk_block(_case.stmts); }
    };
}

void AST::remove_dead_code(vector<ast_module_ptr>& modules) {
    for (auto& module : modules) dead_code_remover().run(*module);
}
