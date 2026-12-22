#include "module-builder.h"
#include <utility>

using namespace CFG;
using statements = vector<nodePtr>;

// Jumps to the innermost loop or switch, by kind
struct jump_lists {
    statements& breaks;
    statements& continues;
    statements& advances;
};

static void append(statements& to, const statements& from) {
    to.insert(to.end(), from.begin(), from.end());
}

// `previous` can run right before the block. Returns what can run right before the code after it
static statements link_block(const Block& block, statements previous, jump_lists jumps) {
    for (auto& node : block.stmts) {
        // These don't run anything
        if (node->type == NodeType::VAR_DECL || node->type == NodeType::BLOCK_EDGE) continue;
        auto stmt = std::static_pointer_cast<CFGStmt>(node);
        stmt->antecedents = std::exchange(previous, { stmt });

        switch (stmt->type) {
            case NodeType::IF: {
                auto& branch = static_cast<IfStmt&>(*stmt);
                previous = link_block(branch.thenBlock, { stmt }, jumps);
                append(previous, link_block(branch.elseBlock, { stmt }, jumps));
                break;
            }
            case NodeType::WHILE: {
                auto& loop = static_cast<WhileStmt&>(*stmt);
                statements breaks, continues;
                // The condition runs again after the body
                append(loop.antecedents, link_block(loop.loopBody, { stmt }, { breaks, continues, jumps.advances }));
                append(loop.antecedents, continues);
                previous = std::move(breaks);
                previous.push_back(stmt);
                break;
            }
            case NodeType::SWITCH: {
                auto& switch_stmt = static_cast<SwitchStmt&>(*stmt);
                statements breaks, advances;
                for (auto& body : switch_stmt.cases) {
                    // A case runs after the switch, or after an advance in the case before it
                    auto before = std::exchange(advances, {});
                    before.push_back(stmt);
                    link_block(body, std::move(before), { breaks, jumps.continues, advances });
                }
                previous = std::move(breaks);
                append(previous, advances);
                // Without a default, maybe no case ran
                if (switch_stmt.defaultCaseBlockNum == -1) previous.push_back(stmt);
                break;
            }
            case NodeType::UNCOND_JMP: {
                auto type = static_cast<UncondJump&>(*stmt).jmpType;
                auto& target = type == JumpType::BREAK ? jumps.breaks
                    : type == JumpType::CONTINUE ? jumps.continues : jumps.advances;
                target.push_back(stmt);
                break;
            }
            case NodeType::RETURN: previous.clear(); break;
            default: break;
        }
    }
    return previous;
}

void CFG::link_statements(Function& func) {
    // The verifier rejects jumps outside of loops and switches
    statements breaks, continues, advances;
    link_block(func.block, {}, { breaks, continues, advances });
}
