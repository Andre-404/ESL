#pragma once
#include "llvm/IR/IRBuilder.h"

#include <functional>

// Emits an if/else and leaves the builder on the merge block. Branches that already terminated
// (a return, an unreachable after a runtime error) don't get a jump to merge.
inline void create_if(llvm::IRBuilder<>& b, llvm::Value* cond,
    const std::function<void()>& then,
    const std::function<void()>& _else) {
    llvm::Function* F = b.GetInsertBlock()->getParent();
    llvm::BasicBlock* then_bb = llvm::BasicBlock::Create(b.getContext(), "then", F);
    llvm::BasicBlock* else_bb = llvm::BasicBlock::Create(b.getContext(), "else");
    llvm::BasicBlock* merge_bb = llvm::BasicBlock::Create(b.getContext(), "merge");

    b.CreateCondBr(cond, then_bb, else_bb);
    b.SetInsertPoint(then_bb);
    then();
    if (b.GetInsertBlock()->empty() || !b.GetInsertBlock()->back().isTerminator()) b.CreateBr(merge_bb);

    F->insert(F->end(), else_bb);
    b.SetInsertPoint(else_bb);
    _else();
    if (b.GetInsertBlock()->empty() || !b.GetInsertBlock()->back().isTerminator()) b.CreateBr(merge_bb);

    F->insert(F->end(), merge_bb);
    b.SetInsertPoint(merge_bb);
}
