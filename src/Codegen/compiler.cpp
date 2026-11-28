#include "compiler.h"
#include "CompilerParts/Optimizer.h"
#include "../ErrorHandling/errorHandler.h"
#include "../Includes/fmt/core.h"
#include "../Runtime/Values/valueHelpers.h"

#include "llvm/TargetParser/Host.h"
#include "llvm/IR/Verifier.h"
#include "llvm/IR/Type.h"
#include "llvm/IR/Function.h"
#include "llvm/IR/Constants.h"

using namespace compileCore;

// Numbers, bools and nil are never references to a managed object
static bool never_ref(const types::tyPtr& ty){
    return ty->type == types::TypeFlag::NUMBER || ty->type == types::TypeFlag::BOOL || ty->type == types::TypeFlag::NIL;
}
// Stores to a Value slot, without the barrier when the value can't be a reference
static void store_val(runtime_bridge& br, llvm::Value* slot, llvm::Value* val, bool nonRef){
    field_ref(br, br.eslValType(), slot, runtime_bridge::ref_slot_align, "",
              nonRef ? slot_kind::non_ref_val : slot_kind::val).store(val);
}

Compiler::Compiler(vector<File*>& _srcFiles, fastMap<string, std::pair<int, int>>& _classHierarchy,
                   fastMap<string, types::tyPtr>& natives, const llvm::DataLayout& DL, errorHandler::ErrorHandler& errHandler) :
        errHandler(errHandler),
        ctx(std::make_unique<llvm::LLVMContext>()),
        curModule(std::make_unique<llvm::Module>("Module", *ctx)),
        builder(llvm::IRBuilder<>(*ctx)),
        _bridge(builder, *curModule, DL),
        _tyhelp(builder, _bridge, _classHierarchy),
        _ct(builder, errHandler, _tyhelp, _bridge),
        _rt(builder, _tyhelp, _ct, _bridge),
        _inst_builder(builder, _tyhelp, _ct, _rt, _bridge, errHandler) {

    sourceFiles = _srcFiles;

    setupModule(DL);
    debugEmitter = DebugEmitter(*curModule, *sourceFiles.back(), true);
    generateNativeFuncs(natives);
}

llvm::orc::ThreadSafeModule Compiler::compile(std::shared_ptr<CFG::Function> _code, string mainFnName){
    createMainEntrypoint(mainFnName);
    try {
        for (auto stmt: _code->block.stmts) {
            stmt->codegen(this); // Codegen of statements returns nullptr, so we can safely discard it
        }
    }catch(CompilerError err){
        errHandler.displayErrors();
        exit(64);
    }
    // Get all string constants into gc
    pastAllocas([this](auto& tb)  {
        auto val = tb.CreateIntrinsic(tb.getPtrTy(), llvm::Intrinsic::frameaddress, {tb.getInt32(0)});
        auto res = tb.CreateCall(safeGetFunc("gc_init"), {_bridge.gc_flag()});
        tb.CreateCall(safeGetFunc("thd_init"), { val, res, llvm::ConstantPointerNull::get(tb.getPtrTy()) });
        for(auto strObj : _ct.ESL_strings()) {
            tb.CreateCall(safeGetFunc("intern_str"), { strObj });
        }
    });
    // Ends the main function
    builder.CreateCall(safeGetFunc("thd_destruct"));
    builder.CreateCall(safeGetFunc("end_program"));
    builder.CreateRetVoid();
    llvm::verifyFunction(*inProgressFuncs.top().fn);
    llvm::verifyModule(*curModule, &llvm::errs());
    llvm::errs()<<"--------------------Unoptimized module--------------------\n";
#ifdef COMPILER_DEBUG
    curModule->print(llvm::errs(), nullptr);
#endif
    debugEmitter.finalize();
    llvm::errs()<<"--------------------Optimized module--------------------\n";
    optimize(*curModule);
    curModule->print(llvm::errs(), nullptr);
    return std::move(llvm::orc::ThreadSafeModule(std::move(curModule), std::move(ctx)));
}


llvm::Value* Compiler::visitVarDecl(CFG::VarDecl* decl) {
    debugEmitter.emitNewLocation(builder, decl->dbgInfo.varName);
    switch(decl->varType){
        case CFG::VarType::LOCAL:
        case CFG::VarType::FREEVAR: {
            // Alloca at the beginning of the function to make use of mem2reg pass
            pastAllocas([this, decl](auto& tb) {
                auto tmp = tb.CreateAlloca(_tyhelp.getESLValType(), nullptr, decl->dbgInfo.varName.getLexeme());
                variables.insert_or_assign(decl->uuid, tmp);
                debugEmitter.addLocalVarDecl(builder, tmp, decl->dbgInfo.varName, false);
            });
            break;
        }
        case CFG::VarType::GLOBAL_FUNC:
        case CFG::VarType::GLOBAL:{
            string varName = decl->dbgInfo.varName.getLexeme() + std::to_string(decl->uuid);
            llvm::GlobalVariable* gvar = new llvm::GlobalVariable(*curModule, _tyhelp.getESLValType(), false,
                llvm::GlobalVariable::PrivateLinkage, _tyhelp.ConstCastToESLVal(builder.getInt64(mask_signature_null)),varName);
            gvar->setAlignment(llvm::Align::Of<Value>());
            // Globals aren't on the stack, so they need to be marked for GC collection separately
            if(decl->varType == CFG::VarType::GLOBAL) {
                builder.CreateCall(safeGetFunc("gc_add_root"), gvar);
            }
            variables.insert_or_assign(decl->uuid, gvar);
            debugEmitter.addGlobalVar(gvar, decl->dbgInfo.varName);
            break;
        }
        default: errHandler.reportUnrecoverableError("Unreachable code reached during compilation.");
    }

    return nullptr; // Stmts return nullptr on codegen
}

llvm::Value* Compiler::visitVarRead(CFG::VarRead* expr) {
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.varName);
    return codegenVarRead(expr->varPtr);
}
llvm::Value* Compiler::visitVarStore(CFG::VarStore* expr) {
    llvm::Value* valToStore = expr->toStore->codegen(this);
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.varName);
    return codegenVarStore(expr->varPtr, valToStore, never_ref(expr->toStore->exprType));
}
llvm::Value* Compiler::visitVarReadNative(CFG::VarReadNative* expr) {
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.varName);
    // Since native variables are known at compile time reading them is noop
    return nativeFunctions[expr->nativeName];
}

static bool isFloatingPointOp(CFG::ArithmeticOp op){
    return op == CFG::ArithmeticOp::SUB || op == CFG::ArithmeticOp::MUL ||
           op == CFG::ArithmeticOp::DIV || op == CFG::ArithmeticOp::MOD;
}

static llvm::Value* compileArithmeticOp(CFG::ArithmeticOp op, llvm::IRBuilder<>& builder, llvm::Value* lhs, llvm::Value* rhs){
    using CFG::ArithmeticOp;
    llvm::Value* ilhs = nullptr;
    llvm::Value* irhs = nullptr;
    if(!isFloatingPointOp(op)){
        // TODO: this can break if val > 2^63
        ilhs = builder.CreateFPToSI(lhs, builder.getInt64Ty());
        irhs = builder.CreateFPToSI(rhs, builder.getInt64Ty());
    }

    llvm::Value* val = nullptr;
    switch(op){
        case ArithmeticOp::SUB: val = builder.CreateFSub(lhs, rhs, "fsub"); break;
        case ArithmeticOp::MUL: val = builder.CreateFMul(lhs, rhs, "fmul"); break;
        case ArithmeticOp::DIV: val = builder.CreateFDiv(lhs, rhs, "fdiv"); break;
        case ArithmeticOp::MOD: val = builder.CreateFRem(lhs, rhs, "frem"); break;
        case ArithmeticOp::AND: val = builder.CreateAnd(ilhs, irhs, "and"); break;
        case ArithmeticOp::OR: val = builder.CreateOr(ilhs, irhs, "or"); break;
        case ArithmeticOp::XOR: val =builder.CreateXor(ilhs, irhs, "xor"); break;
        case ArithmeticOp::BITSHIFT_L: val =builder.CreateShl(ilhs, irhs, "shl"); break;
        case ArithmeticOp::BITSHIFT_R: val =builder.CreateAShr(ilhs, irhs, "ashr"); break;
        case ArithmeticOp::IDIV: {
            auto tmp1 = builder.CreateUnaryIntrinsic(llvm::Intrinsic::floor, lhs);
            auto tmp2 = builder.CreateUnaryIntrinsic(llvm::Intrinsic::floor, rhs);
            val = builder.CreateFDiv(tmp1, tmp2, "floordiv.tmp");
            break;
        }
        // Add is handles separately because of string concatenating
        case ArithmeticOp::ADD:
        default: break;
    }
    if(!isFloatingPointOp(op)) val = builder.CreateSIToFP(val, builder.getDoubleTy());
    return val;
}

llvm::Value* Compiler::visitArithmeticExpr(CFG::ArithmeticExpr* expr) {
    using CFG::ArithmeticOp;
    llvm::Value* lhs = expr->lhs->codegen(this);
    llvm::Value* rhs = expr->rhs->codegen(this);
    auto castlhs = _tyhelp.ESLValTo(lhs, builder.getDoubleTy());
    auto castrhs = _tyhelp.ESLValTo(rhs, builder.getDoubleTy());
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.op);
    if(expr->opType == ArithmeticOp::ADD)
        return codegenBinaryAdd(lhs, rhs, expr->dbgInfo.op, expr->lhs->exprType, expr->rhs->exprType);
    // Only the sides that aren't known to be numbers at compile time need a runtime check
    bool lnum = exprIsType(expr->lhs, types::getBasicType(types::TypeFlag::NUMBER));
    bool rnum = exprIsType(expr->rhs, types::getBasicType(types::TypeFlag::NUMBER));
    if(!lnum || !rnum) {
        // If either or both aren't numbers, go to error since all other ops work only on numbers
        string err = fmt::format("Operator '{}' expects numbers, got '{}' and '{}'.", expr->dbgInfo.op.getLexeme(), "{}", "{}");
        _rt.createTypeCheckBinary(err, lhs, rhs, TypeHelper::getNumberTypeMasks(), !lnum, !rnum);
    }

    llvm::Value* val = compileArithmeticOp(expr->opType, builder, castlhs, castrhs);
    return _tyhelp.CastToESLVal(val);
}
llvm::Value* Compiler::visitComparisonExpr(CFG::ComparisonExpr* expr) {
    using CFG::ComparisonOp;
    // Special cases of comparison operators that don't use numbers
    if(expr->opType == ComparisonOp::OR || expr->opType == ComparisonOp::AND)
        return codegenLogicOps(expr->lhs, expr->rhs, expr->opType);

    if(expr->opType == ComparisonOp::EQUAL || expr->opType == ComparisonOp::NOT_EQUAL)
        return codegenCmp(expr->lhs, expr->rhs, expr->opType == ComparisonOp::NOT_EQUAL);

    llvm::Value* lhs = expr->lhs->codegen(this);
    llvm::Value* rhs = expr->rhs->codegen(this);
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.op);
    // Only the sides that aren't known to be numbers at compile time need a runtime check
    bool lnum = exprIsType(expr->lhs, types::getBasicType(types::TypeFlag::NUMBER));
    bool rnum = exprIsType(expr->rhs, types::getBasicType(types::TypeFlag::NUMBER));
    if(!lnum || !rnum) {
        string err = fmt::format("Operator '{}' expects numbers, got '{}' and '{}'.", expr->dbgInfo.op.getLexeme(), "{}", "{}");
        _rt.createTypeCheckBinary(err, lhs, rhs, TypeHelper::getNumberTypeMasks(), !lnum, !rnum);
    }

    lhs = _tyhelp.ESLValTo(lhs, builder.getDoubleTy());
    rhs = _tyhelp.ESLValTo(rhs, builder.getDoubleTy());
    llvm::Value* val;

    switch(expr->opType){
        case ComparisonOp::LESS: val = builder.CreateFCmpOLT(lhs, rhs, "olt.tmp"); break;
        case ComparisonOp::LESSEQ: val = builder.CreateFCmpOLE(lhs, rhs, "ole.tmp"); break;
        case ComparisonOp::GREAT: val = builder.CreateFCmpOGT(lhs, rhs, "ogt.tmp"); break;
        case ComparisonOp::GREATEQ: val = builder.CreateFCmpOGE(lhs, rhs, "oge.tmp"); break;
        default: errHandler.reportUnrecoverableError("Unreachable code reached during compilation.");
    }
    return builder.CreateCall(safeGetFunc("encode_bool"), val);
}
llvm::Value* Compiler::visitInstanceofExpr(CFG::InstanceofExpr* expr){
    llvm::Value* inst = expr->lhs->codegen(this);
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.op);

    auto typeWidth = _tyhelp.class_hierarchy(expr->className);
    auto ty = expr->lhs->exprType;
    llvm::Value* res = nullptr;
    // An instance's class is its static class or a subclass of it, and hierarchy ranges are either nested or disjoint
    if(ty->type == types::TypeFlag::INSTANCE){
        auto [start, end] = _tyhelp.class_hierarchy(std::reinterpret_pointer_cast<types::InstanceType>(ty)->klass->name);
        if(start >= typeWidth.first && end <= typeWidth.second) res = builder.getTrue();
        else if(end <= typeWidth.first || start >= typeWidth.second) res = builder.getFalse();
    } else if(ty->type != types::TypeFlag::ANY && ty->type != types::TypeFlag::UNKNOWN) res = builder.getFalse();
    if(!res) res = builder.CreateCall(safeGetFunc("is_inst_of_class"),
        { inst, builder.getInt32(typeWidth.first), builder.getInt32(typeWidth.second) });
    // The helper answers with an i1; everything downstream expects an ESL Value
    return builder.CreateCall(safeGetFunc("encode_bool"), res);
}
llvm::Value* Compiler::visitUnaryExpr(CFG::UnaryExpr* expr) {
    using CFG::UnaryOp;
    if(expr->opType >= UnaryOp::NEG){
        llvm::Value* rhs = expr->rhs->codegen(this);
        debugEmitter.emitNewLocation(builder, expr->dbgInfo.op);

        if (expr->opType >= UnaryOp::FNEG) return codegenNeg(rhs, expr->rhs->exprType, expr->opType, expr->dbgInfo.op);

        // If type is known to be a bool skip the runtime check and just execute the expr
        if(!exprIsType(expr->rhs, types::getBasicType(types::TypeFlag::BOOL)))
            _rt.createTypeCheckUnary("Operator '!' expects boolean value, got '{}'", rhs, TypeHelper::getBoolTypeMasks());

        return _tyhelp.CastToESLVal(builder.CreateXor(_tyhelp.ESLValTo(rhs, builder.getInt64Ty()), mask_type_true));
    }
    return codegenIncrement(expr->opType, expr->rhs, expr->dbgInfo.op);
}

llvm::Value* Compiler::visitLiteralExpr(CFG::LiteralExpr* expr) {
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.literal);
    switch(expr->val.index()){
        case 0:
            return _tyhelp.CastToESLVal(llvm::ConstantFP::get(*ctx, llvm::APFloat(get<double>(expr->val))));
        case 1:
            return _tyhelp.CastToESLVal(builder.getInt64(get<bool>(expr->val) ? mask_signature_true : mask_signature_false));
        case 2:
            return _tyhelp.CastToESLVal(builder.getInt64(mask_signature_null));
        case 3:
            return _ct.createESLString(get<string>(expr->val));
        default: errHandler.reportUnrecoverableError("Unreachable code reached during compilation.");
    }
    __builtin_unreachable();
}

llvm::Value* Compiler::visitHashmapExpr(CFG::HashmapExpr* expr) {
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.brace1);
    vector<llvm::Value*> args = {builder.getInt32(expr->fields.size())};
    // For each field, compile it and get the constant of the field name
    int i = 0;
    for (auto entry : expr->fields) {
        debugEmitter.emitNewLocation(builder, expr->dbgInfo.fields[i].str);
        args.push_back(_ct.createESLString(entry.first));
        args.push_back(entry.second->codegen(this));
        i++;
    }

    return builder.CreateCall(safeGetFunc("create_hashmap"), args);
}
llvm::Value* Compiler::visitArrayExpr(CFG::ArrayExpr* expr) {
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.bracket1);
    vector<llvm::Value*> vals;
    for(auto mem : expr->fields)
        vals.push_back(mem->codegen(this));
    
    auto arrNum = builder.getInt32(vals.size());
    auto arr = builder.CreateCall(safeGetFunc("alloc_arr"), {arrNum}, "array");
    // I think this should be faster than passing everything to "alloc_arr", but I could be wrong
    auto storage = _bridge.arr(arr).storage();
    llvm::Value* containsObj = builder.getInt1(0);
    for(int i = 0; i < vals.size(); i++){
        bool nonRef = never_ref(expr->fields[i]->exprType);
        storage.data(i, nonRef ? slot_kind::non_ref_val : slot_kind::val).store(vals[i]);
        if(nonRef) continue;
        containsObj = builder.CreateOr(
            containsObj, builder.CreateCall(safeGetFunc("is_obj"), vals[i])
        );
        _bridge.call("gc_write_barrier", { vals[i] });
    }
    // Safe to do here since no allocations or safepoints happen between alloc_arr and here
    storage.contains_obj().store(
        builder.CreateZExt(containsObj, builder.getInt8Ty()), llvm::AtomicOrdering::Release
    );
   
    return arr;
}

// Returns whether collection is array(0b01) or hashmap(0b10), used in switch
static llvm::Value* collectionTypeCheck(llvm::IRBuilder<>& builder, llvm::Value* collection, llvm::Function* typeChecker){
    // Have to use i8 otherwise we won't know which function returned true
    llvm::Value* cond1 = builder.CreateCall(typeChecker,{collection, builder.getInt8(+object::rt_type::ARRAY)});
    cond1 = builder.CreateZExt(cond1, builder.getInt8Ty());

    llvm::Value* cond2 = builder.CreateCall(typeChecker,{collection, builder.getInt8(+object::rt_type::HASH_MAP)});
    cond2 = builder.CreateZExt(cond2,builder.getInt8Ty());
    cond2 = builder.CreateShl(cond2, 1, "shl", true, true);

    auto num = builder.CreateOr(cond1, cond2);
    return num;
}

llvm::Value* Compiler::visitCollectionGet(CFG::CollectionGet* expr) {
    llvm::Value* collection = expr->collection->codegen(this);
    llvm::Value* field = expr->field->codegen(this);
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.accessor);

    bool optArrIndex = exprIsType(expr->field, types::getBasicType(types::TypeFlag::NUMBER));
    bool optMapString = exprIsType(expr->field, types::getBasicType(types::TypeFlag::STRING));

    if(exprIsComplexType(expr->collection, types::TypeFlag::ARRAY))
        return getArrElement(collection, field, optArrIndex, expr->dbgInfo.accessor);

    if(exprIsComplexType(expr->collection, types::TypeFlag::HASHMAP))
        return getMapElement(collection, field, optMapString, expr->dbgInfo.accessor);

    if(optArrIndex){
        _rt.createTypeCheckUnary("Expected an array for a number index, got '{}'.", collection,
                                 obj_type_masks(object::rt_type::ARRAY));
        return getArrElement(collection, field, optArrIndex, expr->dbgInfo.accessor);
    }
    if(optMapString){
        _rt.createTypeCheckUnary("Expected a hashmap for a string index, got '{}'.", collection,
                                 obj_type_masks(object::rt_type::HASH_MAP));
        return getMapElement(collection, field, optMapString, expr->dbgInfo.accessor);
    }

    // Uses switch instead of chained comparisons, this should be faster?
    llvm::Function *F = builder.GetInsertBlock()->getParent();
    llvm::BasicBlock *isArray = llvm::BasicBlock::Create(*ctx, "is.arr", F);
    llvm::BasicBlock *isHashmap = llvm::BasicBlock::Create(*ctx, "is.map");
    llvm::BasicBlock *errorBB = llvm::BasicBlock::Create(*ctx, "error");
    llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(*ctx, "merge");

    auto num = collectionTypeCheck(builder, collection, safeGetFunc("is_rt_type"));
    _rt.createWeightedSwitch(num, { { 0, errorBB, 0 }, { 1, isArray, 1<<31 }, { 2, isHashmap, 1 << 31 }});

    // Reuses getArrElement and getMapElement
    builder.SetInsertPoint(isArray);
    llvm::Value* arrVal = getArrElement(collection, field, optArrIndex, expr->dbgInfo.accessor);
    isArray = builder.GetInsertBlock();
    builder.CreateBr(mergeBB);

    F->insert(F->end(), isHashmap);
    builder.SetInsertPoint(isHashmap);
    llvm::Value* mapVal = getMapElement(collection, field, optMapString, expr->dbgInfo.accessor);
    isHashmap = builder.GetInsertBlock();
    builder.CreateBr(mergeBB);

    F->insert(F->end(), errorBB);
    builder.SetInsertPoint(errorBB);
    _rt.createTypeCheckFail("Expected an array or hashmap, got '{}'.", collection);

    F->insert(F->end(), mergeBB);
    builder.SetInsertPoint(mergeBB);

    auto phi = builder.CreatePHI(_tyhelp.getESLValType(), 2, "collection.get");
    phi->addIncoming(arrVal, isArray);
    phi->addIncoming(mapVal, isHashmap);
    return phi;

}

llvm::Value* Compiler::visitCollectionSet(CFG::CollectionSet* expr) {
    llvm::Value* collection = expr->collection->codegen(this);
    llvm::Value* field = expr->field->codegen(this);
    llvm::Value* val = expr->toStore->codegen(this);
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.accessor);

    bool optArrIndex = exprIsType(expr->field, types::getBasicType(types::TypeFlag::NUMBER));
    bool optMapString = exprIsType(expr->field, types::getBasicType(types::TypeFlag::STRING));
    bool optRhs = exprIsType(expr->toStore, types::getBasicType(types::TypeFlag::NUMBER));
    bool rhsNonRef = never_ref(expr->toStore->exprType);

    if(exprIsComplexType(expr->collection, types::TypeFlag::ARRAY))
        return setArrElement(collection, field, val, optArrIndex, optRhs, rhsNonRef, expr->operationType,expr->dbgInfo.op);

    if(exprIsComplexType(expr->collection, types::TypeFlag::HASHMAP))
        return setMapElement(collection, field, val, optMapString, optRhs, expr->operationType,expr->dbgInfo.op);

    if(optArrIndex){
        _rt.createTypeCheckUnary("Expected an array for a number index, got '{}'.", collection,
                                 obj_type_masks(object::rt_type::ARRAY));
        return setArrElement(collection, field, val, optArrIndex, optRhs, rhsNonRef, expr->operationType,expr->dbgInfo.op);
    }
    if(optMapString){
        _rt.createTypeCheckUnary("Expected a hashmap for a string index, got '{}'.", collection,
                                 obj_type_masks(object::rt_type::HASH_MAP));
        return setMapElement(collection, field, val, optMapString, optRhs, expr->operationType,expr->dbgInfo.op);
    }

    // Uses switch instead of chained comparisons, this should be faster?
    llvm::Function *F = builder.GetInsertBlock()->getParent();
    llvm::BasicBlock *isArray = llvm::BasicBlock::Create(*ctx, "is.arr", F);
    llvm::BasicBlock *isHashmap = llvm::BasicBlock::Create(*ctx, "is.map");
    llvm::BasicBlock *errorBB = llvm::BasicBlock::Create(*ctx, "error");
    llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(*ctx, "merge");

    auto num = collectionTypeCheck(builder, collection, safeGetFunc("is_rt_type"));
    _rt.createWeightedSwitch(num, { { 0, errorBB, 0 }, { 1, isArray, 1<<31 }, { 2, isHashmap, 1 << 31 }});

    // Reuses setArrElement and setMapElelent
    builder.SetInsertPoint(isArray);
    llvm::Value* arrVal = setArrElement(collection, field, val, optArrIndex, optRhs, rhsNonRef, expr->operationType,
                                        expr->dbgInfo.op);
    isArray = builder.GetInsertBlock();
    builder.CreateBr(mergeBB);

    F->insert(F->end(), isHashmap);
    builder.SetInsertPoint(isHashmap);
    llvm::Value* mapVal = setMapElement(collection, field, val, optMapString, optRhs, expr->operationType,
                                         expr->dbgInfo.op);
    isHashmap = builder.GetInsertBlock();
    builder.CreateBr(mergeBB);

    F->insert(F->end(), errorBB);
    builder.SetInsertPoint(errorBB);
    _rt.createTypeCheckFail("Expected an array or hashmap, got '{}'.", collection);

    F->insert(F->end(), mergeBB);
    builder.SetInsertPoint(mergeBB);

    auto phi = builder.CreatePHI(_tyhelp.getESLValType(), 2, "collection.set");
    phi->addIncoming(arrVal, isArray);
    phi->addIncoming(mapVal, isHashmap);
    return phi;
}

llvm::Value* Compiler::visitConditionalExpr(CFG::ConditionalExpr* expr) {
    auto condtmp = expr->cond->codegen(this);
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.questionmark);
    llvm::Value* cond = codegenTruthy(condtmp, expr->cond->exprType);

    auto phi = llvm::PHINode::Create(_tyhelp.getESLValType(), 2);
    create_if(cond,
        [&]() {
            phi->addIncoming(expr->thenExpr->codegen(this), builder.GetInsertBlock());
        },
        [&]() {
            phi->addIncoming(expr->elseExpr->codegen(this), builder.GetInsertBlock());
        }
    );
    return builder.Insert(phi);
}

llvm::Value* Compiler::visitCallExpr(CFG::CallExpr* expr) {
    bool opt = exprIsComplexType(expr->callee, types::TypeFlag::FUNCTION);
    llvm::Value* closureVal = expr->callee->codegen(this);
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.paren1);
    // First param of every function is reserved for closure ptr
    std::vector args = { closureVal };
    for(auto arg : expr->args) args.push_back(arg->codegen(this));

    if(!opt)
        return builder.CreateCall(_rt.createUnoptFunCall(closureVal, expr->args.size()), args);

    auto funcType = std::reinterpret_pointer_cast<types::FunctionType>(expr->callee->exprType);
    // TODO: this should be done in a separate pass
    if(funcType->argCount != expr->args.size()){
        errHandler.reportError(fmt::format("Function expects {} parameters, got {} arguments.", funcType->argCount, expr->args.size()),
                                      expr->dbgInfo.paren1);
        throw CompilerError("Incorrect number of arguments passed");
    }
    return builder.CreateCall(_tyhelp.ty_to_fn(funcType), args, "call.res");
}
llvm::Value* Compiler::visitInvokeExpr(CFG::InvokeExpr* expr) {
    auto inst = expr->inst->codegen(this);
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.method);

    vector<llvm::Value*> args = {};
    for(auto arg : expr->args) args.push_back(arg->codegen(this));
    auto exec = [&](llvm::FunctionCallee fn, std::span<llvm::Value*> sp) {
        args.insert(args.begin(), sp.begin(), sp.end());
        auto res = builder.CreateCall(fn, args);
        args.erase(args.begin(), args.begin() + sp.size());
        return res;
    };

    if(exprIsComplexType(expr->inst, types::TypeFlag::INSTANCE)) {
        auto &klass = classes[std::reinterpret_pointer_cast<types::InstanceType>(expr->inst->exprType)->klass->name];

        return _inst_builder.optimizeInvoke({ inst, expr->field, *klass.ty }, klass.methodArrPtr, expr->args.size(), exec);
    }
    return _inst_builder.unoptimizedInvoke({ inst, expr->field }, expr->args.size(), exec);
}

llvm::Value* Compiler::visitNewExpr(CFG::NewExpr* expr) {
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.keyword);
    Class& klass = classes[expr->className];
    // The runtime sizes the instance from the class' field count and memcpys the already nulled
    // field template in, so instantiation doesn't have to write each field.
    llvm::Value* raw = builder.CreateCall(safeGetFunc("create_inst"),
                                          {klass.classPtr, klass.fieldTemplatePtr}, "inst");
    llvm::Value* inst = RtInst::from_raw(_bridge, raw).to_val();
    // The constructor's argCount counts 'this'
    size_t params = 0;
    if (klass.ty->methods.contains(klass.ty->ctor))
        params = std::reinterpret_pointer_cast<types::FunctionType>(klass.ty->methods[klass.ty->ctor].first)->argCount - 1;
    if(params != expr->args.size()){
        errHandler.reportError(fmt::format("Constructor expects {} parameters, got {} arguments.", params, expr->args.size()),
                               expr->dbgInfo.paren1);
        throw CompilerError("Incorrect number of arguments passed");
    }
    if(!klass.ty->methods.contains(klass.ty->ctor)) return inst;

    auto [m_ty, m_idx] = klass.ty->methods[klass.ty->ctor];
    auto fn  = _tyhelp.ty_to_fn(m_ty);
    // Methods live inline in the class' method array, so the slot address is the closure; tag it
    auto ptr = _ct.constObjToVal(
        llvm::ConstantExpr::getInBoundsGetElementPtr(
                _bridge.sty(bridge_ty::rt_closure_aligned),
                klass.methodArrPtr, builder.getInt32(m_idx)
            ),
        RtClosure::tag
    );
    std::vector<llvm::Value*> args = { ptr, inst };
    for(const auto& arg : expr->args) args.push_back(arg->codegen(this));
    return builder.CreateCall(fn, args);
}

//TODO: create a wrapper function that takes a single argument(param) in an array and then calls the function with them
llvm::Value* Compiler::visitSpawnStmt(CFG::SpawnStmt* stmt){
    // func being nonnull means we got optimized function
    if(stmt->call->type == CFG::NodeType::CALL){
        std::shared_ptr<CFG::CallExpr> expr = std::reinterpret_pointer_cast<CFG::CallExpr>(stmt->call);
        llvm::Value* closureVal = expr->callee->codegen(this);
        // Inserts tagged closure since that is what functions expect
        std::vector args = {closureVal};
        for(const auto& arg : expr->args) args.push_back(arg->codegen(this));
        debugEmitter.emitNewLocation(builder, stmt->dbgInfo.keyword);

        llvm::FunctionCallee callee;
        if(!exprIsComplexType(expr->callee, types::TypeFlag::FUNCTION))
            callee = _rt.createUnoptFunCall(closureVal, expr->args.size());
        else{
            // Safe cast because of opt
            auto funcType = std::reinterpret_pointer_cast<types::FunctionType>(expr->callee->exprType);
            // TODO: this should be done in a separate pass
            if(funcType->argCount != expr->args.size()){
                errHandler.reportError(fmt::format("Function expects {} parameters, got {} arguments.",
                    funcType->argCount, expr->args.size()),expr->dbgInfo.paren1);
                throw CompilerError("Incorrect number of arguments passed");
            }
            callee = _tyhelp.ty_to_fn(funcType);
        }
        setupThreadCreation(callee, args);
    } else { // Must be NodeType::INVOKE
        std::shared_ptr<CFG::InvokeExpr> expr = std::reinterpret_pointer_cast<CFG::InvokeExpr>(stmt->call);
        auto encodedInst = expr->inst->codegen(this);

        vector<llvm::Value*> args;
        for(const auto& arg : expr->args) args.push_back(arg->codegen(this));
        debugEmitter.emitNewLocation(builder, stmt->dbgInfo.keyword);
        auto exec = [&](llvm::FunctionCallee callee, std::span<llvm::Value*> sp) {
            args.insert(args.begin(), sp.begin(), sp.end());
            setupThreadCreation(callee, args);
            args.erase(args.begin(), args.begin() + sp.size());
            return builder.getInt64(0);
        };

        if(exprIsComplexType(expr->inst, types::TypeFlag::INSTANCE)) {
            auto &klass = classes[std::reinterpret_pointer_cast<types::InstanceType>(expr->inst->exprType)->klass->name];
            _inst_builder.optimizeInvoke({ encodedInst, expr->field, *klass.ty }, klass.methodArrPtr, expr->args.size(), exec);
            return nullptr;
        }
        return _inst_builder.unoptimizedInvoke({ encodedInst, expr->field }, expr->args.size(), exec);
    }
    return nullptr; // Stmts return nullptr on codegen
}

llvm::Value* Compiler::visitCreateClosureExpr(CFG::CreateClosureExpr* expr) {
    // Creating a new compilerInfo sets us up with a clean slate for writing IR, the enclosing functions info
    // is stored in parserCurrent->enclosing
    inProgressFuncs.emplace(startFuncDef(expr->fn->name, expr->fn->fnTy, expr->dbgInfo.keyword));

    // Essentially copies all freevars out of the closure env and onto the machine stack
    RtClosure cl = _bridge.closure(inProgressFuncs.top().fn->getArg(0));
    for(int i = 0; i < expr->freevars.size(); i++){
        auto& freevar = expr->freevars[i];
        llvm::Value* tmp = cl.env(i).load();
        auto var = builder.CreateAlloca(_tyhelp.getESLValType(), builder.getInt32(1));
        builder.CreateStore(tmp, var);
        variables.insert_or_assign(freevar.second->uuid, var);
    }

    declareFuncArgs(expr->fn->args);

    for(auto stmt : expr->fn->block.stmts)
        stmt->codegen(this); // Codegen of statements returns nullptr, so we can safely discard it

    // Enclosing function become the active one, the function that was just compiled is stored in fn
    auto lambda = inProgressFuncs.top().fn;
    inProgressFuncs.pop();
    debugEmitter.popScope(builder, expr->dbgInfo.keyword);

    // Set insertion point to the end of the enclosing function
    builder.SetInsertPoint(&inProgressFuncs.top().fn->back());

    // Every function is converted to a closure(if even it has 0 freevars for ease of use when calling)
    // If expr->freevars.size() is 0 then no array for freevars is allocated
    auto closure = RtClosure::from_raw(
        _bridge,
        builder.CreateCall(safeGetFunc("create_closure"), {
            llvm::ConstantExpr::getBitCast(lambda, builder.getPtrTy()),
            builder.getInt8(expr->fn->args.size()),
            _ct.createConstStr(expr->fn->name),
            builder.getInt32(expr->freevars.size())
        },
        "closure"
    ));

    // The env comes back zeroed
    // Freevars are gathered after switching to the enclosing function
    for(int i = 0; i < expr->freevars.size(); i++){
        auto& freevar = expr->freevars[i];
        // Freevars are on the stack so a plain load is fine
        auto val = builder.CreateLoad(_tyhelp.getESLValType(), variables.at(freevar.first->uuid));
        closure.env(i).store(val);
        _bridge.call("gc_write_barrier", { val });
        // Removes the freevars uuid from the variable pool since compilation for this function is done and this won't be used again
        variables.erase(freevar.second->uuid);
    }
    return closure.to_val();
}

llvm::Value* Compiler::visitFuncDecl(CFG::FuncDecl* stmt) {
    inProgressFuncs.emplace(startFuncDef(stmt->fn->name, stmt->fn->fnTy, stmt->dbgInfo.name));

    declareFuncArgs(stmt->fn->args);

    for(auto s : stmt->fn->block.stmts)
        s->codegen(this); // Codegen of statements returns nullptr, so we can safely discard it

    // Enclosing function become the active one, the function that was just compiled is stored in fn
    auto fn = inProgressFuncs.top().fn;
    inProgressFuncs.pop();
    debugEmitter.popScope(builder, stmt->dbgInfo.keyword);

    // Set insertion point to the end of the enclosing function
    builder.SetInsertPoint(&inProgressFuncs.top().fn->back());
    // Every function is converted to a closure(even if it has 0 freevars) for ease of use when calling
    // Since this is a global function declaration number of freevars is always going to be 0
    auto typeErasedFn = llvm::ConstantExpr::getBitCast(fn, builder.getPtrTy());
    llvm::Constant* fnC = RtClosure::const_build(_bridge, stmt->fn->args.size(), 0, typeErasedFn,
                                                 _ct.createConstStr(stmt->fn->name));

    llvm::Constant* fnLoc = _ct.storeConstObj(fnC);
    auto gv = (llvm::dyn_cast<llvm::GlobalVariable>(variables.at(stmt->globalVarUuid)));
    gv->setInitializer(_ct.constObjToVal(fnLoc, RtClosure::tag));

    return nullptr; // Stmts return nullptr on codegen
}

llvm::Value* Compiler::visitExprStmt(CFG::ExprStmt* stmt) {
    stmt->expr->codegen(this);
    return nullptr;
}

llvm::Value* Compiler::visitReturnStmt(CFG::ReturnStmt* stmt) {
    debugEmitter.emitNewLocation(builder, stmt->dbgInfo.keyword);
    builder.CreateRet(stmt->expr->codegen(this));
    return nullptr; // Stmts return nullptr on codegen
}
llvm::Value* Compiler::visitUncondJump(CFG::UncondJump* stmt) {
    debugEmitter.emitNewLocation(builder, stmt->dbgInfo.keyword);
    switch(stmt->jmpType){
        case CFG::JumpType::BREAK: builder.CreateBr(breakJumpDest.top()); break;
        case CFG::JumpType::CONTINUE: builder.CreateBr(continueJumpDest.top()); break;
        case CFG::JumpType::ADVANCE: builder.CreateBr(advanceJumpDest.top()); break;
        default: __builtin_unreachable();
    }
    return nullptr; // Stmts return nullptr on codegen
}

llvm::Value* Compiler::visitIfStmt(CFG::IfStmt* stmt) {
    auto condtmp = stmt->cond->codegen(this);
    llvm::Value* cond = codegenTruthy(condtmp, stmt->cond->exprType);

    create_if(cond,
        [&]() {
            codegenBlock(stmt->thenBlock);
        },
        [&]() {
            codegenBlock(stmt->elseBlock);
        }
    );
    return nullptr; // Stmts return nullptr on codegen
}
llvm::Value* Compiler::visitWhileStmt(CFG::WhileStmt* stmt) {
    llvm::Function* F = builder.GetInsertBlock()->getParent();

    llvm::BasicBlock* headerBB = llvm::BasicBlock::Create(*ctx, "while.header", F);
    llvm::BasicBlock* loopBB = llvm::BasicBlock::Create(*ctx, "while.loop");
    llvm::BasicBlock* mergeBB = llvm::BasicBlock::Create(*ctx, "while.merge");
    // End of the body and target of continue, so a for loop's step runs on both paths
    llvm::BasicBlock* latchBB = llvm::BasicBlock::Create(*ctx, "while.latch");

    continueJumpDest.push(latchBB);
    breakJumpDest.push(mergeBB);
    builder.CreateBr(headerBB);
    builder.SetInsertPoint(headerBB);
    // stmt->cond might be null if the for statement that got transformed into while stmt didn't have a condition
    llvm::Value* cond = builder.getInt1(true);
    if(stmt->cond) cond = codegenTruthy(stmt->cond->codegen(this), stmt->cond->exprType);
    builder.CreateCondBr(cond, loopBB, mergeBB);

    // Loop body
    F->insert(F->end(), loopBB);
    builder.SetInsertPoint(loopBB);
    codegenBlock(stmt->loopBody);
    if(!stmt->loopBody.terminates) builder.CreateBr(latchBB);

    F->insert(F->end(), latchBB);
    builder.SetInsertPoint(latchBB);
    // As the name suggests, this is eval-ed after the main body of the loop is ran
    if(stmt->afterLoopExpr) stmt->afterLoopExpr->codegen(this);
    builder.CreateBr(headerBB);

    F->insert(F->end(), mergeBB);
    // Sets the builder up to emit code after the while stmt
    builder.SetInsertPoint(mergeBB);
    // Pop destinations so that any break/continue for an outer loop works correctly
    continueJumpDest.pop();
    breakJumpDest.pop();

    return nullptr; // Stmts return nullptr on codegen
}
llvm::Value* Compiler::visitSwitchStmt(CFG::SwitchStmt* stmt) {
    // Switch directly compares Int64 contents to determine equality, this should work for most ints represented as doubles(i hope)
    auto compVal = _tyhelp.ESLValTo(stmt->cond->codegen(this), builder.getInt64Ty());
    llvm::Function *F = builder.GetInsertBlock()->getParent();
    // Have to create the basic blocks before codegening because of advance stmt
    vector<llvm::BasicBlock *> blocks = createNCaseBlocks(stmt->cases.size());
    llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(*ctx, "switch.merge");
    llvm::BasicBlock* defaultDest = stmt->defaultCaseBlockNum == -1 ? mergeBB : blocks[stmt->defaultCaseBlockNum];

    // If this switch doesn't contain strings as case constants it can be optimized
    if(!stmt->containsStrings){
        auto inst = builder.CreateSwitch(compVal, defaultDest);
        for(auto constant : stmt->constants)
            inst->addCase(createSwitchConstantInt(constant.first), blocks[constant.second]);
    }
    else {
        llvm::Value *BBIdx = createSeqCmp(compVal, stmt->constants);
        auto inst = builder.CreateSwitch(BBIdx, defaultDest);
        for (int i = 0; i < blocks.size(); i++)
            inst->addCase(builder.getInt32(i), blocks[i]);
    }

    // Sets the destination blocks for break stmts
    breakJumpDest.push(mergeBB);

    for(int i = 0; i < stmt->cases.size(); i++){
        // First push the next block(or merge block) as the advance jump destination
        advanceJumpDest.push(i+1 < blocks.size() ? blocks[i+1] : mergeBB);

        F->insert(F->end(), blocks[i]);
        builder.SetInsertPoint(blocks[i]);

        debugEmitter.emitNewLocation(builder, stmt->dbgInfo.cases[i]);
        codegenBlock(stmt->cases[i]);
        if(!stmt->cases[i].terminates)
            builder.CreateBr(mergeBB);
        advanceJumpDest.pop();
    }
    F->insert(F->end(), mergeBB);
    builder.SetInsertPoint(mergeBB);
    breakJumpDest.pop();
    return nullptr; // Stmts return nullptr on codegen
}

llvm::Value* Compiler::visitClassDecl(CFG::ClassDecl* stmt) {
    auto name = _ct.createConstStr(stmt->fullName);
    auto fieldsLen = stmt->classType->fields.size();
    auto methodsLen = stmt->classType->methods.size();
    // Generates functions to call when type of instance is not known at compile time to get the index into the field/method array
    auto fieldsFunc = createStrToIdxFunc(stmt->classType, false);
    auto methodsFunc = createStrToIdxFunc(stmt->classType, true);
    // Result of a dfs done on the class graph
    auto [hierarchyStart, hierarchyEnd] = _tyhelp.class_hierarchy(stmt->fullName);

    vector<llvm::Constant*> methods(stmt->classType->methods.size());
    // Copy all methods of parent class, these can then be (possibly) overriden
    if(classes.contains(stmt->parentClassName)){
        int i = 0;
        for(llvm::Constant* parentMethod : classes[stmt->parentClassName].methodArr){
            methods[i++] = parentMethod;
        }
    }
    // The closure goes through a class check on `this`, callers that know the class call methodFn directly
    fastMap<string, llvm::Function*> checkedFns;
    for(auto& [mName, method] : stmt->methods){
        llvm::Function* methodFn = declareFunction(method.first.code->fnTy);
        methodFn->setName(stmt->fullName + mName);
        auto checked = llvm::Function::Create(methodFn->getFunctionType(), llvm::Function::PrivateLinkage,
                                              methodFn->getName() + ".checked", curModule.get());
        checkedFns[mName] = checked;
        // Creates an ObjClosure associated with this method
        methods[method.second] = _ct.createMethodObj(method.first.code->name, method.first.code->args.size(), checked);
    }
    // comp_class has no gc header: it is emitted by the compiler and never allocated at runtime.
    // const_build appends the method array and owns the tail padding that keeps it 16 byte aligned.
    llvm::Constant* obj = CompClass::const_build(_bridge, methodsLen, fieldsLen, hierarchyStart,
        hierarchyEnd, name, methodsFunc, fieldsFunc, methods);
    llvm::GlobalVariable* klass = new llvm::GlobalVariable(*curModule, obj->getType(), false,
                                                           llvm::GlobalVariable::PrivateLinkage, obj);
    // The method array is tagged as an object, so the class has to start 16 byte aligned
    klass->setAlignment(llvm::Align(16));
    // ArrayRef can't be taken out into its own thing because it causes a segfault for some reason
    llvm::Constant* methodArrPtr = llvm::ConstantExpr::getInBoundsGetElementPtr(obj->getType(), klass,
        llvm::ArrayRef<llvm::Constant*>({builder.getInt32(0), builder.getInt32(1)}));
    // Associates a full class name with the class object and its field template
    classes[stmt->fullName] = Class(klass, _inst_builder.createFieldTemplate(stmt->fields.size()),
        stmt->classType, methods, methodArrPtr);

    for(auto& [mName, method] : stmt->methods)
        codegenMethod(stmt->fullName, method.first, checkedFns[mName], builder.getInt32(hierarchyStart),
                      builder.getInt32(hierarchyEnd));
    return nullptr; // Stmts return nullptr on codegen
}

llvm::Value* Compiler::visitInstGet(CFG::InstGet* expr) {
    auto inst = expr->instance->codegen(this);
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.field);
    if(exprIsComplexType(expr->instance, types::TypeFlag::INSTANCE)) {
        auto &klass = classes[std::reinterpret_pointer_cast<types::InstanceType>(expr->instance->exprType)->klass->name];
        return _inst_builder.optimizeInstGet({ inst, expr->field, *klass.ty }, klass.methodArrPtr);
    }
    return _inst_builder.instGetUnoptimized({ inst, expr->field });
}
llvm::Value* Compiler::visitInstSet(CFG::InstSet* expr) {
    auto inst = expr->instance->codegen(this);
    debugEmitter.emitNewLocation(builder, expr->dbgInfo.field);
    llvm::Value* fieldPtr = nullptr;
    if(exprIsComplexType(expr->instance, types::TypeFlag::INSTANCE)) {
        auto &klass = classes[std::reinterpret_pointer_cast<types::InstanceType>(expr->instance->exprType)->klass->name];
        fieldPtr = _inst_builder.getOptInstFieldPtr({ inst, expr->field, *klass.ty });
    }else
        fieldPtr = _inst_builder.getUnoptInstFieldPtr({ inst, expr->field });
    auto val = expr->toStore->codegen(this);

    if(expr->operationType == CFG::SetType::SET){
        bool nonRef = never_ref(expr->toStore->exprType);
        store_val(_bridge, fieldPtr, val, nonRef);
        if(!nonRef)
            builder.CreateCall(safeGetFunc("gc_write_barrier"), { val });
        return val;
    }
    if(expr->operationType == CFG::SetType::ADD_SET){
        // Special case because of strings
        auto storedVal = _bridge.call("gc_read_val", { fieldPtr });
        val = codegenBinaryAdd(storedVal, val, expr->dbgInfo.op, nullptr, expr->toStore->exprType);
        // Adding a number can only give a number
        bool num = exprIsType(expr->toStore, types::getBasicType(types::TypeFlag::NUMBER));
        store_val(_bridge, fieldPtr, val, num);
        if(!num)
            builder.CreateCall(safeGetFunc("gc_write_barrier"), { val });
        return val;
    }
    auto storedField = _bridge.call("gc_read_val", { fieldPtr });
    if(!exprIsType(expr->toStore, types::getBasicType(types::TypeFlag::NUMBER))) {
        string err = fmt::format("Operator '{}' expects numbers, field '{}' is '{}', rhs is '{}'.",
                                 expr->dbgInfo.op.getLexeme(), expr->field, "{}", "{}");
        _rt.createTypeCheckBinary(err, storedField, val, TypeHelper::getNumberTypeMasks());
    }else{
        string err = fmt::format("Operator '{}' expects numbers, field '{}' is '{}'.", expr->dbgInfo.op.getLexeme(), expr->field, "{}");
        _rt.createTypeCheckUnary(err, storedField, TypeHelper::getNumberTypeMasks());
    }

    // The other compound operators always produce a number
    val = _tyhelp.CastToESLVal(decoupleSetOperation(storedField, val, expr->operationType, expr->dbgInfo.op));
    store_val(_bridge, fieldPtr, val, true);
    return val;
}

llvm::Value* Compiler::visitScopeBlock(CFG::ScopeEdge* stmt) {
    // Erases local variables which will no longer be used, done to keep memory usage at least somewhat reasonable
    for(auto uuid : stmt->toPop)
        variables.erase(uuid);
    // TODO: very hacky, but macroExpander creates synthetic scopes that shouldn't be a part of debug info
    if(stmt->location.isSynthetic) return nullptr;
    if(stmt->edgeType == CFG::ScopeEdgeType::START) debugEmitter.addScope(builder, stmt->location);
    else debugEmitter.popScope(builder, stmt->location);
    return nullptr; // Stmts return nullptr on codegen
}

void Compiler::setupModule(const llvm::DataLayout& DL){
    curModule->addModuleFlag(llvm::Module::Warning, "Debug Info Version",
                             llvm::DEBUG_METADATA_VERSION);
    auto targetTriple = llvm::sys::getDefaultTargetTriple();
    curModule->setDataLayout(DL);
    curModule->setTargetTriple(llvm::Triple(targetTriple));
}

llvm::Function* Compiler::declareFunction(const std::shared_ptr<types::FunctionType> fnType){
    // First argument is always the thread data ptr
    vector<llvm::Type*> params {};
    // Second argument is always the closure structure
    for(int i = 0; i < fnType->argCount + 1; i++) params.push_back(_tyhelp.getESLValType());
    llvm::FunctionType* fty = llvm::FunctionType::get(_tyhelp.getESLValType(), params, false);
    auto tmp = llvm::Function::Create(fty, llvm::Function::PrivateLinkage, "thunk", curModule.get());
    _tyhelp.set_fn_attrs(tmp);
    tmp->setGC("statepoint-example");
    // Creates a connection between function types and functions
    _tyhelp.add_fn_mapping(fnType, tmp);
    return tmp;
}

void Compiler::createMainEntrypoint(string entrypointName){
    // Create internal entrypoint function, takes in the thread data ptr
    llvm::FunctionType* entryFT = llvm::FunctionType::get(builder.getVoidTy(),false);
    auto entryFn = llvm::Function::Create(entryFT, llvm::Function::PrivateLinkage, "entrypoint", curModule.get());
    _tyhelp.set_fn_attrs(entryFn);
    entryFn->setGC("statepoint-example");
    entryFn->addFnAttr(llvm::Attribute::AttrKind::NoInline);
    debugEmitter.addMainFunc(entryFn);
    // Create the runtime entrypoint that calls the internal entrypoint
    llvm::FunctionType* FT = llvm::FunctionType::get(builder.getInt32Ty(),{builder.getInt32Ty(), builder.getPtrTy()}, false);
    auto tmpfn = llvm::Function::Create(FT, llvm::Function::ExternalLinkage, entrypointName, curModule.get());
    _tyhelp.set_fn_attrs(tmpfn);
    tmpfn->setGC("statepoint-example");

    llvm::BasicBlock* BB = llvm::BasicBlock::Create(*ctx, "entry", tmpfn);
    builder.SetInsertPoint(BB);

    builder.CreateCall(entryFn);
    builder.CreateCall(safeGetFunc("exit"), builder.getInt32(0));
    builder.CreateRet(builder.getInt32(0));
    llvm::verifyFunction(*tmpfn);

    // Setup to start writing to internal entrypoint
    entryFn->setGC("statepoint-example");
    BB = llvm::BasicBlock::Create(*ctx, "entry", entryFn);
    builder.SetInsertPoint(BB);
    inProgressFuncs.emplace(entryFn);
}

void Compiler::pastAllocas(std::function<void(llvm::IRBuilder<>&)> func) {
    llvm::IRBuilder<> tempBuilder(*ctx);
    tempBuilder.SetInsertPointPastAllocas(inProgressFuncs.top().fn);
    func(tempBuilder);
}

#pragma region helpers

// Compile time type checking
bool Compiler::exprIsType(const typedExprPtr expr, const types::tyPtr ty){
    return types::types_equal(expr->exprType, ty);
}
bool Compiler::exprIsType(const typedExprPtr expr1, const typedExprPtr expr2, const types::tyPtr ty) {
    return exprIsType(expr1, ty) && exprIsType(expr2, ty);
}
bool Compiler::exprIsComplexType(const typedExprPtr expr, const types::TypeFlag flag){
    return expr->exprType->type == flag;
}


// Runtime type checking


void Compiler::create_if(llvm::Value* cond, std::function<void()> then, std::function<void()> _else) {
    llvm::Function *F = builder.GetInsertBlock()->getParent();
    llvm::BasicBlock *thenBB = llvm::BasicBlock::Create(*ctx, "then", F);
    llvm::BasicBlock *elseBB = llvm::BasicBlock::Create(*ctx, "else");
    llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(*ctx, "merge");
    builder.CreateCondBr(cond, thenBB, elseBB);
    builder.SetInsertPoint(thenBB);
    then();
    if (builder.GetInsertBlock()->empty() || !builder.GetInsertBlock()->back().isTerminator()) builder.CreateBr(mergeBB);

    F->insert(F->end(), elseBB);
    builder.SetInsertPoint(elseBB);
    _else();
    if (builder.GetInsertBlock()->empty() || !builder.GetInsertBlock()->back().isTerminator()) builder.CreateBr(mergeBB);
    F->insert(F->end(), mergeBB);
    builder.SetInsertPoint(mergeBB);
}

// Codegen functions
llvm::Value* Compiler::codegenBinaryAdd(llvm::Value* lhs, llvm::Value* rhs, Token op, types::tyPtr lhsTy, types::tyPtr rhsTy){
    debugEmitter.emitNewLocation(builder, op);
    auto is = [](const types::tyPtr& ty, types::TypeFlag flag) { return ty && ty->type == flag; };
    bool lnum = is(lhsTy, types::TypeFlag::NUMBER), rnum = is(rhsTy, types::TypeFlag::NUMBER);
    bool lstr = is(lhsTy, types::TypeFlag::STRING), rstr = is(rhsTy, types::TypeFlag::STRING);
    // One side known to be a number or a string decides the addition, the other side then only needs a check
    if(lnum || rnum || lstr || rstr){
        bool num = lnum || rnum;
        bool checkLhs = num ? !lnum : !lstr, checkRhs = num ? !rnum : !rstr;
        if(checkLhs || checkRhs)
            _rt.createTypeCheckBinary("Addition expects numbers or strings, got '{}' and '{}'.", lhs, rhs,
                num ? TypeHelper::getNumberTypeMasks() : obj_type_masks(object::rt_type::STRING), checkLhs, checkRhs);
        if(!num) return builder.CreateCall(safeGetFunc("str_add"), {lhs, rhs});
        auto castlhs = _tyhelp.ESLValTo(lhs, builder.getDoubleTy());
        auto castrhs = _tyhelp.ESLValTo(rhs, builder.getDoubleTy());
        return _tyhelp.CastToESLVal(builder.CreateFAdd(castlhs, castrhs, "addtmp"));
    }
    // If both are a number go to addNum, if not try adding as string
    auto phi = llvm::PHINode::Create(_tyhelp.getESLValType(), 2);

    // Call isNum on both values and && the results
    auto isnum = safeGetFunc("is_num");
    auto c1 = builder.CreateCall(isnum, lhs);
    auto c2 = builder.CreateCall(isnum, rhs);
    create_if(builder.CreateAnd(c1, c2),
        [&]() {
            auto castlhs = _tyhelp.ESLValTo(lhs, builder.getDoubleTy());
            auto castrhs = _tyhelp.ESLValTo(rhs, builder.getDoubleTy());
            auto numAddRes = _tyhelp.CastToESLVal(builder.CreateFAdd(castlhs, castrhs, "addtmp"));
            phi->addIncoming(numAddRes, builder.GetInsertBlock());
        },
        [&]() {
            _rt.createTypeCheckBinary("Addition expects numbers or strings, got '{}' and '{}'.", lhs, rhs,
                          obj_type_masks(object::rt_type::STRING));
            auto stringAddRes = builder.CreateCall(safeGetFunc("str_add"), {lhs, rhs,});
            phi->addIncoming(stringAddRes, builder.GetInsertBlock());
        }
    );
    return builder.Insert(phi);
}
llvm::Value* Compiler::codegenTruthy(llvm::Value* val, const types::tyPtr& ty){
    switch(ty->type){
        case types::TypeFlag::BOOL: return builder.CreateCall(safeGetFunc("decode_bool"), val);
        case types::TypeFlag::NIL: return builder.getFalse();
        case types::TypeFlag::ANY:
        case types::TypeFlag::UNKNOWN: return builder.CreateCall(safeGetFunc("is_truthy"), val);
        // Numbers, strings and objects are always truthy
        default: return builder.getTrue();
    }
}
llvm::Value* Compiler::codegenLogicOps(const typedExprPtr expr1, const typedExprPtr expr2, const CFG::ComparisonOp op){
    auto phi = llvm::PHINode::Create(builder.getInt1Ty(), 2);

    llvm::Value* lhs = codegenTruthy(expr1->codegen(this), expr1->exprType);
    create_if(op == CFG::ComparisonOp::OR ? builder.CreateNot(lhs) : lhs,
        [&]() {
            llvm::Value* rhs = codegenTruthy(expr2->codegen(this), expr2->exprType);
            // For both operators, if control flow is coming from evalRhsBB rhs becomes the value of the entire expression
            phi->addIncoming(rhs, builder.GetInsertBlock());
        },
        [&]() {
            phi->addIncoming(builder.getInt1(op == CFG::ComparisonOp::OR ? true : false), builder.GetInsertBlock());
        }
    );

    // If we're coming from the originalBB and the operator is 'or' it means that lhs is true, and thus the entire expression is true
    // For 'and' it's the opposite, if lhs is false, then the entire expression is false
    builder.Insert(phi);
    return builder.CreateCall(safeGetFunc("encode_bool"), phi);
}
llvm::Value* Compiler::codegenCmp(const typedExprPtr expr1, const typedExprPtr expr2, const bool neg){
    llvm::Value* lhs = expr1->codegen(this);
    llvm::Value* rhs = expr2->codegen(this);
    // Numbers have to be compared using fcmp for rounding reasons,
    // other value types are compared as 64 bit ints since every object is unique(strings are interned)

    // Optimizations if types are known, no need to do runtime checks
    const auto numTy = types::getBasicType(types::TypeFlag::NUMBER);
    const auto stringTy = types::getBasicType(types::TypeFlag::STRING);
    // Anything that isn't a number is a NaN when read as a double, so one side known to be a number makes
    // fcmp exact. une, so that NaN != NaN like on the generic path
    if(exprIsType(expr1, numTy) || exprIsType(expr2, numTy)){
        lhs = _tyhelp.ESLValTo(lhs, builder.getDoubleTy());
        rhs = _tyhelp.ESLValTo(rhs, builder.getDoubleTy());

        auto val = neg ? builder.CreateFCmpUNE(lhs, rhs, "fcmp.une") : builder.CreateFCmpOEQ(lhs, rhs, "fcmp.oeq");
        return builder.CreateCall(safeGetFunc("encode_bool"), val);
    }
    // str_cmp answers equality, so != flips it
    auto strCmp = [&]() -> llvm::Value* {
        llvm::Value* res = builder.CreateCall(safeGetFunc("str_cmp"), {lhs, rhs});
        if(!neg) return res;
        return _tyhelp.CastToESLVal(builder.CreateXor(_tyhelp.ESLValTo(res, builder.getInt64Ty()), mask_type_true));
    };
    if(exprIsType(expr1, expr2, stringTy)) return strCmp();
    // Only another string can equal a string
    if(exprIsType(expr1, stringTy) || exprIsType(expr2, stringTy)){
        auto other = exprIsType(expr1, stringTy) ? rhs : lhs;
        auto phi = llvm::PHINode::Create(_tyhelp.getESLValType(), 2);
        create_if(builder.CreateCall(safeGetFunc("is_rt_type"), {other, builder.getInt8(+object::rt_type::STRING)}),
            [&]() {
                llvm::Value* res = strCmp();
                phi->addIncoming(res, builder.GetInsertBlock());
            },
            [&]() {
                phi->addIncoming(
                    _tyhelp.CastToESLVal(builder.getInt64(neg ? mask_signature_true : mask_signature_false)),
                    builder.GetInsertBlock()
                );
            }
        );
        return builder.Insert(phi);
    }
    // Values of these types are equal exactly when their bits are, whatever the other side holds
    auto byBits = [](const types::tyPtr& ty) {
        return ty->type != types::TypeFlag::NUMBER && ty->type != types::TypeFlag::STRING &&
               ty->type != types::TypeFlag::ANY && ty->type != types::TypeFlag::UNKNOWN;
    };
    if(byBits(expr1->exprType) || byBits(expr2->exprType)){
        auto val = neg ? builder.CreateICmpNE(lhs, rhs, "icmpne") : builder.CreateICmpEQ(lhs, rhs, "icmp.eq");
        return builder.CreateCall(safeGetFunc("encode_bool"), val);
    }

    // If both values are numbers, use the floating comparison, if there is type mismatch/values are of some other type use icmp
    auto isnum = safeGetFunc("is_num");
    auto c1 = builder.CreateCall(isnum, lhs);
    auto c2 = builder.CreateCall(isnum, rhs);

    llvm::Value* icmptmp = builder.CreateICmpEQ(lhs, rhs, "icmp.tmp");
    llvm::Value* fcmptmp = builder.CreateFCmpOEQ(_tyhelp.ESLValTo(lhs, builder.getDoubleTy()),
        _tyhelp.ESLValTo(rhs, builder.getDoubleTy()), "fcmp.tmp");
    if(neg){
        icmptmp = builder.CreateNot(icmptmp, "icmp.neg.tmp");
        fcmptmp = builder.CreateNot(fcmptmp, "fcmp.neg.tmp");
    }
    // To reduce branching on a common operation, select instruction is used
    auto sel = builder.CreateSelect(builder.CreateAnd(c1, c2), fcmptmp, icmptmp);
    llvm::Value* cmpRes = builder.CreateCall(safeGetFunc("encode_bool"), sel);

    // Strings need to be compared using strcmp because some of them are not interned
    auto phi = llvm::PHINode::Create(_tyhelp.getESLValType(), 2);
    auto sc1 = builder.CreateCall(safeGetFunc("is_rt_type"), {lhs, builder.getInt8(+object::rt_type::STRING)});
    auto sc2 = builder.CreateCall(safeGetFunc("is_rt_type"), {rhs, builder.getInt8(+object::rt_type::STRING)});

    create_if(builder.CreateAnd(sc1, sc2),
        [&]() {
            llvm::Value* strCmpRes = strCmp();
            phi->addIncoming(strCmpRes, builder.GetInsertBlock());
        },
        [&]() {
            phi->addIncoming(cmpRes, builder.GetInsertBlock());
        }
    );
    return builder.Insert(phi);
}
llvm::Value* Compiler::codegenNeg(llvm::Value* rhs, const types::tyPtr type, CFG::UnaryOp op, Token dbg){
    // If rhs is known to be a number, no need for the type check
    if(type != types::getBasicType(types::TypeFlag::NUMBER)){
        string err = fmt::format("Operator '{}' expects a number, got '{}'.", dbg.getLexeme(), "{}");
        _rt.createTypeCheckUnary(err, rhs, TypeHelper::getNumberTypeMasks());
    }
    // For binary negation, the casting is as follows Value -> double -> int64 -> double -> Value
    if(op == CFG::UnaryOp::BIN_NEG){
        // Cast value to double, then convert to signed 64bit integer and negate
        auto tmp = _tyhelp.ESLValTo(rhs, builder.getDoubleTy());
        auto negated = builder.CreateNot(builder.CreateFPToSI(tmp, builder.getInt64Ty()),"bin.neg.tmp");
        // Cast back to double and then to 64bit int
        auto castToDouble = builder.CreateSIToFP(negated, llvm::Type::getDoubleTy(*ctx));
        return _tyhelp.CastToESLVal(castToDouble);
    }
    auto tmp = _tyhelp.ESLValTo(rhs, builder.getDoubleTy());
    return _tyhelp.CastToESLVal(builder.CreateFNeg(tmp, "fneg.tmp"));
}
void Compiler::codegenBlock(const CFG::Block& block){
    for(auto stmt : block.stmts){
        stmt->codegen(this);
    }
}
llvm::Value * Compiler::codegenIncrement(const CFG::UnaryOp op, const typedExprPtr expr, const Token dbg) {
    // No array/hashmap field access because it's too complicated
    if(expr->type == CFG::NodeType::VAR_READ)
        return codegenVarIncrement(op, std::reinterpret_pointer_cast<CFG::VarRead>(expr), dbg);

    if(expr->type == CFG::NodeType::INST_GET)
        return codegenInstIncrement(op, std::reinterpret_pointer_cast<CFG::InstGet>(expr), dbg);

    // TODO: error
    errHandler.reportUnrecoverableError("Unreachable code reached during compilation.");
    return nullptr;
}
// Reuses var read and var store
llvm::Value * Compiler::codegenVarIncrement(const CFG::UnaryOp op, const std::shared_ptr<CFG::VarRead> expr, Token dbg) {
    llvm::Value* val = codegenVarRead(expr->varPtr);
    debugEmitter.emitNewLocation(builder, dbg);
    // Right now we can only increment numbers, maybe change this when adding iterators?
    if(!exprIsType(expr, types::getBasicType(types::TypeFlag::NUMBER))){
        string err = fmt::format("Operator '{}' expects a number, but got '{}'.", dbg.getLexeme(), "{}");
        _rt.createTypeCheckUnary(err, val, TypeHelper::getNumberTypeMasks());
    }
    llvm::Value* res = _tyhelp.ESLValTo(val, builder.getDoubleTy());

    if(op == CFG::UnaryOp::INC_POST) res = builder.CreateFAdd(res, llvm::ConstantFP::get(builder.getDoubleTy(), 1.));
    else res = builder.CreateFSub(res, llvm::ConstantFP::get(builder.getDoubleTy(), 1.));
    res = _tyhelp.CastToESLVal(res);
    codegenVarStore(expr->varPtr, res, true);
    return val;
}
llvm::Value * Compiler::codegenInstIncrement(const CFG::UnaryOp op, const std::shared_ptr<CFG::InstGet> expr, Token dbg) {
    auto inst = expr->instance->codegen(this);

    llvm::Value* fieldPtr = nullptr;
    // If type of instance if known optimize getting pointer to field
    if(exprIsComplexType(expr->instance, types::TypeFlag::INSTANCE)) {
        auto &klass = classes[std::reinterpret_pointer_cast<types::InstanceType>(expr->instance->exprType)->klass->name];
        fieldPtr = _inst_builder.getOptInstFieldPtr({ inst, expr->field, *klass.ty});
    }else{
        fieldPtr = _inst_builder.getUnoptInstFieldPtr({ inst, expr->field });
    }
    llvm::Value* storedField = _bridge.call("gc_read_val", { fieldPtr });
    // Set debug to operator after getting field for more correct error messages
    debugEmitter.emitNewLocation(builder, dbg);
    string err = fmt::format("Operator '{}' expects a number, field '{}' is '{}'.", dbg.getLexeme(), expr->field, "{}");
    _rt.createTypeCheckUnary(err, storedField, TypeHelper::getNumberTypeMasks());

    llvm::Value* res = _tyhelp.ESLValTo(storedField, builder.getDoubleTy());
    if(op == CFG::UnaryOp::INC_POST) res = builder.CreateFAdd(res, llvm::ConstantFP::get(builder.getDoubleTy(), 1.));
    else res = builder.CreateFSub(res, llvm::ConstantFP::get(builder.getDoubleTy(), 1.));

    res = _tyhelp.CastToESLVal(res);
    store_val(_bridge, fieldPtr, res, true);
    return storedField;
}

// Function codegen helpers
llvm::Function* Compiler::startFuncDef(const string &name, const std::shared_ptr<types::FunctionType> fnTy, Token& loc){
    auto fn = declareFunction(fnTy);
    fn->setName(name);
    debugEmitter.addNewFunc(builder, fn, *fnTy, loc);

    llvm::BasicBlock* BB = llvm::BasicBlock::Create(*ctx, "entry", fn);
    builder.SetInsertPoint(BB);
    return fn;
}
void Compiler::declareFuncArgs(const vector<std::shared_ptr<CFG::VarDecl>>& args){
    // We define the args as locals, when the function is called, the args will be sitting on the stack in order
    // We just assign those positions to each arg
    // First argument is ALWAYS the thread data ptr, and second is obj closure ptr
    int argIndex = 1;
    for (auto var : args) {
        llvm::Value* varPtr;
        // Don't need to use temp builder when creating alloca since this happens in the first basicblock of the function
        // Since closures capture by value we can make everything a stack variable
        varPtr = builder.CreateAlloca(_tyhelp.getESLValType(), nullptr, var->dbgInfo.varName.getLexeme());
        builder.CreateStore(inProgressFuncs.top().fn->getArg(argIndex++), varPtr);
        debugEmitter.addLocalVarDecl(builder, varPtr, var->dbgInfo.varName, true, argIndex);
        // Insert the argument into the pool of variables
        variables.insert_or_assign(var->uuid, varPtr);
    }
}

llvm::Value* Compiler::decoupleSetOperation(llvm::Value* storedVal, llvm::Value* newVal, CFG::SetType opTy, Token dbg){
    auto num1 = _tyhelp.ESLValTo(storedVal, builder.getDoubleTy());
    auto num2 = _tyhelp.ESLValTo(newVal, builder.getDoubleTy());
    switch(opTy){
        case CFG::SetType::ADD_SET:
        case CFG::SetType::INC_POST:
            return builder.CreateFAdd(num1, num2);
        case CFG::SetType::SUB_SET:
        case CFG::SetType::DEC_POST:
            return builder.CreateFSub(num1, num2);
        case CFG::SetType::MUL_SET:
            return builder.CreateFMul(num1, num2);
        case CFG::SetType::DIV_SET:
            return builder.CreateFDiv(num1, num2);
        case CFG::SetType::REM_SET:
            return builder.CreateFRem(num1, num2);
        case CFG::SetType::AND_SET:
            num1 = builder.CreateFPToUI(num1, builder.getInt64Ty());
            num2 = builder.CreateFPToUI(num2, builder.getInt64Ty());
            return builder.CreateUIToFP(builder.CreateAnd(num1, num2), builder.getDoubleTy());
        case CFG::SetType::OR_SET:
            num1 = builder.CreateFPToUI(num1, builder.getInt64Ty());
            num2 = builder.CreateFPToUI(num2, builder.getInt64Ty());
            return builder.CreateUIToFP(builder.CreateOr(num1, num2), builder.getDoubleTy());
        case CFG::SetType::XOR_SET:
            num1 = builder.CreateFPToUI(num1, builder.getInt64Ty());
            num2 = builder.CreateFPToUI(num2, builder.getInt64Ty());
            return builder.CreateUIToFP(builder.CreateXor(num1, num2), builder.getDoubleTy());
        default: __builtin_unreachable();
    }
    // This will never be hit
}

llvm::Value* Compiler::getArrElement(llvm::Value* arr, llvm::Value* field, bool opt, Token dbg){
    if(!opt) _rt.createTypeCheckUnary("Array accessor must be a number, got '{}'.", field, TypeHelper::getNumberTypeMasks());
    // Check the index first because we need the untagged version of the index for error reporting
    _rt.createArrBoundsCheck("Index {} outside of array range, array size is {}.", arr, field);
    field = _tyhelp.ESLValTo(field, builder.getDoubleTy());
    field = builder.CreateFPToSI(field, builder.getInt64Ty());


    return _bridge.arr(arr).storage().data(field).load();
}

llvm::Value* Compiler::getMapElement(llvm::Value* map, llvm::Value* field, bool opt, Token dbg){
    if(!opt) _rt.createTypeCheckUnary("Map accessor must be a string, got '{}'.", field,
                                  obj_type_masks(object::rt_type::STRING));

    map = builder.CreateCall(safeGetFunc("decode_obj"), map);
    field = builder.CreateCall(safeGetFunc("decode_obj"), field);
    return builder.CreateCall(safeGetFunc("hashmap_get"), {map, field}, "map.elem");
}

// arr_write_barrier must be emitted after the storage write, and isn't needed for a Value that is never a reference
llvm::Value* Compiler::setArrElement(llvm::Value* arr, llvm::Value* index, llvm::Value* val, bool optIdx, bool optVal,
                                     bool valNonRef, CFG::SetType opTy, Token dbg){
    if(!optIdx) _rt.createTypeCheckUnary("Array accessor must be a number, got '{}'.", index, TypeHelper::getNumberTypeMasks());

    _rt.createArrBoundsCheck("Index {} outside of array range, array size is {}.", arr, index);
    index = _tyhelp.ESLValTo(index, builder.getDoubleTy());
    index = builder.CreateFPToUI(index, builder.getInt64Ty());
    RtArr arrObj = _bridge.arr(arr);
    // Adding a number, or any other compound operator, can only give a number
    bool nonRef = opTy == CFG::SetType::SET ? valNonRef : opTy != CFG::SetType::ADD_SET || optVal;
    field_ref elem = arrObj.storage().data(index, nonRef ? slot_kind::non_ref_val : slot_kind::val);

    if(opTy == CFG::SetType::SET){
        elem.store(val);
        if(!nonRef) builder.CreateCall(safeGetFunc("arr_write_barrier"), {arrObj.ptr(), val});
        return val;
    }
    if(opTy == CFG::SetType::ADD_SET){
        // Special case because of strings
        auto storedVal = elem.load();
        val = codegenBinaryAdd(storedVal, val, dbg, nullptr, optVal ? types::getBasicType(types::TypeFlag::NUMBER) : nullptr);
        elem.store(val);
        if(!nonRef) builder.CreateCall(safeGetFunc("arr_write_barrier"), {arrObj.ptr(), val});
        return val;
    }
    auto storedVal = elem.load();
    if(!optVal) {
        _rt.createTypeCheckBinary("Operator expects numbers, array element is '{}', rhs is '{}'.", storedVal, val, TypeHelper::getNumberTypeMasks());
    }else{
        _rt.createTypeCheckUnary("Operator expects numbers, array element is '{}'.", storedVal, TypeHelper::getNumberTypeMasks());
    }

    val = _tyhelp.CastToESLVal(decoupleSetOperation(storedVal, val, opTy, dbg));
    elem.store(val);
    return opTy == CFG::SetType::INC_POST || opTy == CFG::SetType::DEC_POST ? storedVal : val;
}
llvm::Value* Compiler::setMapElement(llvm::Value* map, llvm::Value* field, llvm::Value* val, bool optIdx, bool optVal,
                                     CFG::SetType opTy, Token dbg){
    if(!optIdx) _rt.createTypeCheckUnary("Map accessor must be a string, got '{}'.", field,
                                  obj_type_masks(object::rt_type::STRING));

    map = builder.CreateCall(safeGetFunc("decode_obj"), map);
    field = builder.CreateCall(safeGetFunc("decode_obj"), field);

    if(opTy == CFG::SetType::SET){
        builder.CreateCall(safeGetFunc("hashmap_set"), {map, field, val});
        return val;
    }
    if(opTy == CFG::SetType::ADD_SET){
        // Special case because of strings
        auto storedVal = builder.CreateCall(safeGetFunc("hashmap_get"), {map, field});
        val = codegenBinaryAdd(storedVal, val, dbg, nullptr, optVal ? types::getBasicType(types::TypeFlag::NUMBER) : nullptr);
        builder.CreateCall(safeGetFunc("hashmap_set"), {map, field, val});
        return val;
    }
    auto storedVal = builder.CreateCall(safeGetFunc("hashmap_get"), {map, field});
    if(!optVal)
        _rt.createTypeCheckBinary("Operator expects numbers, array element is '{}', rhs is '{}'.", storedVal, val, TypeHelper::getNumberTypeMasks());
    else
        _rt.createTypeCheckUnary("Operator expects numbers, array element is '{}'.", storedVal, TypeHelper::getNumberTypeMasks());

    val = _tyhelp.CastToESLVal(decoupleSetOperation(storedVal, val, opTy, dbg));
    builder.CreateCall(safeGetFunc("hashmap_set"), {map, field, val});
    return opTy == CFG::SetType::INC_POST || opTy == CFG::SetType::DEC_POST ? storedVal : val;
}

// Switch stmt stuff
// For everything except strings
llvm::ConstantInt* Compiler::createSwitchConstantInt(std::variant<double, bool, void*, string>& constant){
    switch(constant.index()){
        case 0: return builder.getInt64(*reinterpret_cast<uInt64*>(&get<double>(constant)));
        case 1: return builder.getInt64(get<bool>(constant) ? mask_signature_true : mask_signature_false);
        case 2: return builder.getInt64(mask_signature_null);
        default: errHandler.reportUnrecoverableError("Unreachable code reached during compilation.");

    }
    __builtin_unreachable();
}

vector<llvm::BasicBlock*> Compiler::createNCaseBlocks(int n){
    vector<llvm::BasicBlock*> blocks;
    for(int i = 0; i < n; i++){
        auto caseBB = llvm::BasicBlock::Create(*ctx, fmt::format("case.{}", i));
        blocks.emplace_back(caseBB);
    }
    return blocks;
}

llvm::Value* Compiler::createSeqCmp(llvm::Value* compVal, vector<std::pair<std::variant<double, bool, void*, string>, int>>& constants){
    // Starting index is outside the range of blocks so that if switch executes with it control flow goes to default dest
    llvm::Value* BBIdx = builder.getInt32(-1);
    for(auto c : constants){
        llvm::Value* val = _ct.createConstant(c.first);
        // All constants(constant strings are interned) have a unique representation as I64, so ICmpEQ is sufficient
        // compVal is i64
        llvm::Value* cmp = builder.CreateICmpEQ(compVal, val);
        // If comparison is successful BBIdx becomes the index of the block that the switch needs to jump to
        BBIdx = builder.CreateSelect(cmp, builder.getInt32(c.second), BBIdx);
    }
    return BBIdx;
}

// Class helpers
llvm::Function* Compiler::createStrToIdxFunc(std::shared_ptr<types::ClassType> classType, bool isMethod){
    string fnName = classType->name + (isMethod ? ":methodChoose" : "fieldChoose");
    auto& collection = isMethod ? classType->methods : classType->fields;
    llvm::FunctionType* fty = llvm::FunctionType::get(builder.getInt32Ty(), { _tyhelp.getESLValType() }, false);
    auto fn = llvm::Function::Create(fty, llvm::Function::PrivateLinkage, fnName, curModule.get());

    llvm::BasicBlock* BB = llvm::BasicBlock::Create(*ctx, "entry", fn);
    builder.SetInsertPoint(BB);
    llvm::Value* idx = builder.getInt32(-1);
    for(auto& p : collection){
        auto toCmp = _ct.createESLString(p.first);
        auto cmp = builder.CreateICmpEQ(fn->getArg(0), toCmp);
        idx = builder.CreateSelect(cmp, builder.getInt32(p.second.second), idx);
    }
    builder.CreateRet(idx);

    // Set insertion point to the end of the enclosing function
    builder.SetInsertPoint(&inProgressFuncs.top().fn->back());
    return fn;
}
void Compiler::codegenMethod(string classname, CFG::ClassMethod& method, llvm::Function* checked,
                             llvm::Constant* subClassIdxStart, llvm::Constant* subClassIdxEnd){
    llvm::Function* methodFn = _tyhelp.ty_to_fn(method.code->fnTy);
    inProgressFuncs.emplace(methodFn);
    debugEmitter.addNewFunc(builder, methodFn, *method.code->fnTy, method.dbg.name);
    llvm::BasicBlock* BB = llvm::BasicBlock::Create(*ctx, "entry", inProgressFuncs.top().fn);
    builder.SetInsertPoint(BB);
    declareFuncArgs(method.code->args);

    for(auto s : method.code->block.stmts)
        s->codegen(this); // Codegen of statements returns nullptr, so we can safely discard it

    // Enclosing function become the active one
    inProgressFuncs.pop();
    debugEmitter.popScope(builder, method.dbg.keyword);

    // The entry the method's closure points to: checks `this` and forwards to methodFn
    _tyhelp.set_fn_attrs(checked);
    checked->setGC("statepoint-example");
    debugEmitter.addNewFunc(builder, checked, *method.code->fnTy, method.dbg.name);
    builder.SetInsertPoint(llvm::BasicBlock::Create(*ctx, "entry", checked));
    _rt.createInstClassCheck(fmt::format("Expected instance of class '{}', got '{}'.", classname, "{}"),
                             checked->getArg(1), subClassIdxStart, subClassIdxEnd);
    vector<llvm::Value*> args;
    for(auto& arg : checked->args()) args.push_back(&arg);
    builder.CreateRet(builder.CreateCall(methodFn, args));
    debugEmitter.popScope(builder, method.dbg.keyword);

    // Set insertion point to the end of the enclosing method
    builder.SetInsertPoint(&inProgressFuncs.top().fn->back());
}

// Multithreading
llvm::Function* Compiler::createThreadWrapper(llvm::FunctionType* funcType, int numArgs){
    llvm::FunctionType* fty = llvm::FunctionType::get(builder.getPtrTy(), { builder.getPtrTy() }, false);
    auto fn = llvm::Function::Create(fty, llvm::Function::PrivateLinkage, "threadWrapper", curModule.get());
    fn->addFnAttr("uwtable", "sync");

    llvm::BasicBlock* BB = llvm::BasicBlock::Create(*ctx, "entry", fn);
    builder.SetInsertPoint(BB);
    // thd_init copies the func ptr and args here, into the frame the gc scans from then on
    auto base = builder.CreateAlloca(builder.getInt64Ty(), builder.getInt32(numArgs + 1), "args");
    llvm::Value* frameAddr = builder.CreateIntrinsic(builder.getPtrTy(), llvm::Intrinsic::frameaddress, {builder.getInt32(0)});
    builder.CreateCall(safeGetFunc("thd_init"), { frameAddr, fn->getArg(0), base });

    vector<llvm::Value*>args;
    for(int i = 0; i < numArgs; i++){
        llvm::Value* gep = builder.CreateConstInBoundsGEP1_32(_tyhelp.getESLValType(), base, i + 1);
        args.push_back(builder.CreateLoad(_tyhelp.getESLValType(), gep));
    }
    llvm::Value* funcPtr = builder.CreateLoad(builder.getPtrTy(), base);

    builder.CreateCall(funcType, funcPtr, args);

    builder.CreateCall(safeGetFunc("thd_destruct"));
    builder.CreateRet(llvm::ConstantPointerNull::get(builder.getPtrTy()));

    llvm::verifyFunction(*fn);

    // Set insertion point to the end of the enclosing function
    builder.SetInsertPoint(&inProgressFuncs.top().fn->back());
    return fn;
}

void Compiler::setupThreadCreation(llvm::FunctionCallee callee, vector<llvm::Value*>& args){
    // alloca content: func ptr + args
    llvm::AllocaInst* alloca = builder.CreateAlloca(builder.getInt64Ty(), builder.getInt32(args.size()+1), "args");
    for(int i = 0; i < args.size(); i++){
        llvm::Value* ptr = builder.CreateConstInBoundsGEP1_32(builder.getInt64Ty(), alloca, i+1, fmt::format("{}.arg", i));
        builder.CreateStore(args[i], ptr);
    }
    // Store pointer to func in first slot of alloca
    builder.CreateStore(callee.getCallee(), alloca);
    llvm::Function* wrapper = createThreadWrapper(callee.getFunctionType(), args.size());
    // C++ function that actually calls pthread_create and also does cleanup when a thread dies
    builder.CreateCall(safeGetFunc("create_new_thd"), { wrapper, alloca, builder.getInt64(args.size()+1)});
}

// Misc

llvm::Function* Compiler::safeGetFunc(const string& name){
    return _bridge.fn(name);
}

llvm::Value* Compiler::codegenVarRead(std::shared_ptr<CFG::VarDecl> varPtr){
    switch(varPtr->varType){
        case CFG::VarType::LOCAL:
        case CFG::VarType::FREEVAR: {
            return builder.CreateLoad(_tyhelp.getESLValType(), variables.at(varPtr->uuid), "load.local");
        }
        // A root: the collector reads and rewrites it and other threads store to it
        case CFG::VarType::GLOBAL:
            return _bridge.call("gc_read_val", { variables.at(varPtr->uuid) }, "load.gvar");
        // Never stored to and never registered as a root, it only holds its constant closure
        case CFG::VarType::GLOBAL_FUNC:{
            return builder.CreateLoad(_tyhelp.getESLValType(), variables.at(varPtr->uuid), "load.gvar");
        }
    }
    errHandler.reportUnrecoverableError("Unreachable code reached during compilation.");
    __builtin_unreachable();
}

llvm::Value* Compiler::codegenVarStore(std::shared_ptr<CFG::VarDecl> varPtr, llvm::Value* toStore, bool nonRef){
    if(varPtr->varType == CFG::VarType::GLOBAL)
        store_val(_bridge, variables.at(varPtr->uuid), toStore, nonRef);
    else
        builder.CreateStore(toStore, variables.at(varPtr->uuid));
    return toStore;
}

void Compiler::generateNativeFuncs(fastMap<string, types::tyPtr>& natives){
    auto addNativeFn = [&](string name, int argc, std::shared_ptr<types::FunctionType> type){
        // Every function is declared in generateNativeFuncs, natives need to fix up the linkage
        llvm::Function* func = declareFunction(type);
        func->setLinkage(llvm::Function::ExternalLinkage);
        func->setName(name);

        auto typeErasedFn = llvm::ConstantExpr::getBitCast(func, builder.getPtrTy());
        // Create function constant
        llvm::Constant* fnC = RtClosure::const_build(_bridge, argc, 0, typeErasedFn,
                                                     _ct.createConstStr(name));
        // Creates a place in memory for the function and stores it there
        llvm::Constant* fnLoc = _ct.storeConstObj(fnC);
        return _ct.constObjToVal(fnLoc, RtClosure::tag);
    };
    for(auto& [name, type] : natives){
        if (type->type == types::TypeFlag::FUNCTION) {
            auto fnTy = std::reinterpret_pointer_cast<types::FunctionType>(type);
            nativeFunctions[name] = addNativeFn(name, fnTy->argCount, fnTy);
        }

    }
}
#pragma endregion
