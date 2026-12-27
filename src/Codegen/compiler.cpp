#include "compiler.h"
#include "CompilerParts/optimizer.h"
#include "../Includes/fmt/core.h"
#include "../Runtime/value.h"
#include "../TypedAST/type-rules.h"

#include "llvm/TargetParser/Host.h"
#include "llvm/IR/Verifier.h"
#include "llvm/IR/Type.h"
#include "llvm/IR/Function.h"
#include "llvm/IR/Constants.h"

using namespace compile_core;

// A slot that holds a Value of this type, accessed without barriers if that's never a reference
static field_ref val_slot(runtime_bridge& br, llvm::Value* slot, const types::type& ty, const char* name = "") {
    return { br, br.esl_val_type(), slot, runtime_bridge::ref_slot_align, name, value_slot(ty) };
}

compiler::compiler(source_file& main_file, fast_map<string, std::shared_ptr<types::function_type>>& natives, const llvm::DataLayout& DL)
    : _ctx(std::make_unique<llvm::LLVMContext>()),
    _cur_module(std::make_unique<llvm::Module>("Module", *_ctx)),
    _builder(llvm::IRBuilder<>(*_ctx)),
    _bridge(_builder, *_cur_module, DL),
    _tyhelp(_builder, _bridge),
    _ct(_builder, _tyhelp, _bridge),
    _rt(_builder, _tyhelp, _ct, _bridge),
    _inst_builder(_builder, _tyhelp, _ct, _rt, _bridge) {
    setup_module(DL);
    _debug_emitter = debug_emitter(*_cur_module, main_file, true);
    generate_native_funcs(natives);
}

llvm::orc::ThreadSafeModule compiler::compile(const vector<CFG::typed_module_ptr>& modules, string main_fn_name) {
    // Before any code is generated, since functions can use classes from later modules
    for (auto& module : modules) for (auto& decl : module->declarations)
        if (decl->type == CFG::node_type::CLASS_DECL) declare_class(static_cast<CFG::class_decl&>(*decl));
    vector<llvm::Function*> inits;
    for (auto& module : modules) inits.push_back(codegen_module(*module));
    create_main_entrypoint(main_fn_name, inits);
    llvm::verifyModule(*_cur_module, &llvm::errs());
    llvm::errs() << "--------------------Unoptimized module--------------------\n";
#ifdef COMPILER_DEBUG
    _cur_module->print(llvm::errs(), nullptr);
#endif
    _debug_emitter.finalize();
    llvm::errs() << "--------------------Optimized module--------------------\n";
    optimize(*_cur_module);
    _cur_module->print(llvm::errs(), nullptr);
    return std::move(llvm::orc::ThreadSafeModule(std::move(_cur_module), std::move(_ctx)));
}

llvm::Value* compiler::visit(CFG::var_decl& decl) {
    _debug_emitter.emit_new_location(_builder, decl.dbg_info.var_name);
    switch (decl.kind) {
        case CFG::var_kind::LOCAL: {
            // Alloca at the beginning of the function to make use of mem2reg pass
            past_allocas([&](auto& tb) {
                auto tmp = tb.CreateAlloca(_tyhelp.get_esl_val_type(), nullptr, decl.dbg_info.var_name.get_lexeme());
                _variables.insert_or_assign(decl.uuid, tmp);
                _debug_emitter.add_local_var_decl(_builder, tmp, decl.dbg_info.var_name, false);
            });
            break;
        }
        case CFG::var_kind::GLOBAL_FUNC:
        case CFG::var_kind::GLOBAL: {
            string var_name = decl.dbg_info.var_name.get_lexeme() + std::to_string(decl.uuid);
            llvm::GlobalVariable* gvar = new llvm::GlobalVariable(*_cur_module, _tyhelp.get_esl_val_type(), false,
                llvm::GlobalVariable::PrivateLinkage, _tyhelp.const_cast_to_esl_val(_builder.getInt64(val_null)), var_name);
            gvar->setAlignment(llvm::Align::Of<Value>());
            // Globals aren't on the stack, so they need to be marked for GC collection separately
            if (decl.kind == CFG::var_kind::GLOBAL) {
                _builder.CreateCall(safe_get_func("gc_add_root"), gvar);
            }
            _variables.insert_or_assign(decl.uuid, gvar);
            _debug_emitter.add_global_var(gvar, decl.dbg_info.var_name);
            break;
        }
        default: std::unreachable();
    }

    return nullptr; // Stmts return nullptr on codegen
}

llvm::Value* compiler::visit(CFG::var_read& expr) {
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.var_name);
    return codegen_var_read(expr.var, expr.expr_type);
}
llvm::Value* compiler::visit(CFG::var_store& expr) {
    llvm::Value* val_to_store = expr.to_store->codegen(*this);
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.var_name);
    return codegen_var_store(expr.var, val_to_store, expr.expr_type);
}
llvm::Value* compiler::visit(CFG::var_read_native& expr) {
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.var_name);
    // Since native variables are known at compile time reading them is noop
    return _native_functions[expr.native_name];
}

static bool is_floating_point_op(CFG::arithmetic_op op) {
    return op == CFG::arithmetic_op::SUB || op == CFG::arithmetic_op::MUL ||
           op == CFG::arithmetic_op::DIV || op == CFG::arithmetic_op::MOD;
}

static llvm::Value* compile_arithmetic_op(CFG::arithmetic_op op, llvm::IRBuilder<>& builder, llvm::Value* lhs, llvm::Value* rhs) {
    using CFG::arithmetic_op;
    llvm::Value* ilhs = nullptr;
    llvm::Value* irhs = nullptr;
    if (!is_floating_point_op(op)) {
        // TODO: this can break if val > 2^63
        ilhs = builder.CreateFPToSI(lhs, builder.getInt64Ty());
        irhs = builder.CreateFPToSI(rhs, builder.getInt64Ty());
    }

    llvm::Value* val = nullptr;
    switch (op) {
        case arithmetic_op::SUB: val = builder.CreateFSub(lhs, rhs, "fsub"); break;
        case arithmetic_op::MUL: val = builder.CreateFMul(lhs, rhs, "fmul"); break;
        case arithmetic_op::DIV: val = builder.CreateFDiv(lhs, rhs, "fdiv"); break;
        case arithmetic_op::MOD: val = builder.CreateFRem(lhs, rhs, "frem"); break;
        case arithmetic_op::AND: val = builder.CreateAnd(ilhs, irhs, "and"); break;
        case arithmetic_op::OR: val = builder.CreateOr(ilhs, irhs, "or"); break;
        case arithmetic_op::XOR: val = builder.CreateXor(ilhs, irhs, "xor"); break;
        case arithmetic_op::BITSHIFT_L: val = builder.CreateShl(ilhs, irhs, "shl"); break;
        case arithmetic_op::BITSHIFT_R: val = builder.CreateAShr(ilhs, irhs, "ashr"); break;
        case arithmetic_op::IDIV: {
            auto tmp1 = builder.CreateUnaryIntrinsic(llvm::Intrinsic::floor, lhs);
            auto tmp2 = builder.CreateUnaryIntrinsic(llvm::Intrinsic::floor, rhs);
            val = builder.CreateFDiv(tmp1, tmp2, "floordiv.tmp");
            break;
        }
        // Add is handled separately because of string concatenation
        case arithmetic_op::ADD:
        default: break;
    }
    if (!is_floating_point_op(op)) val = builder.CreateSIToFP(val, builder.getDoubleTy());
    return val;
}

llvm::Value* compiler::visit(CFG::arithmetic_expr& expr) {
    using CFG::arithmetic_op;
    llvm::Value* lhs = expr.lhs->codegen(*this);
    llvm::Value* rhs = expr.rhs->codegen(*this);
    auto castlhs = _tyhelp.esl_val_to(lhs, _builder.getDoubleTy());
    auto castrhs = _tyhelp.esl_val_to(rhs, _builder.getDoubleTy());
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.op);
    if (expr.op_type == arithmetic_op::ADD)
        return codegen_binary_add(lhs, rhs, expr.dbg_info.op, expr.lhs->expr_type, expr.rhs->expr_type);
    // Only the sides that aren't known to be numbers at compile time need a runtime check
    bool lnum = expr.lhs->expr_type.subset_of(types::NUMBER);
    bool rnum = expr.rhs->expr_type.subset_of(types::NUMBER);
    if (!lnum || !rnum) {
        // If either or both aren't numbers, go to error since all other ops work only on numbers
        string err = fmt::format("Operator '{}' expects numbers, got '{}' and '{}'.", expr.dbg_info.op.get_lexeme(), "{}", "{}");
        _rt.create_type_check_binary(err, lhs, rhs, type_helper::get_number_type_masks(), !lnum, !rnum);
    }

    llvm::Value* val = compile_arithmetic_op(expr.op_type, _builder, castlhs, castrhs);
    return _tyhelp.cast_to_esl_val(val);
}
llvm::Value* compiler::visit(CFG::comparison_expr& expr) {
    using CFG::comparison_op;
    // Special cases of comparison operators that don't use numbers
    if (expr.op_type == comparison_op::OR || expr.op_type == comparison_op::AND)
        return codegen_logic_ops(expr.lhs, expr.rhs, expr.op_type);

    if (expr.op_type == comparison_op::EQUAL || expr.op_type == comparison_op::NOT_EQUAL)
        return codegen_cmp(expr.lhs, expr.rhs, expr.op_type == comparison_op::NOT_EQUAL);

    llvm::Value* lhs = expr.lhs->codegen(*this);
    llvm::Value* rhs = expr.rhs->codegen(*this);
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.op);
    // Only the sides that aren't known to be numbers at compile time need a runtime check
    bool lnum = expr.lhs->expr_type.subset_of(types::NUMBER);
    bool rnum = expr.rhs->expr_type.subset_of(types::NUMBER);
    if (!lnum || !rnum) {
        string err = fmt::format("Operator '{}' expects numbers, got '{}' and '{}'.", expr.dbg_info.op.get_lexeme(), "{}", "{}");
        _rt.create_type_check_binary(err, lhs, rhs, type_helper::get_number_type_masks(), !lnum, !rnum);
    }

    lhs = _tyhelp.esl_val_to(lhs, _builder.getDoubleTy());
    rhs = _tyhelp.esl_val_to(rhs, _builder.getDoubleTy());
    llvm::Value* val;

    switch (expr.op_type) {
        case comparison_op::LESS: val = _builder.CreateFCmpOLT(lhs, rhs, "olt.tmp"); break;
        case comparison_op::LESSEQ: val = _builder.CreateFCmpOLE(lhs, rhs, "ole.tmp"); break;
        case comparison_op::GREAT: val = _builder.CreateFCmpOGT(lhs, rhs, "ogt.tmp"); break;
        case comparison_op::GREATEQ: val = _builder.CreateFCmpOGE(lhs, rhs, "oge.tmp"); break;
        default: std::unreachable();
    }
    return _builder.CreateCall(safe_get_func("encode_bool"), val);
}
llvm::Value* compiler::visit(CFG::instanceof_expr& expr) {
    llvm::Value* inst = expr.lhs->codegen(*this);
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.op);

    auto& target = *expr.class_type;
    llvm::Value* res = nullptr;
    if (expr.expr_type.subset_of(types::FALSE)) res = _builder.getFalse();
    else if (expr.expr_type.subset_of(types::TRUE)) res = _builder.getTrue();
    else res = _builder.CreateCall(safe_get_func("is_inst_of_class"),
        { inst, _builder.getInt32(target.first), _builder.getInt32(target.last) });
    // The helper answers with an i1; everything downstream expects an ESL Value
    return _builder.CreateCall(safe_get_func("encode_bool"), res);
}
llvm::Value* compiler::visit(CFG::unary_expr& expr) {
    using CFG::unary_op;
    if (expr.op_type >= unary_op::NEG) {
        llvm::Value* rhs = expr.rhs->codegen(*this);
        _debug_emitter.emit_new_location(_builder, expr.dbg_info.op);

        if (expr.op_type >= unary_op::FNEG) return codegen_neg(rhs, expr.rhs->expr_type, expr.op_type, expr.dbg_info.op);

        // If type is known to be a bool skip the runtime check and just execute the expr
        if (!expr.rhs->expr_type.subset_of(types::BOOL))
            _rt.create_type_check_unary("Operator '!' expects boolean value, got '{}'", rhs, type_helper::get_bool_type_masks());

        return _tyhelp.cast_to_esl_val(_builder.CreateXor(_tyhelp.esl_val_to(rhs, _builder.getInt64Ty()), val_true ^ val_false));
    }
    return codegen_increment(expr.op_type, expr.rhs, expr.dbg_info.op);
}

llvm::Value* compiler::visit(CFG::literal_expr& expr) {
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.literal);
    switch (expr.val.index()) {
        case 0:
            return _tyhelp.cast_to_esl_val(llvm::ConstantFP::get(*_ctx, llvm::APFloat(get<double>(expr.val))));
        case 1:
            return _tyhelp.cast_to_esl_val(_builder.getInt64(get<bool>(expr.val) ? val_true : val_false));
        case 2:
            return _tyhelp.cast_to_esl_val(_builder.getInt64(val_null));
        case 3:
            return _ct.create_esl_string(get<string>(expr.val));
        default: std::unreachable();
    }
}

llvm::Value* compiler::visit(CFG::hashmap_expr& expr) {
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.brace1);
    vector<llvm::Value*> args = { _builder.getInt32(expr.fields.size()) };
    // For each field, compile it and get the constant of the field name
    int i = 0;
    for (auto entry : expr.fields) {
        _debug_emitter.emit_new_location(_builder, expr.dbg_info.fields[i].str);
        args.push_back(_ct.create_esl_string(entry.first));
        args.push_back(entry.second->codegen(*this));
        i++;
    }

    return _builder.CreateCall(safe_get_func("create_hashmap"), args);
}
llvm::Value* compiler::visit(CFG::array_expr& expr) {
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.bracket1);
    vector<llvm::Value*> vals;
    for (auto mem : expr.fields)
        vals.push_back(mem->codegen(*this));

    auto arr_num = _builder.getInt32(vals.size());
    auto arr = _builder.CreateCall(safe_get_func("alloc_arr"), { arr_num }, "array");
    // I think this should be faster than passing everything to "alloc_arr", but I could be wrong
    auto storage = _bridge.arr(arr).storage();
    llvm::Value* contains_obj = _builder.getInt1(0);
    for (int i = 0; i < vals.size(); i++) {
        auto kind = value_slot(expr.fields[i]->expr_type);
        storage.data(i, kind).store(vals[i]);
        if (kind == slot_kind::non_ref_val) continue;
        contains_obj = _builder.CreateOr(
            contains_obj, _builder.CreateCall(safe_get_func("is_obj"), vals[i])
        );
        _bridge.call("gc_write_barrier", { vals[i] });
    }
    // Safe to do here since no allocations or safepoints happen between alloc_arr and here
    storage.contains_obj().store(
        _builder.CreateZExt(contains_obj, _builder.getInt8Ty()), llvm::AtomicOrdering::Release
    );

    return arr;
}

// Returns whether collection is array(0b01) or hashmap(0b10), used in switch
static llvm::Value* collection_type_check(llvm::IRBuilder<>& builder, llvm::Value* collection, llvm::Function* type_checker) {
    // Have to use i8 otherwise we won't know which function returned true
    llvm::Value* cond1 = builder.CreateCall(type_checker, { collection, builder.getInt8(+object::rt_type::ARRAY) });
    cond1 = builder.CreateZExt(cond1, builder.getInt8Ty());

    llvm::Value* cond2 = builder.CreateCall(type_checker, { collection, builder.getInt8(+object::rt_type::HASH_MAP) });
    cond2 = builder.CreateZExt(cond2, builder.getInt8Ty());
    cond2 = builder.CreateShl(cond2, 1, "shl", true, true);

    auto num = builder.CreateOr(cond1, cond2);
    return num;
}

llvm::Value* compiler::visit(CFG::collection_get& expr) {
    llvm::Value* collection = expr.collection->codegen(*this);
    llvm::Value* field = expr.field->codegen(*this);
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.accessor);

    bool opt_arr_index = expr.field->expr_type.subset_of(types::NUMBER);
    bool opt_map_string = expr.field->expr_type.subset_of(types::STRING);

    if (expr.collection->expr_type.subset_of(types::ARRAY))
        return get_arr_element(collection, field, opt_arr_index, expr.expr_type, expr.dbg_info.accessor);

    if (expr.collection->expr_type.subset_of(types::HASHMAP))
        return get_map_element(collection, field, opt_map_string, expr.dbg_info.accessor);

    if (opt_arr_index) {
        _rt.create_type_check_unary("Expected an array for a number index, got '{}'.", collection,
            obj_type_masks(object::rt_type::ARRAY));
        return get_arr_element(collection, field, opt_arr_index, expr.expr_type, expr.dbg_info.accessor);
    }
    if (opt_map_string) {
        _rt.create_type_check_unary("Expected a hashmap for a string index, got '{}'.", collection,
            obj_type_masks(object::rt_type::HASH_MAP));
        return get_map_element(collection, field, opt_map_string, expr.dbg_info.accessor);
    }

    // Uses switch instead of chained comparisons, this should be faster?
    llvm::Function* F = _builder.GetInsertBlock()->getParent();
    llvm::BasicBlock* is_array = llvm::BasicBlock::Create(*_ctx, "is.arr", F);
    llvm::BasicBlock* is_hashmap = llvm::BasicBlock::Create(*_ctx, "is.map");
    llvm::BasicBlock* error_bb = llvm::BasicBlock::Create(*_ctx, "error");
    llvm::BasicBlock* merge_bb = llvm::BasicBlock::Create(*_ctx, "merge");

    auto num = collection_type_check(_builder, collection, safe_get_func("is_rt_type"));
    _rt.create_weighted_switch(num, { { 0, error_bb, 0 }, { 1, is_array, 1 << 31 }, { 2, is_hashmap, 1 << 31 } });

    // Reuses get_arr_element and get_map_element
    _builder.SetInsertPoint(is_array);
    llvm::Value* arr_val = get_arr_element(collection, field, opt_arr_index, expr.expr_type, expr.dbg_info.accessor);
    is_array = _builder.GetInsertBlock();
    _builder.CreateBr(merge_bb);

    F->insert(F->end(), is_hashmap);
    _builder.SetInsertPoint(is_hashmap);
    llvm::Value* map_val = get_map_element(collection, field, opt_map_string, expr.dbg_info.accessor);
    is_hashmap = _builder.GetInsertBlock();
    _builder.CreateBr(merge_bb);

    F->insert(F->end(), error_bb);
    _builder.SetInsertPoint(error_bb);
    _rt.create_type_check_fail("Expected an array or hashmap, got '{}'.", collection);

    F->insert(F->end(), merge_bb);
    _builder.SetInsertPoint(merge_bb);

    auto phi = _builder.CreatePHI(_tyhelp.get_esl_val_type(), 2, "collection.get");
    phi->addIncoming(arr_val, is_array);
    phi->addIncoming(map_val, is_hashmap);
    return phi;
}

llvm::Value* compiler::visit(CFG::collection_set& expr) {
    llvm::Value* collection = expr.collection->codegen(*this);
    llvm::Value* field = expr.field->codegen(*this);
    llvm::Value* val = expr.to_store->codegen(*this);
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.accessor);

    bool opt_arr_index = expr.field->expr_type.subset_of(types::NUMBER);
    bool opt_map_string = expr.field->expr_type.subset_of(types::STRING);

    if (expr.collection->expr_type.subset_of(types::ARRAY))
        return set_arr_element(collection, field, val, opt_arr_index, expr);

    if (expr.collection->expr_type.subset_of(types::HASHMAP))
        return set_map_element(collection, field, val, opt_map_string, expr);

    if (opt_arr_index) {
        _rt.create_type_check_unary("Expected an array for a number index, got '{}'.", collection,
            obj_type_masks(object::rt_type::ARRAY));
        return set_arr_element(collection, field, val, opt_arr_index, expr);
    }
    if (opt_map_string) {
        _rt.create_type_check_unary("Expected a hashmap for a string index, got '{}'.", collection,
            obj_type_masks(object::rt_type::HASH_MAP));
        return set_map_element(collection, field, val, opt_map_string, expr);
    }

    // Uses switch instead of chained comparisons, this should be faster?
    llvm::Function* F = _builder.GetInsertBlock()->getParent();
    llvm::BasicBlock* is_array = llvm::BasicBlock::Create(*_ctx, "is.arr", F);
    llvm::BasicBlock* is_hashmap = llvm::BasicBlock::Create(*_ctx, "is.map");
    llvm::BasicBlock* error_bb = llvm::BasicBlock::Create(*_ctx, "error");
    llvm::BasicBlock* merge_bb = llvm::BasicBlock::Create(*_ctx, "merge");

    auto num = collection_type_check(_builder, collection, safe_get_func("is_rt_type"));
    _rt.create_weighted_switch(num, { { 0, error_bb, 0 }, { 1, is_array, 1 << 31 }, { 2, is_hashmap, 1 << 31 } });

    // Reuses set_arr_element and set_map_element
    _builder.SetInsertPoint(is_array);
    llvm::Value* arr_val = set_arr_element(collection, field, val, opt_arr_index, expr);
    is_array = _builder.GetInsertBlock();
    _builder.CreateBr(merge_bb);

    F->insert(F->end(), is_hashmap);
    _builder.SetInsertPoint(is_hashmap);
    llvm::Value* map_val = set_map_element(collection, field, val, opt_map_string, expr);
    is_hashmap = _builder.GetInsertBlock();
    _builder.CreateBr(merge_bb);

    F->insert(F->end(), error_bb);
    _builder.SetInsertPoint(error_bb);
    _rt.create_type_check_fail("Expected an array or hashmap, got '{}'.", collection);

    F->insert(F->end(), merge_bb);
    _builder.SetInsertPoint(merge_bb);

    auto phi = _builder.CreatePHI(_tyhelp.get_esl_val_type(), 2, "collection.set");
    phi->addIncoming(arr_val, is_array);
    phi->addIncoming(map_val, is_hashmap);
    return phi;
}

llvm::Value* compiler::visit(CFG::conditional_expr& expr) {
    auto condtmp = expr.cond->codegen(*this);
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.questionmark);
    llvm::Value* cond = codegen_truthy(condtmp, expr.cond->expr_type);

    auto phi = llvm::PHINode::Create(_tyhelp.get_esl_val_type(), 2);
    create_if(cond,
        [&]() {
            phi->addIncoming(expr.then_expr->codegen(*this), _builder.GetInsertBlock());
        },
        [&]() {
            phi->addIncoming(expr.else_expr->codegen(*this), _builder.GetInsertBlock());
        }
    );
    return _builder.Insert(phi);
}

llvm::Value* compiler::visit(CFG::call_expr& expr) {
    llvm::Value* closure_val = expr.callee->codegen(*this);
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.paren1);
    // First param of every function is reserved for closure ptr
    std::vector args = { closure_val };
    for (auto arg : expr.args) args.push_back(arg->codegen(*this));

    return _builder.CreateCall(_rt.create_fun_call(closure_val, expr.callee->expr_type, expr.args.size()), args, "call.res");
}
llvm::Value* compiler::visit(CFG::invoke_expr& expr) {
    auto inst = expr.inst->codegen(*this);
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.method);

    vector<llvm::Value*> args = {};
    for (auto arg : expr.args) args.push_back(arg->codegen(*this));
    auto exec = [&](llvm::FunctionCallee fn, std::span<llvm::Value*> sp) {
        args.insert(args.begin(), sp.begin(), sp.end());
        auto res = _builder.CreateCall(fn, args);
        args.erase(args.begin(), args.begin() + sp.size());
        return res;
    };

    return _inst_builder.invoke(inst, expr.inst->expr_type, expr.field, expr.args.size(), exec);
}

llvm::Value* compiler::visit(CFG::new_expr& expr) {
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.keyword);
    compiled_class& klass = _classes[expr.klass->name];
    // The runtime sizes the instance from the class' field count and memcpys the already nulled
    // field template in, so instantiation doesn't have to write each field.
    llvm::Value* raw = _builder.CreateCall(safe_get_func("create_inst"),
        { klass.class_ptr, klass.field_template_ptr }, "inst");
    llvm::Value* inst = rt_inst_ref::from_raw(_bridge, raw).to_val();
    auto constructor = expr.klass->constructor();
    if (!constructor) return inst;

    std::vector<llvm::Value*> args = { _tyhelp.method_closure(*constructor), inst };
    for (const auto& arg : expr.args) args.push_back(arg->codegen(*this));
    _builder.CreateCall(_tyhelp.function(*constructor), args);
    return inst;
}

// TODO: create a wrapper function that takes a single argument(param) in an array and then calls the function with them
llvm::Value* compiler::visit(CFG::spawn_stmt& stmt) {
    if (stmt.call->type == CFG::node_type::CALL) {
        std::shared_ptr<CFG::call_expr> expr = std::reinterpret_pointer_cast<CFG::call_expr>(stmt.call);
        llvm::Value* closure_val = expr->callee->codegen(*this);
        // Inserts tagged closure since that is what functions expect
        std::vector args = { closure_val };
        for (const auto& arg : expr->args) args.push_back(arg->codegen(*this));
        _debug_emitter.emit_new_location(_builder, stmt.dbg_info.keyword);

        setup_thread_creation(_rt.create_fun_call(closure_val, expr->callee->expr_type, expr->args.size()), args);
    } else { // Must be node_type::INVOKE
        std::shared_ptr<CFG::invoke_expr> expr = std::reinterpret_pointer_cast<CFG::invoke_expr>(stmt.call);
        auto encoded_inst = expr->inst->codegen(*this);

        vector<llvm::Value*> args;
        for (const auto& arg : expr->args) args.push_back(arg->codegen(*this));
        _debug_emitter.emit_new_location(_builder, stmt.dbg_info.keyword);
        auto exec = [&](llvm::FunctionCallee callee, std::span<llvm::Value*> sp) {
            args.insert(args.begin(), sp.begin(), sp.end());
            setup_thread_creation(callee, args);
            args.erase(args.begin(), args.begin() + sp.size());
            return _builder.getInt64(0);
        };

        _inst_builder.invoke(encoded_inst, expr->inst->expr_type, expr->field, expr->args.size(), exec);
    }
    return nullptr; // Stmts return nullptr on codegen
}

llvm::Value* compiler::visit(CFG::create_closure_expr& expr) {
    // The enclosing functions stay below this one in _in_progress_funcs
    _in_progress_funcs.emplace(start_func_def(*expr.fn->fn_ty, expr.dbg_info.keyword));

    // Essentially copies all freevars out of the closure env and onto the machine stack
    rt_closure_ref cl = _bridge.closure(_in_progress_funcs.top()->getArg(0));
    for (int i = 0; i < expr.fn->freevars.size(); i++) {
        auto& freevar = expr.fn->freevars[i];
        llvm::Value* tmp = cl.env(i).load();
        auto var = _builder.CreateAlloca(_tyhelp.get_esl_val_type(), _builder.getInt32(1));
        _builder.CreateStore(tmp, var);
        _variables.insert_or_assign(freevar.second->uuid, var);
    }

    declare_func_args(expr.fn->args);

    for (auto stmt : expr.fn->block.stmts)
        stmt->codegen(*this); // Codegen of statements returns nullptr, so we can safely discard it

    // Enclosing function become the active one, the function that was just compiled is stored in fn
    auto lambda = _in_progress_funcs.top();
    _in_progress_funcs.pop();
    _debug_emitter.pop_scope(_builder, expr.dbg_info.keyword);

    // Set insertion point to the end of the enclosing function
    _builder.SetInsertPoint(&_in_progress_funcs.top()->back());

    // Every function is converted to a closure(if even it has 0 freevars for ease of use when calling)
    // If expr.fn->freevars.size() is 0 then no array for freevars is allocated
    auto closure = rt_closure_ref::from_raw(
        _bridge,
        _builder.CreateCall(safe_get_func("create_closure"), {
            llvm::ConstantExpr::getBitCast(lambda, _builder.getPtrTy()),
            _builder.getInt8(expr.fn->args.size()),
            _ct.create_const_str(expr.fn->fn_ty->name),
            _builder.getInt32(expr.fn->freevars.size())
        },
        "closure"
    ));

    // The env comes back zeroed
    // Freevars are gathered after switching to the enclosing function
    for (int i = 0; i < expr.fn->freevars.size(); i++) {
        auto& freevar = expr.fn->freevars[i];
        // Freevars are on the stack so a plain load is fine
        auto val = _builder.CreateLoad(_tyhelp.get_esl_val_type(), _variables.at(freevar.first->uuid));
        closure.env(i).store(val);
        _bridge.call("gc_write_barrier", { val });
        // Removes the freevars uuid from the variable pool since compilation for this function is done and this won't be used again
        _variables.erase(freevar.second->uuid);
    }
    return closure.to_val();
}

llvm::Value* compiler::visit(CFG::func_decl& stmt) {
    _in_progress_funcs.emplace(start_func_def(*stmt.fn->fn_ty, stmt.dbg_info.name));

    declare_func_args(stmt.fn->args);

    for (auto s : stmt.fn->block.stmts)
        s->codegen(*this); // Codegen of statements returns nullptr, so we can safely discard it

    // Enclosing function become the active one, the function that was just compiled is stored in fn
    auto fn = _in_progress_funcs.top();
    _in_progress_funcs.pop();
    _debug_emitter.pop_scope(_builder, stmt.dbg_info.keyword);

    // Set insertion point to the end of the enclosing function
    _builder.SetInsertPoint(&_in_progress_funcs.top()->back());
    // Every function is converted to a closure(even if it has 0 freevars) for ease of use when calling
    // Since this is a global function declaration number of freevars is always going to be 0
    auto type_erased_fn = llvm::ConstantExpr::getBitCast(fn, _builder.getPtrTy());
    llvm::Constant* fn_c = rt_closure_ref::const_build(_bridge, stmt.fn->args.size(), 0, type_erased_fn,
        _ct.create_const_str(stmt.fn->fn_ty->name));

    llvm::Constant* fn_loc = _ct.store_const_obj(fn_c);
    auto gv = (llvm::dyn_cast<llvm::GlobalVariable>(_variables.at(stmt.global_var_uuid)));
    gv->setInitializer(_ct.const_obj_to_val(fn_loc, rt_closure_ref::tag));

    return nullptr; // Stmts return nullptr on codegen
}

llvm::Value* compiler::visit(CFG::expr_stmt& stmt) {
    stmt.expr->codegen(*this);
    return nullptr;
}

llvm::Value* compiler::visit(CFG::return_stmt& stmt) {
    _debug_emitter.emit_new_location(_builder, stmt.dbg_info.keyword);
    _builder.CreateRet(stmt.expr->codegen(*this));
    return nullptr; // Stmts return nullptr on codegen
}
llvm::Value* compiler::visit(CFG::uncond_jump& stmt) {
    _debug_emitter.emit_new_location(_builder, stmt.dbg_info.keyword);
    switch (stmt.jmp_type) {
        case CFG::jump_type::BREAK: _builder.CreateBr(_break_jump_dest.top()); break;
        case CFG::jump_type::CONTINUE: _builder.CreateBr(_continue_jump_dest.top()); break;
        case CFG::jump_type::ADVANCE: _builder.CreateBr(_advance_jump_dest.top()); break;
        default: __builtin_unreachable();
    }
    return nullptr; // Stmts return nullptr on codegen
}

llvm::Value* compiler::visit(CFG::if_stmt& stmt) {
    auto condtmp = stmt.cond->codegen(*this);
    llvm::Value* cond = codegen_truthy(condtmp, stmt.cond->expr_type);

    create_if(cond,
        [&]() {
            codegen_block(stmt.then_block);
        },
        [&]() {
            codegen_block(stmt.else_block);
        }
    );
    return nullptr; // Stmts return nullptr on codegen
}
llvm::Value* compiler::visit(CFG::while_stmt& stmt) {
    llvm::Function* F = _builder.GetInsertBlock()->getParent();

    llvm::BasicBlock* header_bb = llvm::BasicBlock::Create(*_ctx, "while.header", F);
    llvm::BasicBlock* loop_bb = llvm::BasicBlock::Create(*_ctx, "while.loop");
    llvm::BasicBlock* merge_bb = llvm::BasicBlock::Create(*_ctx, "while.merge");
    // End of the body and target of continue, so a for loop's step runs on both paths
    llvm::BasicBlock* latch_bb = llvm::BasicBlock::Create(*_ctx, "while.latch");

    _continue_jump_dest.push(latch_bb);
    _break_jump_dest.push(merge_bb);
    _builder.CreateBr(header_bb);
    _builder.SetInsertPoint(header_bb);
    // stmt.cond might be null if the for statement that got transformed into while stmt didn't have a condition
    llvm::Value* cond = _builder.getInt1(true);
    if (stmt.cond) cond = codegen_truthy(stmt.cond->codegen(*this), stmt.cond->expr_type);
    _builder.CreateCondBr(cond, loop_bb, merge_bb);

    // Loop body
    F->insert(F->end(), loop_bb);
    _builder.SetInsertPoint(loop_bb);
    codegen_block(stmt.loop_body);
    if (!stmt.loop_body.terminates) _builder.CreateBr(latch_bb);

    F->insert(F->end(), latch_bb);
    _builder.SetInsertPoint(latch_bb);
    // As the name suggests, this is eval-ed after the main body of the loop is ran
    if (stmt.after_loop_expr) stmt.after_loop_expr->codegen(*this);
    _builder.CreateBr(header_bb);

    F->insert(F->end(), merge_bb);
    // Sets the builder up to emit code after the while stmt
    _builder.SetInsertPoint(merge_bb);
    // Pop destinations so that any break/continue for an outer loop works correctly
    _continue_jump_dest.pop();
    _break_jump_dest.pop();

    return nullptr; // Stmts return nullptr on codegen
}
llvm::Value* compiler::visit(CFG::switch_stmt& stmt) {
    // Switch directly compares Int64 contents to determine equality, this should work for most ints represented as doubles(i hope)
    auto comp_val = _tyhelp.esl_val_to(stmt.cond->codegen(*this), _builder.getInt64Ty());
    llvm::Function* F = _builder.GetInsertBlock()->getParent();
    // Have to create the basic blocks before codegening because of advance stmt
    vector<llvm::BasicBlock*> blocks = create_n_case_blocks(stmt.cases.size());
    llvm::BasicBlock* merge_bb = llvm::BasicBlock::Create(*_ctx, "switch.merge");
    llvm::BasicBlock* default_dest = stmt.default_case_block_num == -1 ? merge_bb : blocks[stmt.default_case_block_num];

    // If this switch doesn't contain strings as case constants it can be optimized
    if (!stmt.contains_strings) {
        auto inst = _builder.CreateSwitch(comp_val, default_dest);
        for (auto constant : stmt.constants)
            inst->addCase(create_switch_constant_int(constant.first), blocks[constant.second]);
    }
    else {
        llvm::Value* bb_idx = create_seq_cmp(comp_val, stmt.constants);
        auto inst = _builder.CreateSwitch(bb_idx, default_dest);
        for (int i = 0; i < blocks.size(); i++)
            inst->addCase(_builder.getInt32(i), blocks[i]);
    }

    // Sets the destination blocks for break stmts
    _break_jump_dest.push(merge_bb);

    for (int i = 0; i < stmt.cases.size(); i++) {
        // First push the next block(or merge block) as the advance jump destination
        _advance_jump_dest.push(i + 1 < blocks.size() ? blocks[i + 1] : merge_bb);

        F->insert(F->end(), blocks[i]);
        _builder.SetInsertPoint(blocks[i]);

        _debug_emitter.emit_new_location(_builder, stmt.dbg_info.cases[i]);
        codegen_block(stmt.cases[i]);
        if (!stmt.cases[i].terminates)
            _builder.CreateBr(merge_bb);
        _advance_jump_dest.pop();
    }
    F->insert(F->end(), merge_bb);
    _builder.SetInsertPoint(merge_bb);
    _break_jump_dest.pop();
    return nullptr; // Stmts return nullptr on codegen
}

void compiler::declare_class(CFG::class_decl& decl) {
    auto name = _ct.create_const_str(decl.full_name);
    auto fields_len = decl.class_type->fields.size();
    auto methods_len = decl.class_type->methods.size();
    // Generates functions to call when type of instance is not known at compile time to get the index into the field/method array
    auto fields_func = create_str_to_idx_func(decl.full_name + "fieldChoose", decl.class_type->fields);
    auto methods_func = create_str_to_idx_func(decl.full_name + ":methodChoose", decl.class_type->methods);

    vector<llvm::Constant*> methods(decl.class_type->methods.size());
    // Copy all methods of parent class, these can then be (possibly) overriden
    if (_classes.contains(decl.parent_class_name)) {
        int i = 0;
        for (llvm::Constant* parent_method : _classes[decl.parent_class_name].method_arr) {
            methods[i++] = parent_method;
        }
    }
    // The closure goes through a class check on `this`, callers that know the class call method_fn directly
    vector<llvm::Function*> checked_fns(methods_len);
    for (auto& [method, slot] : decl.methods | std::views::values) {
        llvm::Function* method_fn = _tyhelp.function(*method.code->fn_ty);
        auto checked = llvm::Function::Create(method_fn->getFunctionType(), llvm::Function::PrivateLinkage,
            method_fn->getName() + ".checked", _cur_module.get());
        checked_fns[slot] = checked;
        // The closure of this method
        methods[slot] = _ct.create_method_obj(method.code->fn_ty->name, method.code->args.size(), checked);
    }
    // comp_class has no gc header: it is emitted by the compiler and never allocated at runtime.
    // const_build appends the method array and owns the tail padding that keeps it 16 byte aligned.
    llvm::Constant* obj = comp_class_ref::const_build(_bridge, methods_len, fields_len, decl.class_type->first,
        decl.class_type->last, name, methods_func, fields_func, methods);
    llvm::GlobalVariable* klass = new llvm::GlobalVariable(*_cur_module, obj->getType(), false,
        llvm::GlobalVariable::PrivateLinkage, obj);
    // The method array is tagged as an object, so the class has to start 16 byte aligned
    klass->setAlignment(llvm::Align(16));
    _classes[decl.full_name] = { klass, _inst_builder.create_field_template(fields_len), methods };

    // Methods live inline in the class' method array
    // ArrayRef can't be taken out into its own thing because it causes a segfault for some reason
    llvm::Constant* method_arr_ptr = llvm::ConstantExpr::getInBoundsGetElementPtr(obj->getType(), klass,
        llvm::ArrayRef<llvm::Constant*>({ _builder.getInt32(0), _builder.getInt32(1) }));
    for (auto& [method, slot] : decl.methods | std::views::values) {
        auto closure = llvm::ConstantExpr::getInBoundsGetElementPtr(
            _bridge.sty(bridge_ty::rt_closure_aligned), method_arr_ptr, _builder.getInt32(slot));
        _tyhelp.add_method(*method.code->fn_ty, checked_fns[slot], _ct.const_obj_to_val(closure, rt_closure_ref::tag));
    }
}

llvm::Value* compiler::visit(CFG::class_decl& stmt) {
    for (auto& method : stmt.methods | std::views::values)
        codegen_method(stmt.full_name, method.first, _builder.getInt32(stmt.class_type->first),
            _builder.getInt32(stmt.class_type->last));
    return nullptr; // Stmts return nullptr on codegen
}

llvm::Value* compiler::visit(CFG::inst_get& expr) {
    auto inst = expr.instance->codegen(*this);
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.field);
    return _inst_builder.inst_get(inst, expr.instance->expr_type, expr.field);
}
llvm::Value* compiler::visit(CFG::inst_set& expr) {
    auto inst = expr.instance->codegen(*this);
    _debug_emitter.emit_new_location(_builder, expr.dbg_info.field);
    auto field_ptr = _inst_builder.inst_field_ptr(inst, expr.instance->expr_type, expr.field);
    auto val = expr.to_store->codegen(*this);

    auto field_ty = types::member_type(expr.instance->expr_type, expr.field);
    if (expr.operation_type != CFG::set_type::SET) {
        auto stored_field = val_slot(_bridge, field_ptr, field_ty).load();
        string err = fmt::format("Operator '{}' expects numbers, field '{}' is '{}', rhs is '{}'.",
            expr.dbg_info.op.get_lexeme(), expr.field, "{}", "{}");
        val = codegen_compound(expr.operation_type, stored_field, val, field_ty, expr.to_store->expr_type, err, expr.dbg_info.op);
    }
    auto slot = val_slot(_bridge, field_ptr, expr.expr_type);
    slot.store(val);
    if (slot.kind() == slot_kind::val)
        _builder.CreateCall(safe_get_func("gc_write_barrier"), { val });
    return val;
}

llvm::Value* compiler::visit(CFG::scope_edge& stmt) {
    // Erases local variables which will no longer be used, done to keep memory usage at least somewhat reasonable
    for (auto uuid : stmt.to_pop)
        _variables.erase(uuid);
    // TODO: very hacky, but the macro expander creates synthetic scopes that shouldn't be a part of debug info
    if (stmt.location.is_synthetic) return nullptr;
    if (stmt.edge_type == CFG::scope_edge_type::START) _debug_emitter.add_scope(_builder, stmt.location);
    else _debug_emitter.pop_scope(_builder, stmt.location);
    return nullptr; // Stmts return nullptr on codegen
}

void compiler::setup_module(const llvm::DataLayout& DL) {
    _cur_module->addModuleFlag(llvm::Module::Warning, "Debug Info Version",
        llvm::DEBUG_METADATA_VERSION);
    auto target_triple = llvm::sys::getDefaultTargetTriple();
    _cur_module->setDataLayout(DL);
    _cur_module->setTargetTriple(llvm::Triple(target_triple));
}

llvm::Function* compiler::codegen_module(const CFG::typed_module& module) {
    llvm::FunctionType* FT = llvm::FunctionType::get(_builder.getVoidTy(), false);
    auto init = llvm::Function::Create(FT, llvm::Function::PrivateLinkage, module.init->fn_ty->name, _cur_module.get());
    _tyhelp.set_fn_attrs(init);
    init->setGC("statepoint-example");
    init->addFnAttr(llvm::Attribute::AttrKind::NoInline);
    _debug_emitter.add_init_func(_builder, init, *module.file);

    _builder.SetInsertPoint(llvm::BasicBlock::Create(*_ctx, "entry", init));
    _in_progress_funcs.emplace(init);
    // Codegen of statements returns nullptr, so we can safely discard it
    for (auto& var : module.globals) var->codegen(*this);
    for (auto& decl : module.declarations) decl->codegen(*this);
    for (auto& stmt : module.init->block.stmts) stmt->codegen(*this);
    _builder.CreateRetVoid();
    _in_progress_funcs.pop();
    return init;
}

void compiler::create_main_entrypoint(string entrypoint_name, const vector<llvm::Function*>& inits) {
    llvm::FunctionType* FT = llvm::FunctionType::get(_builder.getInt32Ty(), { _builder.getInt32Ty(), _builder.getPtrTy() }, false);
    auto fn = llvm::Function::Create(FT, llvm::Function::ExternalLinkage, entrypoint_name, _cur_module.get());
    _tyhelp.set_fn_attrs(fn);
    fn->setGC("statepoint-example");
    _builder.SetInsertPoint(llvm::BasicBlock::Create(*_ctx, "entry", fn));
    _builder.SetCurrentDebugLocation(llvm::DebugLoc());

    auto val = _builder.CreateIntrinsic(_builder.getPtrTy(), llvm::Intrinsic::frameaddress, { _builder.getInt32(0) });
    auto res = _builder.CreateCall(safe_get_func("gc_init"), { _bridge.gc_flag() });
    _builder.CreateCall(safe_get_func("thd_init"), { val, res, llvm::ConstantPointerNull::get(_builder.getPtrTy()) });
    // Get all string constants into gc
    for (auto str_obj : _ct.esl_strings()) {
        _builder.CreateCall(safe_get_func("intern_str"), { str_obj });
    }
    for (auto init : inits) _builder.CreateCall(init);
    _builder.CreateCall(safe_get_func("thd_destruct"));
    _builder.CreateCall(safe_get_func("end_program"));
    _builder.CreateCall(safe_get_func("exit"), _builder.getInt32(0));
    _builder.CreateRet(_builder.getInt32(0));
}

void compiler::past_allocas(std::function<void(llvm::IRBuilder<>&)> func) {
    llvm::IRBuilder<> temp_builder(*_ctx);
    temp_builder.SetInsertPointPastAllocas(_in_progress_funcs.top());
    func(temp_builder);
}

#pragma region Helpers

void compiler::create_if(llvm::Value* cond, std::function<void()> then, std::function<void()> _else) {
    llvm::Function* F = _builder.GetInsertBlock()->getParent();
    llvm::BasicBlock* then_bb = llvm::BasicBlock::Create(*_ctx, "then", F);
    llvm::BasicBlock* else_bb = llvm::BasicBlock::Create(*_ctx, "else");
    llvm::BasicBlock* merge_bb = llvm::BasicBlock::Create(*_ctx, "merge");
    _builder.CreateCondBr(cond, then_bb, else_bb);
    _builder.SetInsertPoint(then_bb);
    then();
    if (_builder.GetInsertBlock()->empty() || !_builder.GetInsertBlock()->back().isTerminator()) _builder.CreateBr(merge_bb);

    F->insert(F->end(), else_bb);
    _builder.SetInsertPoint(else_bb);
    _else();
    if (_builder.GetInsertBlock()->empty() || !_builder.GetInsertBlock()->back().isTerminator()) _builder.CreateBr(merge_bb);
    F->insert(F->end(), merge_bb);
    _builder.SetInsertPoint(merge_bb);
}

// Codegen functions
llvm::Value* compiler::codegen_binary_add(llvm::Value* lhs, llvm::Value* rhs, Token op, const types::type& lhs_ty, const types::type& rhs_ty) {
    _debug_emitter.emit_new_location(_builder, op);
    bool lnum = lhs_ty.subset_of(types::NUMBER), rnum = rhs_ty.subset_of(types::NUMBER);
    bool lstr = lhs_ty.subset_of(types::STRING), rstr = rhs_ty.subset_of(types::STRING);
    // One side known to be a number or a string decides the addition, the other side then only needs a check
    if (lnum || rnum || lstr || rstr) {
        bool num = lnum || rnum;
        bool check_lhs = num ? !lnum : !lstr, check_rhs = num ? !rnum : !rstr;
        if (check_lhs || check_rhs)
            _rt.create_type_check_binary("Addition expects numbers or strings, got '{}' and '{}'.", lhs, rhs,
                num ? type_helper::get_number_type_masks() : obj_type_masks(object::rt_type::STRING), check_lhs, check_rhs);
        if (!num) return _builder.CreateCall(safe_get_func("str_add"), { lhs, rhs });
        auto castlhs = _tyhelp.esl_val_to(lhs, _builder.getDoubleTy());
        auto castrhs = _tyhelp.esl_val_to(rhs, _builder.getDoubleTy());
        return _tyhelp.cast_to_esl_val(_builder.CreateFAdd(castlhs, castrhs, "addtmp"));
    }
    // If both are numbers add them, if not try adding as strings
    auto phi = llvm::PHINode::Create(_tyhelp.get_esl_val_type(), 2);

    auto isnum = safe_get_func("is_num");
    auto c1 = _builder.CreateCall(isnum, lhs);
    auto c2 = _builder.CreateCall(isnum, rhs);
    create_if(_builder.CreateAnd(c1, c2),
        [&]() {
            auto castlhs = _tyhelp.esl_val_to(lhs, _builder.getDoubleTy());
            auto castrhs = _tyhelp.esl_val_to(rhs, _builder.getDoubleTy());
            auto num_add_res = _tyhelp.cast_to_esl_val(_builder.CreateFAdd(castlhs, castrhs, "addtmp"));
            phi->addIncoming(num_add_res, _builder.GetInsertBlock());
        },
        [&]() {
            _rt.create_type_check_binary("Addition expects numbers or strings, got '{}' and '{}'.", lhs, rhs,
                obj_type_masks(object::rt_type::STRING));
            auto string_add_res = _builder.CreateCall(safe_get_func("str_add"), { lhs, rhs });
            phi->addIncoming(string_add_res, _builder.GetInsertBlock());
        }
    );
    return _builder.Insert(phi);
}
llvm::Value* compiler::codegen_truthy(llvm::Value* val, const types::type& ty) {
    if (ty.subset_of(types::BOOL)) return _builder.CreateCall(safe_get_func("decode_bool"), val);
    if (ty.subset_of(types::NIL)) return _builder.getFalse();
    // Numbers, strings and objects are always truthy
    if (!ty.intersects(types::BOOL | types::NIL)) return _builder.getTrue();
    return _builder.CreateCall(safe_get_func("is_truthy"), val);
}
llvm::Value* compiler::codegen_logic_ops(const CFG::expr_ptr expr1, const CFG::expr_ptr expr2, const CFG::comparison_op op) {
    auto phi = llvm::PHINode::Create(_builder.getInt1Ty(), 2);

    llvm::Value* lhs = codegen_truthy(expr1->codegen(*this), expr1->expr_type);
    create_if(op == CFG::comparison_op::OR ? _builder.CreateNot(lhs) : lhs,
        [&]() {
            llvm::Value* rhs = codegen_truthy(expr2->codegen(*this), expr2->expr_type);
            // For both operators, if the right side runs it becomes the value of the entire expression
            phi->addIncoming(rhs, _builder.GetInsertBlock());
        },
        [&]() {
            phi->addIncoming(_builder.getInt1(op == CFG::comparison_op::OR ? true : false), _builder.GetInsertBlock());
        }
    );

    // If the right side doesn't run, lhs is true for 'or' and false for 'and', and so is the entire expression
    _builder.Insert(phi);
    return _builder.CreateCall(safe_get_func("encode_bool"), phi);
}
llvm::Value* compiler::codegen_cmp(const CFG::expr_ptr expr1, const CFG::expr_ptr expr2, const bool neg) {
    llvm::Value* lhs = expr1->codegen(*this);
    llvm::Value* rhs = expr2->codegen(*this);
    // Numbers have to be compared using fcmp for rounding reasons,
    // other value types are compared as 64 bit ints since every object is unique(strings are interned)

    // Optimizations if types are known, no need to do runtime checks
    auto& ty1 = expr1->expr_type;
    auto& ty2 = expr2->expr_type;
    // Anything that isn't a number is a NaN when read as a double, so one side known to be a number makes
    // fcmp exact. une, so that NaN != NaN like on the generic path
    if (ty1.subset_of(types::NUMBER) || ty2.subset_of(types::NUMBER)) {
        lhs = _tyhelp.esl_val_to(lhs, _builder.getDoubleTy());
        rhs = _tyhelp.esl_val_to(rhs, _builder.getDoubleTy());

        auto val = neg ? _builder.CreateFCmpUNE(lhs, rhs, "fcmp.une") : _builder.CreateFCmpOEQ(lhs, rhs, "fcmp.oeq");
        return _builder.CreateCall(safe_get_func("encode_bool"), val);
    }
    // str_cmp answers equality, so != flips it
    auto str_cmp = [&]() -> llvm::Value* {
        llvm::Value* res = _builder.CreateCall(safe_get_func("str_cmp"), { lhs, rhs });
        if (!neg) return res;
        return _tyhelp.cast_to_esl_val(_builder.CreateXor(_tyhelp.esl_val_to(res, _builder.getInt64Ty()), val_true ^ val_false));
    };
    if (ty1.subset_of(types::STRING) && ty2.subset_of(types::STRING)) return str_cmp();
    // Only another string can equal a string
    if (ty1.subset_of(types::STRING) || ty2.subset_of(types::STRING)) {
        auto other = ty1.subset_of(types::STRING) ? rhs : lhs;
        auto phi = llvm::PHINode::Create(_tyhelp.get_esl_val_type(), 2);
        create_if(_builder.CreateCall(safe_get_func("is_rt_type"), { other, _builder.getInt8(+object::rt_type::STRING) }),
            [&]() {
                llvm::Value* res = str_cmp();
                phi->addIncoming(res, _builder.GetInsertBlock());
            },
            [&]() {
                phi->addIncoming(
                    _tyhelp.cast_to_esl_val(_builder.getInt64(neg ? val_true : val_false)),
                    _builder.GetInsertBlock()
                );
            }
        );
        return _builder.Insert(phi);
    }
    // Values of these types are equal exactly when their bits are, whatever the other side holds
    if (!ty1.intersects(types::NUMBER | types::STRING) || !ty2.intersects(types::NUMBER | types::STRING)) {
        auto val = neg ? _builder.CreateICmpNE(lhs, rhs, "icmpne") : _builder.CreateICmpEQ(lhs, rhs, "icmp.eq");
        return _builder.CreateCall(safe_get_func("encode_bool"), val);
    }

    // If both values are numbers, use the floating comparison, if there is type mismatch/values are of some other type use icmp
    auto isnum = safe_get_func("is_num");
    auto c1 = _builder.CreateCall(isnum, lhs);
    auto c2 = _builder.CreateCall(isnum, rhs);

    llvm::Value* icmptmp = _builder.CreateICmpEQ(lhs, rhs, "icmp.tmp");
    llvm::Value* fcmptmp = _builder.CreateFCmpOEQ(_tyhelp.esl_val_to(lhs, _builder.getDoubleTy()),
        _tyhelp.esl_val_to(rhs, _builder.getDoubleTy()), "fcmp.tmp");
    if (neg) {
        icmptmp = _builder.CreateNot(icmptmp, "icmp.neg.tmp");
        fcmptmp = _builder.CreateNot(fcmptmp, "fcmp.neg.tmp");
    }
    // To reduce branching on a common operation, select instruction is used
    auto sel = _builder.CreateSelect(_builder.CreateAnd(c1, c2), fcmptmp, icmptmp);
    llvm::Value* cmp_res = _builder.CreateCall(safe_get_func("encode_bool"), sel);

    // Strings need to be compared using strcmp because some of them are not interned
    auto phi = llvm::PHINode::Create(_tyhelp.get_esl_val_type(), 2);
    auto sc1 = _builder.CreateCall(safe_get_func("is_rt_type"), { lhs, _builder.getInt8(+object::rt_type::STRING) });
    auto sc2 = _builder.CreateCall(safe_get_func("is_rt_type"), { rhs, _builder.getInt8(+object::rt_type::STRING) });

    create_if(_builder.CreateAnd(sc1, sc2),
        [&]() {
            llvm::Value* str_cmp_res = str_cmp();
            phi->addIncoming(str_cmp_res, _builder.GetInsertBlock());
        },
        [&]() {
            phi->addIncoming(cmp_res, _builder.GetInsertBlock());
        }
    );
    return _builder.Insert(phi);
}
llvm::Value* compiler::codegen_neg(llvm::Value* rhs, const types::type& type, CFG::unary_op op, Token dbg) {
    // If rhs is known to be a number, no need for the type check
    if (!type.subset_of(types::NUMBER)) {
        string err = fmt::format("Operator '{}' expects a number, got '{}'.", dbg.get_lexeme(), "{}");
        _rt.create_type_check_unary(err, rhs, type_helper::get_number_type_masks());
    }
    // For binary negation, the casting is as follows Value -> double -> int64 -> double -> Value
    if (op == CFG::unary_op::BIN_NEG) {
        // Cast value to double, then convert to signed 64bit integer and negate
        auto tmp = _tyhelp.esl_val_to(rhs, _builder.getDoubleTy());
        auto negated = _builder.CreateNot(_builder.CreateFPToSI(tmp, _builder.getInt64Ty()), "bin.neg.tmp");
        // Cast back to double and then to 64bit int
        auto cast_to_double = _builder.CreateSIToFP(negated, llvm::Type::getDoubleTy(*_ctx));
        return _tyhelp.cast_to_esl_val(cast_to_double);
    }
    auto tmp = _tyhelp.esl_val_to(rhs, _builder.getDoubleTy());
    return _tyhelp.cast_to_esl_val(_builder.CreateFNeg(tmp, "fneg.tmp"));
}
void compiler::codegen_block(const CFG::typed_block& block) {
    for (auto stmt : block.stmts) {
        stmt->codegen(*this);
    }
}
llvm::Value* compiler::codegen_increment(const CFG::unary_op op, const CFG::expr_ptr expr, const Token dbg) {
    // No array/hashmap field access because it's too complicated
    if (expr->type == CFG::node_type::VAR_READ)
        return codegen_var_increment(op, std::reinterpret_pointer_cast<CFG::var_read>(expr), dbg);

    if (expr->type == CFG::node_type::INST_GET)
        return codegen_inst_increment(op, std::reinterpret_pointer_cast<CFG::inst_get>(expr), dbg);

    // The parser rejects everything else
    std::unreachable();
}
// Reuses var read and var store
llvm::Value* compiler::codegen_var_increment(const CFG::unary_op op, const std::shared_ptr<CFG::var_read> expr, Token dbg) {
    llvm::Value* val = codegen_var_read(expr->var, expr->expr_type);
    _debug_emitter.emit_new_location(_builder, dbg);
    // Right now we can only increment numbers, maybe change this when adding iterators?
    if (!expr->expr_type.subset_of(types::NUMBER)) {
        string err = fmt::format("Operator '{}' expects a number, but got '{}'.", dbg.get_lexeme(), "{}");
        _rt.create_type_check_unary(err, val, type_helper::get_number_type_masks());
    }
    llvm::Value* res = _tyhelp.esl_val_to(val, _builder.getDoubleTy());

    if (op == CFG::unary_op::INC_POST) res = _builder.CreateFAdd(res, llvm::ConstantFP::get(_builder.getDoubleTy(), 1.));
    else res = _builder.CreateFSub(res, llvm::ConstantFP::get(_builder.getDoubleTy(), 1.));
    res = _tyhelp.cast_to_esl_val(res);
    codegen_var_store(expr->var, res, types::NUMBER);
    return val;
}
llvm::Value* compiler::codegen_inst_increment(const CFG::unary_op op, const std::shared_ptr<CFG::inst_get> expr, Token dbg) {
    auto inst = expr->instance->codegen(*this);

    auto field_ptr = _inst_builder.inst_field_ptr(inst, expr->instance->expr_type, expr->field);
    llvm::Value* stored_field = val_slot(_bridge, field_ptr, expr->expr_type).load();
    // Set debug to operator after getting field for more correct error messages
    _debug_emitter.emit_new_location(_builder, dbg);
    if (!expr->expr_type.subset_of(types::NUMBER)) {
        string err = fmt::format("Operator '{}' expects a number, field '{}' is '{}'.", dbg.get_lexeme(), expr->field, "{}");
        _rt.create_type_check_unary(err, stored_field, type_helper::get_number_type_masks());
    }

    llvm::Value* res = _tyhelp.esl_val_to(stored_field, _builder.getDoubleTy());
    if (op == CFG::unary_op::INC_POST) res = _builder.CreateFAdd(res, llvm::ConstantFP::get(_builder.getDoubleTy(), 1.));
    else res = _builder.CreateFSub(res, llvm::ConstantFP::get(_builder.getDoubleTy(), 1.));

    res = _tyhelp.cast_to_esl_val(res);
    val_slot(_bridge, field_ptr, types::NUMBER).store(res);
    return stored_field;
}

// Function codegen helpers
llvm::Function* compiler::start_func_def(types::function_type& fn_ty, Token& loc) {
    auto fn = _tyhelp.function(fn_ty);
    _debug_emitter.add_new_func(_builder, fn, fn_ty, loc);

    llvm::BasicBlock* BB = llvm::BasicBlock::Create(*_ctx, "entry", fn);
    _builder.SetInsertPoint(BB);
    return fn;
}
void compiler::declare_func_args(const vector<std::shared_ptr<CFG::var_decl>>& args) {
    // We define the args as locals, when the function is called, the args will be sitting on the stack in order
    // We just assign those positions to each arg
    // First argument is ALWAYS the thread data ptr, and second is obj closure ptr
    int arg_index = 1;
    for (auto var : args) {
        // Don't need to use temp builder when creating alloca since this happens in the first basicblock of the function
        // Since closures capture by value we can make everything a stack variable
        auto slot = _builder.CreateAlloca(_tyhelp.get_esl_val_type(), nullptr, var->dbg_info.var_name.get_lexeme());
        _builder.CreateStore(_in_progress_funcs.top()->getArg(arg_index++), slot);
        _debug_emitter.add_local_var_decl(_builder, slot, var->dbg_info.var_name, true, arg_index);
        // Insert the argument into the pool of variables
        _variables.insert_or_assign(var->uuid, slot);
    }
}

static bool is_postfix(CFG::set_type op) { return op == CFG::set_type::INC_POST || op == CFG::set_type::DEC_POST; }

llvm::Value* compiler::codegen_compound(CFG::set_type op, llvm::Value* stored, llvm::Value* val, const types::type& stored_ty,
    const types::type& val_ty, const string& err, Token dbg) {
    // Also adds strings
    if (op == CFG::set_type::ADD_SET) return codegen_binary_add(stored, val, dbg, stored_ty, val_ty);
    bool stored_num = stored_ty.subset_of(types::NUMBER), val_num = val_ty.subset_of(types::NUMBER);
    if (!stored_num || !val_num) _rt.create_type_check_binary(err, stored, val, type_helper::get_number_type_masks(), !stored_num, !val_num);
    return _tyhelp.cast_to_esl_val(decouple_set_operation(stored, val, op, dbg));
}

llvm::Value* compiler::decouple_set_operation(llvm::Value* stored_val, llvm::Value* new_val, CFG::set_type op_ty, Token dbg) {
    auto num1 = _tyhelp.esl_val_to(stored_val, _builder.getDoubleTy());
    auto num2 = _tyhelp.esl_val_to(new_val, _builder.getDoubleTy());
    switch (op_ty) {
        case CFG::set_type::ADD_SET:
        case CFG::set_type::INC_POST:
            return _builder.CreateFAdd(num1, num2);
        case CFG::set_type::SUB_SET:
        case CFG::set_type::DEC_POST:
            return _builder.CreateFSub(num1, num2);
        case CFG::set_type::MUL_SET:
            return _builder.CreateFMul(num1, num2);
        case CFG::set_type::DIV_SET:
            return _builder.CreateFDiv(num1, num2);
        case CFG::set_type::REM_SET:
            return _builder.CreateFRem(num1, num2);
        case CFG::set_type::AND_SET:
            num1 = _builder.CreateFPToUI(num1, _builder.getInt64Ty());
            num2 = _builder.CreateFPToUI(num2, _builder.getInt64Ty());
            return _builder.CreateUIToFP(_builder.CreateAnd(num1, num2), _builder.getDoubleTy());
        case CFG::set_type::OR_SET:
            num1 = _builder.CreateFPToUI(num1, _builder.getInt64Ty());
            num2 = _builder.CreateFPToUI(num2, _builder.getInt64Ty());
            return _builder.CreateUIToFP(_builder.CreateOr(num1, num2), _builder.getDoubleTy());
        case CFG::set_type::XOR_SET:
            num1 = _builder.CreateFPToUI(num1, _builder.getInt64Ty());
            num2 = _builder.CreateFPToUI(num2, _builder.getInt64Ty());
            return _builder.CreateUIToFP(_builder.CreateXor(num1, num2), _builder.getDoubleTy());
        default: __builtin_unreachable();
    }
    // This will never be hit
}

llvm::Value* compiler::get_arr_element(llvm::Value* arr, llvm::Value* field, bool opt, const types::type& elem_ty, Token dbg) {
    if (!opt) _rt.create_type_check_unary("Array accessor must be a number, got '{}'.", field, type_helper::get_number_type_masks());
    // Check the index first because we need the untagged version of the index for error reporting
    _rt.create_arr_bounds_check("Index {} outside of array range, array size is {}.", arr, field);
    field = _tyhelp.esl_val_to(field, _builder.getDoubleTy());
    field = _builder.CreateFPToSI(field, _builder.getInt64Ty());

    return _bridge.arr(arr).storage().data(field, value_slot(elem_ty)).load();
}

llvm::Value* compiler::get_map_element(llvm::Value* map, llvm::Value* field, bool opt, Token dbg) {
    if (!opt) _rt.create_type_check_unary("Map accessor must be a string, got '{}'.", field,
        obj_type_masks(object::rt_type::STRING));

    map = _builder.CreateCall(safe_get_func("decode_obj"), map);
    field = _builder.CreateCall(safe_get_func("decode_obj"), field);
    return _builder.CreateCall(safe_get_func("hashmap_get"), { map, field }, "map.elem");
}

// arr_write_barrier must be emitted after the storage write, and isn't needed for a Value that is never a reference
llvm::Value* compiler::set_arr_element(llvm::Value* arr, llvm::Value* index, llvm::Value* val, bool opt_idx, CFG::collection_set& expr) {
    if (!opt_idx) _rt.create_type_check_unary("Array accessor must be a number, got '{}'.", index, type_helper::get_number_type_masks());

    _rt.create_arr_bounds_check("Index {} outside of array range, array size is {}.", arr, index);
    index = _tyhelp.esl_val_to(index, _builder.getDoubleTy());
    index = _builder.CreateFPToUI(index, _builder.getInt64Ty());
    rt_arr_ref arr_obj = _bridge.arr(arr);
    auto storage = arr_obj.storage();
    llvm::Value* stored_val = nullptr;
    if (expr.operation_type != CFG::set_type::SET) {
        auto elem_ty = types::element_type(expr.collection->expr_type.intersection(types::ARRAY));
        stored_val = storage.data(index, value_slot(elem_ty)).load();
        val = codegen_compound(expr.operation_type, stored_val, val, elem_ty, expr.to_store->expr_type,
            "Operator expects numbers, array element is '{}', rhs is '{}'.", expr.dbg_info.op);
    }
    auto elem = storage.data(index, value_slot(expr.expr_type));
    elem.store(val);
    if (elem.kind() == slot_kind::val) _builder.CreateCall(safe_get_func("arr_write_barrier"), { arr_obj.ptr(), val });
    return is_postfix(expr.operation_type) ? stored_val : val;
}
llvm::Value* compiler::set_map_element(llvm::Value* map, llvm::Value* field, llvm::Value* val, bool opt_idx, CFG::collection_set& expr) {
    if (!opt_idx) _rt.create_type_check_unary("Map accessor must be a string, got '{}'.", field,
        obj_type_masks(object::rt_type::STRING));

    map = _builder.CreateCall(safe_get_func("decode_obj"), map);
    field = _builder.CreateCall(safe_get_func("decode_obj"), field);
    llvm::Value* stored_val = nullptr;
    if (expr.operation_type != CFG::set_type::SET) {
        auto elem_ty = types::element_type(expr.collection->expr_type.intersection(types::HASHMAP));
        stored_val = _builder.CreateCall(safe_get_func("hashmap_get"), { map, field });
        val = codegen_compound(expr.operation_type, stored_val, val, elem_ty, expr.to_store->expr_type,
            "Operator expects numbers, array element is '{}', rhs is '{}'.", expr.dbg_info.op);
    }
    _builder.CreateCall(safe_get_func("hashmap_set"), { map, field, val });
    return is_postfix(expr.operation_type) ? stored_val : val;
}

// Switch stmt stuff
// For everything except strings
llvm::ConstantInt* compiler::create_switch_constant_int(std::variant<double, bool, void*, string>& constant) {
    switch (constant.index()) {
        case 0: return _builder.getInt64(std::bit_cast<uint64_t>(get<double>(constant)));
        case 1: return _builder.getInt64(get<bool>(constant) ? val_true : val_false);
        case 2: return _builder.getInt64(val_null);
        default: std::unreachable();
    }
}

vector<llvm::BasicBlock*> compiler::create_n_case_blocks(int n) {
    vector<llvm::BasicBlock*> blocks;
    for (int i = 0; i < n; i++) {
        auto case_bb = llvm::BasicBlock::Create(*_ctx, fmt::format("case.{}", i));
        blocks.emplace_back(case_bb);
    }
    return blocks;
}

llvm::Value* compiler::create_seq_cmp(llvm::Value* comp_val, vector<std::pair<std::variant<double, bool, void*, string>, int>>& constants) {
    // Starting index is outside the range of blocks so that if switch executes with it control flow goes to default dest
    llvm::Value* bb_idx = _builder.getInt32(-1);
    for (auto c : constants) {
        llvm::Value* val = _ct.create_constant(c.first);
        // All constants(constant strings are interned) have a unique representation as I64, so ICmpEQ is sufficient
        // comp_val is i64
        llvm::Value* cmp = _builder.CreateICmpEQ(comp_val, val);
        // If comparison is successful bb_idx becomes the index of the block that the switch needs to jump to
        bb_idx = _builder.CreateSelect(cmp, _builder.getInt32(c.second), bb_idx);
    }
    return bb_idx;
}

// Class helpers
llvm::Function* compiler::create_str_to_idx_func(const string& fn_name, const auto& members) {
    llvm::FunctionType* fty = llvm::FunctionType::get(_builder.getInt32Ty(), { _tyhelp.get_esl_val_type() }, false);
    auto fn = llvm::Function::Create(fty, llvm::Function::PrivateLinkage, fn_name, _cur_module.get());

    llvm::BasicBlock* BB = llvm::BasicBlock::Create(*_ctx, "entry", fn);
    _builder.SetInsertPoint(BB);
    llvm::Value* idx = _builder.getInt32(-1);
    for (auto& p : members) {
        auto to_cmp = _ct.create_esl_string(p.first);
        auto cmp = _builder.CreateICmpEQ(fn->getArg(0), to_cmp);
        idx = _builder.CreateSelect(cmp, _builder.getInt32(p.second.slot), idx);
    }
    _builder.CreateRet(idx);
    return fn;
}
void compiler::codegen_method(string classname, CFG::class_method& method, llvm::Constant* subclass_idx_start,
    llvm::Constant* subclass_idx_end) {
    llvm::Function* method_fn = _tyhelp.function(*method.code->fn_ty);
    llvm::Function* checked = _tyhelp.closure_entry(*method.code->fn_ty);
    _in_progress_funcs.emplace(method_fn);
    _debug_emitter.add_new_func(_builder, method_fn, *method.code->fn_ty, method.dbg.name);
    llvm::BasicBlock* BB = llvm::BasicBlock::Create(*_ctx, "entry", _in_progress_funcs.top());
    _builder.SetInsertPoint(BB);
    declare_func_args(method.code->args);

    for (auto s : method.code->block.stmts)
        s->codegen(*this); // Codegen of statements returns nullptr, so we can safely discard it

    // Enclosing function become the active one
    _in_progress_funcs.pop();
    _debug_emitter.pop_scope(_builder, method.dbg.keyword);

    // The entry the method's closure points to: checks `this` and forwards to method_fn
    _tyhelp.set_fn_attrs(checked);
    checked->setGC("statepoint-example");
    _debug_emitter.add_new_func(_builder, checked, *method.code->fn_ty, method.dbg.name);
    _builder.SetInsertPoint(llvm::BasicBlock::Create(*_ctx, "entry", checked));
    _rt.create_inst_class_check(fmt::format("Expected instance of class '{}', got '{}'.", classname, "{}"),
        checked->getArg(1), subclass_idx_start, subclass_idx_end);
    vector<llvm::Value*> args;
    for (auto& arg : checked->args()) args.push_back(&arg);
    _builder.CreateRet(_builder.CreateCall(method_fn, args));
    _debug_emitter.pop_scope(_builder, method.dbg.keyword);

    // Set insertion point to the end of the enclosing method
    _builder.SetInsertPoint(&_in_progress_funcs.top()->back());
}

// Multithreading
llvm::Function* compiler::create_thread_wrapper(llvm::FunctionType* func_type, int num_args) {
    llvm::FunctionType* fty = llvm::FunctionType::get(_builder.getPtrTy(), { _builder.getPtrTy() }, false);
    auto fn = llvm::Function::Create(fty, llvm::Function::PrivateLinkage, "threadWrapper", _cur_module.get());
    fn->addFnAttr("uwtable", "sync");

    llvm::BasicBlock* BB = llvm::BasicBlock::Create(*_ctx, "entry", fn);
    _builder.SetInsertPoint(BB);
    // thd_init copies the func ptr and args here, into the frame the gc scans from then on
    auto base = _builder.CreateAlloca(_builder.getInt64Ty(), _builder.getInt32(num_args + 1), "args");
    llvm::Value* frame_addr = _builder.CreateIntrinsic(_builder.getPtrTy(), llvm::Intrinsic::frameaddress, { _builder.getInt32(0) });
    _builder.CreateCall(safe_get_func("thd_init"), { frame_addr, fn->getArg(0), base });

    vector<llvm::Value*> args;
    for (int i = 0; i < num_args; i++) {
        llvm::Value* gep = _builder.CreateConstInBoundsGEP1_32(_tyhelp.get_esl_val_type(), base, i + 1);
        args.push_back(_builder.CreateLoad(_tyhelp.get_esl_val_type(), gep));
    }
    llvm::Value* func_ptr = _builder.CreateLoad(_builder.getPtrTy(), base);

    _builder.CreateCall(func_type, func_ptr, args);

    _builder.CreateCall(safe_get_func("thd_destruct"));
    _builder.CreateRet(llvm::ConstantPointerNull::get(_builder.getPtrTy()));

    llvm::verifyFunction(*fn);

    // Set insertion point to the end of the enclosing function
    _builder.SetInsertPoint(&_in_progress_funcs.top()->back());
    return fn;
}

void compiler::setup_thread_creation(llvm::FunctionCallee callee, vector<llvm::Value*>& args) {
    // alloca content: func ptr + args
    llvm::AllocaInst* alloca = _builder.CreateAlloca(_builder.getInt64Ty(), _builder.getInt32(args.size() + 1), "args");
    for (int i = 0; i < args.size(); i++) {
        llvm::Value* ptr = _builder.CreateConstInBoundsGEP1_32(_builder.getInt64Ty(), alloca, i + 1, fmt::format("{}.arg", i));
        _builder.CreateStore(args[i], ptr);
    }
    // Store pointer to func in first slot of alloca
    _builder.CreateStore(callee.getCallee(), alloca);
    llvm::Function* wrapper = create_thread_wrapper(callee.getFunctionType(), args.size());
    // C++ function that actually calls pthread_create and also does cleanup when a thread dies
    _builder.CreateCall(safe_get_func("create_new_thd"), { wrapper, alloca, _builder.getInt64(args.size() + 1) });
}

// Misc

llvm::Function* compiler::safe_get_func(const string& name) {
    return _bridge.fn(name);
}

llvm::Value* compiler::codegen_var_read(std::shared_ptr<CFG::var_decl> var, const types::type& ty) {
    switch (var->kind) {
        case CFG::var_kind::LOCAL: {
            return _builder.CreateLoad(_tyhelp.get_esl_val_type(), _variables.at(var->uuid), "load.local");
        }
        // A root: the collector reads and rewrites it and other threads store to it
        case CFG::var_kind::GLOBAL:
            return val_slot(_bridge, _variables.at(var->uuid), ty, "load.gvar").load();
        // Never stored to and never registered as a root, it only holds its constant closure
        case CFG::var_kind::GLOBAL_FUNC: {
            return _builder.CreateLoad(_tyhelp.get_esl_val_type(), _variables.at(var->uuid), "load.gvar");
        }
    }
    std::unreachable();
}

llvm::Value* compiler::codegen_var_store(std::shared_ptr<CFG::var_decl> var, llvm::Value* to_store, const types::type& ty) {
    if (var->kind == CFG::var_kind::GLOBAL)
        val_slot(_bridge, _variables.at(var->uuid), ty).store(to_store);
    else
        _builder.CreateStore(to_store, _variables.at(var->uuid));
    return to_store;
}

void compiler::generate_native_funcs(fast_map<string, std::shared_ptr<types::function_type>>& natives) {
    auto add_native_fn = [&](const types::function_type& type) {
        // Functions are declared as private, natives need to fix up the linkage
        llvm::Function* func = _tyhelp.function(type);
        func->setLinkage(llvm::Function::ExternalLinkage);

        auto type_erased_fn = llvm::ConstantExpr::getBitCast(func, _builder.getPtrTy());
        // Create function constant
        llvm::Constant* fn_c = rt_closure_ref::const_build(_bridge, type.params.size(), 0, type_erased_fn,
            _ct.create_const_str(type.name));
        // Creates a place in memory for the function and stores it there
        llvm::Constant* fn_loc = _ct.store_const_obj(fn_c);
        return _ct.const_obj_to_val(fn_loc, rt_closure_ref::tag);
    };
    for (auto& [name, type] : natives) _native_functions[name] = add_native_fn(*type);
}
#pragma endregion
