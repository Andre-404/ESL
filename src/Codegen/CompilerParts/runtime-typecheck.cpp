#include "runtime-typecheck.h"
#include "ir-utils.h"
#include "../../Includes/fmt/core.h"

#include "llvm/IR/Module.h"

enum class rterr_ty : uint8_t {
    WRONG_TYPE,
    WRONG_TYPE_BINARY,
    ARG_CNT,
    INST_FIELD,
    OUT_OF_BOUNDS
};
constexpr unsigned operator+(rterr_ty const val) { return static_cast<byte>(val); }

rt_inst_ref runtime_typecheck::checked_inst(const string& err, llvm::Value* val) const {
    create_type_check_unary(err, val, obj_type_masks(rt_inst_ref::tag));
    return _bridge.inst(val);
}
rt_arr_ref runtime_typecheck::checked_arr(const string& err, llvm::Value* val) const {
    create_type_check_unary(err, val, obj_type_masks(rt_arr_ref::tag));
    return _bridge.arr(val);
}

void runtime_typecheck::create_type_check_fail(const string& err, llvm::Value* val) const {
    auto int_max = _b.getInt64(UINT64_MAX);
    auto cast_val = _tyhelp.esl_val_to(val, _b.getInt64Ty());
    _bridge.call(
        "rt_error",
        { _ct.create_const_str(err), _b.getInt8(+rterr_ty::WRONG_TYPE), cast_val, int_max, int_max }
    );
    _b.CreateUnreachable();
}

// All type info is contained inside the 64bits of the NaN boxed value, so we can just ICmp
// rt_error requires that the unused arguments be UINT64_MAX
void runtime_typecheck::create_type_check_unary(const string& err, llvm::Value* const val, std::tuple<uint64_t, uint64_t, bool> masks) const {
    auto [expected, mask, use_neq] = masks;

    auto cast_val = _tyhelp.esl_val_to(val, _b.getInt64Ty());
    auto expected_type = _b.getInt64(expected);
    auto cond = _b.CreateICmpEQ(_b.CreateAnd(cast_val, mask), expected_type, "type.check");
    if (use_neq) cond = _b.CreateNot(cond);

    cond = _b.CreateIntrinsic(_b.getInt1Ty(), llvm::Intrinsic::expect, { cond, _b.getInt1(true) });
    create_if(_b, _b.CreateNot(cond),
        [&]() {
            auto int_max = _b.getInt64(UINT64_MAX);
            _bridge.call(
                "rt_error",
                { _ct.create_const_str(err), _b.getInt8(+rterr_ty::WRONG_TYPE), cast_val, int_max, int_max }
            );
            _b.CreateUnreachable();
        },
        []() {}
    );
}
void runtime_typecheck::create_type_check_binary(
    const string& err, llvm::Value* const lhs, llvm::Value* const rhs, std::tuple<uint64_t, uint64_t, bool> masks,
    bool check_lhs, bool check_rhs
) const {
    auto [expected, mask, use_neq] = masks;

    auto cast_lhs = _tyhelp.esl_val_to(lhs, _b.getInt64Ty());
    auto cast_rhs = _tyhelp.esl_val_to(rhs, _b.getInt64Ty());
    auto expected_type = _b.getInt64(expected);

    auto check = [&](llvm::Value* val, const char* name) -> llvm::Value* {
        auto cond = _b.CreateICmpEQ(_b.CreateAnd(val, mask), expected_type, name);
        return use_neq ? _b.CreateNot(cond) : cond;
    };
    auto cond_lhs = check_lhs ? check(cast_lhs, "type.check.lhs") : _b.getTrue();
    auto cond_rhs = check_rhs ? check(cast_rhs, "type.check.rhs") : _b.getTrue();
    auto cond = _b.CreateAnd(cond_lhs, cond_rhs);
    cond = _b.CreateIntrinsic(_b.getInt1Ty(), llvm::Intrinsic::expect, { cond, _b.getInt1(true) });
    create_if(_b, _b.CreateNot(cond),
        [&]() {
            auto int_max = _b.getInt64(UINT64_MAX);
            auto str = _ct.create_const_str(err);
            _bridge.call(
                "rt_error",
                { str, _b.getInt8(+rterr_ty::WRONG_TYPE_BINARY), cast_lhs, cast_rhs, int_max }
            );
            _b.CreateUnreachable();
        },
        []() {}
    );
}
void runtime_typecheck::create_arg_count_check(const string& err, llvm::Value* closure, uint8_t expected_arity) const {
    auto arg_num = _bridge.closure(closure).arity().load();

    auto cond = _b.CreateICmpNE(arg_num, _b.getInt8(expected_arity));
    cond = _b.CreateIntrinsic(_b.getInt1Ty(), llvm::Intrinsic::expect, { cond, _b.getInt1(false) });
    create_if(_b, cond,
        [&]() {
            auto int_max = _b.getInt64(UINT64_MAX);
            auto str = _ct.create_const_str(err);
            _bridge.call(
                "rt_error",
                {
                    str, _b.getInt8(+rterr_ty::ARG_CNT),
                    _tyhelp.esl_val_to(closure, _b.getInt64Ty()),
                    _b.getInt64(expected_arity), int_max
                }
            );
            _b.CreateUnreachable();
        },
        []() {}
    );
}
void runtime_typecheck::create_arr_bounds_check(const string& err, llvm::Value* arr, llvm::Value* index) const {
    llvm::Value* upperbound = _bridge.arr(arr).size().load();
    upperbound = _b.CreateZExt(upperbound, _b.getInt64Ty());

    // Index can be negative
    auto cast_index = _b.CreateFPToSI(_tyhelp.esl_val_to(index, _b.getDoubleTy()), _b.getInt64Ty(), "index");
    auto cond = _b.CreateICmpSGE(cast_index, upperbound);
    auto cond2 = _b.CreateICmpSLT(cast_index, _b.getInt64(0));
    cond = _b.CreateOr(cond, cond2, "out.of.bounds");
    cond = _b.CreateIntrinsic(_b.getInt1Ty(), llvm::Intrinsic::expect, { cond, _b.getInt1(false) });

    create_if(_b, cond,
        [&]() {
            auto int_max = _b.getInt64(UINT64_MAX);
            auto str = _ct.create_const_str(err);
            auto cast_array = _tyhelp.esl_val_to(arr, _b.getInt64Ty());
            _bridge.call(
                "rt_error",
                { str, _b.getInt8(+rterr_ty::OUT_OF_BOUNDS), cast_array, cast_index, int_max }
            );
            _b.CreateUnreachable();
        },
        []() {}
    );
}
// Only reports the error, the caller has already checked for the field
void runtime_typecheck::create_inst_no_field(const string& err, const string& field, llvm::Value* inst) const {
    auto cast_inst = _tyhelp.esl_val_to(inst, _b.getInt64Ty());
    auto int_max = _b.getInt64(UINT64_MAX);
    auto str = _ct.create_const_str(err);
    auto field_str = _ct.create_const_str(field);
    // rt_error takes int64s and casts this one back to a ptr
    field_str = llvm::ConstantExpr::getPtrToInt(field_str, _b.getInt64Ty());
    _bridge.call(
        "rt_error",
        { str, _b.getInt8(+rterr_ty::INST_FIELD), cast_inst, field_str, int_max }
    );
}
void runtime_typecheck::create_inst_class_check(
    const string& err, llvm::Value* inst, llvm::Constant* subclass_idx_start, llvm::Constant* subclass_idx_end
) const {
    llvm::Value* cond = _bridge.call("is_inst_of_class", { inst, subclass_idx_start, subclass_idx_end });
    cond = _b.CreateIntrinsic(_b.getInt1Ty(), llvm::Intrinsic::expect, { cond, _b.getInt1(true) });
    create_if(_b, _b.CreateNot(cond),
       [&]() {
            auto int_max = _b.getInt64(UINT64_MAX);
            auto str = _ct.create_const_str(err);
            _bridge.call(
                "rt_error",
                { str, _b.getInt8(+rterr_ty::WRONG_TYPE),
                    _tyhelp.esl_val_to(inst, _b.getInt64Ty()), int_max, int_max
                }
            );
            _b.CreateUnreachable();
       },
       []() {}
   );
}

llvm::FunctionCallee runtime_typecheck::create_fun_call(llvm::Value* closure_val, const types::type& ty, int argc) const {
    if (!ty.subset_of(types::FUNCTION))
        create_type_check_unary("Expected a function for a callee, got '{}'.", closure_val, obj_type_masks(rt_closure_ref::tag));

    auto functions = types::functions(ty);
    if (functions.empty() || std::ranges::any_of(functions, [&](auto fn) { return fn->params.size() != argc; }))
        create_arg_count_check(fmt::format("Function {} being called with {} arguments when it accepts {}.", "{}", argc, "{}"),
            closure_val, argc);
    else if (auto function = types::single_function(ty)) return _tyhelp.closure_entry(*function);

    auto fn_ptr = _bridge.closure(closure_val).func().load();
    return { _tyhelp.get_func_type(argc), _b.CreateBitCast(fn_ptr, _b.getPtrTy()) };
}

void runtime_typecheck::create_weighted_switch(llvm::Value* cond, vector<std::tuple<int, llvm::BasicBlock*, int>> cases) const {
    auto sw = _b.CreateSwitch(cond, std::get<1>(cases.front()));
    // Convert weights to LLVM constants. branch_weights needs one entry per successor, and the
    // default block is a successor too, so its weight goes in before the cases.
    std::vector<llvm::Metadata*> weights;
    weights.push_back(llvm::MDString::get(_b.getContext(), "branch_weights"));
    weights.push_back(llvm::ConstantAsMetadata::get(_b.getInt32(std::get<2>(cases.front()))));

    for (auto [_case, BB, weight] : cases | std::views::drop(1)) {
        sw->addCase(_b.getInt8(_case), BB);
        weights.push_back(llvm::ConstantAsMetadata::get(_b.getInt32(weight)));
    }

    sw->setMetadata(
        llvm::LLVMContext::MD_prof, llvm::MDNode::get(_b.getContext(), weights)
    );
}
