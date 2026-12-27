#include "comptime-values.h"
#include "../../Runtime/value.h"

llvm::Constant* comptime_values::create_esl_string(const string& str) {
    if (_esl_strings.contains(str)) return _esl_strings[str];
    const auto val = const_obj_to_val(store_const_obj(rt_string_ref::const_build(_bridge, str)), rt_string_ref::tag);
    _esl_strings[str] = val;
    return val;
}

llvm::Constant* comptime_values::create_method_obj(const std::string& name, uint8_t arity, llvm::Function* method_ptr) {
    // Every function is converted to a closure(if even it has 0 freevars) for ease of use when calling.
    // Methods can't capture surrounding context, so the env is always empty.
    return rt_closure_ref::const_build_aligned(_bridge, arity, 0,
        llvm::ConstantExpr::getBitCast(method_ptr, _b.getPtrTy()), create_const_str(name)
    );
}

llvm::Constant* comptime_values::const_obj_to_val(llvm::Constant* obj, object::rt_type type) const {
    // Same as encode_obj: a byte offset rather than ptrtoint to keep pointer provenance
    auto tagged = llvm::ConstantExpr::getGetElementPtr(_b.getInt8Ty(), obj, _b.getInt64(tag_obj | +type));
    return llvm::ConstantExpr::getAddrSpaceCast(tagged, _tyhelper.get_esl_val_type());
}

llvm::GlobalVariable* comptime_values::store_const_obj(llvm::Constant* obj) const {
    auto gv = new llvm::GlobalVariable(*_b.GetInsertBlock()->getModule(), obj->getType(), true,
        llvm::GlobalVariable::LinkageTypes::PrivateLinkage, obj, "internal.const.obj"
    );
    // 16 because const_obj_to_val tags the address, and the tag occupies the low 4 bits
    gv->setAlignment(llvm::Align(16));
    return gv;
}

llvm::Constant* comptime_values::create_const_str(const string& str) {
    if (_c_strings.contains(str)) return _c_strings[str];
    auto constant = _b.CreateGlobalString(str, "internal.string");
    _c_strings[str] = constant;
    return constant;
}

// Returns i64 constant
llvm::Constant* comptime_values::create_constant(const std::variant<double, bool, void*, string>& constant) {
    switch (constant.index()) {
        case 0: {
            return llvm::ConstantExpr::getBitCast(
                llvm::ConstantFP::get(
                    _b.getContext(), llvm::APFloat(get<double>(constant))
                ),
                _b.getInt64Ty()
            );
        }
        case 1: {
            return _b.getInt64(
                get<bool>(constant) ? val_true : val_false
            );
        }
        case 2: return _b.getInt64(val_null);
        case 3: {
            return _tyhelper.esl_const_to(
                create_esl_string(get<string>(constant)), _b.getInt64Ty()
            );
        }
        default: std::unreachable();
    }
}
