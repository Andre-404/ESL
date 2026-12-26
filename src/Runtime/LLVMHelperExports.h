#pragma once
#include "../Includes/fmt/core.h"
#include "../Includes/rpmalloc/rpmalloc.h"
#include "Objects/objects.h"
#include "esl-gc-helpers.h"
#include "rt-error.h"
#include "Objects/string-interner.h"
#include <stdarg.h>
#include "JIT/JIT.h"
#include <unwind.h>
#include <pthread.h>

using namespace object;


// Functions which the compiler calls, separate from the native functions provided by the language as part of runtime library
#define EXPORT extern "C" DLLEXPORT

EXPORT NOINLINE void safepoint(){
    gc::poll();
}

// A bit hacky, but we only ever need a maximum of 3 values for errors, what does values are(ESL "Value"s, char ptrs..)
// is up to the error type to interpret
EXPORT void rt_error(const char* msg, uint8_t errType, uint64_t val1, uint64_t val2, uint64_t val3){
    string str(msg);
    switch(errType){
        case +runtimeErrorType::WRONG_TYPE: {
            auto type = val_type_str(val1);
            str = fmt::vformat(msg, fmt::make_format_args(type));
            break;
        }
        case +runtimeErrorType::WRONG_TYPE_BINARY:{
            auto lhsType = val_type_str(val1);
            auto rhsType = val_type_str(val2);
            str = fmt::vformat(msg, fmt::make_format_args(lhsType, rhsType));
            break;
        }
        case +runtimeErrorType::ARG_CNT:{
            auto funcName = as<rt_closure>(val1)->name();
            auto funcArity = as<rt_closure>(val1)->arity();
            auto wrongArgCount = val2;
            str = fmt::vformat(msg, fmt::make_format_args(funcName, funcArity, wrongArgCount));
            break;
        }
        case +runtimeErrorType::INST_FIELD:{
            string instType = val_type_str(val1);
            char* field = reinterpret_cast<char*>(val2);
            str = fmt::vformat(msg, fmt::make_format_args(instType, std::string_view(field)));
            break;
        }
        case +runtimeErrorType::OUT_OF_BOUNDS:{
            auto array = as<rt_arr>(val1);
            auto arrCnt = array->get_data().size();
            // Hacky, but index is a signed 64bit num, and reinterpret cast doesn't let you convert uint->int
            auto index = *reinterpret_cast<int64_t*>(&val2);
            str = fmt::vformat(msg, fmt::make_format_args(index, arrCnt));
            break;
        }
    }
    std::cout<<str<<std::endl;
    _Unwind_Backtrace([](struct _Unwind_Context* context, void* arg){
        uint64_t ip = (uint64_t)_Unwind_GetIP(context);
        // This takes care of printing
        ESLJIT::getJIT().addressToFunc(ip);
        return _URC_NO_REASON;
    }, nullptr);
    exit(64);
}
// The function of a closure, the class of an instance, the value of a bool, the tag of any other value
static uint64_t type_id(Value val){
    if(is<rt_closure>(val)) return reinterpret_cast<uint64_t>(as<rt_closure>(val)->fn());
    if(is<rt_inst>(val)) return reinterpret_cast<uint64_t>(as<rt_inst>(val)->get_class());
    if(is_num(val)) return 0;
    if(is_bool(val)) return val;
    return val & (is_obj(val) ? mask_tag | mask_rt_type : mask_tag);
}
// For -check-types: exits with an error if the value has none of the types that were inferred for it
EXPORT void check_type(Value val, const uint64_t* type_ids, uint32_t count){
    if(!std::ranges::contains(std::span(type_ids, count), type_id(val)))
        rt_error("Type inference is wrong, this can't be '{}'.", +runtimeErrorType::WRONG_TYPE, val, 0, 0);
}
// Both values are known to be strings
EXPORT Value str_add(Value lhs, Value rhs){
    return encode_obj(as<rt_string>(lhs)->concat(as<rt_string>(rhs)));
}

EXPORT Value str_cmp(Value lhs, Value rhs){
    return encode_bool(as<rt_string>(lhs)->compare(as<rt_string>(rhs)));
}

EXPORT Value alloc_arr(uint32_t arrSize){
    // The constructor sizes the storage to bit_ceil(arrSize), so the caller can safely write arrSize elements
    return encode_obj(gc::esl_make_gc<rt_arr>(0, arrSize));
}

EXPORT gc::tcb_handle* gc_init(uint8_t* gcFlag){
    gc::init_gc(*gcFlag);
    object::string_interner::init();
    return gc::create_tcb(nullptr, 0);
}

// TODO: right now we cant allocate this because it uses ankerl::unordered and that can cause issues
EXPORT Value create_hashmap(int nFields, ...){
    auto map = gc::esl_make_gc<rt_hashmap>(0);
    va_list ap;
    va_start(ap, nFields);
    for(int i=0; i<nFields; i++){
        auto k = as<rt_string>(va_arg(ap, Value));
        map->insert_or_assign(k, va_arg(ap, Value));
    }
    va_end(ap);
    return encode_obj(map);
}

// The env comes back zeroed, the jitted caller fills it
EXPORT rt_closure* create_closure(void* fn, uint8_t arity, char* name, int upvalCount){
    return gc::esl_make_gc<rt_closure>(upvalCount*sizeof(Value), arity, upvalCount, fn, name);
}

EXPORT void gc_add_root(Value* ptr){
    gc::register_root(ptr);
}

// Slow paths of gc_read_val/gc_read_ptr
EXPORT [[clang::preserve_all]] Value gc_heal_val(Value* slot, Value seen) {
    return gc::heal_word(slot, seen);
}
EXPORT [[clang::preserve_all]] size_t gc_heal_ptr(size_t* slot, size_t seen) {
    return gc::heal_ptr(slot, seen);
}

EXPORT Value hashmap_get(rt_hashmap* map, rt_string* key){
    if (auto v = map->find(key); v) return gc::read_ref(*v);
    return val_null;
}

// Can't error since if str isn't in map it's inserted as a new value
EXPORT void hashmap_set(rt_hashmap* map, rt_string* key, Value v){
    map->insert_or_assign(key, v);
}

EXPORT rt_inst* create_inst(comp_class* klass, Value* fields) {
    return gc::esl_make_gc<rt_inst>(klass->fieldsArrLen*sizeof(Value), klass, fields);
}

EXPORT void intern_str(Value val){
    object::string_interner::get().intern(as<rt_string>(val));
}

using wrapper = void*(*)(void*);

EXPORT void create_new_thd(wrapper llvmWrapper, int64_t* alloca, int64_t argc){
    auto mem = rpmalloc(argc*sizeof(Value));
    memcpy(mem, alloca, argc*sizeof(Value));
    auto tcb = gc::create_tcb(mem, argc);
    pthread_t p;
    // The tcb is already registered, and a thread that never runs would keep its args alive for good
    if (auto err = pthread_create(&p, nullptr, llvmWrapper, tcb)) {
        fmt::print(stderr, "Failed to create a thread: {}\n", std::strerror(err));
        std::abort();
    }
    pthread_detach(p);
}

EXPORT void thd_init(uintptr_t* frameAddr, gc::tcb_handle* handle, int64_t* args){
    gc::set_tcb(handle);
    auto start = gc::init_thd(handle, frameAddr);
    if (start.empty()) return;
    memcpy(args, start.data(), start.size_bytes());
    rpfree(start.data());
}

EXPORT void thd_destruct(){
    gc::delete_tcb(gc::read_tcb());
}

EXPORT void flush_wb() {
    gc::push_wbbuf(gc::read_tcb());
}

// Main returning ends the program and kills the threads that haven't finished. _Exit skips the static
// destructors and the JIT teardown, which would pull memory out from under them
EXPORT void end_program() {
    gc::end_gc();
    auto s = gc::stats();
    fmt::print("GC pause metrics over {} cycle(s) (last / max / avg ms):\n", s.cycles);
    std::pair<const char*, gc::phase_stats> rows[] = { { "pause", s.pause }, { "ttsp", s.ttsp }, { "stw", s.stw },
                                                       { "mark", s.mark }, { "copy", s.copy }, { "sweep", s.sweep } };
    for (auto [name, p] : rows)
        fmt::print("  {:<6} {:.3f} / {:.3f} / {:.3f}\n", name, p.last_ms, p.max_ms, p.avg_ms);
    auto mb = [](size_t b) { return double(b) / (1 << 20); };
    fmt::print("GC heap (MB): {:.2f} allocated, {:.2f} copied in {} cycle(s), {:.2f} live, {:.2f} in use, {:.2f} resident\n\n",
               mb(s.allocated_bytes), mb(s.copied_bytes), s.copying_cycles, mb(s.live_bytes),
               mb(s.heap_in_use_bytes), mb(s.heap_resident_bytes));
    // Not fflush(nullptr): that locks every stream, and a thread blocked in input() holds stdin's
    std::fflush(stdout);
    std::_Exit(0);
}

#undef EXPORT
