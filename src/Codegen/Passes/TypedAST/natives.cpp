#include "build-modules.h"

using namespace types;

// Natives have generic signatures. In Kotlin the one of arr_push would be
// fun <T> arr_push(arr: Array<in T>, value: T)
// Type inference can't look at the code of a native. If it stores, returns or calls an argument, the signature has to
// say so, otherwise the types are wrong
static generic_param T;
// An array that the native stores a T in. As a result, it's the array that was passed to the native
static generic_param array { ARRAY, { T } };
// A function that the native calls with a T
static generic_param callback { FUNCTION, { T } };

ankerl::unordered_dense::map<string, std::shared_ptr<FunctionType>>& CFG::native_functions() {
    static auto natives = [] {
        ankerl::unordered_dense::map<string, std::shared_ptr<FunctionType>> table;
        auto declare = [&](string name, vector<type> params, type result) {
            auto native = std::make_shared<FunctionType>(name, std::move(params));
            native->result = std::move(result);
            native->is_native = true;
            table.emplace(std::move(name), native);
        };
        declare("print", { ANY }, NIL);
        declare("to_string", { ANY }, STRING);
        declare("ms_since_epoch", {}, NUMBER);
        declare("arr_push", { array, T }, array);
        declare("input", {}, STRING);
        declare("as_number", { NUMBER | STRING }, NUMBER);
        declare("cpu_clock", {}, NUMBER);
        declare("clocks_per_sec", {}, NUMBER);
        declare("random_num", {}, NUMBER);
        declare("add_cleanup", { ANY, callback, T }, NUMBER);
        declare("remove_cleanup", { NUMBER }, BOOL);
        declare("mtx_new", {}, MUTEX);
        declare("mtx_lock", { MUTEX }, NIL);
        declare("mtx_unlock", { MUTEX }, NIL);
        return table;
    }();
    return natives;
}
