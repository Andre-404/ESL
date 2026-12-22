#include "build-modules.h"

ankerl::unordered_dense::map<string, types::tyPtr>& CFG::native_functions() {
    using enum types::TypeFlag;
    using types::getBasicType;
    static auto natives = [] {
        ankerl::unordered_dense::map<string, types::tyPtr> table;
        auto declare = [&](string name, int param_count, types::tyPtr result) {
            table.emplace(std::move(name), std::make_shared<types::FunctionType>(param_count, result));
        };
        declare("print", 1, getBasicType(NIL));
        declare("to_string", 1, getBasicType(STRING));
        declare("ms_since_epoch", 0, getBasicType(NUMBER));
        declare("arr_push", 2, std::make_shared<types::ArrayType>(getBasicType(ANY)));
        declare("input", 0, getBasicType(STRING));
        declare("as_number", 1, getBasicType(NUMBER));
        declare("cpu_clock", 0, getBasicType(NUMBER));
        declare("clocks_per_sec", 0, getBasicType(NUMBER));
        declare("random_num", 0, getBasicType(NUMBER));
        declare("add_cleanup", 3, getBasicType(NUMBER));
        declare("remove_cleanup", 1, getBasicType(BOOL));
        declare("mtx_new", 0, getBasicType(MUTEX));
        declare("mtx_lock", 1, getBasicType(NIL));
        declare("mtx_unlock", 1, getBasicType(NIL));
        return table;
    }();
    return natives;
}
