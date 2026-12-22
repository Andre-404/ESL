#include "value.h"
#include "../Includes/fmt/core.h"
#include "Objects/objects.h"

using namespace object;

// Objects being printed, innermost first. Lives on the stack, which pins them, so their addresses can be compared
struct open_obj {
    rt_obj* obj;
    const open_obj* outer;
};

static string to_str(Value x, const open_obj* outer);

static string obj_to_str(const open_obj& open) {
    auto obj = open.obj;
    switch (obj->type()) {
        case rt_type::STRING: return string(static_cast<rt_string*>(obj)->view());
        case rt_type::ARRAY: {
            auto arr = static_cast<rt_arr*>(obj);
            string str = "[";
            for (auto& slot : arr->get_data()) {
                gc::poll();
                str.append(" " + to_str(gc::read_ref(slot), &open)).append(",");
            }
            if (arr->size() > 0) str.erase(str.size() - 1);
            return str.append(" ]");
        }
        case rt_type::CLOSURE: return "<" + string(static_cast<rt_closure*>(obj)->name()) + ">";
        case rt_type::INSTANCE: return "<" + string(static_cast<rt_inst*>(obj)->get_class()->name) + " instance>";
        case rt_type::MUTEX: return "<mutex>";
        case rt_type::BUFFER: return "<buffer>";
        case rt_type::HASH_MAP: {
            auto map = static_cast<rt_hashmap*>(obj);
            string str = "{";
            map->for_each([&](Value key, Value val) {
                gc::poll();
                str.append(" \"").append(as<rt_string>(key)->view()).append("\" : ");
                str.append(to_str(val, &open)).append(",");
            });
            if (map->size() > 0) str.erase(str.size() - 1);
            return str.append(" }");
        }
        default: return "cannot stringfy object";
    }
}

static string to_str(Value x, const open_obj* outer) {
    if (is_int(x)) {
        // int64_t can't hold integral doubles from 2^63 up, fmt prints those (slower)
        // + 0.0 makes -0 print as 0
        double r = std::round(decode_num(x)) + 0.0;
        return std::abs(r) < 9223372036854775808.0 ? std::to_string(int64_t(r)) : fmt::format("{:.0f}", r);
    }
    if (is_num(x)) return std::to_string(decode_num(x));
    if (is_bool(x)) return decode_bool(x) ? "true" : "false";
    if (!is_obj(x)) return "null";

    auto obj = decode_obj(x);
    for (auto o = outer; o; o = o->outer)
        if (o->obj == obj) return fmt::format("[Circular ref {:#08x}]", reinterpret_cast<uint64_t>(obj));
    return obj_to_str({ obj, outer });
}

string val_to_str(Value x) { return to_str(x, nullptr); }

string val_type_str(Value x) {
    if (is_num(x)) return "<number>";
    if (is_bool(x)) return "<bool>";
    if (!is_obj(x)) return "<null>";
    switch (decode_obj(x)->type()) {
        case rt_type::ARRAY: return "<array>";
        case rt_type::CLOSURE: return "<function>";
        case rt_type::INSTANCE: return "<instance: " + string(as<rt_inst>(x)->get_class()->name) + ">";
        case rt_type::STRING: return "<string>";
        case rt_type::HASH_MAP: return "<hash map>";
        case rt_type::BUFFER: return "<buffer>";
        case rt_type::FILE_HANDLE: return "<file>";
        case rt_type::MUTEX: return "<mutex>";
        default: return "error, couldn't determine type of value";
    }
}

bool equals(Value x, Value y) {
    if (is_num(x) && is_num(y)) return decode_num(x) == decode_num(y);
    if (is<rt_string>(x) && is<rt_string>(y)) return as<rt_string>(x)->compare(as<rt_string>(y));
    return x == y;
}
