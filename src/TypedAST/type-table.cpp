#include "type-rules.h"

using namespace types;

static const generic T = ANY;
// array<in T>: values of type T are stored in the array. For a function, T is its argument
static generic_type in(generic_type container, const generic& type) { container.in = type; return container; }
// array<out T>: values that are read from the array have type T. For a function, T is what it returns
static generic_type out(generic_type container, const generic& type) { container.out = type; return container; }
static generic_type anything_but(const type& values) { generic_type result = ANY; result.except = values; return result; }
static constexpr kind_set NOT_NIL = ANY & ~kind_set(NIL);

namespace types::table {
    const vector<rule> add {
        { { NUMBER, NUMBER }, NUMBER },
        { { STRING, STRING }, STRING }
    };
    // - * / % & | ^ << >>
    const vector<rule> arithmetic { { { NUMBER, NUMBER }, NUMBER } };
    // < <= > >=
    const vector<rule> order { { { NUMBER, NUMBER }, BOOL } };
    // -a ~a a++ a--
    const vector<rule> negate { { { NUMBER }, NUMBER } };
    const vector<rule> logical_not {
        { { TRUE }, FALSE },
        { { FALSE }, TRUE }
    };

    // Values of the same kind can be equal. Two nulls always are
    const vector<rule> equal {
        { { T, T }, TRUE },
        { { NOT_NIL, ANY }, FALSE },
        { { ANY, NOT_NIL }, FALSE }
    };
    const vector<rule> not_equal {
        { { T, T }, FALSE },
        { { NOT_NIL, ANY }, TRUE },
        { { ANY, NOT_NIL }, TRUE }
    };
    vector<rule> is(const class_type& klass) {
        return {
            { { klass.instances }, TRUE },
            { { anything_but(klass.instances) }, FALSE }
        };
    }

    // a[b], null if the hashmap doesn't have the key
    const vector<rule> index {
        { { out(ARRAY, T), NUMBER }, T },
        { { out(HASHMAP, T), STRING }, T },
        { { HASHMAP, STRING }, NIL }
    };
    // a[b] = c
    const vector<rule> set_index {
        { { in(ARRAY, T), NUMBER, T }, T },
        { { in(HASHMAP, T), STRING, T }, T }
    };
    // `new` and literals start with an empty array, hashmap or instance
    vector<rule> make(alloc_site& site) { return { { {}, type(site) } }; }
    // Adds a value of a literal to its array or hashmap, and gives back that array or hashmap
    static const generic collection = in(ARRAY | HASHMAP, T);
    const vector<rule> insert { { { collection, T }, collection } };
    // a(...) and a.x(...)
    const vector<rule> call { { {}, ANY, "", true } };
    vector<rule> call_method(const string& name) { return { { {}, ANY, name, true } }; }
    // a.x and a.x = b
    vector<rule> member(const string& name) { return { { { out(INSTANCE, T) }, T, name } }; }
    vector<rule> set_member(const string& name) { return { { { in(INSTANCE, T), T }, T, name } }; }
}

// Type inference can't look at the code of a native. If a native stores, returns or calls an argument, its rule has to say so
static const generic array = in(ARRAY, T);
static const ankerl::unordered_dense::map<string, rule> natives {
    { "print", { { ANY }, NIL } },
    { "to_string", { { ANY }, STRING } },
    { "ms_since_epoch", { {}, NUMBER } },
    // Returns its first argument
    { "arr_push", { { array, T }, array } },
    { "input", { {}, STRING } },
    { "as_number", { { NUMBER | STRING }, NUMBER } },
    { "cpu_clock", { {}, NUMBER } },
    { "clocks_per_sec", { {}, NUMBER } },
    { "random_num", { {}, NUMBER } },
    // Calls the function with the last argument
    { "add_cleanup", { { ANY, in(FUNCTION, T), T }, NUMBER } },
    { "remove_cleanup", { { NUMBER }, BOOL } },
    { "mtx_new", { {}, MUTEX } },
    { "mtx_lock", { { MUTEX }, NIL } },
    { "mtx_unlock", { { MUTEX }, NIL } }
};

const rule* table::native(const function_type& func) {
    // Functions of the program have a . in their name
    auto native = natives.find(func.name);
    return native == natives.end() ? nullptr : &native->second;
}

ankerl::unordered_dense::map<string, std::shared_ptr<function_type>>& types::native_functions() {
    static auto functions = [] {
        ankerl::unordered_dense::map<string, std::shared_ptr<function_type>> result;
        for (auto& [name, rule] : natives) result.emplace(name, std::make_shared<function_type>(name, rule.operands.size()));
        return result;
    }();
    return functions;
}
