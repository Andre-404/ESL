#pragma once
#include "../common.h"
#include "../Includes/unorderedDense.h"
#include <algorithm>
#include <memory>
#include <ranges>
#include <utility>

namespace types {
    // A new kind goes anywhere before GENERIC_PARAM, and needs a name in to_string and a tag in checked-compiler.cpp
    enum class kind {
        NIL, BOOL, NUMBER, STRING, MUTEX, ARRAY, HASHMAP, FUNCTION, INSTANCE,
        // The T in array<T>, only in the signatures of natives. Expressions never have it, each call deduces what T is
        GENERIC_PARAM
    };
    using enum kind;

    // Any number of kinds, e.g. NUMBER | STRING. Each kind has a bit
    struct kind_set {
        unsigned bits = 0;

        constexpr kind_set() = default;
        constexpr kind_set(kind k) : bits(1u << std::to_underlying(k)) {}
        constexpr explicit kind_set(unsigned bits) : bits(bits) {}
        // False if it's empty
        constexpr explicit operator bool() const { return bits; }
        constexpr bool operator==(const kind_set&) const = default;
    };
    constexpr kind_set operator|(kind_set a, kind_set b) { return kind_set(a.bits | b.bits); }
    constexpr kind_set operator|(kind a, kind b) { return kind_set(a) | kind_set(b); }
    constexpr kind_set operator&(kind_set a, kind_set b) { return kind_set(a.bits & b.bits); }
    constexpr kind_set operator~(kind_set kinds) { return kind_set(~kinds.bits); }

    // All kinds before GENERIC_PARAM
    constexpr kind_set ANY(kind_set(GENERIC_PARAM).bits - 1);
    // Type of something that never has a value
    constexpr kind_set EMPTY;
    // E.g. number|string
    inline string to_string(kind_set kinds) {
        if (kinds == ANY) return "anything";
        constexpr const char* names[] = { "null", "bool", "number", "string", "mutex", "array", "hashmap", "function", "instance" };
        static_assert(std::size(names) == size_t(GENERIC_PARAM));
        string result;
        for (int i = 0; i < std::size(names); i++)
            if (kinds & kind(i)) result += (result.empty() ? "" : "|") + string(names[i]);
        return result;
    }

    // Represents a location in the program where memory is allocated for some value
    // The type of that value is value_kind, we then have a specialized struct for each type
    // that can contain other values (arrays, hashmaps, closures, etc.) that contain additional information
    struct alloc_site {
        kind value_kind;
    };

    // Union of all types an expression can possibly have,
    // needs to be a union because of a case like `x ? nil : [1]`
    // Empty if it never has one, e.g. a parameter of a function that's never called
    class type {
        // Kinds with all of their values: nil, bools, numbers, strings and mutexes
        // Other kinds are unknown values from outside of the program, e.g. ANY. Everything that comes out of those is ANY too
        kind_set _simple;
        // Arrays, hashmaps, functions and instances that are made at these sites
        ankerl::unordered_dense::set<alloc_site*> _sites;

        bool contains(alloc_site* site) const { return _simple & site->value_kind || _sites.contains(site); }
    public:
        // Empty. Explicit so that `{}` isn't a type, it looks like "unknown" but that's ANY
        explicit type() = default;
        type(kind_set kinds) : _simple(kinds) {}
        type(kind kind) : _simple(kind) {}
        type(alloc_site& site) : _sites({ &site }) {}

        bool empty() const { return !_simple && _sites.empty(); }
        kind_set kinds() const {
            kind_set result = _simple;
            for (auto site : _sites) result = result | site->value_kind;
            return result;
        }
        // True if kinds() is a subset of kinds
        bool subset_of(kind_set kinds) const { return !(this->kinds() & ~kinds); }
        // True if kinds() and kinds have at least one kind in common
        bool intersects(kind_set kinds) const { return bool(this->kinds() & kinds); }
        // If it returns true it means that this type can be any possible
        // function/instance/array/hashmap
        bool has_unknown_site(kind_set kinds) const { return bool(_simple & kinds); }
        kind_set simple() const { return _simple; }
        const auto& sites() const { return _sites; }

        // Returns whether the type changed
        bool unite(const type& other) {
            auto simple = _simple;
            auto count = _sites.size();
            _simple = _simple | other._simple;
            _sites.insert(other._sites.begin(), other._sites.end());
            return simple != _simple || count != _sites.size();
        }
        // Values that are in both types, intersection(ARRAY) are all arrays in this type
        type intersection(const type& other) const {
            type result(_simple & other._simple);
            for (auto site : _sites) if (other.contains(site)) result._sites.insert(site);
            for (auto site : other._sites) if (contains(site)) result._sites.insert(site);
            return result;
        }
        // Values of this type that aren't in the other one
        type difference(const type& other) const {
            type result(_simple & ~other._simple);
            for (auto site : _sites) if (!other.contains(site)) result._sites.insert(site);
            return result;
        }
    };

    // Placeholder for a type in the signature of a native
    // Nothing is allocated for it, it's a site because each parameter has to be different from other to allow
    // func(T param1, U param2)
    //
    // Arrays, hashmaps and functions in a signature also say how the native uses them, like Array<in T> in Kotlin
    struct generic_param : alloc_site {
        // Kinds of arguments that it stands for: ANY for T, ARRAY for an array<T>
        kind_set matches;
        // What the native stores in the array (at most one type), or the arguments it calls the function with
        vector<type> in;
        // What the native reads from the array, or uses of what the function returns
        type out;

        generic_param(kind_set matches = ANY, vector<type> in = {}, type out = EMPTY)
            : alloc_site(GENERIC_PARAM), matches(matches), in(std::move(in)), out(std::move(out)) {}
    };

    // An array or hashmap literal
    struct collection_site : alloc_site {
        // Everything that's ever stored in this collection
        type elements;
    };

    struct FunctionType : alloc_site {
        string name;
        // Of an ESL function: the arguments of all calls, grows during type inference
        // Useful for optimizing functions that are only ever called with the same typed arguments
        // Of a native: its generic signature, never changes, see natives.cpp
        vector<type> params;
        type result;
        bool is_native = false;

        FunctionType(string name, vector<type> params) : alloc_site(FUNCTION), name(std::move(name)), params(std::move(params)) {}
        FunctionType(string name, size_t param_count) : FunctionType(std::move(name), vector<type>(param_count)) {}
    };

    struct ClassType {
        struct field {
            // Everything that's ever stored in this field
            type values;
            uint32_t slot;
        };
        struct method {
            std::shared_ptr<FunctionType> func;
            uint32_t slot;
        };
        // Key of a member in fields and methods, private ones start with "priv."
        static string member_key(const string& name, bool is_public) { return is_public ? name : "priv." + name; }
        static bool is_public(const string& key) { return !key.starts_with("priv."); }
        // A subclass has its own copy of the inherited fields
        // If `a` can be an A or a B, which inherits from A, `a.x = 1` adds number to the x of both classes
        std::unordered_map<string, field> fields;
        std::unordered_map<string, method> methods;
        string name;
        string ctor;
        std::shared_ptr<ClassType> parent;
        // Id of the class is `first`, ids of its subclasses are in [first, last]
        int first = 0;
        int last = 0;

        void inherit(const std::shared_ptr<ClassType> _parent){
            parent = _parent;
            methods = parent->methods;
            fields = parent->fields;
        }
        // Null if neither the class nor its ancestors have one
        FunctionType* constructor() const {
            auto method = methods.find(ctor);
            return method == methods.end() ? nullptr : method->second.func.get();
        }
        // Also true for the class itself
        bool derives_from(const ClassType& other) const { return first >= other.first && last <= other.last; }
    };

    // A `new` expression
    struct instance_site : alloc_site {
        std::shared_ptr<ClassType> klass;

        instance_site(std::shared_ptr<ClassType> klass) : alloc_site(INSTANCE), klass(std::move(klass)) {}
    };

    // Filter out sites that don't match kinds
    template<class T>
    auto sites_as(const type& ty, kind_set kinds) {
        return ty.sites()
            | std::views::filter([=](alloc_site* site) { return bool(site->value_kind & kinds); })
            | std::views::transform([](alloc_site* site) { return static_cast<T*>(site); });
    }
    inline auto functions(const type& ty) { return sites_as<FunctionType>(ty, FUNCTION); }
    inline auto instances(const type& ty) { return sites_as<instance_site>(ty, INSTANCE); }
    // The instances in a type whose class passes the test, unknown ones always do
    template<class Test>
    type instances_if(const type& ty, Test test) {
        type result = ty.has_unknown_site(INSTANCE) ? INSTANCE : EMPTY;
        for (auto site : instances(ty)) if (test(*site->klass)) result.unite(*site);
        return result;
    }
    inline auto collections(const type& ty) { return sites_as<collection_site>(ty, ARRAY | HASHMAP); }
    // Returns a set of classes, dedupes if we have multiple instance_sites of the same class
    inline vector<ClassType*> classes(const type& ty) {
        vector<ClassType*> result;
        for (auto site : instances(ty))
            if (auto klass = site->klass.get(); !std::ranges::contains(result, klass)) result.push_back(klass);
        return result;
    }
    // Null if it can be more than one function, or an unknown one
    inline FunctionType* single_function(const type& ty) {
        if (ty.has_unknown_site(FUNCTION)) return nullptr;
        auto all = functions(ty);
        return std::ranges::distance(all) == 1 ? all.front() : nullptr;
    }

    inline type element_type(const type& collection) {
        if (collection.has_unknown_site(ARRAY | HASHMAP)) return ANY;
        type result;
        for (auto site : collections(collection)) result.unite(site->elements);
        // Reading a missing key returns nil
        if (collection.kinds() & HASHMAP) result.unite(NIL);
        return result;
    }

    inline type member_type(const type& instance, const string& name) {
        if (instance.has_unknown_site(INSTANCE)) return ANY;
        type result;
        for (auto klass : classes(instance)) {
            if (auto field = klass->fields.find(name); field != klass->fields.end()) result.unite(field->second.values);
            if (auto method = klass->methods.find(name); method != klass->methods.end()) result.unite(*method->second.func);
        }
        return result;
    }
}
