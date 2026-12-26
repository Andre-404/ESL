#pragma once
#include "../common.h"
#include "../Includes/unorderedDense.h"
#include <algorithm>
#include <memory>
#include <ranges>
#include <utility>

namespace types {
    // A new kind goes anywhere before INSTANCE, and needs a name in to_string and a tag in checked-compiler.cpp
    // True and false are separate so that a condition can say what it is for a value: `x == null` is only true if x is nil
    enum class kind {
        NIL, FALSE, TRUE, NUMBER, STRING, MUTEX, ARRAY, HASHMAP, FUNCTION, INSTANCE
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

    constexpr int KIND_COUNT = std::to_underlying(INSTANCE) + 1;
    constexpr kind_set ANY((1u << KIND_COUNT) - 1);
    constexpr kind_set BOOL = FALSE | TRUE;
    // Type of something that never has a value
    constexpr kind_set EMPTY;
    // E.g. number|string
    inline string to_string(kind_set kinds) {
        // A name for more than one kind goes first
        constexpr std::pair<kind_set, const char*> names[] = {
            { ANY, "anything" }, { NIL, "null" }, { BOOL, "bool" }, { FALSE, "false" }, { TRUE, "true" }, { NUMBER, "number" }, { STRING, "string" },
            { MUTEX, "mutex" }, { ARRAY, "array" }, { HASHMAP, "hashmap" }, { FUNCTION, "function" }, { INSTANCE, "instance" }
        };
        static_assert(std::size(names) == KIND_COUNT + 2);
        string result;
        for (auto& [named, name] : names) {
            if ((kinds & named) != named) continue;
            result += (result.empty() ? "" : "|") + string(name);
            kinds = kinds & ~named;
        }
        return result;
    }

    // Represents a location in the program where memory is allocated for some value
    // The type of that value is value_kind, we then have a specialized struct for each type
    // that can contain other values (arrays, hashmaps, closures, etc.) that contain additional information
    struct alloc_site {
        kind value_kind;
        // A site that stands for more values, these included: the class of a `new` expression
        alloc_site* part_of = nullptr;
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

        bool contains(alloc_site* site) const {
            return _simple & site->value_kind || _sites.contains(site) || _sites.contains(site->part_of);
        }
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
        const auto& sites() const { return _sites; }

        // Returns whether the type changed
        bool unite(const type& other) {
            auto simple = _simple;
            auto count = _sites.size();
            _simple = _simple | other._simple;
            // Copying the whole set is faster than adding its sites one by one
            if (_sites.empty() && !other._sites.empty()) _sites = other._sites;
            else _sites.insert(other._sites.begin(), other._sites.end());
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
        // Types that represent all sites (eg. all instances/arrays/hashmaps)
        // cannot take out a specific instance (say class A specifically)
        type difference(const type& other) const {
            type result(_simple & ~other._simple);
            for (auto site : _sites) if (!other.contains(site)) result._sites.insert(site);
            return result;
        }
    };

    // An array or hashmap literal
    struct collection_site : alloc_site {
        // Everything that's ever stored in this collection
        type elements;
    };

    struct FunctionType : alloc_site {
        string name;
        // The arguments of all calls, grows during type inference
        // Useful for optimizing functions that are only ever called with the same typed arguments
        vector<type> params;
        type result;

        FunctionType(string name, size_t param_count) : alloc_site(FUNCTION), name(std::move(name)), params(param_count) {}
    };

    // As a site it stands for all instances of exactly this class, no matter where they are made
    struct ClassType : alloc_site {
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
        // Instances of this class and its subclasses
        type instances;

        ClassType() : alloc_site(INSTANCE) {}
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
    };

    // Filter out sites that don't match kinds
    template<class T>
    auto sites_as(const type& ty, kind_set kinds) {
        return ty.sites()
            | std::views::filter([=](alloc_site* site) { return bool(site->value_kind & kinds); })
            | std::views::transform([](alloc_site* site) { return static_cast<T*>(site); });
    }
    inline auto functions(const type& ty) { return sites_as<FunctionType>(ty, FUNCTION); }
    inline auto collections(const type& ty) { return sites_as<collection_site>(ty, ARRAY | HASHMAP); }
    inline auto instances(const type& ty) { return sites_as<alloc_site>(ty, INSTANCE); }
    inline ClassType& class_of(alloc_site& instance) { return static_cast<ClassType&>(instance.part_of ? *instance.part_of : instance); }
    // Returns a set of classes, dedupes if we have more than one `new` of the same class
    inline vector<ClassType*> classes(const type& ty) {
        vector<ClassType*> result;
        for (auto instance : instances(ty))
            if (auto klass = &class_of(*instance); !std::ranges::contains(result, klass)) result.push_back(klass);
        return result;
    }
    // Null if it can be more than one function, or an unknown one
    inline FunctionType* single_function(const type& ty) {
        if (ty.has_unknown_site(FUNCTION)) return nullptr;
        auto all = functions(ty);
        return std::ranges::distance(all) == 1 ? all.front() : nullptr;
    }
}
