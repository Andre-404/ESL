#pragma once
#include "../common.h"
#include "../Includes/unorderedDense.h"
#include <algorithm>
#include <memory>
#include <numeric>
#include <ranges>
#include <unordered_set>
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

    using site_set = ankerl::unordered_dense::set<alloc_site*>;

    // All sets of sites that types use
    // A set never changes, and equal sets are the same object, so types compare them by address
    class site_set_table {
        struct hash {
            // The order of the sites doesn't matter
            size_t operator()(const site_set& sites) const {
                return std::transform_reduce(
                    sites.begin(), sites.end(), size_t(0), std::plus(), ankerl::unordered_dense::hash<alloc_site*>()
                );
            }
        };
        // Not an ankerl set, since that moves its elements when it grows and types point to them
        std::unordered_set<site_set, hash> _sets;
        // _unions[a][b] is the result of unite(a, b), so that the same set isn't copied and hashed again
        ankerl::unordered_dense::map<const site_set*, ankerl::unordered_dense::map<const site_set*, const site_set*>> _unions;
    public:
        // Returns the set in the table that has these sites, adds it if there is none
        const site_set* intern(site_set sites) { return &*_sets.insert(std::move(sites)).first; }
        const site_set* unite(const site_set* a, const site_set* b) {
            if (a == b || b->empty()) return a;
            if (a->empty()) return b;
            auto [known, is_new] = _unions[a].try_emplace(b);
            if (is_new) {
                auto both = *a;
                both.insert(b->begin(), b->end());
                known->second = intern(std::move(both));
            }
            return known->second;
        }
    };
    inline site_set_table site_sets;
    inline const site_set* const NO_SITES = site_sets.intern({});

    // Union of all types an expression can possibly have,
    // needs to be a union because of a case like `x ? nil : [1]`
    // Empty if it never has one, e.g. a parameter of a function that's never called
    class type {
        // Kinds with all of their values: nil, bools, numbers, strings and mutexes
        // Other kinds are unknown values from outside of the program, e.g. ANY. Everything that comes out of those is ANY too
        kind_set _simple;
        // Arrays, hashmaps, functions and instances that are made at these sites
        const site_set* _sites = NO_SITES;

        bool contains(alloc_site* site) const {
            return _simple & site->value_kind || _sites->contains(site) || _sites->contains(site->part_of);
        }
        // The sites of this type for which keep is true
        const site_set* filter(const auto& keep) const {
            // Faster than making the same set again
            if (std::ranges::all_of(*_sites, keep)) return _sites;
            return site_sets.intern(*_sites | std::views::filter(keep) | std::ranges::to<site_set>());
        }
    public:
        // Empty. Explicit so that `{}` isn't a type, it looks like "unknown" but that's ANY
        explicit type() = default;
        type(kind_set kinds) : _simple(kinds) {}
        type(kind kind) : _simple(kind) {}
        type(alloc_site& site) : _sites(site_sets.intern({ &site })) {}
        bool operator==(const type&) const = default;

        bool empty() const { return !_simple && _sites->empty(); }
        kind_set kinds() const {
            kind_set result = _simple;
            for (auto site : *_sites)
                result = result | site->value_kind;
            return result;
        }
        // True if kinds() is a subset of kinds
        bool subset_of(kind_set kinds) const { return !(this->kinds() & ~kinds); }
        // True if kinds() and kinds have at least one kind in common
        bool intersects(kind_set kinds) const { return bool(this->kinds() & kinds); }
        // If it returns true it means that this type can be any possible
        // function/instance/array/hashmap
        bool has_unknown_site(kind_set kinds) const { return bool(_simple & kinds); }
        const auto& sites() const { return *_sites; }

        // Returns whether the type changed
        bool unite(const type& other) {
            auto before = *this;
            _simple = _simple | other._simple;
            _sites = site_sets.unite(_sites, other._sites);
            return *this != before;
        }
        // Values that are in both types, intersection(ARRAY) are all arrays in this type
        type intersection(const type& other) const {
            type result(_simple & other._simple);
            auto from_this = filter([&](auto site) { return other.contains(site); });
            auto from_other = other.filter([&](auto site) { return contains(site); });
            result._sites = site_sets.unite(from_this, from_other);
            return result;
        }
        // Values of this type that aren't in the other one
        // Types that represent all sites (eg. all instances/arrays/hashmaps)
        // cannot take out a specific instance (say class A specifically)
        type difference(const type& other) const {
            type result(_simple & ~other._simple);
            result._sites = filter([&](auto site) { return !other.contains(site); });
            return result;
        }
    };

    // An array or hashmap literal
    struct collection_site : alloc_site {
        // Everything that's ever stored in this collection
        type elements;
    };

    struct function_type : alloc_site {
        string name;
        // The arguments of all calls, grows during type inference
        // Useful for optimizing functions that are only ever called with the same typed arguments
        vector<type> params;
        type result;

        function_type(string name, size_t param_count) : alloc_site(FUNCTION), name(std::move(name)), params(param_count) {}
    };

    // As a site it stands for all instances of exactly this class, no matter where they are made
    struct class_type : alloc_site {
        struct field {
            // Everything that's ever stored in this field
            type values;
            uint32_t slot;
        };
        struct method {
            std::shared_ptr<function_type> func;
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
        std::shared_ptr<class_type> parent;
        // Id of the class is `first`, ids of its subclasses are in [first, last]
        int first = 0;
        int last = 0;
        // Instances of this class and its subclasses
        type instances;

        class_type() : alloc_site(INSTANCE) {}
        void inherit(std::shared_ptr<class_type> from) {
            parent = std::move(from);
            methods = parent->methods;
            fields = parent->fields;
        }
        // Null if neither the class nor its ancestors have one
        function_type* constructor() const {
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
    inline auto functions(const type& ty) { return sites_as<function_type>(ty, FUNCTION); }
    inline auto collections(const type& ty) { return sites_as<collection_site>(ty, ARRAY | HASHMAP); }
    inline auto instances(const type& ty) { return sites_as<alloc_site>(ty, INSTANCE); }
    inline class_type& class_of(alloc_site& instance) { return static_cast<class_type&>(instance.part_of ? *instance.part_of : instance); }
    // Returns a set of classes, dedupes if we have more than one `new` of the same class
    inline vector<class_type*> classes(const type& ty) {
        vector<class_type*> result;
        for (auto instance : instances(ty))
            if (auto klass = &class_of(*instance); !std::ranges::contains(result, klass)) result.push_back(klass);
        return result;
    }
    // Null if it can be more than one function, or an unknown one
    inline function_type* single_function(const type& ty) {
        if (ty.has_unknown_site(FUNCTION)) return nullptr;
        auto all = functions(ty);
        return std::ranges::distance(all) == 1 ? all.front() : nullptr;
    }
}
