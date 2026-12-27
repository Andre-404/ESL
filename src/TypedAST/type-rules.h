#pragma once
#include "types.h"

namespace types {
    // The type of an operand or result in a rule: number, T, array<out T>
    struct generic_type {
        // Values that an operand can have: ANY for T, ARRAY for array<T>. The ones in except aren't allowed
        type allowed, except;
        // array<in T>: values of type T are stored in the array
        // array<out T>: values that are read from the array have type T
        // For a function, `in` is its argument and `out` is what it returns
        std::shared_ptr<const generic_type> in, out;

        generic_type(std::convertible_to<type> auto allowed) : allowed(allowed) {}
    };
    struct generic : std::shared_ptr<const generic_type> {
        generic(std::convertible_to<generic_type> auto type) : shared_ptr(std::make_shared<generic_type>(std::move(type))) {}
    };

    // One case in which an operation works. + has two: (number, number) -> number and (string, string) -> string
    // If the operands fit none of the rules of an operation, it's a runtime error
    struct rule {
        vector<generic> operands;
        generic result;
        // Name of the field or method that is read or stored, for a.x and a.x()
        string member;
        // For calls. What these take and give depends on the functions that operands[0] or its member can be
        bool is_call = false;
    };

    namespace table {
        extern const vector<rule> add, arithmetic, order, equal, not_equal, negate, logical_not, index, set_index, insert, call;
        vector<rule> member(const string& name);
        vector<rule> set_member(const string& name);
        vector<rule> call_method(const string& name);
        vector<rule> is(const class_type& klass);
        vector<rule> make(alloc_site& site);
        // Null for functions of the program
        const rule* native(const function_type& func);
    }

    // Shared types (parameters, results, fields, elements and globals) that some code has read, and what they were then
    class shared_reads {
        ankerl::unordered_dense::map<const type*, type> _reads;
    public:
        const type& read(const type& shared) {
            _reads.try_emplace(&shared, shared);
            return shared;
        }
        bool changed() const { return std::ranges::any_of(_reads, [](auto& read) { return *read.first != read.second; }); }
    };

    // Returns the type of what an operation gives for operands of these types
    // Removes the values that the operation doesn't work for from operand_types. If it never works, all of them are empty
    //
    // expected: ignores rules that can't give one of these values
    // store: adds to the types of the elements, fields and parameters that the rules store in
    //        Not together with expected, because a rule stores before its result is known
    // reads: gets the types of all elements, fields and results that the operation reads
    type apply(const vector<rule>& rules, vector<type>& operand_types, kind_set expected = ANY, bool store = false, shared_reads* reads = nullptr);
    // For error messages: the operand types that each rule takes
    // A call has one entry for each function that it can get to: the function, then what its parameters take
    vector<vector<type>> accepted_operands(const vector<rule>& rules, const type& called);

    ankerl::unordered_dense::map<string, std::shared_ptr<function_type>>& native_functions();

    // Only null and false are false in a condition
    constexpr kind_set FALSY = NIL | FALSE, TRUTHY = ANY & ~FALSY;
    // Everything that's stored in the arrays and hashmaps
    inline type element_type(const type& collection) {
        vector<type> operand_types { collection, NUMBER | STRING };
        return apply(table::index, operand_types);
    }
    // Type of a field or method
    inline type member_type(const type& instance, const string& name) {
        vector<type> operand_types { instance };
        return apply(table::member(name), operand_types);
    }
}
