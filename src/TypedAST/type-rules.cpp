#include "type-rules.h"
#include <optional>
#include <span>

using namespace types;

namespace {
    // Elements, fields, parameters and results
    struct shared_types {
        // False if apply is only asked what an operation gives
        bool store = false;
        shared_reads* reads = nullptr;

        const type& read(const type& shared) { return reads ? reads->read(shared) : shared; }
        void add(type& shared, const type& values) { if (store) shared.unite(values); }
    };
}

// The values of operand i that fit the rule
static type fitting_values(const rule& rule, std::span<const type> operand_types, size_t i) {
    auto& generic = rule.operands[i];
    auto values = operand_types[i].intersection(generic->allowed);
    if (!generic->except.empty()) values = values.difference(generic->except);
    // Two operands of type T have to be of the same kind
    for (size_t j = 0; j < operand_types.size(); j++)
        if (j != i && rule.operands[j] == generic) values = values.intersection(operand_types[j].kinds());
    if (!generic->in && !generic->out) return values;
    for (auto klass : classes(values)) {
        // `in` needs a field, `out` also takes a method
        bool has_member = klass->fields.contains(rule.member) || !generic->in && klass->methods.contains(rule.member);
        if (!has_member) values = values.difference(*klass);
    }
    return values;
}

// Returns what is read from the arrays, hashmaps and fields of an operand, or what its functions return
// Adds `stored` to those elements and fields, or passes it to the functions
static type read_and_store(const type& operand_type, const string& member, const type& stored, shared_types shared) {
    // An unknown array, hashmap or instance can contain anything
    type read = operand_type.has_unknown_site(ARRAY | HASHMAP | INSTANCE) ? ANY : EMPTY;
    auto use = [&](type& contents) {
        read.unite(shared.read(contents));
        shared.add(contents, stored);
    };
    for (auto collection : collections(operand_type)) use(collection->elements);
    for (auto klass : classes(operand_type)) {
        if (auto field = klass->fields.find(member); field != klass->fields.end()) use(field->second.values);
        if (auto method = klass->methods.find(member); method != klass->methods.end()) read.unite(*method->second.func);
    }
    if (operand_type.intersects(FUNCTION)) {
        vector<type> call { operand_type, stored };
        read.unite(apply(table::call, call, ANY, shared.store, shared.reads));
    }
    return read;
}

// Returns the result, or nothing if the rule doesn't fit
// 1. Remove the values that don't fit from each operand. The rule doesn't fit if an operand has none left
// 2. Read from the operands and store in them. Repeat this while `deduced` grows, since what was read can be stored again
// 3. Look up the result in `deduced`
static std::optional<type> try_apply(const rule& rule, std::span<type> operand_types, shared_types shared) {
    if (rule.operands.size() != operand_types.size()) return {};
    // What each generic type stands for in this use of the rule
    unordered_map<const generic_type*, type> deduced;
    for (size_t i = 0; i < operand_types.size(); i++) {
        operand_types[i] = fitting_values(rule, operand_types, i);
        if (operand_types[i].empty()) return {};
        deduced[rule.operands[i].get()].unite(operand_types[i]);
        // Empty until step 2 reads something
        if (auto& out = rule.operands[i]->out) deduced[out.get()];
    }
    // A type that isn't in an operand stands for everything it allows, e.g. NUMBER as the result of a + b
    auto values_of = [&](const generic_type& generic) {
        auto found = deduced.find(&generic);
        return found == deduced.end() ? generic.allowed : found->second;
    };
    bool repeat = true;
    while (std::exchange(repeat, false)) {
        for (auto [generic, operand_type] : std::views::zip(rule.operands, operand_types)) {
            if (!generic->in && !generic->out) continue;
            auto read = read_and_store(operand_type, rule.member, generic->in ? values_of(*generic->in) : type(EMPTY), shared);
            if (generic->out) repeat |= deduced[generic->out.get()].unite(read);
        }
    }
    return values_of(*rule.result);
}

#pragma region Calls

namespace {
    // A function that called(...) or called.method(...) can get to
    struct callee {
        // Null if the function is unknown
        function_type* func;
        // The values of `called` for which the call gets to this function
        type called_value;
        // Methods also get the instance as an argument
        bool is_method = false;
    };
}
static vector<callee> callees(const type& called, const string& method, shared_types shared = {}) {
    vector<callee> result;
    if (method.empty()) {
        if (called.has_unknown_site(FUNCTION)) result.emplace_back(nullptr, FUNCTION);
        for (auto func : functions(called)) result.emplace_back(func, *func);
        return result;
    }
    if (called.has_unknown_site(INSTANCE)) result.emplace_back(nullptr, INSTANCE);
    for (auto instance : instances(called)) {
        auto& klass = class_of(*instance);
        if (auto found = klass.methods.find(method); found != klass.methods.end())
            result.emplace_back(found->second.func.get(), *instance, true);
        if (auto field = klass.fields.find(method); field != klass.fields.end())
            for (auto& callee : callees(shared.read(field->second.values), "")) result.emplace_back(callee.func, *instance);
    }
    return result;
}

// Returns the result of the call, or nothing if the callee doesn't take these arguments
static std::optional<type> try_apply(const callee& callee, std::span<type> operand_types, shared_types shared) {
    operand_types[0] = callee.called_value;
    auto args = operand_types.subspan(callee.is_method ? 0 : 1);
    if (!callee.func) {
        // An unknown function can return anything, and store anything in the arrays and hashmaps that it gets
        for (auto& arg : args)
            for (auto collection : collections(arg)) shared.add(collection->elements, ANY);
        return ANY;
    }
    if (auto rule = table::native(*callee.func)) return try_apply(*rule, args, shared);
    // All calls to a function of the program share its parameters and result
    auto& params = callee.func->params;
    if (params.size() != args.size()) return {};
    for (auto [param, arg] : std::views::zip(params, args)) shared.add(param, arg);
    return shared.read(callee.func->result);
}

#pragma endregion

type types::apply(const vector<rule>& rules, vector<type>& operand_types, kind_set expected, bool store, shared_reads* reads) {
    shared_types shared { store, reads };
    type result;
    // The operation works for a value if at least one rule or callee does
    vector<type> narrowed(operand_types.size());
    auto add_case = [&](const auto& rule_or_callee) {
        auto case_types = operand_types;
        auto case_result = try_apply(rule_or_callee, case_types, shared);
        if (!case_result || expected != ANY && !case_result->intersects(expected)) return;
        result.unite(*case_result);
        for (auto [narrowed_type, case_type] : std::views::zip(narrowed, case_types)) narrowed_type.unite(case_type);
    };
    for (auto& rule : rules) {
        if (!rule.is_call) add_case(rule);
        else for (auto& callee : callees(operand_types[0], rule.member, shared)) add_case(callee);
    }
    operand_types = std::move(narrowed);
    return result;
}

static vector<type> allowed_operands(const rule& rule) {
    return rule.operands | std::views::transform([](auto& operand) { return operand->allowed; }) | std::ranges::to<vector>();
}

vector<vector<type>> types::accepted_operands(const vector<rule>& rules, const type& called) {
    vector<vector<type>> result;
    for (auto& rule : rules) {
        if (!rule.is_call) result.push_back(allowed_operands(rule));
        else for (auto& callee : callees(called, rule.member)) {
            // An unknown function takes anything, so it's never the reason for an error
            if (!callee.func) continue;
            auto native = table::native(*callee.func);
            // `this` isn't written at the call
            auto params = native ? allowed_operands(*native) : vector<type>(callee.func->params.size() - callee.is_method, ANY);
            params.insert(params.begin(), *callee.func);
            result.push_back(std::move(params));
        }
    }
    return result;
}
