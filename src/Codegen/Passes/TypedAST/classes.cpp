#include "module-builder.h"
#include "../../../ErrorHandling/error-handler.h"
#include <utility>

using namespace AST;
using namespace CFG;
using std::make_shared;
using types::class_type;

class_ptr module_builder::declare_class(AST::class_decl& decl) {
    string class_name = decl.name.get_lexeme();
    auto klass = make_shared<class_type>();
    klass->name = full_name(decl.name);
    _symbols.insert_or_assign(class_name, klass);
    if (decl.superclass) klass->inherit(find_class(*decl.superclass));

    auto has_member = [](auto& members, const string& name) {
        return members.contains(class_type::member_key(name, true)) || members.contains(class_type::member_key(name, false));
    };
    constexpr string_view duplicate_field = "Duplicate symbol found. Fields are inherited from parents.";

    for (auto& [is_public, token] : decl.fields) {
        string name = token.get_lexeme();
        if (has_member(klass->fields, name)) _errors.report_error(duplicate_field, token);
        uint32_t slot = klass->fields.size();
        klass->fields.insert_or_assign(class_type::member_key(name, is_public), class_type::field { types::EMPTY, slot });
    }
    for (auto& [is_public, override, method, overrides] : decl.methods) {
        string name = method->name.get_lexeme();
        bool is_inherited = has_member(klass->methods, name);
        if (is_inherited && !overrides) _errors.report_error(
            "Duplicate symbol found. Methods that override need to be explicitly marked with 'override'.", method->name);
        else if (!is_inherited && overrides) _errors.report_error(
            "Method marked as 'override' but there is no parent method with matching name.", method->name);
        else if (has_member(klass->fields, name)) _errors.report_error(duplicate_field, method->name);

        string key = class_type::member_key(name, is_public);
        uint32_t slot = klass->methods.size();
        // An override takes the inherited method's slot
        if (auto inherited = klass->methods.find(key); inherited != klass->methods.end()) slot = inherited->second.slot;
        auto type = make_shared<types::function_type>(klass->name + ".method." + name, method->args.size());
        klass->methods.insert_or_assign(key, class_type::method { type, slot });
    }
    if (klass->methods.contains(class_name)) klass->ctor = class_name;
    else if (klass->parent) klass->ctor = klass->parent->ctor;
    return klass;
}

void module_builder::visit(AST::class_decl& decl) {
    // The type is complete before the methods are built, they can use every member
    auto klass = declare_class(decl);
    unordered_map<string, std::pair<class_method, int>> methods;
    for (auto& [is_public, override, method, overrides] : decl.methods) {
        string name = method->name.get_lexeme();
        string key = class_type::member_key(name, is_public);
        auto& [type, slot] = klass->methods.at(key);
        auto func = build_function(type, method->args, *method->body, klass);
        method_debug_info dbg(override, method->keyword, method->name, method->args);
        methods.insert_or_assign(key, std::make_pair(CFG::class_method(func, dbg), slot));
    }
    class_decl_debug_info dbg(decl.keyword, decl.name);
    dbg.colon = decl.colon;
    _module->declarations.push_back(make_shared<CFG::class_decl>(klass, dbg, methods));
}
