#include "module-builder.h"
#include "../../../ErrorHandling/errorHandler.h"
#include <utility>

using namespace AST;
using namespace CFG;
using std::make_shared;
using types::ClassType;

class_ptr module_builder::declare_class(class_decl& decl) {
    string class_name = decl.name.getLexeme();
    auto klass = make_shared<ClassType>();
    klass->name = full_name(decl.name);
    _symbols.insert_or_assign(class_name, klass);
    if (decl.superclass) klass->inherit(find_class(*decl.superclass));

    auto has_member = [](auto& members, const string& name) {
        return members.contains(ClassType::member_key(name, true)) || members.contains(ClassType::member_key(name, false));
    };
    constexpr string_view duplicate_field = "Duplicate symbol found. Fields are inherited from parents.";

    for (auto& [is_public, token] : decl.fields) {
        string name = token.getLexeme();
        if (has_member(klass->fields, name)) _errors.reportError(duplicate_field, token);
        uint32_t slot = klass->fields.size();
        klass->fields.insert_or_assign(ClassType::member_key(name, is_public), ClassType::field { types::EMPTY, slot });
    }
    for (auto& [is_public, override, method, overrides] : decl.methods) {
        string name = method->name.getLexeme();
        bool is_inherited = has_member(klass->methods, name);
        if (is_inherited && !overrides) _errors.reportError(
            "Duplicate symbol found. Methods that override need to be explicitly marked with 'override'.", method->name);
        else if (!is_inherited && overrides) _errors.reportError(
            "Method marked as 'override' but there is no parent method with matching name.", method->name);
        else if (has_member(klass->fields, name)) _errors.reportError(duplicate_field, method->name);

        string key = ClassType::member_key(name, is_public);
        uint32_t slot = klass->methods.size();
        // An override takes the inherited method's slot
        if (auto inherited = klass->methods.find(key); inherited != klass->methods.end()) slot = inherited->second.slot;
        auto type = make_shared<types::FunctionType>(klass->name + ".method." + name, method->args.size());
        klass->methods.insert_or_assign(key, ClassType::method { type, slot });
    }
    if (klass->methods.contains(class_name)) klass->ctor = class_name;
    else if (klass->parent) klass->ctor = klass->parent->ctor;
    return klass;
}

void module_builder::visit(class_decl& decl) {
    // The type is complete before the methods are built, they can use every member
    auto klass = declare_class(decl);
    unordered_map<string, std::pair<ClassMethod, int>> methods;
    for (auto& [is_public, override, method, overrides] : decl.methods) {
        string name = method->name.getLexeme();
        string key = ClassType::member_key(name, is_public);
        auto& [type, slot] = klass->methods.at(key);
        auto func = build_function(type, method->args, *method->body, klass);
        MethodDebugInfo dbg(override, method->keyword, method->name, method->args);
        methods.insert_or_assign(key, std::make_pair(ClassMethod(func, dbg), slot));
    }
    ClassDeclDebugInfo dbg(decl.keyword, decl.name);
    dbg.colon = decl.colon;
    _module->declarations.push_back(make_shared<ClassDecl>(klass, dbg, methods));
}
