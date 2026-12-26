#include "outside-code.h"
#include "infer-types.h"
#include "../../../TypedAST/typed-ast-walker.h"

using namespace CFG;
using namespace types;

namespace {
    // Finds all functions, closures and classes
    struct declaration_finder : typed_ast_walker {
        // By how deep they are nested: functions and methods, then the closures in those, ...
        vector<vector<FunctionType*>> functions;
        size_t depth = 0;
        vector<ClassDecl*> classes;

        explicit declaration_finder(const vector<typed_module_ptr>& modules) {
            for (auto& module : modules) walk(*module);
        }
        void add(Function& func) {
            if (functions.size() == depth) functions.emplace_back();
            functions[depth++].push_back(func.fnTy.get());
            walk(func.block);
            depth--;
        }
        void visitFuncDecl(FuncDecl* decl) override { add(*decl->fn); }
        void visitCreateClosureExpr(CreateClosureExpr* expr) override { add(*expr->fn); }
        void visitClassDecl(ClassDecl* decl) override {
            classes.push_back(decl);
            for (auto& [method, slot] : decl->methods | std::views::values) add(*method.code);
        }
    };
}

// This is an approximation since some code might actually use nil
// But for the most part unused class fields/globals are initialized with nil, so we approximate
// what they might be by setting them to any
static void set_any_if_unused(type& ty) {
    if (ty.subset_of(NIL)) ty = ANY;
    for (auto site : collections(ty)) if (site->elements.subset_of(NIL)) site->elements = ANY;
}

void CFG::infer_with_outside_code(const vector<typed_module_ptr>& modules) {
    declaration_finder program(modules);

    for (auto klass : program.classes)
        for (auto& [method, slot] : klass->methods | std::views::values) method.code->fnTy->params[0] = klass->classType->instances;
    // Infers parameters for every function that gets called, unused code has empty types for params
    // Outer functions go first, whether a call to a closure can run depends on the parameters around it
    for (auto& level : program.functions) {
        infer_types(modules);
        for (auto func : level)
            for (auto& param : func->params)
                set_any_if_unused(param);
    }
    // Infers the types of globals, fields and results that depend on function parameters
    // Unused globals then have empty/nil types
    infer_types(modules);

    for (auto& module : modules)
        for (auto& global : module->globals)
            set_any_if_unused(global->declType);

    for (auto klass : program.classes) {
        for (auto& field : klass->classType->fields | std::views::values) set_any_if_unused(field.values);
        // Another class can override it
        for (auto& method : klass->classType->methods | std::views::values) set_any_if_unused(method.func->result);
    }
    // Whatever is still only null is ANY now, this updates the code that uses it
    infer_types(modules);
}
