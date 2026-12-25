#include "outside-code.h"
#include "infer-types.h"
#include "../../../TypedAST/typed-ast-walker.h"

using namespace CFG;
using namespace types;

namespace {
    // Finds all functions, closures and classes
    struct declaration_finder : typed_ast_walker {
        vector<FunctionType*> functions;
        vector<ClassDecl*> classes;

        explicit declaration_finder(const vector<typed_module_ptr>& modules) {
            for (auto& module : modules) {
                for (auto& decl : module->declarations) decl->accept(this);
                walk(module->init->block);
            }
        }
        void add(Function& func) {
            functions.push_back(func.fnTy.get());
            walk(func.block);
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
static void set_outside(type& ty) {
    if (ty.subset_of(NIL)) ty = ANY;
    for (auto site : collections(ty)) if (site->elements.subset_of(NIL)) site->elements = ANY;
}

vector<instance_site> CFG::infer_with_outside_code(const vector<typed_module_ptr>& modules) {
    declaration_finder program(modules);

    vector<instance_site> instances;
    for (auto klass : program.classes) instances.emplace_back(klass->classType);
    type self;
    for (auto& site : instances) self.unite(site);
    for (auto klass : program.classes)
        for (auto& [method, slot] : klass->methods | std::views::values) method.code->fnTy->params[0] = self;
    // Infers parameters for every function that gets called, unused code has empty types for params
    infer_types(modules);

    for (auto func : program.functions)
        for (auto& param : func->params)
            set_outside(param);
    // Infers the types of globals, fields and results that depend on function parameters
    // Unused globals then have empty/nil types
    infer_types(modules);

    for (auto& module : modules)
        for (auto& global : module->globals)
            set_outside(global->declType);

    for (auto klass : program.classes) {
        for (auto& field : klass->classType->fields | std::views::values) set_outside(field.values);
        // Another class can override it
        for (auto& method : klass->classType->methods | std::views::values) set_outside(method.func->result);
    }
    // Whatever is still only null is ANY now, this updates the code that uses it
    infer_types(modules);
    return instances;
}
