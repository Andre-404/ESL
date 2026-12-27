#include "module-builder.h"

using namespace AST;
using namespace CFG;

using subclass_map = unordered_map<const types::class_type*, vector<types::class_type*>>;

// Sets first and last of all subclasses of parent, starting with next. Returns the next free id
static int number_subclasses(const types::class_type* parent, const subclass_map& subclasses, int next) {
    auto it = subclasses.find(parent);
    if (it == subclasses.end()) return next;
    for (auto klass : it->second) {
        klass->first = next;
        next = klass->last = number_subclasses(klass, subclasses, next + 1);
    }
    return next;
}

static void number_classes(const vector<typed_module_ptr>& modules) {
    // The key is null for classes without a parent
    subclass_map subclasses;
    for (auto& module : modules) for (auto& decl : module->declarations) {
        if (decl->type != node_type::CLASS_DECL) continue;
        auto klass = static_cast<CFG::class_decl&>(*decl).class_type.get();
        subclasses[klass->parent.get()].push_back(klass);
        for (auto base = klass; base; base = base->parent.get()) base->instances.unite(*klass);
    }
    number_subclasses(nullptr, subclasses, 0);
}

vector<typed_module_ptr> CFG::build_modules(const vector<ast_module_ptr>& asts, error_handling::error_handler& errors) {
    vector<typed_module_ptr> modules;
    finished_modules finished;
    for (auto& ast : asts) {
        modules.push_back(module_builder(*ast, finished, errors).build());
        finished.emplace(ast.get(), modules.back().get());
    }
    number_classes(modules);
    return modules;
}
