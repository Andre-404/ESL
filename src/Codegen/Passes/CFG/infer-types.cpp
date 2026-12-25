#include "infer-types.h"
#include "definite-assignment.h"
#include <cassert>
#include <optional>
#include <ranges>
#include <utility>

using namespace CFG;
using namespace types;

// Types of the locals at one point in a function
using local_types = unordered_map<const VarDecl*, type>;
// Empty if that point is unreachable, e.g. after a return
using state = std::optional<local_types>;
// Maps generic parameters to concrete types
// The signature of arr_push is (array<in T>, T) -> array
// In arr_push(nums, 5), `array` is nums and T is number
using generics = unordered_map<const alloc_site*, type>;

// Merges the state of another path into `into`, returns whether that changed it
static bool join(state& into, const state& from) {
    if (!from) return false;
    if (!into) {
        into = from;
        return true;
    }
    // Locals declared on only one of the paths are out of scope
    bool changed = std::erase_if(*into, [&](auto& local) { return !from->contains(local.first); });
    for (auto& [var, type] : *into) changed |= type.unite(from->at(var));
    return changed;
}

// Type of `left op right`, which only works for two numbers, or for two strings if it's an addition
static type operation_result(bool is_add, const type& left, const type& right) {
    return left.kinds() & right.kinds() & (is_add ? NUMBER | STRING : kind_set(NUMBER));
}

// Type of a field or element after `old = value`, `old += value`, ...
static type stored(SetType operation, const type& old, const type& value) {
    if (operation == SetType::SET) return value;
    return operation_result(operation == SetType::ADD_SET, old, value);
}

// Infers the types in one function, returns whether that changed a type that functions share
// klass is null if it's not a method, start has the variables that a closure captured
static bool infer_function(Function& func, const ClassType* klass = nullptr, local_types start = {});

namespace {
    // Infers the types in one function by visiting its code in execution order
    class function_walker : CFGVisitor {
        struct outcomes { state if_true, if_false; };

        // Whether a type shared between functions changed
        bool _changed = false;
        // Type of everything that the function returns
        type _result;
        state _state;
        // Merged states at the break, continue and advance statements of the innermost loop or switch
        state _breaks, _continues, _advances;
        // Whether the current statement has assigned a local, nothing is narrowed after that
        // In `x - (x = 1)` the - checks the old x
        bool _assigned = false;

        // Shared types: globals, fields, elements, parameters and results
        void add_shared(type& shared, const type& values) { if (_state) _changed |= shared.unite(values); }
        void add_to_field(const type& instance, const string& name, const type& values);
        type read(const VarDecl* var);
        void store(VarDecl* var, const type& value);

        // Narrows the type of a local after a check, or after a use that fails for all other values
        // Does nothing for other expressions, fields and globals can change at any time due to multithreading
        // `possible` has every value that expr can still have
        void narrow(state& at, const exprPtr& expr, const type& possible);
        // For array[number] and hashmap[string], returns the narrowed type of the collection
        type narrow_index(const exprPtr& collection, const exprPtr& index);
        void narrow_member(const exprPtr& instance, const string& name);

        outcomes visit_condition(TypedExpr& cond);
        void visit_logic(TypedExpr& cond);
        vector<type> visit_args(const vector<exprPtr>& args);

        // Adds args to the types of the parameters, returns the type of the result
        type call(FunctionType& func, const vector<type>& args);
        type call(const type& callee, const vector<type>& args);
        // Same for a native which uses generic types, T is deduced for each call
        type call_native(const FunctionType& native, const vector<type>& args);
        // Matches a parameter of a native with its argument, returns whether that changed `deduced`
        // For array<in T> T is stored in the arrays that were passed, for array<out T> their elements are added to T
        bool match(const type& param, const type& arg, generics& deduced);

        void visitVarDecl(VarDecl* decl) override { store(decl, NIL); }
        void visitVarRead(VarRead* expr) override { expr->exprType = read(expr->varPtr.get()); }
        void visitVarStore(VarStore* expr) override;
        // The type is set when the node is built
        void visitVarReadNative(VarReadNative*) override {}
        void visitArithmeticExpr(ArithmeticExpr* expr) override;
        void visitComparisonExpr(ComparisonExpr* expr) override;
        void visitInstanceofExpr(InstanceofExpr* expr) override { visit_logic(*expr); }
        void visitUnaryExpr(UnaryExpr* expr) override;
        void visitLiteralExpr(LiteralExpr* expr) override;
        void visitHashmapExpr(HashmapExpr* expr) override;
        void visitArrayExpr(ArrayExpr* expr) override;
        void visitCollectionGet(CollectionGet* expr) override;
        void visitCollectionSet(CollectionSet* expr) override;
        void visitConditionalExpr(ConditionalExpr* expr) override;
        void visitCallExpr(CallExpr* expr) override;
        void visitInvokeExpr(InvokeExpr* expr) override;
        void visitNewExpr(NewExpr* expr) override;
        void visitCreateClosureExpr(CreateClosureExpr* expr) override;
        void visitInstGet(InstGet* expr) override;
        void visitInstSet(InstSet* expr) override;

        void visitExprStmt(ExprStmt* stmt) override { stmt->expr->accept(this); }
        void visitSpawnStmt(SpawnStmt* stmt) override { stmt->call->accept(this); }
        void visitReturnStmt(ReturnStmt* stmt) override;
        void visitUncondJump(UncondJump* stmt) override;
        void visitIfStmt(IfStmt* stmt) override;
        void visitWhileStmt(WhileStmt* stmt) override;
        void visitSwitchStmt(SwitchStmt* stmt) override;
        void visitScopeBlock(ScopeEdge*) override {}
        // Never inside of a function, infer_module goes through them
        void visitFuncDecl(FuncDecl*) override {}
        void visitClassDecl(ClassDecl*) override {}
    public:
        explicit function_walker(local_types start) : _state(std::move(start)) {}

        void walk(const Block& block);
        bool changed() const { return _changed; }
        const type& result() const { return _result; }
    };
}

void function_walker::walk(const Block& block) {
    for (auto& stmt : block.stmts) {
        _assigned = false;
        stmt->accept(this);
    }
}

static bool infer_function(Function& func, const ClassType* klass, local_types start) {
    auto& type = *func.fnTy;
    for (size_t i = 0; i < func.args.size(); i++) start[func.args[i].get()] = type.params[i];
    // Calling a method with a `this` of another class is a runtime error
    if (klass) {
        auto& self = start[func.args[0].get()];
        self = instances_if(self, [&](auto& other) { return other.derives_from(*klass); });
    }
    function_walker walker(std::move(start));
    walker.walk(func.block);
    bool result_changed = type.result.unite(walker.result());
    return walker.changed() || result_changed;
}

static bool infer_module(const typed_module& module) {
    bool changed = false;
    for (auto& decl : module.declarations) {
        if (decl->type == NodeType::FUNC_DECL) changed |= infer_function(*static_cast<FuncDecl&>(*decl).fn);
        else {
            auto& klass = static_cast<ClassDecl&>(*decl);
            for (auto& [method, slot] : klass.methods | std::views::values)
                changed |= infer_function(*method.code, klass.classType.get());
        }
    }
    changed |= infer_function(*module.init);
    return changed;
}

void CFG::infer_types(const vector<typed_module_ptr>& modules) {
    add_nil_to_unassigned_fields(modules);
    // A function can change types that others already used, so repeat until none of them change
    bool changed = true;
    while (changed) {
        changed = false;
        for (auto& module : modules) changed |= infer_module(*module);
    }
}

#pragma region Variables

type function_walker::read(const VarDecl* var) {
    if (!_state) return EMPTY;
    if (var->varType != VarType::LOCAL) return var->declType;
    auto local = _state->find(var);
    return local == _state->end() ? EMPTY : local->second;
}

void function_walker::store(VarDecl* var, const type& value) {
    if (var->varType != VarType::LOCAL) return add_shared(var->declType, value);
    if (_state) (*_state)[var] = value;
    _assigned = true;
}

void function_walker::narrow(state& at, const exprPtr& expr, const type& possible) {
    if (expr->type != NodeType::VAR_READ || !at || _assigned) return;
    auto var = static_cast<VarRead&>(*expr).varPtr.get();
    if (auto local = at->find(var); local != at->end())
        local->second = local->second.intersection(possible);
}

void function_walker::visitVarStore(VarStore* expr) {
    expr->toStore->accept(this);
    expr->exprType = expr->toStore->exprType;
    store(expr->varPtr.get(), expr->exprType);
}

void function_walker::visitCreateClosureExpr(CreateClosureExpr* expr) {
    // Captured variables are copied, later stores don't change them
    local_types captured;
    for (auto& [outer, inner] : expr->fn->freevars) captured[inner.get()] = read(outer.get());
    _changed |= infer_function(*expr->fn, nullptr, std::move(captured));
}

#pragma endregion

#pragma region Conditions and jumps

function_walker::outcomes function_walker::visit_condition(TypedExpr& cond) {
    if (cond.type == NodeType::UNARY && static_cast<UnaryExpr&>(cond).opType == UnaryOp::NEG) {
        auto& operand = static_cast<UnaryExpr&>(cond).rhs;
        auto [if_true, if_false] = visit_condition(*operand);
        cond.exprType = BOOL;
        for (auto at : { &if_true, &if_false }) narrow(*at, operand, BOOL);
        return { std::move(if_false), std::move(if_true) };
    }
    if (cond.type == NodeType::INSTANCEOF) {
        auto& is = static_cast<InstanceofExpr&>(cond);
        is.lhs->accept(this);
        cond.exprType = BOOL;
        outcomes result { _state, _state };
        auto matching = instances_if(is.lhs->exprType, [&](auto& klass) { return klass.derives_from(*is.classType); });
        auto others = is.lhs->exprType.difference(matching);
        // An unknown instance can be of any class
        if (is.lhs->exprType.has_unknown_site(INSTANCE)) others.unite(INSTANCE);
        narrow(result.if_true, is.lhs, matching);
        narrow(result.if_false, is.lhs, others);
        // It's never one of that class, so the code for true never runs
        if (matching.empty()) result.if_true.reset();
        return result;
    }
    if (cond.type == NodeType::COMPARISON) {
        auto& comparison = static_cast<ComparisonExpr&>(cond);
        bool is_and = comparison.opType == ComparisonOp::AND, is_equal = comparison.opType == ComparisonOp::EQUAL;
        if (is_and || comparison.opType == ComparisonOp::OR) {
            auto lhs = visit_condition(*comparison.lhs);
            // The right side only runs if the left one is true for &&, or false for ||
            _state = std::move(is_and ? lhs.if_true : lhs.if_false);
            auto result = visit_condition(*comparison.rhs);
            join(is_and ? result.if_false : result.if_true, is_and ? lhs.if_false : lhs.if_true);
            cond.exprType = BOOL;
            return result;
        }
        if (is_equal || comparison.opType == ComparisonOp::NOT_EQUAL) {
            cond.accept(this);
            outcomes result { _state, _state };
            auto compare = [&](const exprPtr& value, const exprPtr& other) {
                if (!other->exprType.subset_of(NIL)) return;
                narrow(is_equal ? result.if_true : result.if_false, value, NIL);
                narrow(is_equal ? result.if_false : result.if_true, value, value->exprType.difference(NIL));
            };
            compare(comparison.lhs, comparison.rhs);
            compare(comparison.rhs, comparison.lhs);
            return result;
        }
    }
    cond.accept(this);
    return { _state, _state };
}

void function_walker::visit_logic(TypedExpr& cond) {
    auto [if_true, if_false] = visit_condition(cond);
    _state = std::move(if_true);
    join(_state, if_false);
}

void function_walker::visitConditionalExpr(ConditionalExpr* expr) {
    auto [then_state, else_state] = visit_condition(*expr->cond);
    _state = std::move(then_state);
    expr->thenExpr->accept(this);
    std::swap(_state, else_state);
    expr->elseExpr->accept(this);
    join(_state, else_state);
    expr->exprType = expr->thenExpr->exprType;
    expr->exprType.unite(expr->elseExpr->exprType);
}

void function_walker::visitIfStmt(IfStmt* stmt) {
    auto [then_state, else_state] = visit_condition(*stmt->cond);
    _state = std::move(then_state);
    walk(stmt->thenBlock);
    std::swap(_state, else_state);
    walk(stmt->elseBlock);
    join(_state, else_state);
}

void function_walker::visitWhileStmt(WhileStmt* stmt) {
    auto breaks = std::exchange(_breaks, {}), continues = std::exchange(_continues, {});
    // An iteration can change the types that the next one starts with
    state start = _state, end;
    do {
        _state = start;
        _assigned = false;
        end = {};
        if (stmt->cond) {
            auto [if_true, if_false] = visit_condition(*stmt->cond);
            _state = std::move(if_true);
            end = std::move(if_false);
        }
        walk(stmt->loopBody);
        join(_state, std::exchange(_continues, {}));
        if (stmt->afterLoopExpr) stmt->afterLoopExpr->accept(this);
    } while (join(start, _state));
    join(end, _breaks);
    _state = std::move(end);
    _breaks = std::move(breaks);
    _continues = std::move(continues);
}

void function_walker::visitSwitchStmt(SwitchStmt* stmt) {
    stmt->cond->accept(this);
    auto breaks = std::exchange(_breaks, {}), advances = std::exchange(_advances, {});
    auto start = _state;
    for (auto& body : stmt->cases) {
        // Reached from the switch itself, or by an advance in the previous case
        _state = start;
        join(_state, std::exchange(_advances, {}));
        walk(body);
        join(_breaks, _state);
    }
    _state = std::move(_breaks);
    join(_state, _advances);
    // Without a default it's possible that no case runs
    if (stmt->defaultCaseBlockNum == -1) join(_state, start);
    _breaks = std::move(breaks);
    _advances = std::move(advances);
}

void function_walker::visitUncondJump(UncondJump* stmt) {
    join(stmt->jmpType == JumpType::BREAK ? _breaks : stmt->jmpType == JumpType::CONTINUE ? _continues : _advances, _state);
    _state.reset();
}

void function_walker::visitReturnStmt(ReturnStmt* stmt) {
    stmt->expr->accept(this);
    if (_state) _result.unite(stmt->expr->exprType);
    _state.reset();
}

#pragma endregion

#pragma region Operators and literals

void function_walker::visitArithmeticExpr(ArithmeticExpr* expr) {
    expr->lhs->accept(this);
    expr->rhs->accept(this);
    expr->exprType = operation_result(expr->opType == ArithmeticOp::ADD, expr->lhs->exprType, expr->rhs->exprType);
    for (auto side : { expr->lhs, expr->rhs }) narrow(_state, side, expr->exprType);
}

void function_walker::visitComparisonExpr(ComparisonExpr* expr) {
    if (expr->opType == ComparisonOp::AND || expr->opType == ComparisonOp::OR) return visit_logic(*expr);
    expr->lhs->accept(this);
    expr->rhs->accept(this);
    expr->exprType = BOOL;
    if (expr->opType == ComparisonOp::EQUAL || expr->opType == ComparisonOp::NOT_EQUAL) return;
    for (auto side : { expr->lhs, expr->rhs }) narrow(_state, side, NUMBER);
}

void function_walker::visitUnaryExpr(UnaryExpr* expr) {
    if (expr->opType == UnaryOp::NEG) return visit_logic(*expr);
    expr->rhs->accept(this);
    expr->exprType = expr->rhs->exprType.intersection(NUMBER);
    if (expr->opType == UnaryOp::FNEG || expr->opType == UnaryOp::BIN_NEG) return narrow(_state, expr->rhs, NUMBER);
    // Increments store the new value
    if (expr->rhs->type == NodeType::VAR_READ) return store(static_cast<VarRead&>(*expr->rhs).varPtr.get(), expr->exprType);
    // The parser and module_builder reject everything that isn't a variable or a field, a[i]++ is a CollectionSet
    auto& field = static_cast<InstGet&>(*expr->rhs);
    add_to_field(field.instance->exprType, field.field, expr->exprType);
}

void function_walker::visitLiteralExpr(LiteralExpr* expr) {
    constexpr kind kinds[] = { NUMBER, BOOL, NIL, STRING };
    expr->exprType = kinds[expr->val.index()];
}

void function_walker::visitHashmapExpr(HashmapExpr* expr) {
    for (auto& value : expr->fields | std::views::values) {
        value->accept(this);
        add_shared(expr->site.elements, value->exprType);
    }
    expr->exprType = expr->site;
}

void function_walker::visitArrayExpr(ArrayExpr* expr) {
    for (auto& value : expr->fields) {
        value->accept(this);
        add_shared(expr->site.elements, value->exprType);
    }
    expr->exprType = expr->site;
}

#pragma endregion

#pragma region Collections and instances

type function_walker::narrow_index(const exprPtr& collection, const exprPtr& index) {
    // Kinds that work together, everything else is a runtime error
    kind_set collections, indices;
    auto allow = [&](kind collection_kind, kind index_kind) {
        if (!collection->exprType.intersects(collection_kind) || !index->exprType.intersects(index_kind)) return;
        collections = collections | collection_kind;
        indices = indices | index_kind;
    };
    allow(ARRAY, NUMBER);
    allow(HASHMAP, STRING);
    narrow(_state, collection, collections);
    narrow(_state, index, indices);
    return collection->exprType.intersection(collections);
}

void function_walker::visitCollectionGet(CollectionGet* expr) {
    expr->collection->accept(this);
    expr->field->accept(this);
    expr->exprType = element_type(narrow_index(expr->collection, expr->field));
}

void function_walker::visitCollectionSet(CollectionSet* expr) {
    expr->collection->accept(this);
    expr->field->accept(this);
    expr->toStore->accept(this);
    auto collection = narrow_index(expr->collection, expr->field);
    expr->exprType = stored(expr->operationType, element_type(collection), expr->toStore->exprType);
    for (auto site : collections(collection)) add_shared(site->elements, expr->exprType);
}

void function_walker::add_to_field(const type& instance, const string& name, const type& values) {
    for (auto klass : classes(instance))
        if (auto field = klass->fields.find(name); field != klass->fields.end()) add_shared(field->second.values, values);
}

void function_walker::narrow_member(const exprPtr& instance, const string& name) {
    narrow(_state, instance, instances_if(instance->exprType, [&](auto& klass) {
        return klass.fields.contains(name) || klass.methods.contains(name);
    }));
}

void function_walker::visitInstGet(InstGet* expr) {
    expr->instance->accept(this);
    expr->exprType = member_type(expr->instance->exprType, expr->field);
    narrow_member(expr->instance, expr->field);
}

void function_walker::visitInstSet(InstSet* expr) {
    expr->instance->accept(this);
    expr->toStore->accept(this);
    auto& instance = expr->instance->exprType;
    expr->exprType = stored(expr->operationType, member_type(instance, expr->field), expr->toStore->exprType);
    add_to_field(instance, expr->field, expr->exprType);
    narrow_member(expr->instance, expr->field);
}

#pragma endregion

#pragma region Calls

vector<type> function_walker::visit_args(const vector<exprPtr>& args) {
    vector<type> types;
    for (auto& arg : args) {
        arg->accept(this);
        types.push_back(arg->exprType);
    }
    return types;
}

type function_walker::call(FunctionType& func, const vector<type>& args) {
    // The call is a runtime error
    if (func.params.size() != args.size()) return EMPTY;
    if (func.is_native) return call_native(func, args);
    for (size_t i = 0; i < args.size(); i++) add_shared(func.params[i], args[i]);
    return func.result;
}

// Takes a (possibly) generic parameter and the mapping, and produces out concrete type from that mapping
// T|nil becomes number|nil
static type substitute(const type& generic, const generics& deduced) {
    type result = generic.simple();
    for (auto site : generic.sites())
        if (auto found = deduced.find(site); found != deduced.end()) result.unite(found->second);
    return result;
}

bool function_walker::match(const type& param, const type& arg, generics& deduced) {
    bool changed = false;
    // Loops because a param could be a union of things, eg. array<T> | hashmap<T>
    for (auto site : param.sites()) {
        assert(site->value_kind == GENERIC_PARAM && "Signatures of natives can only have generic_params");
        auto& generic = static_cast<const generic_param&>(*site);
        // T can be anything, but an array<T> only matches arrays
        auto matching = arg.intersection(generic.matches);
        // T can be the type of more than 1 argument, its final type is the union of everything passed as T
        changed |= deduced[site].unite(matching);

        // The 'in' types go into a (potentially compound) generic
        vector<type> in;
        for (auto& type : generic.in) in.push_back(substitute(type, deduced));
        // Functions are called with `in`, so they learn more about their arguments
        auto out = call(matching, in);
        for (auto collection : collections(matching)) {
            assert(in.size() <= 1 && "Arrays and hashmaps store one type, `in` is empty if the native only reads them");
            // 'in' is stored into the collection, so we add it to the union
            if (!in.empty()) add_shared(collection->elements, in[0]);
            out.unite(collection->elements);
        }
        changed |= match(generic.out, out, deduced);
    }
    return changed;
}

type function_walker::call_native(const FunctionType& native, const vector<type>& args) {
    generics deduced;
    // Repeats because T can still change after it was used, eg. arr_push(nums, 5) stores a T in nums before it gets to the 5
    bool changed = true;
    while (changed) {
        changed = false;
        for (size_t i = 0; i < args.size(); i++) changed |= match(native.params[i], args[i], deduced);
    }
    return substitute(native.result, deduced);
}

type function_walker::call(const type& callee, const vector<type>& args) {
    type result;
    if (callee.has_unknown_site(FUNCTION)) {
        // An unknown function can return anything, and store anything in the arrays and hashmaps it gets
        result = ANY;
        for (auto& arg : args)
            for (auto site : collections(arg))
                add_shared(site->elements, ANY);
    }
    for (auto func : functions(callee)) result.unite(call(*func, args));
    return result;
}

void function_walker::visitCallExpr(CallExpr* expr) {
    expr->callee->accept(this);
    expr->exprType = call(expr->callee->exprType, visit_args(expr->args));
    narrow(_state, expr->callee, FUNCTION);
}

void function_walker::visitInvokeExpr(InvokeExpr* expr) {
    expr->inst->accept(this);
    auto args = visit_args(expr->args);
    // The members of unknown instances are unknown too
    expr->exprType = expr->inst->exprType.has_unknown_site(INSTANCE) ? call(ANY, args) : EMPTY;
    for (auto klass : classes(expr->inst->exprType)) {
        auto self = instances_if(expr->inst->exprType, [&](auto& other) { return &other == klass; });
        auto method = klass->methods.find(expr->field);
        if (method == klass->methods.end()) {
            expr->exprType.unite(call(member_type(self, expr->field), args));
            continue;
        }
        auto with_this = args;
        with_this.insert(with_this.begin(), self);
        expr->exprType.unite(call(*method->second.func, with_this));
    }
    narrow_member(expr->inst, expr->field);
}

void function_walker::visitNewExpr(NewExpr* expr) {
    auto args = visit_args(expr->args);
    args.insert(args.begin(), expr->site);
    if (auto constructor = expr->site.klass->constructor()) call(*constructor, args);
    expr->exprType = expr->site;
}

#pragma endregion
