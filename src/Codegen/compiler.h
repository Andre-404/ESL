#pragma once
#include "../Includes/unorderedDense.h"
#include "../TypedAST/typed-ast-defs.h"
#include "debug-emitter.h"
#include "CompilerParts/ComptimeValues.h"
#include "CompilerParts/runtime-typecheck.h"
#include "CompilerParts/inst-builder.h"

#include "llvm/IR/IRBuilder.h"
#include "llvm/ExecutionEngine/Orc/ThreadSafeModule.h"

#include <stack>

namespace llvm{
    class Type;
    class Function;
}

template<class T, class K>
using fastMap = ankerl::unordered_dense::map<T, K>;

namespace compileCore {

    using typedExprPtr = std::shared_ptr<CFG::TypedExpr>;

    struct Class{
        llvm::Constant* classPtr;
        // Nulled [N x Value] that create_inst copies into a fresh instance. Just the fields: the
        // header and class pointer are the runtime's job now.
        llvm::GlobalVariable* fieldTemplatePtr;
        vector<llvm::Constant*> methodArr;
    };

class Compiler : public CFG::CFGCodeGen {
	public:
		Compiler(File& mainFile, fastMap<string, std::shared_ptr<types::FunctionType>>& natives, const llvm::DataLayout& DL);
        llvm::orc::ThreadSafeModule compile(const vector<CFG::typed_module_ptr>& modules, string mainFnName);

		#pragma region Visitor pattern
        llvm::Value* visitVarDecl(CFG::VarDecl* decl) override;
        llvm::Value* visitVarRead(CFG::VarRead* expr) override;
        llvm::Value* visitVarStore(CFG::VarStore* expr) override;
        llvm::Value* visitVarReadNative(CFG::VarReadNative* expr) override;
        llvm::Value* visitArithmeticExpr(CFG::ArithmeticExpr* expr) override;
        llvm::Value* visitComparisonExpr(CFG::ComparisonExpr* expr) override;
        llvm::Value* visitInstanceofExpr(CFG::InstanceofExpr* expr) override;
        llvm::Value* visitUnaryExpr(CFG::UnaryExpr* expr) override;
        llvm::Value* visitLiteralExpr(CFG::LiteralExpr* expr) override;
        llvm::Value* visitHashmapExpr(CFG::HashmapExpr* expr) override;
        llvm::Value* visitArrayExpr(CFG::ArrayExpr* expr) override;
        llvm::Value* visitCollectionGet(CFG::CollectionGet* expr) override;
        llvm::Value* visitCollectionSet(CFG::CollectionSet* expr) override;
        llvm::Value* visitConditionalExpr(CFG::ConditionalExpr* expr) override;
        llvm::Value* visitCallExpr(CFG::CallExpr* expr) override;
        llvm::Value* visitInvokeExpr(CFG::InvokeExpr* expr) override;
        llvm::Value* visitNewExpr(CFG::NewExpr* expr) override;
        llvm::Value* visitSpawnStmt(CFG::SpawnStmt* stmt) override;
        llvm::Value* visitCreateClosureExpr(CFG::CreateClosureExpr* expr) override;
        llvm::Value* visitFuncDecl(CFG::FuncDecl* stmt) override;
        llvm::Value* visitExprStmt(CFG::ExprStmt* stmt) override;
        llvm::Value* visitReturnStmt(CFG::ReturnStmt* stmt) override;
        llvm::Value* visitUncondJump(CFG::UncondJump* stmt) override;
        llvm::Value* visitIfStmt(CFG::IfStmt* stmt) override;
        llvm::Value* visitWhileStmt(CFG::WhileStmt* stmt) override;
        llvm::Value* visitSwitchStmt(CFG::SwitchStmt* stmt) override;
        llvm::Value* visitClassDecl(CFG::ClassDecl* stmt) override;
        llvm::Value* visitInstGet(CFG::InstGet* expr) override;
        llvm::Value* visitInstSet(CFG::InstSet* expr) override;
        llvm::Value* visitScopeBlock(CFG::ScopeEdge* stmt) override;
		#pragma endregion 
	protected:
        // Integers are uuids of VarDecl instances
        fastMap<uint64_t, llvm::Value*> variables;

        // Maps uuids of classes to global variable holding the class struct
        fastMap<string, Class> classes;
        fastMap<string, llvm::Value*> nativeFunctions;
        DebugEmitter debugEmitter;


        std::unique_ptr<llvm::LLVMContext> ctx;
        llvm::IRBuilder<> builder;
        std::unique_ptr<llvm::Module> curModule;

        std::stack<llvm::Function*> inProgressFuncs;
        std::stack<llvm::BasicBlock*> continueJumpDest;
        // Both loops and switch statement push to breakJump stack
        std::stack<llvm::BasicBlock*> breakJumpDest;
        std::stack<llvm::BasicBlock*> advanceJumpDest;

        // Must stay first: it creates the layouts and function declarations everything else uses
        runtime_bridge _bridge;
        TypeHelper _tyhelp;
        ComptimeValues _ct;
        RuntimeTypecheck _rt;
        InstBuilder _inst_builder;


        // LLVM stuff
        void setupModule(const llvm::DataLayout& DL);
        // Emits everything in the module, returns the function that runs its top-level statements
        llvm::Function* codegenModule(const CFG::typed_module& module);
        // Starts the runtime and calls inits
        void createMainEntrypoint(string entrypointName, const vector<llvm::Function*>& inits);
        void pastAllocas(std::function<void(llvm::IRBuilder<>&)> func);

        #pragma region Helpers
        // Branching
        void create_if(llvm::Value* cond, std::function<void()> then, std::function<void()> _else);

        // Codegen functions(take in a CFG expression and transform into LLVM IR)
        // Made to avoid monolithic functions that contain a bunch of builder calls
        // A side typed number or string at compile time decides which addition it has to be
        llvm::Value* codegenBinaryAdd(llvm::Value* lhs, llvm::Value* rhs, Token op,
                                      const types::type& lhsTy, const types::type& rhsTy);
        // Returns the new value for `stored op= val`
        llvm::Value* codegenCompound(CFG::SetType op, llvm::Value* stored, llvm::Value* val, const types::type& storedTy,
                                     const types::type& valTy, const string& err, Token dbg);
        // i1 truthiness of val, a constant when its type decides it
        llvm::Value* codegenTruthy(llvm::Value* val, const types::type& ty);
        llvm::Value* codegenLogicOps(const typedExprPtr lhs, const typedExprPtr rhs, const CFG::ComparisonOp op);
        llvm::Value* codegenCmp(const typedExprPtr expr1, const typedExprPtr expr2, const bool neg);
        llvm::Value* codegenNeg(llvm::Value* rhs, const types::type& type, const CFG::UnaryOp op, const Token dbg);
        void codegenBlock(const CFG::Block& block);
        llvm::Value *codegenIncrement(const CFG::UnaryOp op, const typedExprPtr expr, const Token dbg);
        llvm::Value *codegenVarIncrement(const CFG::UnaryOp op, const std::shared_ptr<CFG::VarRead> expr, Token dbg);
        llvm::Value *codegenInstIncrement(const CFG::UnaryOp op, const std::shared_ptr<CFG::InstGet> expr, Token dbg);
        llvm::Value* codegenVarRead(std::shared_ptr<CFG::VarDecl> varPtr, const types::type& ty);
        llvm::Value* codegenVarStore(std::shared_ptr<CFG::VarDecl> varPtr, llvm::Value* toStore, const types::type& ty);

        // Functions helpers
        llvm::Function* startFuncDef(types::FunctionType& fnTy, Token& loc);
        void declareFuncArgs(const vector<std::shared_ptr<CFG::VarDecl>>& args);

        // Array optimization
        llvm::Value* decoupleSetOperation(llvm::Value* storedVal, llvm::Value* newVal, CFG::SetType opTy, Token dbg);
        llvm::Value* getArrElement(llvm::Value* arr, llvm::Value* index, bool opt, const types::type& elemTy, Token dbg);
        llvm::Value* getMapElement(llvm::Value* map, llvm::Value* field, bool opt, Token dbg);
        llvm::Value* setArrElement(llvm::Value* arr, llvm::Value* index, llvm::Value* val, bool optIdx, CFG::CollectionSet* expr);
        llvm::Value* setMapElement(llvm::Value* map, llvm::Value* field, llvm::Value* val, bool optIdx, CFG::CollectionSet* expr);
        // Switch stmt stuff
        llvm::ConstantInt* createSwitchConstantInt(std::variant<double, bool, void*, string>& constant);
        vector<llvm::BasicBlock*> createNCaseBlocks(int n);
        llvm::Value* createSeqCmp(llvm::Value* compVal, vector<std::pair<std::variant<double, bool, void*, string>, int>>& constants);

        // Class helpers
        // Generates a function that maps the name of a member to its slot, or to -1
        llvm::Function* createStrToIdxFunc(const string& fnName, const auto& members);
        // Emits the class object and declares its methods, visitClassDecl generates their code
        void declareClass(CFG::ClassDecl& decl);
        void codegenMethod(string classname, CFG::ClassMethod& method, llvm::Constant* subClassIdxStart,
                           llvm::Constant* subClassIdxEnd);

        // Multithreading
        // Unfortunately right now we need to create a threadWrapper for each spawn statement
        llvm::Function* createThreadWrapper(llvm::FunctionType* funcType, int numArgs);
        void setupThreadCreation(llvm::FunctionCallee callee, vector<llvm::Value*>& args);

        // Misc
        llvm::Function* safeGetFunc(const string& name);
        void generateNativeFuncs(fastMap<string, std::shared_ptr<types::FunctionType>>& natives);

        #pragma endregion
	};
}