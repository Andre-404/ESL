#pragma once
#include <array>
#include <span>
#include "../common.h"
#include "../AST/ASTDefs.h"
#include "../Includes/fmt/format.h"
#include "../Parsing/macros.h"


namespace SemanticAnalysis {
    enum class FuncType {
        TYPE_FUNC,
        TYPE_METHOD,
        TYPE_CONSTRUCTOR,
        TYPE_SCRIPT,
    };

    struct Local {
        string name = "";
        int depth = -1;
        bool isLocalUpvalue = false;//whether this local variable has been captured as an upvalue
        bool isFunctionParameter = false;
    };

    struct Upvalue {
        uint8_t index = 0;
        bool isLocal = false;
    };

    struct ClassChunkInfo {
        Token name;
        std::unordered_map<string, bool> fields;
        std::shared_ptr<ClassChunkInfo> superclass;

        ClassChunkInfo(Token _name) : name(_name) {
            superclass = nullptr;
        };
    };


    //information about the parserCurrent code chunk we're compiling, contains a reference to the enclosing code chunk which created this one
    struct CurrentChunkInfo {
        //for closures
        CurrentChunkInfo *enclosing;
        FuncType type;
        //locals
        Local locals[LOCAL_MAX];
        uint32_t localCount;
        uint32_t scopeDepth;
        std::array<Upvalue, UPVAL_MAX> upvalues;
        bool hasCapturedLocals;

        CurrentChunkInfo(CurrentChunkInfo *_enclosing, FuncType _type);
    };

    struct GlobalVar {
        Token name;
        AST::ast_type type;
        //If type is CLASS ptr points to the class(used for inheritance)
        std::shared_ptr<ClassChunkInfo> ptr = nullptr;
        bool isDefined = false;
    };

    struct SemanticAnalyzerException {
        int a = 0;
    };

    struct SemanticToken {
        int line = 0;
        int start = 0;
        int length = 0;

        string type;
        vector<string> modifiers;

        SemanticToken(int _line, int _column, int _length, string _type, vector<string> _modifiers = vector<string>()) {
            line = _line;
            start = _column;
            length = _length;
            type = _type;
            modifiers = _modifiers;
        }

        SemanticToken(Token token, string _type, vector<string> _modifiers = vector<string>()) {
            line = token.str.computeLine();
            start = token.str.computeColumn();
            length = token.str.end - token.str.start;
            type = _type;
            modifiers = _modifiers;
        }

        string toJSON(){
            string final = "{";
            final += fmt::format("\"line\": {}, \"start\": {}, \"length\": {}, \"type\": \"{}\"",
                                 line, start, length, type);
            final += ",\"modifiers\": [";
            for(auto str : modifiers){
                final += "\"" + str + "\",";
            }
            if(modifiers.size() > 0) final.pop_back();
            final += "]";
            final += "}";
            return final;
        }
    };

    struct DiagnosticRelatedInfo{
        string message;
        int line, start, length;
        DiagnosticRelatedInfo(){
            line = 0;
            start = 0;
            length = 0;
        }
        DiagnosticRelatedInfo(Token token, string _message){
            line = token.str.computeLine();
            start = token.str.computeColumn();
            length = token.str.end - token.str.start;
            message = _message;
        }

        string toJSON(){
            return "{" + fmt::format("\"line\": {}, \"start\": {}, \"end\": {}, \"message\": {}", line, start, start + length, message) + "}";
        }
    };

    struct Diagnostic{
        int line, start, length;
        int code;

        string message;
        string severity;
        string path;
        vector<DiagnosticRelatedInfo> relatedInfo;
        Diagnostic(){
            line = 0;
            start = 0;
            length = 0;
            code = 0;
            severity = "error";
            path = "";
        }
        Diagnostic(Token token, string _message, int _code){
            line = token.str.computeLine();
            start = token.str.computeColumn();
            length = token.str.end - token.str.start;
            code = _code;
            severity = "error";
            message = _message;
            path = token.str.sourceFile->path;
        }
        string toJSON(){
            string final = "{";
            final += fmt::format("\"path\": \"{}\",\"line\": {}, \"start\": {}, \"end\": {}, \"message\": \"{}\", \"code\": {}, \"severity\": \"{}\"",
                                 path, line, start, start + length, message, code, severity);
            final += ",\"relatedInformation\": [";
            for(DiagnosticRelatedInfo& info : relatedInfo){
                final += info.toJSON() + ",";
            }
            if(relatedInfo.size() > 0) final.pop_back();
            final += "]";
            final += "}";
            return final;
        }
    };

    // Generates diagnostics for entire project and semantic tokens on a file basis
    class SemanticAnalyzer : public AST::visitor {
    public:

        CurrentChunkInfo *current;

        SemanticAnalyzer();

        string highlight(vector<AST::ast_module_ptr> &units, AST::ast_module* unitToHighlight, const AST::macro_table& macros);

        string generateDiagnostics(vector<AST::ast_module_ptr> &units);

        #pragma region Visitor pattern

        void visit(AST::assignment_expr& expr) override;

        void visit(AST::set_field_expr& expr) override;
        void visit(AST::set_index_expr& expr) override;

        void visit(AST::conditional_expr& expr) override;

        void visit(AST::binary_expr& expr) override;
        void visit(AST::instanceof_expr& expr) override;

        void visit(AST::unary_expr& expr) override;

        void visit(AST::call_expr& expr) override;

        void visit(AST::new_expr& expr) override;

        void visit(AST::field_access_expr& expr) override;
        void visit(AST::index_expr& expr) override;

        void visit(AST::array_literal_expr& expr) override;

        void visit(AST::struct_literal& expr) override;

        void visit(AST::literal_expr& expr) override;
        void visit(AST::name_expr& expr) override;

        void visit(AST::func_literal& expr) override;


        void visit(AST::macro_expr& expr) override;

        void visit(AST::var_decl& decl) override;

        void visit(AST::func_decl& decl) override;

        void visit(AST::class_decl& decl) override;

        void visit(AST::expr_stmt& stmt) override;

        void visit(AST::spawn_stmt& stmt) override;

        void visit(AST::block_stmt& stmt) override;

        void visit(AST::if_stmt& stmt) override;

        void visit(AST::while_stmt& stmt) override;

        void visit(AST::for_stmt& stmt) override;

        void visit(AST::jump_stmt& stmt) override;

        void visit(AST::switch_stmt& stmt) override;

        void visit(AST::case_stmt& _case) override;

        void visit(AST::return_stmt& stmt) override;

        #pragma endregion
    private:
        AST::ast_module *curUnit;
        int curGlobalIndex;
        std::span<AST::ast_module_ptr> units;

        vector<GlobalVar> globals;
        std::shared_ptr<ClassChunkInfo> currentClass;

        vector<SemanticToken> semanticTokens;
        // Analyzer needs to run through all files to understand the code, but it only returns semantic tokens for the requested file
        bool generateSemanticTokens;

        vector<Diagnostic> diagnostics;

        #pragma region Helpers

        void createSemanticToken(Token token, string type, std::vector<string> modifiers = std::vector<string>());

        void namedVar(Token name, bool canAssign);

        // Locals
        void declareLocalVar(const Token& name, bool isParam);

        void defineLocalVar();

        uint16_t declareGlobalVar(Token name);

        void defineGlobalVar(uint16_t name, Token token);

        void addLocal(const Token& name, bool isParam);

        int resolveLocal(Token name);

        int resolveLocal(CurrentChunkInfo *func, Token name);

        int resolveUpvalue(CurrentChunkInfo *func, Token name);

        int addUpvalue(CurrentChunkInfo *func, byte index, bool isLocal);

        void beginScope();

        void endScope();

        // Classes and methods
        void method(AST::func_decl& _method, Token className);

        bool invoke(AST::call_expr& expr);

        string resolveClassField(Token name, bool canAssign);

        void resolveSuperClassField(Token name);

        std::shared_ptr<ClassChunkInfo> getClass(const AST::qualified_name& name);

        // Resolve public/private fields when this.object_field in encountered
        bool resolveThis(AST::field_access_expr& expr);

        bool resolveThis(AST::set_field_expr& expr);

        bool resolveImplicitObjectField(AST::call_expr& expr);

        SemanticAnalyzerException error(Token token, const string &msg) noexcept(false);

        // Checks all imports to see if the symbol 'token' is imported
        int checkSymbol(Token token);

        // Given a token and whether the operation is assigning or reading a variable, determines the correct symbol to use
        int resolveGlobal(Token token, bool canAssign);

        // Index in globals of 'symbol' if the module exports it, -1 if it doesn't
        int resolveExport(const AST::ast_module& module, Token symbol);

        // Given a token for module alias and a token for variable name, returns correct symbol to use
        uint32_t resolveModuleVariable(Token moduleAlias, Token variable);

        #pragma endregion
    };
}