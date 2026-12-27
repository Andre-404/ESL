#pragma once

#include "llvm/ExecutionEngine/Orc/LLJIT.h"
#include "llvm/DebugInfo/DWARF/DWARFContext.h"
#include "../../common.h"

using main_fn = int (*)(int, char*);

class esl_jit {
public:
    static void create_jit();
    static esl_jit& get_jit() { return *global; }
    const llvm::DataLayout& DL() { return _underlying_jit->getDataLayout(); }
    void add_ir_module(llvm::orc::ThreadSafeModule module) { llvm::cantFail(_underlying_jit->addIRModule(std::move(module))); }
    main_fn get_main_func();
    void address_to_func(uint64_t address);
private:
    vector<std::pair<std::unique_ptr<llvm::DWARFContext>, llvm::StringMap<std::unique_ptr<llvm::MemoryBuffer>>>> _dwarf_context;
    std::unique_ptr<llvm::orc::LLJIT> _underlying_jit;
    static esl_jit* global;
};
