#include "jit.h"

#include <ranges>

#include "llvm/ExecutionEngine/Orc/EHFrameRegistrationPlugin.h"
#include "llvm/ExecutionEngine/Orc/MapperJITLinkMemoryManager.h"
#include "debug-info-plugin.h"

esl_jit* esl_jit::global = nullptr;

void esl_jit::create_jit() {
    global = new esl_jit();
    esl_jit& JIT = *global;
    llvm::orc::LLJITBuilder builder;

    builder.setObjectLinkingLayerCreator([&JIT](llvm::orc::ExecutionSession& ES, auto& memmng) {
        size_t slab_size = 1024 * 1024 * 1024;
        auto mem_mgr = llvm::orc::MapperJITLinkMemoryManager::CreateWithMapper<llvm::orc::InProcessMemoryMapper>(slab_size);
        if (!mem_mgr) exit(1);

        auto layer = std::make_unique<llvm::orc::ObjectLinkingLayer>(ES, std::move(*mem_mgr));
        layer->addPlugin(std::make_shared<llvm::orc::debug_info_plugin>(
            [&](std::pair<std::unique_ptr<llvm::DWARFContext>, llvm::StringMap<std::unique_ptr<llvm::MemoryBuffer>>> ctx) {
                JIT._dwarf_context.push_back(std::move(ctx));
            }
        ));
        return std::move(layer);
    });

    auto JTMB = llvm::cantFail(llvm::orc::JITTargetMachineBuilder::detectHost());
    if (!JTMB.getCodeModel()) JTMB.setCodeModel(llvm::CodeModel::Small);
    JTMB.setRelocationModel(llvm::Reloc::PIC_);
    JTMB.addFeatures({ "reserve-r15", "reserve-r14" });
    builder.setJITTargetMachineBuilder(JTMB);
    llvm::cantFail(builder.prepareForConstruction());
    JIT._underlying_jit = llvm::cantFail(builder.create());
}

main_fn esl_jit::get_main_func() {
    llvm::orc::ExecutorAddr expr_symbol = llvm::ExitOnError()(_underlying_jit->lookup("func.main"));
    return expr_symbol.toPtr<main_fn>();
}

using fn_kind = llvm::DINameKind;
using file_kind = llvm::DILineInfoSpecifier::FileLineInfoKind;

void esl_jit::address_to_func(uint64_t ip) {
    ip--;
    for (auto& ctx : _dwarf_context | std::views::keys) {
        llvm::DILineInfoSpecifier specifier(file_kind::AbsoluteFilePath, fn_kind::ShortName, true);
        auto inline_info = ctx->getInliningInfoForAddress({ ip, llvm::object::SectionedAddress::UndefSection }, specifier);
        int num = inline_info.getNumberOfFrames();
        for (int i = 0; i < num; i++) {
            auto& frame = inline_info.getFrame(i);
            std::cout << "File " << frame.FileName << ", line " << frame.Line << ", in " << frame.FunctionName << (i < num - 1 ? "(inlined)" : "") << "\n";
        }
    }
}
