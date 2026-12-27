#pragma once

#include "llvm/ExecutionEngine/JITLink/JITLink.h"
#include "llvm/ExecutionEngine/JITLink/JITLinkMemoryManager.h"
#include "llvm/ExecutionEngine/Orc/ObjectLinkingLayer.h"
#include "llvm/DebugInfo/DWARF/DWARFContext.h"
#include <iostream>

namespace llvm::orc {
    std::pair<std::unique_ptr<DWARFContext>, StringMap<std::unique_ptr<MemoryBuffer>>>
        create_dwarf_context(jitlink::LinkGraph& G);

    class debug_info_plugin : public ObjectLinkingLayer::Plugin {
    public:
        explicit debug_info_plugin(std::function<void(std::pair<std::unique_ptr<DWARFContext>, StringMap<std::unique_ptr<MemoryBuffer>>>)> assign_func)
            : _assign_context_fn(std::move(assign_func)) {}

        void modifyPassConfig(MaterializationResponsibility& MR, jitlink::LinkGraph& G, jitlink::PassConfiguration& config) override {
            config.PrePrunePasses.push_back([](jitlink::LinkGraph& G) {
                for (auto& section : G.sections()) {
                    // Every DWARF section should start with this prefix?
                    // Probably better to replace with actual section names
                    if (section.getName().find(".debug_") == 0) {
                        for (auto sym : section.symbols())
                            sym->setLive(true);
                    }
                }
                return Error::success();
            });
            config.PostFixupPasses.push_back([&](jitlink::LinkGraph& G) {
                for (auto& sec : G.sections()) {
                    StringRef sec_name = sec.getName();
                    // Create a DWARFContext object only if we detect debug info in the graph
                    if (sec_name.find(".debug_") == 0) {
                        _assign_context_fn(create_dwarf_context(G));
                        return Error::success();
                    }
                }
                return Error::success();
            });
        }

        Error notifyEmitted(MaterializationResponsibility& MR) override { return Error::success(); }
        Error notifyFailed(MaterializationResponsibility& MR) override { return Error::success(); }
        Error notifyRemovingResources(JITDylib& JD, ResourceKey K) override { return Error::success(); }
        void notifyTransferringResources(JITDylib& JD, ResourceKey dst_key, ResourceKey src_key) override {}
    private:
        std::function<void(std::pair<std::unique_ptr<DWARFContext>, StringMap<std::unique_ptr<MemoryBuffer>>>)>
            _assign_context_fn;
    };
}
