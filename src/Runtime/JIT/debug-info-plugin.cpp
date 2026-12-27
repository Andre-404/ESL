#include "debug-info-plugin.h"

#include "llvm/Support/SmallVectorMemoryBuffer.h"
#include "llvm/ExecutionEngine/Orc/Core.h"

using namespace llvm;

// Taken from llvm/ExecutionEngine/Orc/DebugInfoSupport since it won't compile here for some reason?
static SmallVector<char, 0> get_section_data(jitlink::Section& sec) {
    SmallVector<char, 0> sec_data;
    SmallVector<jitlink::Block*, 8> sec_blocks(sec.blocks().begin(), sec.blocks().end());
    std::sort(sec_blocks.begin(), sec_blocks.end(), [](jitlink::Block* LHS, jitlink::Block* RHS) {
        return LHS->getAddress() < RHS->getAddress();
    });
    for (auto* block : sec_blocks) {
        if (block->isZeroFill())
            sec_data.resize(sec_data.size() + block->getSize(), 0);
        else
            sec_data.append(block->getContent().begin(), block->getContent().end());
    }
    return sec_data;
}

std::pair<std::unique_ptr<DWARFContext>, StringMap<std::unique_ptr<MemoryBuffer>>>
orc::create_dwarf_context(jitlink::LinkGraph& G) {
    StringMap<std::unique_ptr<MemoryBuffer>> dwarf_section_data;
    for (auto& sec : G.sections()) {
        if (sec.getName().find(".debug_") == 0) {
            auto sec_data = get_section_data(sec);
            auto name = sec.getName();
            // DWARFContext expects the section name to not start with a dot
            name.consume_front(".");
            dwarf_section_data[name] = std::make_unique<SmallVectorMemoryBuffer>(std::move(sec_data));
        }
    }
    auto ctx = DWARFContext::create(dwarf_section_data, G.getPointerSize(),
        G.getEndianness() == endianness::little);
    return std::make_pair(std::move(ctx), std::move(dwarf_section_data));
}
