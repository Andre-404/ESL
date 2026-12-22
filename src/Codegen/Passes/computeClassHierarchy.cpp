#include "computeClassHierarchy.h"

using namespace passes::computeClassHierarchy;

ComputeClassHierarchyPass::ComputeClassHierarchyPass(){
    hadError = false;
    order = 0;
}

fastMap<string, std::pair<int, int>> ComputeClassHierarchyPass::run(const vector<CFG::typed_module_ptr>& modules){
    fastMap<string, ClassNode> classes;
    for(auto& module : modules){
        for(auto& decl : module->declarations){
            if(decl->type != CFG::NodeType::CLASS_DECL) continue;
            auto klass = std::static_pointer_cast<CFG::ClassDecl>(decl);
            classes[klass->fullName];
            if(!klass->parentClassName.empty()) classes[klass->parentClassName].subclasses.push_back(klass->fullName);
        }
    }
    for(auto p : classes){
        if(!visited.contains(p.first)){
            hierarchy[p.first] = dfs(p.first, classes);
        }
    }
    return hierarchy;
}

std::pair<int, int> ComputeClassHierarchyPass::dfs(string className, fastMap<string, ClassNode>& classes){
    visited.insert(className);
    int start = order++;
    for(auto s : classes[className].subclasses){
        hierarchy[s] = dfs(s, classes);
    }
    int end = order;
    return std::make_pair(start, end);
}