#pragma once
#include <cstring>
#include <span>
#include "rt-closure.h"
#include "rt-string.h"

namespace object {
    // Takes an encoded string and compares it by address, so only names the compiler interned are found
    using name_field_map = int (*)(Value);

    // Never created at runtime, only emitted by the compiler.
    // compiler appends the method array directly behind the class and
    // tags those closures as objects, and mask_addr reserves the low 4 bits of a Value for the
    // type tag, so anything taggable must be 16 byte aligned. Without this the array starts at offset
    // 40 and every other method gets a corrupted tag.
    struct alignas(16) comp_class {
        uint16_t method_arr_len;
        uint16_t fields_arr_len;
        uint32_t class_hierarchy_start;
        uint32_t class_hierarchy_end;
        const char* name;
        name_field_map get_method;
        name_field_map get_field;

        // Element of the method array, same as bridge_ty::rt_closure_aligned
        struct alignas(16) method_slot { rt_closure fn; };

        rt_closure* method(int idx) { return &reinterpret_cast<method_slot*>(this + 1)[idx].fn; }
    };

    class rt_inst : public rt_obj {
        comp_class* _klass;
    public:
        static constexpr rt_type tag = rt_type::INSTANCE;
        // The whole instance is overwritten with a memcpy after its memory has been allocated
        // Nothing polls in between
        static constexpr bool needs_zeroing = false;

        rt_inst(comp_class* klass, Value* field_init) : rt_obj(tag), _klass(klass) {
            memcpy(get_fields().data(), field_init, get_fields().size() * sizeof(Value));
        }
        // Copies the fields one by one, they can hold references with a stale color
        explicit rt_inst(rt_inst* other);

        std::span<Value> get_fields() { return { (Value*)(this + 1), _klass->fields_arr_len }; }
        comp_class* get_class() { return _klass; }
        // Same as ESL's instanceof
        bool instance_of(comp_class* klass) {
            return _klass->class_hierarchy_start >= klass->class_hierarchy_start && _klass->class_hierarchy_end <= klass->class_hierarchy_end;
        }

        // Both return nullptr if the class doesn't have it. Private members are named priv.<name>
        Value* find_field(rt_string* name);
        rt_closure* find_method(rt_string* name);

        // New instance with the same field values
        rt_inst* copy();

        void gc_trace(trace_fn cb);
    };
}
