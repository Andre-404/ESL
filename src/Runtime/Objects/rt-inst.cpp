#include "rt-inst.h"
#include "string-interner.h"

using namespace object;

rt_inst::rt_inst(rt_inst* other) : rt_obj(tag), _klass(other->_klass) {
    for (size_t i = 0; i < get_fields().size(); i++) {
        auto val = gc::read_ref(other->get_fields()[i]);
        gc::store_ref(get_fields()[i], val);
        if (is_obj(val)) gc::write_b(decode_obj(val));
    }
}

static Value interned(rt_string* name) { return encode_obj(string_interner::get().check_interned(name)); }

Value* rt_inst::find_field(rt_string* name) {
    auto idx = _klass->get_field(interned(name));
    return idx < 0 ? nullptr : &get_fields()[idx];
}

rt_closure* rt_inst::find_method(rt_string* name) {
    auto idx = _klass->get_method(interned(name));
    return idx < 0 ? nullptr : _klass->method(idx);
}

rt_inst* rt_inst::copy() { return gc::esl_make_gc<rt_inst>(get_fields().size_bytes(), this); }
