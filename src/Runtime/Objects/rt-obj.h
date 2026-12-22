#pragma once
#include "../../common.h"
#include "../ConcurrentGC/support.h"
#include "../esl-gc-helpers.h"

namespace object {
    using trace_fn = function_ref<void(gc::managed*)>;

    // Right now we are limited to 15 objects that can be exposed to ESL because of how we encode
    // objects into NaN boxed values (low 4 bits are used to encode the obj type, and 0 is the
    // collector's gc::managed::unbuilt_type)
    enum class rt_type : uint8_t {
        STRING = 1,
        CLOSURE,
        INSTANCE,
        ARRAY,
        HASH_MAP,
        BUFFER,
        MUTEX,
        CHANNEL,
        WAIT_GROUP,
        FILE_HANDLE,
        SOCKET_HANDLE,

        // heap objects that the user of ESL can never see are placed above the first 16
        // so that they dont use the limited space we have for ESL exposed objects
        ARRAY_STORAGE_HEADER,
        FILE_STATE,
        SOCKET_STATE
    };
    inline constexpr unsigned operator+ (rt_type const val) { return static_cast<byte>(val); }

    class rt_obj : public gc::managed {
    public:
        rt_obj(rt_type type) : gc::managed(+type) {}

        rt_type type() { return static_cast<rt_type>(get_type_id()); }
        size_t get_sz();
    };

    inline Value encode_obj(rt_obj* x) { return tag_obj | reinterpret_cast<Value>(x) | +x->type(); }
}
