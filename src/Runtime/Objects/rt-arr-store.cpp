#include "rt-arr-store.h"
#include <bit>
#include "../rt-error.h"
#include "chunked.h"

using namespace object;

// Polls between chunks, the GC reads no slot until set_has_obj
rt_arr_store::rt_arr_store(uint32_t cap, uint32_t zero_start)
    : rt_obj(tag), _contains_obj(0), _capacity(cap) {
    auto s = get_data();
    constexpr auto step = copy_chunk / sizeof(Value);
    for (size_t i = zero_start; i < s.size(); i += step) {
        memset(&s[i], 0, std::min(step, s.size() - i) * sizeof(Value));
        if (i != zero_start) gc::poll();
    }
}

rt_arr_store* rt_arr_store::alloc(uint64_t desired_size, std::span<Value> init, bool has_obj) {
    if (desired_size > (1ull << 31)) rt_error("Array is too long, it can hold up to 2^31 elements.", +rt_error_type::PLAIN, 0, 0, 0);
    auto capacity = std::bit_ceil(desired_size);
    // Small optimization for non obj storing arrays, so that we dont write to the same memory twice
    auto store = gc::esl_make_gc<rt_arr_store>(
        capacity * sizeof(Value), capacity, has_obj ? 0 : init.size()
    );
    store->copy(0, init, has_obj);
    return store;
}

void rt_arr_store::copy(uint32_t to, std::span<Value> from, bool from_has_obj) {
    if (!from_has_obj && !has_obj()) {
        copy_bytes((char*)(get_data().data() + to), (const char*)from.data(), from.size_bytes());
        return;
    }
    for (size_t i = 0; i < from.size(); i++) {
        set(to + i, gc::read_ref(from[i]));
        if (i && i % fill_chunk == 0) gc::poll();
    }
}

void rt_arr_store::shift(uint32_t to, uint32_t from, uint32_t cnt) {
    auto data = get_data();
    if (!has_obj()) {
        move_bytes(data.data() + to, data.data() + from, cnt * sizeof(Value));
        return;
    }
    auto move = [&](uint32_t i) {
        set(to + i, gc::read_ref(data[from + i]));
        if (i && i % fill_chunk == 0) gc::poll();
    };
    if (to < from) for (uint32_t i = 0; i < cnt; i++) move(i);
    else for (uint32_t i = cnt; i-- > 0;) move(i);
}

void rt_arr_store::fill(uint32_t from, uint32_t cnt, Value val) {
    if (is_obj(val)) set_has_obj();
    auto raw = !has_obj();
    for (size_t i = 0; i < cnt; i += fill_chunk) {
        auto part = get_data().subspan(from + i, std::min(fill_chunk, cnt - i));
        if (raw) std::ranges::fill(part, val);
        else for (auto& slot : part) gc::store_ref(slot, val);
        if (i) gc::poll();
    }
    // The stack keeps val alive until here, so one barrier covers every slot
    if (is_obj(val)) gc::write_b(decode_obj(val));
}
