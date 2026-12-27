#include "rt-hashmap.h"
#include "chunked.h"

using namespace object;
using namespace swiss;

static byte h2(uint64_t hash) { return hash & 0x7f; }
static uint64_t h1(uint64_t hash) { return hash >> 7; }
static uint32_t group_mask(uint32_t cap) { return cap / group_sz - 1; }
// Max load factor is 7/8
static uint32_t usable(uint32_t cap) { return cap - cap / 8; }
static uint32_t cap_for(uint32_t entries) {
    uint64_t min = (uint64_t(entries) * 8 + 6) / 7;
    return std::bit_ceil(std::max<uint64_t>(min, group_sz));
}
static uint64_t hash_key(rt_string* key) { return rt_string::hash {}(key); }
static void barrier_item(rt_arr_store* store, Value key, Value val) {
    gc::write_b(decode_obj(key));
    if (is_obj(val)) gc::write_b(decode_obj(val));
}

// Groups are probed triangularly (0, 1, 3, 6, ...) which visits every group of a power of 2 sized table
// Terminates because the load factor guarantees at least one empty slot
static uint32_t find_insert_slot(const byte* ctrl, uint32_t cap, uint64_t hash) {
    auto mask = group_mask(cap);
    uint32_t g = h1(hash) & mask;
    for (uint32_t step = 1;; g = (g + step++) & mask) {
        if (auto m = match_empty_or_deleted(load_group(ctrl, g))) return g * group_sz + first_slot(m);
    }
}

static void fill_slot(byte* ctrl, rt_arr_store* store, uint32_t i, uint64_t hash, rt_string* key, Value val) {
    auto slots = store->get_data().data();
    auto k = encode_obj(key);
    ctrl[i] = h2(hash);
    gc::store_ref(slots[2 * i], k);
    gc::store_ref(slots[2 * i + 1], val);
    barrier_item(store, k, val);
}

rt_hashmap::rt_hashmap(uint32_t expected)
    : rt_obj(tag), _count(0), _growth_left(0), _capacity(cap_for(expected)),
      _ctrl(nullptr), _slots(nullptr) {
    auto ctrl_buf = rt_buffer::alloc(_capacity, ctrl_empty);
    gc::store_ref(_ctrl, ctrl_buf);
    gc::write_b(ctrl_buf);
    auto slots = rt_arr_store::alloc(uint64_t(_capacity) * 2, {});
    slots->set_has_obj();
    gc::store_ref(_slots, slots);
    gc::write_b(slots);
    _growth_left = usable(_capacity);
}

int64_t rt_hashmap::find_slot(const byte* c, Value* s, rt_string* key, uint64_t hash) {
    auto mask = group_mask(_capacity);
    auto tag = h2(hash);
    uint32_t g = h1(hash) & mask;
    for (uint32_t step = 1;; g = (g + step++) & mask) {
        auto group = load_group(c, g);
        for (auto m = match_h2(group, tag); m; m &= m - 1) {
            auto i = g * group_sz + first_slot(m);
            auto k = as<rt_string>(gc::read_ref(s[2 * i]));
            if (k == key || k->compare(key)) return i;
        }
        // An empty slot ends every probe sequence that could have placed key here
        if (match_empty(group)) return -1;
    }
}

Value* rt_hashmap::find(rt_string* key) {
    auto s = slots();
    auto i = find_slot(ctrl(), s, key, hash_key(key));
    return i < 0 ? nullptr : &s[2 * i + 1];
}

void rt_hashmap::insert_or_assign(rt_string* key, Value val) {
    auto hash = hash_key(key);
    auto c = ctrl();
    auto store = get_slots();
    auto s = store->get_data().data();
    if (auto i = find_slot(c, s, key, hash); i >= 0) {
        gc::store_ref(s[2 * i + 1], val);
        if (is_obj(val)) gc::write_b(decode_obj(val));
        return;
    }
    auto i = find_insert_slot(c, _capacity, hash);
    // Tombstone reuse doesn't affect load factor, only rehash when using new empty slot that goes over the limit
    // If we need to rehash but most of the slots are tombstones don't increase capacity
    if (_growth_left == 0 && c[i] == ctrl_empty) {
        rehash(_count >= usable(_capacity) / 2 ? _capacity * 2 : _capacity);
        // A rehash to a different capacity replaces both
        c = ctrl();
        store = get_slots();
        i = find_insert_slot(c, _capacity, hash);
    }
    if (c[i] == ctrl_empty) _growth_left--;
    fill_slot(c, store, i, hash, key, val);
    _count++;
}

bool rt_hashmap::erase(rt_string* key) {
    auto c = ctrl();
    auto s = slots();
    auto i = find_slot(c, s, key, hash_key(key));
    if (i < 0) return false;
    // The whole store is traced so dead slots must be cleared
    gc::store_ref(s[2 * i], 0);
    gc::store_ref(s[2 * i + 1], 0);
    // If group was empty before this erase then setting the control to empty won't break any probe sequence
    // since such a sequence would have had to terminate in this group
    if (match_empty(load_group(c, i / group_sz))) {
        c[i] = ctrl_empty;
        _growth_left++;
    } else c[i] = ctrl_deleted;
    _count--;
    return true;
}

void rt_hashmap::clear() {
    memset(ctrl(), ctrl_empty, _capacity);
    get_slots()->fill(0, _capacity * 2, 0);
    _count = 0;
    _growth_left = usable(_capacity);
}

void rt_hashmap::merge(rt_hashmap* other) {
    size_t n = 0;
    other->for_each([&](Value key, Value val) {
        insert_or_assign(as<rt_string>(key), val);
        if (++n % fill_chunk == 0) gc::poll();
    });
}

rt_hashmap* rt_hashmap::copy() {
    auto map = gc::esl_make_gc<rt_hashmap>(0, _count);
    map->merge(this);
    return map;
}

rt_arr* rt_hashmap::keys() {
    auto arr = gc::esl_make_gc<rt_arr>(0, 0);
    for_each([&](Value key, Value) {
        arr->push(key);
        if (arr->size() % fill_chunk == 0) gc::poll();
    });
    return arr;
}

rt_arr* rt_hashmap::values() {
    auto arr = gc::esl_make_gc<rt_arr>(0, 0);
    for_each([&](Value, Value val) {
        arr->push(val);
        if (arr->size() % fill_chunk == 0) gc::poll();
    });
    return arr;
}

// Reinserted entries get barriered like new insertions because the new store may have been
// allocated black, in which case the marker never scans it
void rt_hashmap::rehash(uint32_t new_cap) {
    if (new_cap == _capacity) return in_place_rehash();

    auto new_ctrl = rt_buffer::alloc(new_cap, ctrl_empty);
    auto new_slots = rt_arr_store::alloc(uint64_t(new_cap) * 2, {});
    new_slots->set_has_obj();
    auto nc = new_ctrl->get_data().data();
    size_t n = 0;
    for_each([&](Value key, Value val) {
        auto k = as<rt_string>(key);
        auto hash = hash_key(k);
        fill_slot(nc, new_slots, find_insert_slot(nc, new_cap, hash), hash, k, val);
        if (++n % fill_chunk == 0) gc::poll();
    });
    gc::store_ref(_ctrl, new_ctrl);
    gc::store_ref(_slots, new_slots);
    _capacity = new_cap;
    gc::write_b(new_ctrl);
    gc::write_b(new_slots);
    _growth_left = usable(new_cap) - _count;
}

void rt_hashmap::in_place_rehash() {
    auto c = ctrl();
    auto store = get_slots();
    auto s = store->get_data().data();

    for (uint32_t g = 0; g < _capacity / group_sz; g++) {
        set_group(c, g, reset_group(load_group(c, g)));
        if (g && g % fill_chunk == 0) gc::poll();
    }

    for (uint32_t i = 0; i < _capacity; i++) {
        if (i && i % fill_chunk == 0) gc::poll();
        if (c[i] != ctrl_deleted) continue;

        auto key = gc::read_ref(s[2 * i]);
        auto hash = hash_key(as<rt_string>(key));
        auto new_i = find_insert_slot(c, _capacity, hash);

        if (new_i / group_sz == i / group_sz) {
            c[i] = h2(hash);
            continue;
        }

        auto is_empty = c[new_i] == ctrl_empty;
        // Swap the item at i with whatever is at new_i
        auto val = gc::read_ref(s[2 * i + 1]);
        auto other_key = gc::read_ref(s[2 * new_i]);
        auto other_val = gc::read_ref(s[2 * new_i + 1]);
        gc::store_ref(s[2 * new_i], key);
        gc::store_ref(s[2 * new_i + 1], val);
        gc::store_ref(s[2 * i], other_key);
        gc::store_ref(s[2 * i + 1], other_val);

        barrier_item(store, key, val);

        c[new_i] = h2(hash);
        // An empty item already has zeroed slot memory
        if (is_empty)
            c[i] = ctrl_empty;
        else {
            // Since the swap is considered as inserting both items again we have to berrier on both paths
            barrier_item(store, other_key, other_val);
            i--;
        }
    }

    _growth_left = usable(_capacity) - _count;
}
