#include "rt-arr.h"
#include "chunked.h"
#include "rt-string.h"

using namespace object;

rt_arr::rt_arr(size_t size) : rt_obj(tag) {
    _size = size;
    _storage = nullptr;
    auto store = rt_arr_store::alloc(size, {});
    gc::store_ref(_storage, store);
    gc::write_b(store);
}

rt_arr::rt_arr(std::span<Value> init, bool has_obj) : rt_obj(tag), _size(init.size()), _storage(nullptr) {
    auto store = rt_arr_store::alloc(init.size(), init, has_obj);
    gc::store_ref(_storage, store);
    gc::write_b(store);
}

rt_arr_store* rt_arr::reserve(uint64_t min_cap) {
    auto store = get_store();
    if (min_cap <= store->get_data().size()) return store;
    auto _new = rt_arr_store::alloc(min_cap, store->get_data().first(_size), store->has_obj());
    gc::store_ref(_storage, _new);
    gc::write_b(_new);
    return _new;
}

void rt_arr::push(Value item) {
    reserve(uint64_t(_size) + 1)->set(_size, item);
    _size++;
}

void rt_arr::append(rt_arr* other) {
    auto cnt = other->_size;
    auto store = reserve(uint64_t(_size) + cnt);
    // After reserve, which replaces the storage if other is this array
    auto from = other->get_store();
    store->copy(_size, from->get_data().first(cnt), from->has_obj());
    _size += cnt;
}

Value rt_arr::pop() {
    if (_size == 0) return val_null;
    auto data = get_store()->get_data();
    Value item = gc::read_ref(data[--_size]);
    // The whole storage is traced, not just the live part, so dead slots must be cleared
    gc::store_ref(data[_size], 0);
    return item;
}

void rt_arr::resize(uint32_t new_size, Value fill) {
    if (new_size == _size) return;
    if (new_size < _size) {
        get_store()->fill(new_size, _size - new_size, 0);
        _size = new_size;
        return;
    }
    reserve(new_size)->fill(_size, new_size - _size, fill);
    _size = new_size;
}

void rt_arr::insert(uint32_t index, Value item) {
    if (index >= _size) { push(item); return; }
    auto store = reserve(uint64_t(_size) + 1);
    store->shift(index + 1, index, _size - index);
    store->set(index, item);
    _size++;
}

void rt_arr::erase(uint32_t index, uint32_t cnt) {
    if (index >= _size) return;
    cnt = std::min(cnt, _size - index);
    auto store = get_store();
    store->shift(index, index + cnt, _size - index - cnt);
    _size -= cnt;
    store->fill(_size, cnt, 0);
}

void rt_arr::fill(Value val, uint32_t from, uint32_t cnt) {
    if (from < _size) get_store()->fill(from, std::min(cnt, _size - from), val);
}

void rt_arr::reverse() {
    auto store = get_store();
    auto data = get_data();
    for (uint32_t i = 0; i < data.size() / 2; i++) {
        uint32_t j = data.size() - 1 - i;
        auto left = gc::read_ref(data[i]), right = gc::read_ref(data[j]);
        store->set(i, right);
        store->set(j, left);
        if (i && i % fill_chunk == 0) gc::poll();
    }
}

// Merge sort between two private copies, so nothing less does can invalidate them
void rt_arr::sort(function_ref<bool(Value, Value)> less) {
    auto old = get_store();
    size_t n = _size;
    auto from = rt_arr_store::alloc(n, old->get_data().first(n), old->has_obj());
    auto to = rt_arr_store::alloc(n, {});
    size_t steps = 0;
    for (size_t run = 1; run < n; run *= 2) {
        auto src = from->get_data();
        for (size_t start = 0; start < n; start += 2 * run) {
            auto mid = std::min(start + run, n), end = std::min(mid + run, n);
            auto l = start, r = mid;
            for (auto i = start; i < end; i++) {
                auto right = l == mid || (r < end && less(gc::read_ref(src[r]), gc::read_ref(src[l])));
                to->set(i, gc::read_ref(src[right ? r++ : l++]));
                if (++steps % fill_chunk == 0) gc::poll();
            }
        }
        std::swap(from, to);
    }
    gc::store_ref(_storage, from);
    gc::write_b(from);
    _size = n;
}

void rt_arr::clear() {
    auto store = get_store();
    store->fill(0, store->get_data().size(), 0);
    _size = 0;
}

rt_arr* rt_arr::slice(uint32_t from, uint32_t to) {
    to = std::min(to, _size);
    from = std::min(from, to);
    auto store = get_store();
    return gc::esl_make_gc<rt_arr>(0, store->get_data().subspan(from, to - from), store->has_obj());
}

int64_t rt_arr::find(Value val, uint32_t from) {
    auto data = get_data();
    for (size_t i = from; i < data.size(); i++) {
        if (equals(gc::read_ref(data[i]), val)) return i;
        if (i && i % fill_chunk == 0) gc::poll();
    }
    return -1;
}

bool rt_arr::compare(rt_arr* other) {
    auto a = get_data(), b = other->get_data();
    if (a.size() != b.size()) return false;
    for (size_t i = 0; i < a.size(); i++) {
        if (!equals(gc::read_ref(a[i]), gc::read_ref(b[i]))) return false;
        if (i && i % fill_chunk == 0) gc::poll();
    }
    return true;
}

rt_string* rt_arr::join(rt_string* sep) {
    string str;
    auto data = get_data();
    for (size_t i = 0; i < data.size(); i++) {
        if (i) str.append(sep->view());
        auto val = gc::read_ref(data[i]);
        if (is<rt_string>(val)) str.append(as<rt_string>(val)->view());
        else str.append(val_to_str(val));
        if (i && i % fill_chunk == 0) gc::poll();
    }
    return rt_string::create(str);
}
