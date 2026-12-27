#include "rt-string.h"
#include <charconv>
#include "../../Includes/rapidhash.h"
#include "../rt-error.h"
#include "chunked.h"
#include "rt-arr.h"
#include "string-interner.h"

using namespace object;

static std::string_view trimmed(std::string_view s, bool start = true, bool end = true) {
    constexpr auto space = " \t\n\v\f\r";
    if (start) s.remove_prefix(std::min(s.find_first_not_of(space), s.size()));
    if (end) s = s.substr(0, s.find_last_not_of(space) + 1);
    return s;
}

rt_string* rt_string::alloc(uint64_t size) {
    // The size with the terminator has to fit too
    if (size >= UINT32_MAX) rt_error("String is too long, it has to be under 4 GiB.", +rt_error_type::PLAIN, 0, 0, 0);
    return gc::esl_make_gc<rt_string>(size + 1, size);
}

template<typename F> rt_string* rt_string::map_bytes(F fn) {
    auto ptr = alloc(_size);
    for (size_t i = 0; i < _size; i += copy_chunk) {
        std::ranges::transform(view().substr(i, copy_chunk), ptr->get_str() + i, fn);
        if (i) gc::poll();
    }
    return string_interner::get().check_interned(ptr);
}

template<typename F> void rt_string::each_match(rt_string* needle, F fn) {
    if (needle->_size == 0) return;
    uint32_t n = 0;
    for (auto i = find(needle); i >= 0; i = find(needle, i + needle->_size)) {
        fn(uint32_t(i));
        if (++n % fill_chunk == 0) gc::poll();
    }
}

bool rt_string::compare(rt_string* other) {
    return _size == other->_size && std::memcmp(get_str(), other->get_str(), _size) == 0;
}

bool rt_string::compare(const string& other) {
    return _size == other.size() && std::memcmp(get_str(), other.c_str(), _size) == 0;
}

int rt_string::order(rt_string* other) {
    if (auto c = compare_bytes(get_str(), other->get_str(), std::min(_size, other->_size))) return c;
    return (_size > other->_size) - (_size < other->_size);
}

int64_t rt_string::find(rt_string* needle, uint32_t from) {
    auto s = view(), n = needle->view();
    // Each step looks for a match that starts in the next chunk
    for (size_t i = from; i + n.size() <= s.size(); i += copy_chunk) {
        if (i != from) gc::poll();
        auto at = s.substr(i, copy_chunk - 1 + n.size()).find(n);
        if (at != s.npos) return i + at;
    }
    return -1;
}

int64_t rt_string::rfind(rt_string* needle) {
    auto s = view(), n = needle->view();
    if (n.size() > s.size()) return -1;
    // Matches that start at end or later are ruled out
    for (size_t end = s.size() - n.size() + 1; end > 0;) {
        auto start = end - std::min(end, copy_chunk);
        auto at = s.substr(start, end - start - 1 + n.size()).rfind(n);
        if (at != s.npos) return start + at;
        end = start;
        gc::poll();
    }
    return -1;
}

bool rt_string::starts_with(rt_string* prefix) {
    return prefix->_size <= _size && compare_bytes(get_str(), prefix->get_str(), prefix->_size) == 0;
}

bool rt_string::ends_with(rt_string* suffix) {
    return suffix->_size <= _size && compare_bytes(get_str() + _size - suffix->_size, suffix->get_str(), suffix->_size) == 0;
}

rt_string* rt_string::concat(rt_string* other) {
    auto ptr = alloc(uint64_t(_size) + other->_size);
    copy_bytes(ptr->get_str(), get_str(), _size);
    copy_bytes(ptr->get_str() + _size, other->get_str(), other->_size);
    return object::string_interner::get().check_interned(ptr);
}

rt_string* rt_string::substr(uint32_t pos, uint32_t len) {
    return create(view().substr(std::min(pos, _size), len));
}

rt_string* rt_string::splice(uint32_t pos, uint32_t len, rt_string* with) {
    pos = std::min(pos, _size);
    auto end = pos + std::min(len, _size - pos);
    auto ptr = alloc(uint64_t(_size) - (end - pos) + with->_size);
    auto to = ptr->get_str();
    copy_bytes(to, get_str(), pos);
    copy_bytes(to + pos, with->get_str(), with->_size);
    copy_bytes(to + pos + with->_size, get_str() + end, _size - end);
    return string_interner::get().check_interned(ptr);
}

rt_string* rt_string::replace(rt_string* needle, rt_string* with) {
    uint64_t matches = 0;
    each_match(needle, [&](uint32_t) { matches++; });
    if (matches == 0) return this;

    auto ptr = alloc(_size - matches * needle->_size + matches * with->_size);
    auto to = ptr->get_str();
    uint32_t from = 0;
    auto copy_until = [&](uint32_t end) {
        copy_bytes(to, get_str() + from, end - from);
        to += end - from;
    };
    each_match(needle, [&](uint32_t at) {
        copy_until(at);
        copy_bytes(to, with->get_str(), with->_size);
        to += with->_size;
        from = at + needle->_size;
    });
    copy_until(_size);
    return string_interner::get().check_interned(ptr);
}

rt_string* rt_string::repeat(uint32_t times) {
    uint64_t size = uint64_t(_size) * times;
    auto ptr = alloc(size);
    auto to = ptr->get_str();
    // Doubles what's already written
    for (uint64_t done = 0; done < size;) {
        auto n = std::min(done ? done : _size, size - done);
        copy_bytes(to + done, done ? to : get_str(), n);
        done += n;
    }
    return string_interner::get().check_interned(ptr);
}

rt_string* rt_string::to_upper() {
    return map_bytes([](char c) -> char { return c >= 'a' && c <= 'z' ? c - 'a' + 'A' : c; });
}

rt_string* rt_string::to_lower() {
    return map_bytes([](char c) -> char { return c >= 'A' && c <= 'Z' ? c - 'A' + 'a' : c; });
}

rt_string* rt_string::trim(bool start, bool end) {
    auto s = trimmed(view(), start, end);
    return s.size() == _size ? this : create(s);
}

rt_arr* rt_string::split(rt_string* sep) {
    auto arr = gc::esl_make_gc<rt_arr>(0, 0);
    uint32_t from = 0;
    each_match(sep, [&](uint32_t at) {
        arr->push(encode_obj(substr(from, at - from)));
        from = at + sep->_size;
    });
    arr->push(encode_obj(substr(from, _size - from)));
    return arr;
}

std::optional<double> rt_string::to_number() {
    auto s = trimmed(view());
    // from_chars doesn't take a plus
    if (s.starts_with('+') && !s.starts_with("+-")) s.remove_prefix(1);
    double num;
    auto [end, err] = std::from_chars(s.data(), s.data() + s.size(), num);
    if (err != std::errc {} || end != s.data() + s.size()) return std::nullopt;
    return num;
}

rt_string* rt_string::create(std::string_view sv) {
    auto ptr = alloc(sv.size());
    copy_bytes(ptr->get_str(), sv.data(), sv.size());
    return object::string_interner::get().check_interned(ptr);
}

uint64_t rt_string::hash::operator()(const rt_string* str) const noexcept {
    return rapidhash(str->get_str(), str->_size);
}
