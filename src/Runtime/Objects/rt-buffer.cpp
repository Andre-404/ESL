#include "rt-buffer.h"
#include "../rt-error.h"
#include "chunked.h"
#include "rt-string.h"

using namespace object;

rt_buffer::rt_buffer(uint32_t size, byte val) : rt_buffer(size) { fill(val); }

void rt_buffer::fill(byte val, uint32_t from, uint32_t cnt) {
    if (from >= _size) return;
    auto part = get_data().subspan(from, std::min(cnt, _size - from));
    for (size_t i = 0; i < part.size(); i += copy_chunk) {
        memset(part.data() + i, val, std::min(copy_chunk, part.size() - i));
        if (i) gc::poll();
    }
}

uint32_t rt_buffer::write(uint32_t at, std::span<const byte> src) {
    if (at >= _size) return 0;
    uint32_t cnt = std::min<size_t>(src.size(), _size - at);
    move_bytes(get_data().data() + at, src.data(), cnt);
    return cnt;
}

int64_t rt_buffer::find(byte val, uint32_t from) {
    auto data = get_data();
    for (size_t i = from; i < data.size(); i += copy_chunk) {
        if (i != from) gc::poll();
        if (auto at = (byte*)memchr(data.data() + i, val, std::min(copy_chunk, data.size() - i))) return at - data.data();
    }
    return -1;
}

bool rt_buffer::compare(rt_buffer* other) {
    return _size == other->_size && compare_bytes(get_data().data(), other->get_data().data(), _size) == 0;
}

rt_buffer* rt_buffer::slice(uint32_t from, uint32_t to) { return create(range(from, to)); }

rt_string* rt_buffer::to_string(uint32_t from, uint32_t to) {
    auto part = range(from, to);
    return rt_string::create({ (char*)part.data(), part.size() });
}

rt_buffer* rt_buffer::create(std::span<const byte> bytes) {
    if (bytes.size() > UINT32_MAX) rt_error("Buffer is too long, it has to be under 4 GiB.", +runtimeErrorType::PLAIN, 0, 0, 0);
    auto buf = gc::esl_make_gc<rt_buffer>(bytes.size(), uint32_t(bytes.size()));
    copy_bytes((char*)buf->get_data().data(), (const char*)bytes.data(), bytes.size());
    return buf;
}

rt_buffer* rt_buffer::alloc(uint32_t size, byte fill) {
    return gc::esl_make_gc<rt_buffer>(size, size, fill);
}
