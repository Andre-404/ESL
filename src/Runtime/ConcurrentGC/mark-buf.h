#pragma once
#include <array>

#include "tstack.h"
#include "managed.h"

namespace gc::detail {
    class mark_buf : public tnode<mark_buf> {
        size_t _cnt;
        std::array<managed*, 128> _data;
    public:
        mark_buf() : _cnt(0), _data(){};

        bool push(managed* obj) {
            _data[_cnt++] = obj;
            return _cnt == _data.size();
        }
        managed* pop() {
            if (_cnt == 0) return nullptr;
            return _data[--_cnt];
        }

        bool empty() const {
            return _cnt == 0;
        }
    };

    class mark_buf_manager {
        tstack<mark_buf> _full;
        tstack<mark_buf> _empty;
        std::atomic<size_t> _empty_cnt;
    public:
        mark_buf_manager() : _empty_cnt(0) {}

        void push_full(mark_buf* buf) { _full.lfpush(buf); }
        mark_buf* pop_full() { return _full.lfpop(); }

        void push_empty(mark_buf*);
        mark_buf* pop_empty();

        // Frees empty bufs above the limit. Safe at any time: only a pop reads a node, and pops exclude each other
        void remove_empty();
    };
}