#pragma once
#include <cassert>
#include <concepts>
#include <cstring>
#include <span>
#include "rt-obj.h"

namespace object {
    using compiled_fn = void*;

    // Multiple closures with different freevars can point to the same function
    class rt_closure : public rt_obj {
        byte _arity;
        byte _env_cnt; // number of variables captured as part of the func env
        compiled_fn _func;
        char* _name;
    public:
        static constexpr rt_type tag = rt_type::CLOSURE;
        // LLVM code fills env
        static constexpr bool needs_zeroing = false;

        rt_closure(byte arity, byte env_cnt, compiled_fn f, char* name) 
            : rt_obj(tag), _arity(arity), _env_cnt(env_cnt), _func(f), _name(name) {
                if (_env_cnt > 0) memset(get_env().data(), 0, env_cnt*sizeof(Value));
            }

        std::span<Value> get_env() { return {reinterpret_cast<Value *>(this + 1), _env_cnt }; }
        
        char* name() { return _name; }
        byte arity() { return _arity; }
        compiled_fn fn() { return _func; }
        // Runs the function, which has to take this many arguments. A method's first argument is its instance
        template<std::same_as<Value>... Args> Value call(Args... args) {
            assert(_arity == sizeof...(args));
            return reinterpret_cast<Value (*)(Value, Args...)>(_func)(encode_obj(this), args...);
        }

        void gc_trace(trace_fn cb);
    };
}
