#pragma once
#include "../Includes/fmt/core.h"
#include "Objects/objects.h"
#include "esl-gc-helpers.h"
#include "llvm-helper-exports.h"
#include <iostream>

using namespace object;

#define EXPORT extern "C" DLLEXPORT

EXPORT Value print(void*, Value x) {
    auto str = val_to_str(x);
    // The write can block on a full pipe, and the collector mustn't wait for this thread meanwhile
    gc::run_blocking([&]() { std::cout << str << std::endl; });
    return val_null;
}

EXPORT Value ms_since_epoch(void*) {
    double duration = duration_cast<std::chrono::milliseconds>(std::chrono::system_clock::now().time_since_epoch()).count();
    return encode_num(duration);
}

EXPORT Value arr_push(void*, Value arr, Value top) {
    as<rt_arr>(arr)->push(top);
    return arr;
}

EXPORT Value input(void*) {
    string in;
    gc::run_blocking([&]() {
        std::getline(std::cin, in);
    });
    return encode_obj(rt_string::create(in));
}

EXPORT Value random_num(void*) {
    return encode_num(rand());
}

EXPORT Value as_number(void*, Value num) {
    if (is_num(num)) { return num; }
    if (!is<rt_string>(num)) {
        std::cerr << "Cannot convert value to number.\n";
        exit(64);
    }
    try {
        return encode_num(std::stod(as<rt_string>(num)->get_str()));
    }
    catch (std::exception& e) {
        std::cerr << fmt::format("Cannot convert \"{}\" to Number.\n", as<rt_string>(num)->get_str());
        exit(64);
    }
}

EXPORT Value to_string(void*, Value val) {
    auto str = val_to_str(val);
    return encode_obj(rt_string::create(str));
}

// doggy?
EXPORT Value cpu_clock(void*) {
    return encode_num(std::clock());
}

// doggy?
EXPORT Value clocks_per_sec(void*) {
    return encode_num(CLOCKS_PER_SEC);
}

static void type_check(bool ok, const char* msg, Value v) {
    if (!ok) rt_error(msg, +rt_error_type::WRONG_TYPE, v, 0, 0);
}

// cleanup(arg) runs on the cleanup runner some time after tracked becomes unreachable. Returns its id
EXPORT Value add_cleanup(void*, Value tracked, Value cleanup, Value arg) {
    type_check(is_obj(tracked), "Expected an object to track, got '{}'.", tracked);
    type_check(is<rt_closure>(cleanup), "Expected a function as the cleanup, got '{}'.", cleanup);
    if (as<rt_closure>(cleanup)->arity() != 1)
        rt_error("Cleanup {} takes {} arguments, it must take {}.", +rt_error_type::ARG_CNT, cleanup, 1, 0);
    auto captures = arg == tracked;
    for (auto& slot : as<rt_closure>(cleanup)->get_env()) captures |= gc::read_ref(slot) == tracked;
    type_check(!captures, "A cleanup and its argument can't hold the object they clean up, it would never be collected.", tracked);
    auto id = gc::add_cleanup(decode_obj(tracked), cleanup, arg);
    // A number is exact up to 2^53, past it the id would round to another cleanup's
    if (id > (int64_t(1) << 53)) rt_error("Ran out of cleanup ids.", +rt_error_type::PLAIN, 0, 0, 0);
    return encode_num(id);
}

// True if the cleanup was registered and now never runs
EXPORT Value remove_cleanup(void*, Value id) {
    type_check(is_int(id), "Expected a cleanup id, got '{}'.", id);
    return encode_bool(gc::remove_cleanup(decode_int(id)));
}

EXPORT Value mtx_new(void*) {
    return encode_obj(gc::esl_make_gc<rt_mutex>(0));
}

EXPORT Value mtx_lock(void*, Value m) {
    type_check(is<rt_mutex>(m), "Expected a mutex, got '{}'.", m);
    as<rt_mutex>(m)->lock();
    return val_null;
}

EXPORT Value mtx_unlock(void*, Value m) {
    type_check(is<rt_mutex>(m), "Expected a mutex, got '{}'.", m);
    as<rt_mutex>(m)->unlock();
    return val_null;
}

#undef EXPORT
