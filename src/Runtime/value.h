#pragma once
#include <bit>
#include <cassert>
#include <cmath>
#include <cstdint>
#include <limits>
#include <string>

// Includes nothing else of ours, so any header can include it
namespace object { class rt_obj; }

// NaN boxed. A number is its own bits, anything else has every bit of mask_qnan set and these top 16 bits:
//   0x7ffc  bool, the lowest bit is its value
//   0x7ffd  null
//   0x7ffe  object, its address is in mask_addr and its rt_type in mask_rt_type
//   0x7fff  object with the gc's color bit set, only found in slots (esl-gc-helpers.h)
using Value = uint64_t;

// 51st bit is set to 1 to avoid Intel's "QNaN Floating-Point Indefinite"
constexpr uint64_t mask_qnan =    0x7ffc'0000'0000'0000;
constexpr uint64_t mask_tag =     0xffff'0000'0000'0000;
// Objects are 16 byte aligned
constexpr uint64_t mask_addr =    0x0000'ffff'ffff'fff0;
constexpr uint64_t mask_rt_type = 0x0000'0000'0000'000f;

constexpr uint64_t tag_bool = 0x7ffc'0000'0000'0000;
constexpr uint64_t tag_obj =  0x7ffe'0000'0000'0000;

constexpr Value val_false = tag_bool;
constexpr Value val_true =  tag_bool | 1;
constexpr Value val_null =  0x7ffd'0000'0000'0000;

// encode_obj is in rt-obj.h
// A NaN's payload could hold any tag, so NaNs from outside jitted code all become the canonical one
inline Value encode_num(double x) { return std::bit_cast<Value>(x == x ? x : std::numeric_limits<double>::quiet_NaN()); }
inline Value encode_bool(bool x) { return tag_bool | x; }

inline double decode_num(Value x) { return std::bit_cast<double>(x); }
inline int64_t decode_int(Value x) { return std::round(decode_num(x)); }
inline bool decode_bool(Value x) { return x == val_true; }
inline object::rt_obj* decode_obj(Value x) { return reinterpret_cast<object::rt_obj*>(x & mask_addr); }

inline bool is_num(Value x) { return (x & mask_qnan) != mask_qnan; }
inline bool is_bool(Value x) { return (x & mask_tag) == tag_bool; }
inline bool is_null(Value x) { return x == val_null; }
inline bool is_obj(Value x) { return (x & mask_tag) == tag_obj; }
inline bool is_int(Value x) {
    return is_num(x) && std::abs(decode_num(x) - std::round(decode_num(x))) <= std::numeric_limits<double>::epsilon();
}

// T is an object class, like rt_string
template<typename T> bool is(Value x) { return (x & (mask_tag | mask_rt_type)) == (tag_obj | +T::tag); }
template<typename T> T* as(Value x) {
    assert(is<T>(x));
    return static_cast<T*>(decode_obj(x));
}

// Same answer as ESL's ==
bool equals(Value x, Value y);
std::string val_to_str(Value x);
// For error messages
std::string val_type_str(Value x);
