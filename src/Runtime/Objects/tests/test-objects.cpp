#include <gtest/gtest.h>

#include <map>
#include <numeric>
#include <random>
#include <stdexcept>
#include <thread>

#include "../objects.h"
#include "../chunked.h"
#include "../string-interner.h"

using namespace object;

// Runs every method while another thread collects nonstop, with the heap verifier on. Most tests compare
// against the same operation on a std container

extern "C" void rt_error(const char* msg, uint8_t, uint64_t, uint64_t, uint64_t) { throw std::runtime_error(msg); }

namespace {
    using ints = std::vector<int>;

    // Around the poll chunks too: fill_chunk elements, copy_chunk bytes
    const std::vector<uint32_t> arr_sizes = { 0, 1, 2, 3, 17, 1000, fill_chunk, 2 * fill_chunk + 5 };
    const std::vector<uint32_t> str_sizes = { 0, 1, 2, 100, copy_chunk - 1, copy_chunk, copy_chunk + 1, 3 * copy_chunk + 7 };

    alignas(8) uint8_t gc_flag = 0;
    Value root = 0;
    // Interned in main, before there are other threads
    rt_string* interned_name;

    // Keeps obj alive until the next call
    void keep(rt_obj* obj) {
        gc::store_ref(root, encode_obj(obj));
        gc::write_b(obj);
    }
    rt_string* str(std::string_view s) { return rt_string::create(s); }
    std::string text(rt_string* s) { return std::string(s->view()); }

    // Long enough that every number puts the string in the 32 byte size class
    const std::string prefix = "element number ";
    // The value that stands for i in an array: every third one is a number, the rest are strings
    Value val(int i) { return i % 3 == 0 ? encode_num(i) : encode_obj(str(prefix + std::to_string(i))); }
    bool is_val(Value v, int i) {
        if (i % 3 == 0) return is_num(v) && decode_num(v) == i;
        return is<rt_string>(v) && as<rt_string>(v)->view() == prefix + std::to_string(i);
    }
    int to_int(Value v) { return is_num(v) ? int(decode_num(v)) : std::stoi(text(as<rt_string>(v)).substr(prefix.size())); }

    ints range(int n) { ints res(n); std::iota(res.begin(), res.end(), 0); return res; }
    ints numbers(int n) { auto res = range(n); for (auto& i : res) i *= 3; return res; }

    // Collects until objects move. Stops right after, since the next mark updates every slot that points to them.
    // Only runs that nothing allocated from for two cycles are copied, and there may be none
    void settle() {
        auto copies = gc::stats().copying_cycles;
        for (int i = 0; i < 5 && gc::stats().copying_cycles == copies; i++) gc::collect(gc::read_tcb());
    }

    // Spreads objects between strings that all die at once, which leaves the objects' runs sparse. A run holds
    // 2048 of them, and it takes a few runs for a copy to free one
    struct spacer {
        rt_arr* junk = gc::esl_make_gc<rt_arr>(0, 0);
        size_t per_obj;

        explicit spacer(size_t objs) : per_obj(std::max<size_t>(4, 20'000 / (objs + 1))) { add(); }
        void add() { for (size_t i = 0; i < per_obj; i++) junk->push(val(1)); gc::poll(); }
        // The objects have moved by the time this returns, and slots that point to them don't know yet
        void drop() { junk->clear(); settle(); }
    };

    rt_arr* arr(const ints& model) {
        auto res = gc::esl_make_gc<rt_arr>(0, 0);
        keep(res);
        spacer space(model.size());
        for (auto i : model) { res->push(val(i)); space.add(); }
        space.drop();
        return res;
    }
    // The live part matches, and everything behind it is zeroed. Still so after the next copy
    void expect_arr(rt_arr* a, const ints& model) {
        keep(a);
        settle();
        ASSERT_EQ(a->size(), model.size());
        auto all = a->get_store()->get_data();
        for (size_t i = 0; i < all.size(); i++) {
            auto v = gc::read_ref(all[i]);
            if (i < model.size()) ASSERT_TRUE(is_val(v, model[i])) << "at " << i << ": " << val_to_str(v);
            else ASSERT_EQ(v, 0u) << "at " << i;
        }
    }

    // Every array test runs on arrays with objects and on arrays without, which take other paths
    template<typename F> void with_arrays(F fn) {
        for (auto n : arr_sizes)
            for (auto& model : { range(n), numbers(n) }) {
                SCOPED_TRACE(::testing::Message() << n << " elements");
                fn(arr(model), model);
                if (::testing::Test::HasFatalFailure()) return;
            }
    }

    std::string random_text(uint32_t n, std::string_view letters, uint32_t seed = 1) {
        std::mt19937 rng(seed);
        std::string res(n, 0);
        for (auto& c : res) c = letters[rng() % letters.size()];
        return res;
    }
    void churn(gc::tcb_handle* tcb, std::atomic<bool>& stop) {
        gc::set_tcb(tcb);
        (void)gc::init_thd(tcb, __builtin_frame_address(0));
        std::mt19937 rng;
        while (!stop) {
            // Leaves some of its own objects behind too, so there are sparse runs to copy
            auto keep = gc::esl_make_gc<rt_arr>(0, 0);
            for (int i = 0; i < 2000; i++) {
                auto s = str(std::string(rng() % 200, 'x'));
                if (i % 16 == 0) keep->push(encode_obj(s));
                gc::poll();
            }
            gc::collect(tcb);
        }
        gc::delete_tcb(tcb);
    }
}

// ------------------------------------------------------------------------------------- rt_string

TEST(String, Order) {
    std::vector<std::string> texts = { "", "a", "ab", "b", "\xff", std::string("a\0b", 3), std::string("a\0c", 3) };
    for (auto& a : texts) for (auto& b : texts) {
        auto want = a.compare(b);
        auto got = str(a)->order(str(b));
        EXPECT_EQ(got < 0, want < 0) << a << " " << b;
        EXPECT_EQ(got > 0, want > 0) << a << " " << b;
    }
    auto big = std::string(3 * copy_chunk, 'a'), bigger = big;
    bigger[2 * copy_chunk + 1] = 'b';
    EXPECT_LT(str(big)->order(str(bigger)), 0);
    EXPECT_EQ(str(big)->order(str(big)), 0);
}

TEST(String, FindMatchesStd) {
    for (auto n : str_sizes) {
        // Few matches, so some searches go through several chunks
        auto s = random_text(n, "aaaaaaaab");
        if (n > 10) s[n / 2] = 'c', s.replace(n - 3, 3, "xyz");
        // A match across the chunk border
        if (n > copy_chunk + 1) s.replace(copy_chunk - 2, 4, "pqrs");
        auto gs = str(s);
        for (std::string needle : { "", "a", "bb", "c", "xyz", "pqrs", "nope" }) {
            auto gn = str(needle);
            for (uint32_t from : { 0u, 1u, n / 2, n, n + 1 }) {
                auto want = s.find(needle, from);
                EXPECT_EQ(gs->find(gn, from), want == s.npos ? -1 : int64_t(want)) << n << " " << needle << " " << from;
            }
            auto want = s.rfind(needle);
            EXPECT_EQ(gs->rfind(gn), want == s.npos ? -1 : int64_t(want)) << n << " " << needle;
            EXPECT_EQ(gs->starts_with(gn), s.starts_with(needle));
            EXPECT_EQ(gs->ends_with(gn), s.ends_with(needle));
        }
        EXPECT_TRUE(gs->starts_with(gs));
        EXPECT_TRUE(gs->ends_with(gs));
        EXPECT_EQ(gs->find(gs), 0);
        EXPECT_EQ(gs->rfind(gs), 0);
    }
}

TEST(String, SubstrAndSpliceMatchStd) {
    for (auto n : str_sizes) {
        auto s = random_text(n, "abcdef");
        for (uint32_t pos : { 0u, 1u, n / 2, n, n + 10 }) for (uint32_t len : { 0u, 1u, n / 2, n, UINT32_MAX }) {
            auto at = std::min(pos, n);
            EXPECT_EQ(text(str(s)->substr(pos, len)), s.substr(at, len)) << n << " " << pos << " " << len;
            for (std::string with : { "", "hello" }) {
                auto want = s;
                want.replace(at, len, with);
                EXPECT_EQ(text(str(s)->splice(pos, len, str(with))), want) << n << " " << pos << " " << len;
            }
        }
    }
}

TEST(String, Replace) {
    auto replace = [](std::string s, std::string needle, std::string with) { return text(str(s)->replace(str(needle), str(with))); };
    EXPECT_EQ(replace("a-b-c", "-", ""), "abc");
    EXPECT_EQ(replace("a-b-c", "-", "--"), "a--b--c");
    EXPECT_EQ(replace("aaaa", "aa", "b"), "bb");
    EXPECT_EQ(replace("aaa", "aa", "b"), "ba");
    EXPECT_EQ(replace("abc", "", "x"), "abc");
    EXPECT_EQ(replace("abc", "abc", ""), "");
    EXPECT_EQ(replace("", "a", "b"), "");
    // More matches than one poll's worth, and bytes across several chunks
    std::string s, want;
    for (size_t i = 0; i < 3 * fill_chunk; i++) s += "key=;", want += "key: ;";
    EXPECT_EQ(replace(s, "=", ": "), want);
}

TEST(String, Repeat) {
    for (uint32_t times : { 0, 1, 2, 3, 100'000 }) for (std::string s : { "", "a", "abc" }) {
        std::string want;
        for (uint32_t i = 0; i < times; i++) want += s;
        EXPECT_EQ(text(str(s)->repeat(times)), want) << s << " " << times;
    }
}

TEST(String, Case) {
    for (auto n : str_sizes) {
        auto s = random_text(n, "aZ[`{@ \xe9 z1A");
        auto up = s, low = s;
        for (auto& c : up) if (c >= 'a' && c <= 'z') c -= 32;
        for (auto& c : low) if (c >= 'A' && c <= 'Z') c += 32;
        EXPECT_EQ(text(str(s)->to_upper()), up);
        EXPECT_EQ(text(str(s)->to_lower()), low);
    }
}

TEST(String, Trim) {
    EXPECT_EQ(text(str(" \t a b\r\n ")->trim()), "a b");
    EXPECT_EQ(text(str("  a  ")->trim(true, false)), "a  ");
    EXPECT_EQ(text(str("  a  ")->trim(false, true)), "  a");
    EXPECT_EQ(text(str(" \n ")->trim()), "");
    EXPECT_EQ(text(str(" \n ")->trim(false, true)), "");
    EXPECT_EQ(text(str("")->trim()), "");
    auto s = str("clean");
    EXPECT_EQ(s->trim(), s);
}

TEST(String, SplitAndJoin) {
    auto pieces = [](std::string s, std::string sep) {
        auto a = str(s)->split(str(sep));
        std::vector<std::string> res;
        for (auto& slot : a->get_data()) res.push_back(text(as<rt_string>(gc::read_ref(slot))));
        EXPECT_EQ(text(a->join(str(sep))), s);
        return res;
    };
    using strings = std::vector<std::string>;
    EXPECT_EQ(pieces("a,b,,c", ","), (strings { "a", "b", "", "c" }));
    EXPECT_EQ(pieces(",", ","), (strings { "", "" }));
    EXPECT_EQ(pieces("", ","), (strings { "" }));
    EXPECT_EQ(pieces("abc", ""), (strings { "abc" }));
    EXPECT_EQ(pieces("a--b---c", "--"), (strings { "a", "b", "-c" }));
    std::string s;
    for (int i = 0; i < 50'000; i++) s += "word" + std::to_string(i) + " ";
    auto words = pieces(s, " ");
    ASSERT_EQ(words.size(), 50'001u);
    for (int i = 0; i < 50'000; i++) ASSERT_EQ(words[i], "word" + std::to_string(i));
}

TEST(String, ToNumber) {
    for (auto [s, want] : std::vector<std::pair<std::string, double>> {
             { "0", 0 }, { "42", 42 }, { "-3.5", -3.5 }, { "+7", 7 }, { " 1e3\n", 1000 }, { ".5", .5 }, { "5.", 5 } })
        EXPECT_EQ(str(s)->to_number(), want) << s;
    for (std::string s : { "", " ", "abc", "12abc", "1 2", "+-5", "++5", "--5", "+", "-", "1e999", "0x10" })
        EXPECT_EQ(str(s)->to_number(), std::nullopt) << s;
}

// What a method returns is the interned string if there is one, as with concat. Class member names rely on it
TEST(String, ResultsAreInterned) {
    auto name = interned_name;
    EXPECT_EQ(str("an interned name")->substr(3, 13), name);
    EXPECT_EQ(str("INTERNED NAME")->to_lower(), name);
    EXPECT_EQ(str("interned")->splice(8, 0, str(" name")), name);
    EXPECT_EQ(str("interned_name")->replace(str("_"), str(" ")), name);
    EXPECT_EQ(str(" interned name ")->trim(), name);
    EXPECT_EQ(str("interned name")->repeat(1), name);
}

TEST(String, TooLongIsAnError) {
    auto s = str(std::string(1 << 20, 'a'));
    EXPECT_THROW(s->repeat(4096), std::runtime_error);
    auto big = str(std::string(1 << 16, 'a'));
    EXPECT_THROW(big->replace(str("a"), big), std::runtime_error);
    EXPECT_THROW(rt_string::create(std::string_view("", size_t(1) << 32)), std::runtime_error);
}

// -------------------------------------------------------------------------------------- rt_arr

TEST(Array, PushInsertPop) {
    with_arrays([](rt_arr* a, ints model) {
        for (uint32_t at : { 0u, uint32_t(model.size() / 2), uint32_t(model.size()) }) {
            a->insert(at, val(7)), model.insert(model.begin() + at, 7);
            expect_arr(a, model);
        }
        EXPECT_TRUE(is_val(a->pop(), model.back()));
        model.pop_back();
        expect_arr(a, model);
    });
}

TEST(Array, Erase) {
    with_arrays([](rt_arr*, ints model) {
        uint32_t n = model.size();
        for (auto [at, cnt] : std::vector<std::pair<uint32_t, uint32_t>> { { 0, 1 }, { n / 2, n / 3 }, { n / 3, UINT32_MAX }, { n, 1 }, { 0, 0 } }) {
            auto a = arr(model);
            auto want = model;
            want.erase(want.begin() + at, want.begin() + at + std::min(cnt, n - at));
            a->erase(at, cnt);
            expect_arr(a, want);
        }
    });
}

TEST(Array, FillAndResize) {
    with_arrays([](rt_arr* a, ints model) {
        uint32_t n = model.size();
        a->fill(val(4), n / 2, n / 3);
        std::fill_n(model.begin() + n / 2, n / 3, 4);
        expect_arr(a, model);
        a->fill(val(3), n + 1);
        expect_arr(a, model);
        a->fill(val(9)), model.assign(n, 9);
        expect_arr(a, model);
        a->resize(2 * n + 1, val(5)), model.resize(2 * n + 1, 5);
        expect_arr(a, model);
        a->resize(n / 2, 0), model.resize(n / 2);
        expect_arr(a, model);
        a->clear();
        expect_arr(a, {});
    });
}

TEST(Array, Reverse) {
    with_arrays([](rt_arr* a, ints model) {
        a->reverse(), std::reverse(model.begin(), model.end());
        expect_arr(a, model);
    });
}

TEST(Array, Append) {
    with_arrays([](rt_arr* a, ints model) {
        for (auto& tail : { ints { 1, 2, 3 }, ints { 3, 6 }, ints {} }) {
            a->append(arr(tail)), model.insert(model.end(), tail.begin(), tail.end());
            expect_arr(a, model);
        }
        a->append(a);
        auto copy = model;
        model.insert(model.end(), copy.begin(), copy.end());
        expect_arr(a, model);
    });
}

TEST(Array, SliceIsACopy) {
    with_arrays([](rt_arr* a, ints model) {
        uint32_t n = model.size();
        for (auto [from, to] : std::vector<std::pair<uint32_t, uint32_t>> { { 0, n }, { n / 3, n / 2 }, { n / 2, UINT32_MAX }, { n, n }, { 2, 1 } }) {
            auto end = std::min(to, n), start = std::min(from, end);
            auto part = a->slice(from, to);
            expect_arr(part, ints(model.begin() + start, model.begin() + end));
            part->push(val(1));
            part->fill(val(2));
        }
        expect_arr(a, model);
    });
}

TEST(Array, FindAndCompare) {
    with_arrays([](rt_arr* a, ints model) {
        int n = model.size();
        for (int i : { 0, n / 2, n - 1 }) {
            if (n == 0) break;
            // A new string, so it's found by its content
            EXPECT_EQ(a->find(val(model[i])), i);
            EXPECT_EQ(a->find(val(model[i]), i + 1), -1);
        }
        EXPECT_EQ(a->find(val_null), -1);
        auto same = arr(model);
        EXPECT_TRUE(a->compare(same));
        EXPECT_TRUE(a->compare(a));
        same->push(val(0));
        EXPECT_FALSE(a->compare(same));
        if (n == 0) return;
        same->pop();
        same->fill(val(-1), n - 1);
        EXPECT_FALSE(a->compare(same));
    });
}

TEST(Array, Sort) {
    std::mt19937 rng;
    with_arrays([&](rt_arr*, ints model) {
        std::ranges::shuffle(model, rng);
        auto a = arr(model);
        a->sort([](Value x, Value y) { return to_int(x) < to_int(y); });
        std::ranges::sort(model);
        expect_arr(a, model);
    });
}

TEST(Array, SortIsStable) {
    ints model = range(5000);
    std::ranges::shuffle(model, std::mt19937 {});
    auto a = arr(model);
    a->sort([](Value x, Value y) { return to_int(x) % 10 < to_int(y) % 10; });
    std::ranges::stable_sort(model, {}, [](int i) { return i % 10; });
    expect_arr(a, model);
}

// A comparator is user code: it can contradict itself, change the array and collect
TEST(Array, SortSurvivesTheComparator) {
    auto a = arr(range(1000));
    keep(a);
    a->sort([](Value, Value) { return true; });
    EXPECT_EQ(a->size(), 1000u);
    uint32_t n = 0;
    a->sort([&](Value x, Value y) {
        if (++n % 100 == 0) a->clear();
        if (n % 1000 == 0) gc::collect(gc::read_tcb());
        a->push(val(1));
        return to_int(x) < to_int(y);
    });
    expect_arr(a, range(1000));
}

// Moves old objects between slots until the marker has often been halfway through them: the only reference
// left to one can be in a slot the marker is done with
TEST(Array, MovedObjectsStayAlive) {
    auto model = range(20'000);
    auto a = arr(model), spare = gc::esl_make_gc<rt_arr>(0, 1), both = gc::esl_make_gc<rt_arr>(0, 0);
    both->push(encode_obj(a));
    both->push(encode_obj(spare));
    keep(both);
    // Not inlined, so no reference stays behind on the stack
    auto move = [] [[gnu::noinline]] (rt_arr* from, uint32_t i, rt_arr* to, uint32_t j) {
        auto v = gc::read_ref(from->get_data()[i]);
        from->fill(0, i, 1);
        to->fill(v, j, 1);
    };
    std::mt19937 rng;
    for (auto end = gc::stats().cycles + 200; gc::stats().cycles < end;) {
        for (int n = 0; n < 200; n++) {
            uint32_t i = rng() % model.size();
            move(a, i, spare, 0);
            gc::poll();
            move(spare, 0, a, i);
            gc::poll();
        }
    }
    expect_arr(a, model);
}

TEST(Array, Join) {
    auto a = arr({ 0, 1, 2, 3 });
    a->push(val_null);
    a->push(encode_bool(true));
    EXPECT_EQ(text(a->join(str(", "))), "0, element number 1, element number 2, 3, null, true");
    EXPECT_EQ(text(arr({})->join(str(","))), "");
    EXPECT_EQ(text(arr({ 1 })->join(str(","))), "element number 1");
}

TEST(Array, TooLongIsAnError) {
    auto a = arr({ 1 });
    EXPECT_THROW(a->resize((1u << 31) + 1, 0), std::runtime_error);
    expect_arr(a, { 1 });
}

// ------------------------------------------------------------------------------------ rt_buffer

TEST(Buffer, BytesMatchStd) {
    for (auto n : str_sizes) {
        auto s = random_text(n, "abcdefgh");
        auto bytes = std::span((const byte*)s.data(), s.size());
        auto buf = rt_buffer::create(bytes);
        EXPECT_EQ(text(buf->to_string()), s);
        EXPECT_EQ(text(buf->to_string(n / 3, n / 2)), s.substr(n / 3, n / 2 - n / 3));
        EXPECT_EQ(text(buf->slice(n / 2, UINT32_MAX)->to_string()), s.substr(n / 2));
        EXPECT_TRUE(buf->compare(rt_buffer::create(bytes)));
        EXPECT_FALSE(buf->compare(rt_buffer::alloc(n + 1)));

        for (char c : { 'a', 'h', 'z' }) for (uint32_t from : { 0u, n / 2, n, n + 1 }) {
            auto want = s.find(c, from);
            EXPECT_EQ(buf->find(c, from), want == s.npos ? -1 : int64_t(want));
        }

        // Overlapping both ways
        auto to_right = s, to_left = s;
        if (n > 5) {
            memmove(to_right.data() + 5, s.data(), n - 5);
            EXPECT_EQ(buf->write(5, buf->get_data()), n - 5);
            EXPECT_EQ(text(buf->to_string()), to_right);
            buf = rt_buffer::create(bytes);
            memmove(to_left.data(), s.data() + 5, n - 5);
            EXPECT_EQ(buf->write(0, buf->get_data().subspan(5)), n - 5);
            EXPECT_EQ(text(buf->to_string()), to_left);
            EXPECT_FALSE(buf->compare(rt_buffer::create(bytes)));
        }
        EXPECT_EQ(buf->write(n, bytes), 0u);

        buf->fill('x', n / 2);
        EXPECT_EQ(text(buf->to_string(n / 2)), std::string(n - n / 2, 'x'));
        EXPECT_EQ(text(rt_buffer::alloc(n, 'y')->to_string()), std::string(n, 'y'));
    }
}

TEST(Buffer, LoadAndStore) {
    auto buf = rt_buffer::alloc(16);
    buf->store<uint32_t>(1, 0x11223344);
    EXPECT_EQ(buf->get_data()[1], 0x44);
    EXPECT_EQ(buf->load<uint32_t>(1), 0x11223344u);
    EXPECT_EQ(buf->load<uint32_t>(1, std::endian::big), 0x44332211u);
    buf->store<uint16_t>(6, 0xabcd, std::endian::big);
    EXPECT_EQ(buf->get_data()[6], 0xab);
    buf->store<double>(8, -2.5, std::endian::big);
    EXPECT_EQ(buf->load<double>(8, std::endian::big), -2.5);
}

// ----------------------------------------------------------------------------------- rt_hashmap

TEST(HashMap, KeysValuesCopyMerge) {
    using model = std::map<std::string, int>;
    auto build = [](int from, int to, int offset) {
        auto map = gc::esl_make_gc<rt_hashmap>(0);
        model want;
        spacer space(to - from);
        for (int i = from; i < to; i++) {
            auto key = "map key number " + std::to_string(i);
            map->insert_or_assign(str(key), val(i + offset)), want[key] = i + offset;
            space.add();
        }
        space.drop();
        return std::pair { map, want };
    };
    auto expect_map = [](rt_hashmap* map, const model& want) {
        ASSERT_EQ(map->size(), want.size());
        settle();
        for (auto& [key, i] : want) {
            auto slot = map->find(str(key));
            ASSERT_TRUE(slot && is_val(gc::read_ref(*slot), i)) << key;
        }
        auto keys = map->keys(), values = map->values();
        ASSERT_EQ(keys->size(), want.size());
        ASSERT_EQ(values->size(), want.size());
        std::set<std::string> seen;
        for (size_t i = 0; i < want.size(); i++) {
            auto key = text(as<rt_string>(gc::read_ref(keys->get_data()[i])));
            ASSERT_TRUE(seen.insert(key).second && want.contains(key)) << key;
            ASSERT_TRUE(is_val(gc::read_ref(values->get_data()[i]), want.at(key))) << key;
        }
    };
    for (int n : { 0, 1, 7, 8, 1000, int(fill_chunk) + 100 }) {
        SCOPED_TRACE(n);
        auto [map, want] = build(0, n, 0);
        auto copy = map->copy();
        expect_map(copy, want);
        auto [other, other_want] = build(n / 2, n + n / 2, 1);
        map->merge(other);
        for (auto& [key, i] : other_want) want[key] = i;
        expect_map(map, want);
        expect_map(other, other_want);
        map->merge(map);
        expect_map(map, want);
        // The copy didn't change with the original
        expect_map(copy, build(0, n, 0).second);
        if (::testing::Test::HasFatalFailure()) return;
    }
}

// ----------------------------------------------------- rt_closure, rt_inst, rt_mutex, values

namespace {
    Value add3(Value self, Value a, Value b, Value c) {
        gc::collect(gc::read_tcb());
        return encode_num(decode_num(gc::read_ref(as<rt_closure>(self)->get_env()[0])) + decode_num(a) + decode_num(b) + decode_num(c));
    }
    Value second_method(Value, Value self) { return gc::read_ref(as<rt_inst>(self)->get_fields()[1]); }

    // What the compiler emits for class C { x; y; first(); second(); }
    struct {
        comp_class klass;
        comp_class::method_slot methods[2];
    } fake_class = {
        { 2, 2, 5, 7, "C",
          [](Value name) { return name == encode_obj(as<rt_string>(name)) && as<rt_string>(name)->compare(string("second")) ? 1 : -1; },
          [](Value name) { return as<rt_string>(name)->compare(string("y")) ? 1 : -1; } },
        { { rt_closure(1, 0, nullptr, nullptr) }, { rt_closure(1, 0, (void*)second_method, nullptr) } }
    };
}

TEST(Closure, Call) {
    auto fn = gc::esl_make_gc<rt_closure>(sizeof(Value), 3, 1, (void*)add3, nullptr);
    gc::store_ref(fn->get_env()[0], encode_num(1000));
    EXPECT_EQ(decode_num(fn->call(encode_num(1), encode_num(20), encode_num(300))), 1321);
}

TEST(Instance, FindAndCopy) {
    Value fields[] = { val_null, val_null };
    auto inst = gc::esl_make_gc<rt_inst>(sizeof(fields), &fake_class.klass, fields);
    EXPECT_EQ(inst->find_field(str("x2")), nullptr);
    auto y = inst->find_field(str("y"));
    ASSERT_EQ(y, &inst->get_fields()[1]);
    auto item = val(1);
    gc::store_ref(*y, item);
    gc::write_b(decode_obj(item));

    EXPECT_EQ(inst->find_method(str("y")), nullptr);
    auto method = inst->find_method(str("second"));
    ASSERT_EQ(method, &fake_class.methods[1].fn);
    EXPECT_TRUE(is_val(method->call(encode_obj(inst)), 1));

    auto copy = inst->copy();
    gc::store_ref(*y, encode_num(3));
    EXPECT_TRUE(is_val(gc::read_ref(copy->get_fields()[1]), 1));
    EXPECT_TRUE(is_null(gc::read_ref(copy->get_fields()[0])));
    EXPECT_EQ(copy->get_class(), &fake_class.klass);

    // Fields that point to objects that just moved
    for (int i = 0; i < 20; i++) {
        // The others give the copy more than one run to pack
        spacer space(20);
        auto others = gc::esl_make_gc<rt_arr>(0, 0);
        for (int j = 1; j <= 20; j++) {
            auto v = val(3 * j + 1);
            others->push(v);
            if (j % 10 == 0) gc::store_ref(inst->get_fields()[j / 10 - 1], v), gc::write_b(decode_obj(v));
            space.add();
        }
        space.drop();
        copy = inst->copy();
        settle();
        ASSERT_TRUE(is_val(gc::read_ref(copy->get_fields()[0]), 31));
        ASSERT_TRUE(is_val(gc::read_ref(copy->get_fields()[1]), 61));
    }

    comp_class base = { .class_hierarchy_start = 4, .class_hierarchy_end = 9 };
    EXPECT_TRUE(inst->instance_of(&base));
    EXPECT_TRUE(inst->instance_of(&fake_class.klass));
    comp_class sub = { .class_hierarchy_start = 6, .class_hierarchy_end = 7 };
    EXPECT_FALSE(inst->instance_of(&sub));
}

TEST(Mutex, LockWaitsWithoutHoldingUpPauses) {
    auto mtx = gc::esl_make_gc<rt_mutex>(0);
    keep(mtx);
    mtx->lock();
    std::atomic<int> step = 0;
    auto tcb = gc::create_tcb(nullptr, 0);
    std::thread other([&, tcb] {
        gc::set_tcb(tcb);
        (void)gc::init_thd(tcb, __builtin_frame_address(0));
        EXPECT_FALSE(mtx->try_lock());
        step = 1;
        mtx->lock();
        step = 2;
        mtx->unlock();
        gc::delete_tcb(tcb);
    });
    while (step == 0) gc::poll();
    // Only finishes if the waiting thread doesn't have to reach a safepoint
    for (int i = 0; i < 5; i++) gc::collect(gc::read_tcb());
    EXPECT_EQ(step, 1);
    mtx->unlock();
    gc::run_blocking([&] { other.join(); });
    EXPECT_TRUE(mtx->try_lock());
    mtx->unlock();
}

TEST(Values, EqualsIsTheLanguagesEquality) {
    EXPECT_TRUE(equals(encode_obj(str("a")), encode_obj(str("a"))));
    EXPECT_FALSE(equals(encode_obj(str("a")), encode_obj(str("b"))));
    EXPECT_FALSE(equals(encode_num(1), encode_obj(str("1"))));
    EXPECT_FALSE(equals(encode_num(NAN), encode_num(NAN)));
    EXPECT_TRUE(equals(encode_num(0.0), encode_num(-0.0)));
    EXPECT_FALSE(equals(encode_num(1e-17), encode_num(0)));
    EXPECT_TRUE(equals(val_null, val_null));
    EXPECT_FALSE(equals(val_null, encode_bool(false)));
}

TEST(Values, ToStr) {
    auto a = gc::esl_make_gc<rt_arr>(0, 0);
    for (auto v : { encode_num(1), encode_num(-0.0), encode_num(0.5), encode_num(1e22), encode_bool(true), val_null, encode_obj(str("s")) }) a->push(v);
    EXPECT_EQ(val_to_str(encode_obj(a)), "[ 1, 0, 0.500000, 10000000000000000000000, true, null, s ]");
    auto map = gc::esl_make_gc<rt_hashmap>(0);
    EXPECT_EQ(val_to_str(encode_obj(map)), "{ }");
    map->insert_or_assign(str("k"), encode_obj(a));
    a->clear();
    EXPECT_EQ(val_to_str(encode_obj(a)), "[ ]");
    a->push(encode_obj(str("s")));
    EXPECT_EQ(val_to_str(encode_obj(map)), "{ \"k\" : [ s ] }");
}

// [0, 1, .. n - 1, others, itself]. Returns with only root holding it, in a sparse run: it's allocated between
// arrays that are garbage by then, but for the few in others
[[gnu::noinline]] static void circular_arr(int n) {
    auto a = gc::esl_make_gc<rt_arr>(0, 0), others = gc::esl_make_gc<rt_arr>(0, 0), junk = gc::esl_make_gc<rt_arr>(0, 0);
    keep(junk);
    for (int i = 0; i < 20'000; i++) {
        auto next = gc::esl_make_gc<rt_arr>(0, 0);
        if (i == 10'000) a = next;
        else (i % 500 == 0 ? others : junk)->push(encode_obj(next));
    }
    for (int i = 0; i < n; i++) a->push(encode_num(i));
    a->push(encode_obj(others));
    a->push(encode_obj(a));
    keep(a);
    junk->clear();
}
// Printing polls, so without a pin the array moves and isn't recognized when it comes up again
TEST(Values, ToStrFindsTheCircleWhileObjectsMove) {
    for (int round = 0; round < 10; round++) {
        circular_arr(100'000);
        auto s = val_to_str(gc::read_ref(root));
        EXPECT_EQ(s.rfind("[ 0,"), 0u);
        EXPECT_NE(s.find("], [Circular ref 0x"), s.npos);
    }
}

int main(int argc, char** argv) {
    ::testing::InitGoogleTest(&argc, argv);
    // Copies whenever it can, however little it frees
    gc::init_gc(gc_flag, { .initial_heap = 1 << 20, .min_copy_gain = 0, .min_copy_bytes = 0, .verify_heap = true });
    string_interner::init();
    gc::register_root(&root);
    auto tcb = gc::create_tcb(nullptr, 0), churn_tcb = gc::create_tcb(nullptr, 0);
    gc::set_tcb(tcb);
    (void)gc::init_thd(tcb, __builtin_frame_address(0));
    // Never moves or dies, main's frame points to it
    interned_name = str("interned name");
    auto volatile on_stack = interned_name;
    string_interner::get().intern(interned_name);

    std::atomic<bool> stop = false;
    std::thread churner(churn, churn_tcb, std::ref(stop));
    auto res = RUN_ALL_TESTS();
    stop = true;
    gc::run_blocking([&] { churner.join(); });

    auto s = gc::stats();
    printf("%zu cycles, %zu of them copied %zu KB\n", size_t(s.cycles), size_t(s.copying_cycles), s.copied_bytes >> 10);
    fflush(stdout);
    (void)on_stack;
    gc::delete_tcb(tcb);
    gc::end_gc();
    std::_Exit(res);
}
