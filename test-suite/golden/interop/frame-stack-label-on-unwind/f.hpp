#pragma once
#include <exception>
#include <stdexcept>
#include <string>
#include <thread>

inline int boom(int x) {
    if (x == 0) throw std::out_of_range("boom");
    return x;
}

// Calls f on 0 and discards its failure.
template <typename F>
int attempt(F f) {
    try { return f(0); } catch (...) { return -1; }
}

// Calls f on 0 and names the type of its failure.
template <typename F>
std::string catchRange(F f) {
    try {
        f(0);
        return "returned";
    } catch (const std::out_of_range& e) {
        return std::string("caught out_of_range: ") + e.what();
    } catch (...) {
        return "caught another type";
    }
}

template <typename F>
int callIt(F f) { return f(0); }

// Calls f on 0 on a thread of its own and raises its failure here.
template <typename F>
int onThread(F f) {
    int out = 0;
    std::exception_ptr err;
    std::thread t([&] { try { out = f(0); } catch (...) { err = std::current_exception(); } });
    t.join();
    if (err) std::rethrow_exception(err);
    return out;
}
