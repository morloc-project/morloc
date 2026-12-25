#pragma once
#include <cstdint>
#include <string>
#include <vector>

// n strings tagged with batch b; element `bad` (if in range) is not UTF-8.
std::vector<std::string> batchOf(int b, int n, int bad) {
    std::vector<std::string> xs;
    for (int i = 0; i < n; i++) {
        if (i == bad) {
            xs.push_back(std::string("bad\xff", 4));
        } else {
            xs.push_back(std::to_string(b) + "-" + std::to_string(i) + std::string(40, 'x'));
        }
    }
    return xs;
}

int countTagged(int b, const std::vector<std::string>& xs) {
    std::string tag = std::to_string(b) + "-";
    int n = 0;
    for (const auto& x : xs) {
        if (x.compare(0, tag.size(), tag) == 0) n++;
    }
    return n;
}

// n lists tagged with batch b: every fifth list is empty, the others hold
// a tag, an empty Str, a two-byte character and 40 bytes. In list `at`, the
// piece `bad` is "ab\xffc" instead.
std::vector<std::vector<std::string>> piecesOf(int b, int n, int at, int bad) {
    std::vector<std::vector<std::string>> xss;
    for (int i = 0; i < n; i++) {
        std::vector<std::string> xs;
        if (i % 5 != 4) {
            xs = {std::to_string(b) + "-" + std::to_string(i), "", "\xc3\xa9", std::string(40, 'y')};
        }
        if (i == at) {
            xs.resize(4);
            xs[bad] = std::string("ab\xff" "c", 4);
        }
        xss.push_back(xs);
    }
    return xss;
}

// n lists tagged with batch b, each a tag and 300000 bytes; in list `at`,
// byte 299990 of the large piece is not UTF-8.
std::vector<std::vector<std::string>> bigOf(int b, int n, int at) {
    std::vector<std::vector<std::string>> xss;
    for (int i = 0; i < n; i++) {
        std::string big(300000, 'z');
        if (i == at) big[299990] = '\xff';
        xss.push_back({std::to_string(b) + "-" + std::to_string(i), big});
    }
    return xss;
}

int countPieces(int b, const std::vector<std::vector<std::string>>& xss) {
    std::string tag = std::to_string(b) + "-";
    int n = 0;
    for (const auto& xs : xss) {
        if (!xs.empty() && xs[0].compare(0, tag.size(), tag) == 0) n++;
    }
    return n;
}

// n reads of batch b, read i of length 10 * b + i % 7 + len; in read `at`,
// symbol `bad` is 'N'.
std::vector<std::vector<uint8_t>> readsOf(int b, int n, int len, int at, int bad) {
    std::vector<std::vector<uint8_t>> xs;
    for (int i = 0; i < n; i++) {
        std::vector<uint8_t> x(10 * b + i % 7 + len);
        for (size_t j = 0; j < x.size(); j++) x[j] = "ACGT"[(i + j) % 4];
        if (i == at) x[bad] = 'N';
        xs.push_back(x);
    }
    return xs;
}

// The reads of batch b, a list of reads holding at least one; in list `at`,
// read 1 holds an 'N' at its end.
std::vector<std::vector<std::vector<uint8_t>>> readListsOf(int b, int n, int at) {
    std::vector<std::vector<std::vector<uint8_t>>> xss;
    for (int i = 0; i < n; i++) xss.push_back(readsOf(b, 3, 0, i == at ? 1 : -1, 10 * b));
    return xss;
}

template <typename T>
int countReads(int b, const std::vector<T>& xs) {
    int n = 0;
    for (const auto& x : xs) {
        if (!x.empty() && x.size() >= static_cast<size_t>(10 * b) && x.size() < static_cast<size_t>(10 * b + 7)) n++;
    }
    return n;
}

int countReadLists(int b, const std::vector<std::vector<std::vector<uint8_t>>>& xss) {
    int n = 0;
    for (const auto& xs : xss) n += countReads(b, xs) == 3 ? 1 : 0;
    return n;
}
