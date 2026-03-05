#include <array>
#include <cstdint>
#include <fstream>
#include <iostream>
#include <string>
#include <unordered_map>
#include <vector>
#include <algorithm>

namespace {

constexpr int DIGITS = 3;
constexpr int BASE = 10;
constexpr int CODES = 1000;
constexpr int WORDS = 16; // 16*64 = 1024 bits

struct State {
    std::array<uint64_t, WORDS> w{};
    int count = 0;
};

struct Key {
    uint8_t depth = 0;
    std::array<uint64_t, WORDS> w{};
    bool operator==(const Key& other) const {
        return depth == other.depth && w == other.w;
    }
};

struct KeyHash {
    std::size_t operator()(const Key& k) const {
        uint64_t h = 1469598103934665603ULL ^ k.depth;
        for (uint64_t x : k.w) {
            h ^= x;
            h *= 1099511628211ULL;
        }
        return static_cast<std::size_t>(h);
    }
};

std::array<std::array<uint8_t, CODES>, CODES> fb{};
std::array<std::array<State, 4>, CODES> masks{};
std::array<int, 32> pow4{};

int code_digit(int code, int pos) {
    if (pos == 0) return code / 100;
    if (pos == 1) return (code / 10) % 10;
    return code % 10;
}

int feedback(int g, int s) {
    int m = 0;
    for (int i = 0; i < DIGITS; ++i) {
        m += (code_digit(g, i) == code_digit(s, i));
    }
    return m;
}

void set_bit(State& st, int idx) {
    st.w[idx >> 6] |= (1ULL << (idx & 63));
}

bool test_bit(const State& st, int idx) {
    return (st.w[idx >> 6] >> (idx & 63)) & 1ULL;
}

State intersect_state(const State& a, const State& b) {
    State out;
    for (int i = 0; i < WORDS; ++i) {
        out.w[i] = a.w[i] & b.w[i];
        out.count += __builtin_popcountll(out.w[i]);
    }
    return out;
}

int first_member(const State& s) {
    for (int i = 0; i < CODES; ++i) {
        if (test_bit(s, i)) return i;
    }
    return -1;
}

class Solver {
public:
    bool feasible(const State& s, int d) {
        if (s.count <= 1) return true;
        if (d == 0) return false;
        if (s.count > pow4[d]) return false;
        if (s.count <= d) return true;

        Key key;
        key.depth = static_cast<uint8_t>(d);
        key.w = s.w;
        auto it = memo_.find(key);
        if (it != memo_.end()) return it->second;

        std::vector<std::pair<int, int>> order;
        order.reserve(CODES);

        for (int g = 0; g < CODES; ++g) {
            std::array<int, 4> cnt{};
            for (int x = 0; x < CODES; ++x) {
                if (!test_bit(s, x)) continue;
                ++cnt[fb[g][x]];
            }
            int worst = *std::max_element(cnt.begin(), cnt.end());
            if (worst > pow4[d - 1]) continue;
            order.push_back({worst, g});
        }

        std::sort(order.begin(), order.end());

        for (const auto& [worst, g] : order) {
            (void)worst;
            bool ok = true;
            for (int k = 0; k <= 3; ++k) {
                State child = intersect_state(s, masks[g][k]);
                if (child.count == 0 || child.count == s.count) {
                    if (k == 3 && child.count == 1) continue;
                    if (child.count == s.count && d > 0) {
                        ok = false;
                        break;
                    }
                    continue;
                }
                if (!feasible(child, d - 1)) {
                    ok = false;
                    break;
                }
            }
            if (ok) {
                memo_[key] = true;
                policy_[key] = g;
                return true;
            }
        }

        memo_[key] = false;
        return false;
    }

    int solve_depth(const State& root, int max_depth = 12) {
        for (int d = 0; d <= max_depth; ++d) {
            std::cerr << "Checking depth " << d << "...\n";
            if (feasible(root, d)) return d;
        }
        return -1;
    }

    void save_policy(const std::string& path, int d_star) {
        std::ofstream out(path, std::ios::binary);
        uint32_t magic = 0x504F4C59; // POLY
        uint32_t version = 1;
        uint32_t depth = static_cast<uint32_t>(d_star);
        uint64_t n = policy_.size();
        out.write(reinterpret_cast<const char*>(&magic), sizeof(magic));
        out.write(reinterpret_cast<const char*>(&version), sizeof(version));
        out.write(reinterpret_cast<const char*>(&depth), sizeof(depth));
        out.write(reinterpret_cast<const char*>(&n), sizeof(n));
        for (const auto& kv : policy_) {
            const Key& key = kv.first;
            uint16_t g = static_cast<uint16_t>(kv.second);
            out.write(reinterpret_cast<const char*>(&key.depth), sizeof(key.depth));
            out.write(reinterpret_cast<const char*>(key.w.data()), sizeof(uint64_t) * WORDS);
            out.write(reinterpret_cast<const char*>(&g), sizeof(g));
        }
    }

    std::size_t memo_size() const { return memo_.size(); }
    std::size_t policy_size() const { return policy_.size(); }

private:
    std::unordered_map<Key, bool, KeyHash> memo_;
    std::unordered_map<Key, int, KeyHash> policy_;
};

void init_tables() {
    pow4[0] = 1;
    for (int i = 1; i < static_cast<int>(pow4.size()); ++i) pow4[i] = pow4[i - 1] * 4;

    for (int g = 0; g < CODES; ++g) {
        for (int s = 0; s < CODES; ++s) {
            int k = feedback(g, s);
            fb[g][s] = static_cast<uint8_t>(k);
            set_bit(masks[g][k], s);
            masks[g][k].count++;
        }
    }
}

State full_state() {
    State s;
    for (int i = 0; i < CODES; ++i) {
        set_bit(s, i);
    }
    s.count = CODES;
    return s;
}

} // namespace

int main(int argc, char** argv) {
    std::string out_path = "policy.bin";
    if (argc >= 2) out_path = argv[1];

    init_tables();
    State root = full_state();

    Solver solver;
    int d_star = solver.solve_depth(root);
    if (d_star < 0) {
        std::cerr << "Failed to prove any depth in search limit.\n";
        return 1;
    }

    bool lower = (d_star == 0) ? true : !solver.feasible(root, d_star - 1);
    std::cout << "D* = " << d_star << "\n";
    std::cout << "Lower bound verified (not feasible in D*-1): " << (lower ? "true" : "false") << "\n";
    std::cout << "Memo states: " << solver.memo_size() << ", policy states: " << solver.policy_size() << "\n";

    solver.save_policy(out_path, d_star);
    std::cout << "Policy saved to " << out_path << "\n";
    return lower ? 0 : 2;
}
