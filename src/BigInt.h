#pragma once
#ifndef PY_BIGINT_H
#define PY_BIGINT_H

#include <cstdint>
#include <cstddef>
#include <string>
#include <vector>
#include <algorithm>
#include <stdexcept>
#include <iostream>

class BigInt {
public:
    // base 10^9, little-endian
    std::vector<uint32_t> d;
    int sign; // 0 for zero, 1 for positive, -1 for negative

    static const uint32_t BASE = 1000000000;
    static const int BASE_DIGITS = 9;

    BigInt() : sign(0) {}
    BigInt(long long v) { assign(v); }
    BigInt(const std::string &s) { fromString(s); }

    void assign(long long v) {
        d.clear();
        if (v == 0) { sign = 0; return; }
        if (v < 0) { sign = -1; v = -v; }
        else sign = 1;
        while (v) {
            d.push_back((uint32_t)(v % BASE));
            v /= BASE;
        }
    }

    void fromString(const std::string &s) {
        d.clear();
        sign = 0;
        int pos = 0;
        int sgn = 1;
        if (!s.empty() && (s[0] == '-' || s[0] == '+')) {
            if (s[0] == '-') sgn = -1;
            pos = 1;
        }
        // skip leading zeros in remainder but keep at least one
        while (pos < (int)s.size() - 1 && s[pos] == '0') pos++;
        std::string t = s.substr(pos);
        if (t.empty() || t == "0") { sign = 0; return; }
        for (int i = (int)t.size(); i > 0; i -= BASE_DIGITS) {
            int l = std::max(0, i - BASE_DIGITS);
            d.push_back((uint32_t)std::stoul(t.substr(l, i - l)));
        }
        trim();
        if (d.empty()) sign = 0;
        else sign = sgn;
    }

    void trim() {
        while (!d.empty() && d.back() == 0) d.pop_back();
        if (d.empty()) sign = 0;
    }

    bool isZero() const { return sign == 0; }

    std::string toString() const {
        if (sign == 0) return "0";
        std::string r;
        if (sign < 0) r = "-";
        r += std::to_string(d.back());
        for (int i = (int)d.size() - 2; i >= 0; i--) {
            std::string p = std::to_string(d[i]);
            r += std::string(BASE_DIGITS - p.size(), '0') + p;
        }
        return r;
    }

    // compare absolute values: -1 less, 0 equal, 1 greater
    static int cmpAbs(const BigInt &a, const BigInt &b) {
        if (a.d.size() != b.d.size()) return a.d.size() < b.d.size() ? -1 : 1;
        for (int i = (int)a.d.size() - 1; i >= 0; i--) {
            if (a.d[i] != b.d[i]) return a.d[i] < b.d[i] ? -1 : 1;
        }
        return 0;
    }

    int cmp(const BigInt &o) const {
        if (sign != o.sign) return sign < o.sign ? -1 : 1;
        if (sign == 0) return 0;
        int c = cmpAbs(*this, o);
        return sign > 0 ? c : -c;
    }

    bool operator<(const BigInt &o) const { return cmp(o) < 0; }
    bool operator<=(const BigInt &o) const { return cmp(o) <= 0; }
    bool operator>(const BigInt &o) const { return cmp(o) > 0; }
    bool operator>=(const BigInt &o) const { return cmp(o) >= 0; }
    bool operator==(const BigInt &o) const { return cmp(o) == 0; }
    bool operator!=(const BigInt &o) const { return cmp(o) != 0; }

    BigInt operator-() const { BigInt r = *this; if (r.sign != 0) r.sign = -r.sign; return r; }

    // absolute add: |a|+|b|
    static BigInt addAbs(const BigInt &a, const BigInt &b) {
        BigInt r;
        r.d.resize(std::max(a.d.size(), b.d.size()) + 1, 0);
        uint64_t carry = 0;
        for (size_t i = 0; i < r.d.size(); i++) {
            uint64_t s = carry;
            if (i < a.d.size()) s += a.d[i];
            if (i < b.d.size()) s += b.d[i];
            r.d[i] = (uint32_t)(s % BASE);
            carry = s / BASE;
        }
        r.trim();
        if (!r.d.empty()) r.sign = 1;
        return r;
    }

    // absolute sub: |a|-|b|, assumes |a|>=|b|
    static BigInt subAbs(const BigInt &a, const BigInt &b) {
        BigInt r;
        r.d.resize(a.d.size(), 0);
        int64_t borrow = 0;
        for (size_t i = 0; i < a.d.size(); i++) {
            int64_t s = (int64_t)a.d[i] - borrow - (i < b.d.size() ? (int64_t)b.d[i] : 0);
            if (s < 0) { s += BASE; borrow = 1; } else borrow = 0;
            r.d[i] = (uint32_t)s;
        }
        r.trim();
        if (!r.d.empty()) r.sign = 1;
        return r;
    }

    BigInt operator+(const BigInt &o) const {
        if (sign == 0) return o;
        if (o.sign == 0) return *this;
        if (sign == o.sign) {
            BigInt r = addAbs(*this, o);
            r.sign = sign;
            return r;
        }
        int c = cmpAbs(*this, o);
        if (c == 0) return BigInt();
        if (c > 0) { BigInt r = subAbs(*this, o); r.sign = sign; return r; }
        else { BigInt r = subAbs(o, *this); r.sign = o.sign; return r; }
    }

    BigInt operator-(const BigInt &o) const {
        return *this + (-o);
    }

    BigInt operator*(const BigInt &o) const {
        if (sign == 0 || o.sign == 0) return BigInt();
        BigInt r;
        r.d.assign(d.size() + o.d.size(), 0);
        for (size_t i = 0; i < d.size(); i++) {
            uint64_t carry = 0;
            for (size_t j = 0; j < o.d.size() || carry; j++) {
                uint64_t cur = r.d[i + j] + carry;
                if (j < o.d.size()) cur += (uint64_t)d[i] * o.d[j];
                r.d[i + j] = (uint32_t)(cur % BASE);
                carry = cur / BASE;
            }
        }
        r.trim();
        r.sign = sign * o.sign;
        return r;
    }

    // divide by small int (abs value), returns quotient, sets rem
    BigInt divModSmall(uint32_t v, uint32_t &rem) const {
        BigInt r;
        r.d.resize(d.size(), 0);
        uint64_t cur = 0;
        for (int i = (int)d.size() - 1; i >= 0; i--) {
            cur = cur * BASE + d[i];
            r.d[i] = (uint32_t)(cur / v);
            cur %= v;
        }
        rem = (uint32_t)cur;
        r.trim();
        if (!r.d.empty()) r.sign = 1;
        return r;
    }

    // big absolute division: returns quotient and remainder (both positive or zero)
    static void divModAbs(const BigInt &a, const BigInt &b, BigInt &q, BigInt &r) {
        // a,b positive abs
        if (b.d.empty()) throw std::runtime_error("div by zero");
        if (b.d.size() == 1) {
            uint32_t rem;
            q = a.divModSmall(b.d[0], rem);
            r = BigInt((long long)rem);
            return;
        }
        // normalize
        int shift = 0;
        uint32_t top = b.d.back();
        while (top < BASE / 2) { top *= 2; shift++; }
        // simple long division using binary search per digit
        q.d.assign(a.d.size(), 0);
        q.sign = 0;
        BigInt cur;
        cur.sign = 0;
        for (int i = (int)a.d.size() - 1; i >= 0; i--) {
            // cur = cur * BASE + a.d[i]
            if (cur.sign == 0) {
                if (a.d[i] != 0) { cur.d.push_back(a.d[i]); cur.sign = 1; }
            } else {
                cur.d.insert(cur.d.begin(), a.d[i]);
                cur.trim();
                if (cur.d.empty()) cur.sign = 0; else cur.sign = 1;
            }
            // binary search for largest x in [0, BASE) such that b*x <= cur
            uint32_t lo = 0, hi = BASE - 1, x = 0;
            while (lo <= hi) {
                uint32_t mid = lo + (hi - lo) / 2;
                BigInt t = b * BigInt((long long)mid);
                if (cmpAbs(t, cur) <= 0) { x = mid; lo = mid + 1; }
                else { if (mid == 0) break; hi = mid - 1; }
            }
            q.d[i] = x;
            if (x) {
                BigInt sub = b * BigInt((long long)x);
                cur = subAbs(cur, sub);
            }
        }
        q.trim();
        if (!q.d.empty()) q.sign = 1;
        r = cur;
        if (!r.d.empty()) r.sign = 1; else r.sign = 0;
        (void)shift;
    }

    // Python-style floor division and modulo
    // a // b (floor), a % b with result matching Python semantics (sign of divisor)
    BigInt operator/(const BigInt &o) const {  // truncation division - used internally
        if (o.sign == 0) throw std::runtime_error("div by zero");
        if (sign == 0) return BigInt();
        BigInt q, r;
        divModAbs(*this, o, q, r);
        q.sign = (sign == o.sign) ? (q.isZero() ? 0 : 1) : (q.isZero() ? 0 : -1);
        return q;
    }

    static void floorDivMod(const BigInt &a, const BigInt &b, BigInt &q, BigInt &r) {
        if (b.sign == 0) throw std::runtime_error("div by zero");
        if (a.sign == 0) { q = BigInt(); r = BigInt(); return; }
        BigInt qa, ra;
        divModAbs(a, b, qa, ra);
        // signs
        if (a.sign == b.sign) {
            q = qa;
            if (!q.d.empty()) q.sign = 1;
            r = ra;
            if (a.sign < 0 && !r.isZero()) r.sign = -1;
            else if (!r.isZero()) r.sign = 1;
        } else {
            // opposite signs
            if (ra.isZero()) {
                q = qa;
                if (!q.d.empty()) q.sign = -1;
                r = BigInt();
            } else {
                // floor: q = -(qa+1), r = b - ra (with sign of b)
                BigInt one((long long)1);
                q = qa + one;
                if (!q.d.empty()) q.sign = -1;
                BigInt babs = b; babs.sign = b.sign < 0 ? 1 : 1; // abs
                // r_abs = |b| - ra
                BigInt rabs = subAbs(babs, ra);
                r = rabs;
                if (!r.isZero()) r.sign = b.sign;
            }
        }
    }

    double toDouble() const {
        double r = 0;
        for (int i = (int)d.size() - 1; i >= 0; i--) {
            r = r * BASE + d[i];
        }
        return sign < 0 ? -r : r;
    }
};

#endif
