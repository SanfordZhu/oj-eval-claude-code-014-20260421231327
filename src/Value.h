#pragma once
#ifndef PY_VALUE_H
#define PY_VALUE_H

#include "BigInt.h"
#include <string>
#include <vector>
#include <cmath>
#include <sstream>
#include <iomanip>
#include <variant>
#include <memory>

struct Value;

enum class VType { NONE, BOOL, INT, FLOAT, STR, TUPLE };

struct Value {
    VType t;
    bool b;
    BigInt i;
    double f;
    std::string s;
    std::vector<Value> tup;

    Value() : t(VType::NONE), b(false), f(0.0) {}
    static Value makeNone() { Value v; v.t = VType::NONE; return v; }
    static Value makeBool(bool x) { Value v; v.t = VType::BOOL; v.b = x; return v; }
    static Value makeInt(const BigInt &x) { Value v; v.t = VType::INT; v.i = x; return v; }
    static Value makeInt(long long x) { Value v; v.t = VType::INT; v.i = BigInt(x); return v; }
    static Value makeFloat(double x) { Value v; v.t = VType::FLOAT; v.f = x; return v; }
    static Value makeStr(const std::string &x) { Value v; v.t = VType::STR; v.s = x; return v; }
    static Value makeTuple(std::vector<Value> x) { Value v; v.t = VType::TUPLE; v.tup = std::move(x); return v; }

    bool isNumeric() const { return t == VType::BOOL || t == VType::INT || t == VType::FLOAT; }

    // convert to bool
    bool toBool() const {
        switch (t) {
            case VType::NONE: return false;
            case VType::BOOL: return b;
            case VType::INT: return !i.isZero();
            case VType::FLOAT: return f != 0.0;
            case VType::STR: return !s.empty();
            case VType::TUPLE: return !tup.empty();
        }
        return false;
    }

    BigInt toInt() const {
        switch (t) {
            case VType::BOOL: return BigInt((long long)(b ? 1 : 0));
            case VType::INT: return i;
            case VType::FLOAT: {
                // truncate toward zero
                double v = f;
                bool neg = v < 0;
                if (neg) v = -v;
                v = std::floor(v);
                // build BigInt from double
                BigInt r;
                if (v == 0) return r;
                // repeatedly divide by 10^9
                std::vector<uint32_t> parts;
                while (v > 0) {
                    double q = std::floor(v / 1e9);
                    double rem = v - q * 1e9;
                    parts.push_back((uint32_t)rem);
                    v = q;
                }
                r.d = parts;
                r.trim();
                if (!r.d.empty()) r.sign = neg ? -1 : 1;
                return r;
            }
            case VType::STR: {
                // parse possibly signed integer; ignore surrounding whitespace? grammar unlikely
                std::string x = s;
                // strip whitespace
                size_t a = 0, bz = x.size();
                while (a < bz && (x[a]==' '||x[a]=='\t'||x[a]=='\n')) a++;
                while (bz > a && (x[bz-1]==' '||x[bz-1]=='\t'||x[bz-1]=='\n')) bz--;
                x = x.substr(a, bz - a);
                return BigInt(x);
            }
            default: return BigInt();
        }
    }

    double toFloat() const {
        switch (t) {
            case VType::BOOL: return b ? 1.0 : 0.0;
            case VType::INT: return i.toDouble();
            case VType::FLOAT: return f;
            case VType::STR: {
                try { return std::stod(s); } catch (...) { return 0.0; }
            }
            default: return 0.0;
        }
    }

    std::string toStr() const;
    std::string toStrFormatted() const; // for print/f-string: float w/ 6 decimals, bool True/False
};

// Format float with 6 decimal digits
inline std::string formatFloat6(double f) {
    std::ostringstream oss;
    oss << std::fixed << std::setprecision(6) << f;
    return oss.str();
}

inline std::string Value::toStr() const {
    switch (t) {
        case VType::NONE: return "None";
        case VType::BOOL: return b ? "True" : "False";
        case VType::INT: return i.toString();
        case VType::FLOAT: return formatFloat6(f);
        case VType::STR: return s;
        case VType::TUPLE: {
            std::string r = "(";
            for (size_t k = 0; k < tup.size(); k++) {
                if (k) r += ", ";
                r += tup[k].toStr();
            }
            if (tup.size() == 1) r += ",";
            r += ")";
            return r;
        }
    }
    return "";
}

inline std::string Value::toStrFormatted() const {
    return toStr();
}

#endif
