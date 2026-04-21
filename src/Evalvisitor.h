#pragma once
#ifndef PYTHON_INTERPRETER_EVALVISITOR_H
#define PYTHON_INTERPRETER_EVALVISITOR_H

#include "Python3ParserBaseVisitor.h"
#include "Python3Parser.h"
#include "Value.h"
#include "BigInt.h"
#include <unordered_map>
#include <vector>
#include <string>
#include <iostream>
#include <any>
#include <memory>
#include <cmath>

// Flow-control sentinel types carried via std::any
struct BreakSig {};
struct ContinueSig {};
struct ReturnSig { Value v; };

// Function definition
struct FuncDef {
    std::vector<std::string> params;
    std::vector<Value> defaults; // aligned to tail of params
    std::vector<bool> hasDefault;
    Python3Parser::SuiteContext *body;
};

class EvalVisitor : public Python3ParserBaseVisitor {
public:
    // scope stack: last is local; [0] is global
    std::vector<std::unordered_map<std::string, Value>> scopes;
    std::unordered_map<std::string, FuncDef> funcs;

    EvalVisitor() {
        scopes.emplace_back(); // global
    }

    // --- scope helpers ---
    Value *lookup(const std::string &n) {
        // search from innermost to outermost
        for (int i = (int)scopes.size() - 1; i >= 0; i--) {
            auto it = scopes[i].find(n);
            if (it != scopes[i].end()) return &it->second;
        }
        return nullptr;
    }
    void assignVar(const std::string &n, const Value &v) {
        // Scope rule: globals are accessible everywhere.
        // If the name exists as a global, write to global.
        // Otherwise, write to the innermost scope (creating a local).
        // Parameters live in the innermost scope, so they naturally shadow.
        if (scopes.size() > 1) {
            auto it = scopes[0].find(n);
            if (it != scopes[0].end()) { it->second = v; return; }
            scopes.back()[n] = v;
        } else {
            scopes[0][n] = v;
        }
    }

    // --- visit helpers ---
    Value toValue(const std::any &a) {
        if (!a.has_value()) return Value::makeNone();
        if (a.type() == typeid(Value)) return std::any_cast<Value>(a);
        return Value::makeNone();
    }

    static std::string processEscapes(const std::string &in) {
        std::string r;
        r.reserve(in.size());
        for (size_t i = 0; i < in.size(); i++) {
            char c = in[i];
            if (c == '\\' && i + 1 < in.size()) {
                char n = in[i + 1];
                switch (n) {
                    case 'n': r += '\n'; break;
                    case 't': r += '\t'; break;
                    case 'r': r += '\r'; break;
                    case '\\': r += '\\'; break;
                    case '\'': r += '\''; break;
                    case '"': r += '"'; break;
                    case '0': r += '\0'; break;
                    case 'a': r += '\a'; break;
                    case 'b': r += '\b'; break;
                    case 'f': r += '\f'; break;
                    case 'v': r += '\v'; break;
                    default: r += n; break;
                }
                i++;
            } else {
                r += c;
            }
        }
        return r;
    }

    // Helper: determine if any is a flow signal
    bool isFlow(const std::any &a) {
        if (!a.has_value()) return false;
        return a.type() == typeid(BreakSig) ||
               a.type() == typeid(ContinueSig) ||
               a.type() == typeid(ReturnSig);
    }

    // --- arithmetic helpers ---

    // Promote two numerics, returning result type (FLOAT or INT). Tuple/str handled elsewhere
    static int numericRank(VType t) {
        if (t == VType::BOOL) return 1;
        if (t == VType::INT) return 2;
        if (t == VType::FLOAT) return 3;
        return 0;
    }

    Value numAdd(const Value &a, const Value &b) {
        // string concatenation
        if (a.t == VType::STR && b.t == VType::STR) return Value::makeStr(a.s + b.s);
        // numeric
        int r = std::max(numericRank(a.t), numericRank(b.t));
        if (r == 3) return Value::makeFloat(a.toFloat() + b.toFloat());
        return Value::makeInt(a.toInt() + b.toInt());
    }
    Value numSub(const Value &a, const Value &b) {
        int r = std::max(numericRank(a.t), numericRank(b.t));
        if (r == 3) return Value::makeFloat(a.toFloat() - b.toFloat());
        return Value::makeInt(a.toInt() - b.toInt());
    }
    Value numMul(const Value &a, const Value &b) {
        // str * int
        if (a.t == VType::STR && (b.t == VType::INT || b.t == VType::BOOL)) {
            long long n = 0;
            if (b.t == VType::BOOL) n = b.b ? 1 : 0;
            else {
                // BigInt to long long (assumed small)
                BigInt bi = b.i;
                if (bi.d.empty()) n = 0;
                else {
                    long long v = 0;
                    for (int i = (int)bi.d.size() - 1; i >= 0; i--) v = v * BigInt::BASE + bi.d[i];
                    n = bi.sign < 0 ? -v : v;
                }
            }
            if (n <= 0) return Value::makeStr("");
            std::string r;
            r.reserve(a.s.size() * (size_t)n);
            for (long long k = 0; k < n; k++) r += a.s;
            return Value::makeStr(r);
        }
        if (b.t == VType::STR && (a.t == VType::INT || a.t == VType::BOOL)) return numMul(b, a);
        int r = std::max(numericRank(a.t), numericRank(b.t));
        if (r == 3) return Value::makeFloat(a.toFloat() * b.toFloat());
        return Value::makeInt(a.toInt() * b.toInt());
    }
    Value numDivTrue(const Value &a, const Value &b) {
        // always float
        return Value::makeFloat(a.toFloat() / b.toFloat());
    }
    Value numFloorDiv(const Value &a, const Value &b) {
        int r = std::max(numericRank(a.t), numericRank(b.t));
        if (r == 3) {
            double x = a.toFloat();
            double y = b.toFloat();
            double q = std::floor(x / y);
            return Value::makeFloat(q);
        }
        BigInt q, rem;
        BigInt bi = a.toInt(), bj = b.toInt();
        BigInt::floorDivMod(bi, bj, q, rem);
        return Value::makeInt(q);
    }
    Value numMod(const Value &a, const Value &b) {
        int r = std::max(numericRank(a.t), numericRank(b.t));
        if (r == 3) {
            double x = a.toFloat();
            double y = b.toFloat();
            double q = std::floor(x / y);
            return Value::makeFloat(x - q * y);
        }
        BigInt q, rem;
        BigInt bi = a.toInt(), bj = b.toInt();
        BigInt::floorDivMod(bi, bj, q, rem);
        return Value::makeInt(rem);
    }

    int cmpValues(const Value &a, const Value &b) {
        // both numeric
        if (a.isNumeric() && b.isNumeric()) {
            if (a.t == VType::FLOAT || b.t == VType::FLOAT) {
                double x = a.toFloat(), y = b.toFloat();
                if (x < y) return -1; if (x > y) return 1; return 0;
            }
            BigInt ai = a.toInt(), bi = b.toInt();
            return ai.cmp(bi);
        }
        if (a.t == VType::STR && b.t == VType::STR) {
            if (a.s < b.s) return -1; if (a.s > b.s) return 1; return 0;
        }
        return -2; // incompatible
    }

    bool valuesEqual(const Value &a, const Value &b) {
        if (a.t == VType::NONE && b.t == VType::NONE) return true;
        if (a.t == VType::NONE || b.t == VType::NONE) return false;
        if (a.isNumeric() && b.isNumeric()) {
            return cmpValues(a, b) == 0;
        }
        if (a.t == VType::STR && b.t == VType::STR) return a.s == b.s;
        if (a.t == VType::TUPLE && b.t == VType::TUPLE) {
            if (a.tup.size() != b.tup.size()) return false;
            for (size_t i = 0; i < a.tup.size(); i++)
                if (!valuesEqual(a.tup[i], b.tup[i])) return false;
            return true;
        }
        return false;
    }

    // --- visitors ---

    virtual std::any visitFile_input(Python3Parser::File_inputContext *ctx) override {
        for (auto *s : ctx->stmt()) {
            auto r = visit(s);
            if (isFlow(r)) break; // shouldn't happen at top level
        }
        return std::any();
    }

    virtual std::any visitFuncdef(Python3Parser::FuncdefContext *ctx) override {
        std::string name = ctx->NAME()->getText();
        FuncDef fd;
        fd.body = ctx->suite();
        auto *pars = ctx->parameters();
        if (pars && pars->typedargslist()) {
            auto *al = pars->typedargslist();
            auto tfpdefs = al->tfpdef();
            auto tests = al->test();
            // Need to know which tfpdefs have default by matching grammar: the N tests align to the last N tfpdefs
            size_t ndef = tests.size();
            size_t n = tfpdefs.size();
            fd.params.resize(n);
            fd.hasDefault.assign(n, false);
            fd.defaults.resize(n);
            for (size_t i = 0; i < n; i++) fd.params[i] = tfpdefs[i]->NAME()->getText();
            for (size_t i = 0; i < ndef; i++) {
                // defaults map to last ndef params
                size_t idx = n - ndef + i;
                fd.hasDefault[idx] = true;
                fd.defaults[idx] = toValue(visit(tests[i]));
            }
        }
        funcs[name] = fd;
        return std::any();
    }

    virtual std::any visitStmt(Python3Parser::StmtContext *ctx) override {
        if (ctx->simple_stmt()) return visit(ctx->simple_stmt());
        return visit(ctx->compound_stmt());
    }

    virtual std::any visitSimple_stmt(Python3Parser::Simple_stmtContext *ctx) override {
        return visit(ctx->small_stmt());
    }

    virtual std::any visitSmall_stmt(Python3Parser::Small_stmtContext *ctx) override {
        if (ctx->expr_stmt()) return visit(ctx->expr_stmt());
        return visit(ctx->flow_stmt());
    }

    virtual std::any visitExpr_stmt(Python3Parser::Expr_stmtContext *ctx) override {
        auto tls = ctx->testlist();
        if (tls.size() == 1 && !ctx->augassign()) {
            // plain expr (no assignment)
            visit(tls[0]);
            return std::any();
        }
        if (ctx->augassign()) {
            // a op= b
            std::string op = ctx->augassign()->getText();
            // LHS is tls[0], single target
            Value rhs = toValue(visit(tls[1]));
            // get current LHS value
            // tls[0] is a testlist but single
            auto *lhsTl = tls[0];
            if (lhsTl->test().size() != 1) {
                // unlikely per grammar
            }
            auto *lhsTest = lhsTl->test(0);
            // get name from atom
            // fetch current value by evaluating the test
            Value cur = toValue(visit(lhsTest));
            Value res;
            if (op == "+=") res = numAdd(cur, rhs);
            else if (op == "-=") res = numSub(cur, rhs);
            else if (op == "*=") res = numMul(cur, rhs);
            else if (op == "/=") res = numDivTrue(cur, rhs);
            else if (op == "//=") res = numFloorDiv(cur, rhs);
            else if (op == "%=") res = numMod(cur, rhs);
            // assign to name
            std::string name = lhsTest->getText();
            assignVar(name, res);
            return std::any();
        }
        // chained assignment: t1 = t2 = ... = tn
        // evaluate last testlist (RHS), assign to previous targets in reverse order? Python evaluates RHS once then assigns left-to-right. But here multiple = means a=b=c => a=c; b=c
        // Evaluate rightmost
        Value rhs;
        std::vector<Value> rhsList;
        // If rightmost has multiple items, it's a tuple for assignment purpose
        auto *rhsTl = tls.back();
        auto rhsTests = rhsTl->test();
        if (rhsTests.size() == 1) {
            rhs = toValue(visit(rhsTests[0]));
            rhsList = {rhs};
        } else {
            rhsList.reserve(rhsTests.size());
            for (auto *t : rhsTests) rhsList.push_back(toValue(visit(t)));
        }
        // For each target (all but last), assign
        for (size_t ti = 0; ti + 1 < tls.size(); ti++) {
            auto *lhs = tls[ti];
            auto lhsTests = lhs->test();
            if (lhsTests.size() == 1) {
                // single target
                Value val;
                if (rhsList.size() == 1) val = rhsList[0];
                else val = Value::makeTuple(rhsList);
                std::string name = lhsTests[0]->getText();
                assignVar(name, val);
            } else {
                // multi targets unpack
                if (lhsTests.size() != rhsList.size()) {
                    // try unpack from tuple if rhs single tuple
                    if (rhsList.size() == 1 && rhsList[0].t == VType::TUPLE && rhsList[0].tup.size() == lhsTests.size()) {
                        for (size_t i = 0; i < lhsTests.size(); i++) {
                            assignVar(lhsTests[i]->getText(), rhsList[0].tup[i]);
                        }
                        continue;
                    }
                    // mismatch; skip
                    continue;
                }
                for (size_t i = 0; i < lhsTests.size(); i++) {
                    assignVar(lhsTests[i]->getText(), rhsList[i]);
                }
            }
        }
        return std::any();
    }

    virtual std::any visitFlow_stmt(Python3Parser::Flow_stmtContext *ctx) override {
        if (ctx->break_stmt()) return std::any(BreakSig{});
        if (ctx->continue_stmt()) return std::any(ContinueSig{});
        return visit(ctx->return_stmt());
    }

    virtual std::any visitReturn_stmt(Python3Parser::Return_stmtContext *ctx) override {
        ReturnSig r;
        if (ctx->testlist()) {
            auto *tl = ctx->testlist();
            auto tests = tl->test();
            if (tests.size() == 1) r.v = toValue(visit(tests[0]));
            else {
                std::vector<Value> t;
                for (auto *e : tests) t.push_back(toValue(visit(e)));
                r.v = Value::makeTuple(std::move(t));
            }
        } else {
            r.v = Value::makeNone();
        }
        return std::any(r);
    }

    virtual std::any visitCompound_stmt(Python3Parser::Compound_stmtContext *ctx) override {
        if (ctx->if_stmt()) return visit(ctx->if_stmt());
        if (ctx->while_stmt()) return visit(ctx->while_stmt());
        if (ctx->funcdef()) return visit(ctx->funcdef());
        return std::any();
    }

    virtual std::any visitIf_stmt(Python3Parser::If_stmtContext *ctx) override {
        auto tests = ctx->test();
        auto suites = ctx->suite();
        for (size_t i = 0; i < tests.size(); i++) {
            Value cond = toValue(visit(tests[i]));
            if (cond.toBool()) {
                return visit(suites[i]);
            }
        }
        // else?
        if (ctx->ELSE()) {
            // last suite
            return visit(suites.back());
        }
        return std::any();
    }

    virtual std::any visitWhile_stmt(Python3Parser::While_stmtContext *ctx) override {
        while (true) {
            Value cond = toValue(visit(ctx->test()));
            if (!cond.toBool()) break;
            auto r = visit(ctx->suite());
            if (r.has_value()) {
                if (r.type() == typeid(BreakSig)) break;
                if (r.type() == typeid(ContinueSig)) continue;
                if (r.type() == typeid(ReturnSig)) return r; // propagate
            }
        }
        return std::any();
    }

    virtual std::any visitSuite(Python3Parser::SuiteContext *ctx) override {
        if (ctx->simple_stmt()) return visit(ctx->simple_stmt());
        for (auto *s : ctx->stmt()) {
            auto r = visit(s);
            if (r.has_value()) {
                if (r.type() == typeid(BreakSig) || r.type() == typeid(ContinueSig) || r.type() == typeid(ReturnSig))
                    return r;
            }
        }
        return std::any();
    }

    virtual std::any visitTest(Python3Parser::TestContext *ctx) override {
        return visit(ctx->or_test());
    }

    virtual std::any visitOr_test(Python3Parser::Or_testContext *ctx) override {
        auto ands = ctx->and_test();
        if (ands.size() == 1) return visit(ands[0]);
        // short-circuit
        Value res;
        for (size_t i = 0; i < ands.size(); i++) {
            res = toValue(visit(ands[i]));
            if (res.toBool()) return std::any(res);
        }
        return std::any(res);
    }

    virtual std::any visitAnd_test(Python3Parser::And_testContext *ctx) override {
        auto nots = ctx->not_test();
        if (nots.size() == 1) return visit(nots[0]);
        Value res;
        for (size_t i = 0; i < nots.size(); i++) {
            res = toValue(visit(nots[i]));
            if (!res.toBool()) return std::any(res);
        }
        return std::any(res);
    }

    virtual std::any visitNot_test(Python3Parser::Not_testContext *ctx) override {
        if (ctx->NOT()) {
            Value v = toValue(visit(ctx->not_test()));
            return std::any(Value::makeBool(!v.toBool()));
        }
        return visit(ctx->comparison());
    }

    virtual std::any visitComparison(Python3Parser::ComparisonContext *ctx) override {
        auto exprs = ctx->arith_expr();
        if (exprs.size() == 1) return visit(exprs[0]);
        auto ops = ctx->comp_op();
        // chained: evaluate left-to-right, each value evaluated at most once
        std::vector<Value> vals;
        vals.reserve(exprs.size());
        vals.push_back(toValue(visit(exprs[0])));
        bool overall = true;
        for (size_t i = 0; i < ops.size(); i++) {
            Value rhs = toValue(visit(exprs[i + 1]));
            Value lhs = vals.back();
            std::string op = ops[i]->getText();
            bool res;
            if (op == "==" || op == "!=") {
                bool eq = valuesEqual(lhs, rhs);
                res = (op == "==") ? eq : !eq;
            } else {
                int c = cmpValues(lhs, rhs);
                if (c == -2) { res = false; }
                else {
                    if (op == "<") res = c < 0;
                    else if (op == ">") res = c > 0;
                    else if (op == "<=") res = c <= 0;
                    else if (op == ">=") res = c >= 0;
                    else res = false;
                }
            }
            if (!res) { overall = false; break; }
            vals.push_back(rhs);
        }
        return std::any(Value::makeBool(overall));
    }

    virtual std::any visitArith_expr(Python3Parser::Arith_exprContext *ctx) override {
        auto terms = ctx->term();
        Value res = toValue(visit(terms[0]));
        auto ops = ctx->addorsub_op();
        for (size_t i = 0; i < ops.size(); i++) {
            Value rhs = toValue(visit(terms[i + 1]));
            std::string op = ops[i]->getText();
            if (op == "+") res = numAdd(res, rhs);
            else res = numSub(res, rhs);
        }
        return std::any(res);
    }

    virtual std::any visitTerm(Python3Parser::TermContext *ctx) override {
        auto facs = ctx->factor();
        Value res = toValue(visit(facs[0]));
        auto ops = ctx->muldivmod_op();
        for (size_t i = 0; i < ops.size(); i++) {
            Value rhs = toValue(visit(facs[i + 1]));
            std::string op = ops[i]->getText();
            if (op == "*") res = numMul(res, rhs);
            else if (op == "/") res = numDivTrue(res, rhs);
            else if (op == "//") res = numFloorDiv(res, rhs);
            else res = numMod(res, rhs);
        }
        return std::any(res);
    }

    virtual std::any visitFactor(Python3Parser::FactorContext *ctx) override {
        if (ctx->factor()) {
            Value v = toValue(visit(ctx->factor()));
            if (ctx->MINUS()) {
                if (v.t == VType::FLOAT) return std::any(Value::makeFloat(-v.f));
                BigInt bi = v.toInt();
                if (!bi.isZero()) bi.sign = -bi.sign;
                return std::any(Value::makeInt(bi));
            }
            // +
            if (v.t == VType::FLOAT) return std::any(v);
            return std::any(Value::makeInt(v.toInt()));
        }
        return visit(ctx->atom_expr());
    }

    virtual std::any visitAtom_expr(Python3Parser::Atom_exprContext *ctx) override {
        auto *atom = ctx->atom();
        auto *trailer = ctx->trailer();
        if (!trailer) return visit(atom);
        // function call: atom must be NAME
        std::string name = atom->getText();
        // collect args
        std::vector<Value> posArgs;
        std::vector<std::pair<std::string, Value>> kwArgs;
        if (trailer->arglist()) {
            auto *al = trailer->arglist();
            for (auto *arg : al->argument()) {
                auto tests = arg->test();
                if (arg->ASSIGN()) {
                    // keyword: first test is NAME expression (atom NAME)
                    std::string kn = tests[0]->getText();
                    Value v = toValue(visit(tests[1]));
                    kwArgs.emplace_back(kn, v);
                } else {
                    posArgs.push_back(toValue(visit(tests[0])));
                }
            }
        }
        return std::any(callFunction(name, posArgs, kwArgs));
    }

    Value callFunction(const std::string &name,
                       const std::vector<Value> &pos,
                       const std::vector<std::pair<std::string, Value>> &kw) {
        // Built-ins
        if (name == "print") {
            for (size_t i = 0; i < pos.size(); i++) {
                if (i) std::cout << ' ';
                std::cout << pos[i].toStr();
            }
            std::cout << '\n';
            return Value::makeNone();
        }
        if (name == "int") {
            if (pos.size() == 1) return Value::makeInt(pos[0].toInt());
            return Value::makeInt(0LL);
        }
        if (name == "float") {
            if (pos.size() == 1) return Value::makeFloat(pos[0].toFloat());
            return Value::makeFloat(0.0);
        }
        if (name == "str") {
            if (pos.size() == 1) return Value::makeStr(pos[0].toStr());
            return Value::makeStr("");
        }
        if (name == "bool") {
            if (pos.size() == 1) return Value::makeBool(pos[0].toBool());
            return Value::makeBool(false);
        }
        // user function
        auto it = funcs.find(name);
        if (it == funcs.end()) return Value::makeNone();
        const FuncDef &fd = it->second;
        // bind parameters
        std::unordered_map<std::string, Value> local;
        std::vector<bool> bound(fd.params.size(), false);
        for (size_t i = 0; i < pos.size() && i < fd.params.size(); i++) {
            local[fd.params[i]] = pos[i];
            bound[i] = true;
        }
        for (auto &kv : kw) {
            for (size_t i = 0; i < fd.params.size(); i++) {
                if (fd.params[i] == kv.first) { local[fd.params[i]] = kv.second; bound[i] = true; break; }
            }
        }
        for (size_t i = 0; i < fd.params.size(); i++) {
            if (!bound[i] && fd.hasDefault[i]) local[fd.params[i]] = fd.defaults[i];
        }
        scopes.push_back(std::move(local));
        Value ret = Value::makeNone();
        auto r = visit(fd.body);
        if (r.has_value() && r.type() == typeid(ReturnSig)) {
            ret = std::any_cast<ReturnSig>(r).v;
        }
        scopes.pop_back();
        return ret;
    }

    virtual std::any visitAtom(Python3Parser::AtomContext *ctx) override {
        if (ctx->NAME()) {
            std::string n = ctx->NAME()->getText();
            Value *p = lookup(n);
            if (p) return std::any(*p);
            return std::any(Value::makeNone());
        }
        if (ctx->NUMBER()) {
            std::string s = ctx->NUMBER()->getText();
            // float if contains dot
            if (s.find('.') != std::string::npos) {
                return std::any(Value::makeFloat(std::stod(s)));
            }
            return std::any(Value::makeInt(BigInt(s)));
        }
        if (ctx->NONE()) return std::any(Value::makeNone());
        if (ctx->TRUE()) return std::any(Value::makeBool(true));
        if (ctx->FALSE()) return std::any(Value::makeBool(false));
        if (ctx->OPEN_PAREN()) return visit(ctx->test());
        if (ctx->format_string()) return visit(ctx->format_string());
        // STRING(s) - possibly concatenated
        auto strs = ctx->STRING();
        std::string res;
        for (auto *s : strs) {
            std::string raw = s->getText();
            // strip surrounding quotes
            if (raw.size() >= 2 && (raw.front() == '"' || raw.front() == '\'')) {
                raw = raw.substr(1, raw.size() - 2);
            }
            res += processEscapes(raw);
        }
        return std::any(Value::makeStr(res));
    }

    virtual std::any visitFormat_string(Python3Parser::Format_stringContext *ctx) override {
        // Iterate children in order: FORMAT_STRING_LITERAL tokens and { testlist } parts
        std::string out;
        auto children = ctx->children;
        for (auto *ch : children) {
            if (auto *term = dynamic_cast<antlr4::tree::TerminalNode *>(ch)) {
                auto sym = term->getSymbol();
                if (!sym) continue;
                size_t type = sym->getType();
                if (type == Python3Parser::FORMAT_STRING_LITERAL) {
                    std::string t = term->getText();
                    // replace {{ and }} first, then process backslash escapes
                    std::string u;
                    for (size_t i = 0; i < t.size(); i++) {
                        if (i + 1 < t.size() && t[i] == '{' && t[i+1] == '{') { u += '{'; i++; }
                        else if (i + 1 < t.size() && t[i] == '}' && t[i+1] == '}') { u += '}'; i++; }
                        else u += t[i];
                    }
                    out += processEscapes(u);
                }
            } else if (auto *tl = dynamic_cast<Python3Parser::TestlistContext *>(ch)) {
                // evaluate
                auto tests = tl->test();
                // expression(s) in {}; per spec single expression expected
                Value v;
                if (tests.size() == 1) v = toValue(visit(tests[0]));
                else {
                    std::vector<Value> t;
                    for (auto *e : tests) t.push_back(toValue(visit(e)));
                    v = Value::makeTuple(std::move(t));
                }
                out += v.toStr();
            }
        }
        return std::any(Value::makeStr(out));
    }

    virtual std::any visitTestlist(Python3Parser::TestlistContext *ctx) override {
        auto tests = ctx->test();
        auto commas = ctx->COMMA();
        // Trailing comma with single item = 1-tuple
        bool trailing = commas.size() >= tests.size() && tests.size() == 1;
        if (tests.size() == 1 && !trailing) return visit(tests[0]);
        std::vector<Value> t;
        for (auto *e : tests) t.push_back(toValue(visit(e)));
        return std::any(Value::makeTuple(std::move(t)));
    }
};

#endif
