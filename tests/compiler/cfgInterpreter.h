#pragma once

#include "jac/machine/context.h"
#include <cassert>
#include <cmath>
#include <cstdint>
#include <cstdlib>
#include <deque>
#include <iostream>
#include <map>
#include <memory>
#include <optional>
#include <span>
#include <string>
#include <type_traits>
#include <utility>
#include <variant>
#include <vector>

#include <quickjs.h>

#include <jac/machine/compiler/quickjsOps.h>
#include <jac/machine/compiler/qjsAtoms.h>
#include <jac/machine/compiler/cfg.h>
#include <jac/machine/compiler/opBodies.h>
#include <jac/machine/compiler/opBindings.h>
#include <jac/machine/functionFactory.h>
#include <jac/util.h>


namespace jac::cfg::interp {

#ifdef JAC_CFG_INTERP_TRACE
inline constexpr bool traceEnabled = JAC_CFG_INTERP_TRACE != 0;
#else
inline constexpr bool traceEnabled = false;
#endif


struct Slot;


struct Code {
    cfg::Function* code;
    std::shared_ptr<cfg::Function> root;
};


struct Closure {
    Code code;
    std::vector<Slot> capturedVars;
};


constexpr Tag mapNormalizedQuickJsTag(int normalizedTag) {
    switch (normalizedTag) {
        case JS_TAG_INT: return Tag::Int;
        case JS_TAG_FLOAT64: return Tag::Float64;
        case JS_TAG_BOOL: return Tag::Bool;
        case JS_TAG_UNDEFINED: return Tag::Undefined;
        case JS_TAG_NULL: return Tag::Null;
        case JS_TAG_STRING:
        case JS_TAG_STRING_ROPE: return Tag::String;
        case JS_TAG_OBJECT: return Tag::Object;
        case JS_TAG_SYMBOL: return Tag::Symbol;
        case JS_TAG_BIG_INT:
        case JS_TAG_SHORT_BIG_INT: return Tag::BigInt;
        case JS_TAG_EXCEPTION: return Tag::Exception;
        case JS_TAG_UNINITIALIZED: return Tag::Uninitialized;
        default: return Tag::Other;
    }
}


struct Value {
    using Content = std::variant<JSValue, Closure>;

    Content val;

    template<typename T>
        requires std::is_constructible_v<Content, T&&>
    explicit Value(T&& val_) : val(std::forward<T>(val_)) {}

    void free(JSContext* ctx) {
        if (std::holds_alternative<JSValue>(val)) {
            JS_FreeValue(ctx, std::get<JSValue>(val));
        }
    }

    Value dup(JSContext* ctx) const {
        if (std::holds_alternative<JSValue>(val)) {
            return Value(JS_DupValue(ctx, std::get<JSValue>(val)));
        }
        return *this;
    }

    JSValue toJSValue(JSContext* ctx) const;
};


inline Tag getTag(const Value& value) {
    if (std::holds_alternative<JSValue>(value.val)) {
        return mapNormalizedQuickJsTag(JS_VALUE_GET_NORM_TAG(std::get<JSValue>(value.val)));
    }
    return Tag::Closure;
}


struct SlotCell {
    virtual ~SlotCell() = default;
    virtual Value load() = 0;
    virtual void store(Value newVal) = 0;
    virtual bool isGlobal() const { return false; }

    bool isConst() const { return _isConst; }
    bool isInitialized() const { return _initialized; }
    void markInitialized() { _initialized = true; }

protected:
    bool _isConst = false;
    bool _initialized = false;
};


struct LocalSlotCell : public SlotCell {
    JSContext* ctx;
    Value val;

    LocalSlotCell(JSContext* ctx_, Value val_, bool isConst_ = false) : ctx(ctx_), val(std::move(val_)) { _isConst = isConst_; }
    ~LocalSlotCell() override { val.free(ctx); }

    Value load() override {
        if (std::holds_alternative<JSValue>(val.val)
            && JS_IsUninitialized(std::get<JSValue>(val.val))) {
            JS_ThrowReferenceError(ctx, "Cannot access uninitialized variable");
            return Value(JS_EXCEPTION);
        }
        return val.dup(ctx);
    }

    void store(Value newVal) override {
        val.free(ctx);
        val = std::move(newVal);
    }

    LocalSlotCell(const LocalSlotCell&) = delete;
    LocalSlotCell& operator=(const LocalSlotCell&) = delete;
    LocalSlotCell(LocalSlotCell&& other) = delete;
    LocalSlotCell& operator=(LocalSlotCell&& other) = delete;
};


struct GlobalSlotCell : public SlotCell {
    JSContext* ctx;
    std::string name;

    GlobalSlotCell(JSContext* ctx_, std::string name_, bool isConst_ = false) : ctx(ctx_), name(std::move(name_)) { _isConst = isConst_; }

    bool isGlobal() const override { return true; }

    Value load() override {
        JSValue globalObj = JS_GetGlobalObject(ctx);
        JSAtom atom = JS_NewAtom(ctx, name.c_str());
        int has = JS_HasProperty(ctx, globalObj, atom);
        JS_FreeAtom(ctx, atom);
        if (has <= 0) {
            JS_FreeValue(ctx, globalObj);
            if (has < 0) {
                assert(false && "Exception during global variable has-check");
            }
            JS_ThrowReferenceError(ctx, "%s is not defined", name.c_str());
            return Value(JS_EXCEPTION);
        }
        JSValue prop = JS_GetPropertyStr(ctx, globalObj, name.c_str());
        JS_FreeValue(ctx, globalObj);
        if (JS_IsException(prop)) {
            assert(false && "Exception during global variable load");
        }
        return Value(prop);
    }

    void store(Value newVal) override {
        JSValue globalObj = JS_GetGlobalObject(ctx);
        if (!std::holds_alternative<JSValue>(newVal.val)) {
            JS_FreeValue(ctx, globalObj);
            assert(false && "Global variables can only store JS values");
        }

        JSValue value = std::get<JSValue>(newVal.val);
        if (JS_SetPropertyStr(ctx, globalObj, name.c_str(), value) < 0) {
            JS_FreeValue(ctx, value);
            JS_FreeValue(ctx, globalObj);
            assert(false && "Exception during global variable store: ");
        }
        JS_FreeValue(ctx, globalObj);
    }
};


struct Slot {
    std::shared_ptr<SlotCell> val;

    Value load() {
        return val->load();
    }

    void store(Value newVal) {
        val->store(std::move(newVal));
    }

    static Slot make(JSContext* ctx, Value val, bool isConst = false) {
        return Slot{ std::make_shared<LocalSlotCell>(ctx, std::move(val), isConst) };
    }

    static Slot makeGlobal(JSContext* ctx, std::string name, bool isConst = false) {
        return Slot{ std::make_shared<GlobalSlotCell>(ctx, std::move(name), isConst) };
    }
};


struct Unset {};
struct Used {};


struct RawValue {
    std::variant<int32_t, double, bool, EnumValue, Code> v;

    explicit RawValue(auto value) : v(std::move(value)) {}
};


struct RegContent {
    using Content = std::variant<Unset, Used, Value, Slot, RawValue>;

    Content content;

    Content takeContent() {
        Content old = std::move(content);
        content = Used{};
        return old;
    }

    Slot getSlot() const {
        assert(std::holds_alternative<Slot>(content) && "Expected slot");
        return std::get<Slot>(content);
    }

    Value getValue() const {
        assert(std::holds_alternative<Value>(content) && "Expected value");
        return std::get<Value>(content);
    }

    Value takeValue() {
        assert(std::holds_alternative<Value>(content) && "Expected value");
        Value value = std::move(std::get<Value>(content));
        content = Used{};
        return value;
    }

    JSValue takeJSValue(JSContext* ctx) {
        return takeValue().toJSValue(ctx);
    }

    const RawValue& getRaw() const {
        assert(std::holds_alternative<RawValue>(content) && "Expected raw value");
        return std::get<RawValue>(content);
    }

    template<typename T>
    bool isRawType() const {
        return isRaw() && std::holds_alternative<T>(getRaw().v);
    }

    template<typename T>
    const T& getRawAs() const {
        assert(isRawType<T>() && "Unexpected raw value kind");
        return std::get<T>(getRaw().v);
    }

    bool isUnset() const { return std::holds_alternative<Unset>(content); }
    bool isUsed() const { return std::holds_alternative<Used>(content); }
    bool isSlot() const { return std::holds_alternative<Slot>(content); }
    bool isValue() const { return std::holds_alternative<Value>(content); }
    bool isRaw() const { return std::holds_alternative<RawValue>(content); }

    bool isI32() const { return isRawType<int32_t>(); }
    bool isF64() const { return isRawType<double>(); }
    bool isBool() const { return isRawType<bool>(); }
    bool isEnum() const { return isRawType<EnumValue>(); }

    const int32_t& getI32() const { return getRawAs<int32_t>(); }
    const double& getF64() const { return getRawAs<double>(); }
    const bool& getBool() const { return getRawAs<bool>(); }
    const EnumValue& getEnum() const { return getRawAs<EnumValue>(); }
};


enum class RunState {
    Runnable,
    Suspended,
    Finished,
};


inline void freeRegContent(JSContext* ctx, const RegContent& content) {
    if (content.isValue()) {
        content.getValue().free(ctx);
    }
}


inline void freeOperands(JSContext* ctx, std::vector<RegContent>& operands) {
    for (auto& operand : operands) {
        freeRegContent(ctx, operand);
    }
    operands.clear();
}


struct Operands {
    std::vector<RegContent> v;

    Operands() = default;
    explicit Operands(std::vector<RegContent> v_) : v(std::move(v_)) {}
    Operands(Operands&& other) noexcept : v(std::move(other.v)) { other.v.clear(); }
    Operands& operator=(Operands&& other) noexcept {
        v = std::move(other.v);
        other.v.clear();
        return *this;
    }
    Operands(const Operands&) = delete;
    Operands& operator=(const Operands&) = delete;
    ~Operands() { assert(v.empty() && "Operands dropped unconsumed"); }

    std::vector<RegContent> take() { return std::move(v); }
};


using Callee = std::variant<const Function*, Closure>;


struct Exited {
    Operands args;
};


struct Awaiting {
    JSValue awaitable;

    explicit Awaiting(JSValue awaitable_) : awaitable(awaitable_) {}
    Awaiting(Awaiting&& other) noexcept : awaitable(other.awaitable) { other.awaitable = JS_UNDEFINED; }
    Awaiting& operator=(Awaiting&& other) noexcept {
        awaitable = other.awaitable;
        other.awaitable = JS_UNDEFINED;
        return *this;
    }
    Awaiting(const Awaiting&) = delete;
    Awaiting& operator=(const Awaiting&) = delete;
    ~Awaiting() { assert(JS_IsUndefined(awaitable) && "Awaitable dropped unconsumed"); }

    JSValue take() {
        JSValue value = awaitable;
        awaitable = JS_UNDEFINED;
        return value;
    }
};


struct Calls {
    Callee callee;
    Operands args;
};


using ExecResult = std::variant<Exited, Awaiting, Calls>;


struct Frame {
    JSContext* ctx;
    std::shared_ptr<Function> root;  // keeps func's constant pool alive
    const Function& func;

    BasicBlockPtr block;
    size_t pc = 0;
    std::map<int, RegContent> regs;
    RunState state = RunState::Runnable;

    Frame(JSContext* ctx_, std::shared_ptr<Function> root_, const Function& func_) : ctx(ctx_), root(std::move(root_)), func(func_), block(func_.entry) {}

    ~Frame() {
#ifndef NDEBUG
        if (state == RunState::Finished) {
            for (const auto& [_, content] : regs) {
                assert((content.isUnset() || content.isUsed()) && "Finished frame left a register unconsumed");
            }
        }
#endif
        for (const auto& [_, content] : regs) {
            freeRegContent(ctx, content);
        }
    }

    Frame(const Frame&) = delete;
    Frame& operator=(const Frame&) = delete;
    Frame(Frame&&) = delete;
    Frame& operator=(Frame&&) = delete;

    RegContent getReg(const Reg& reg) {
        assert(reg.id() != 0 && "Use of register 0 (invalid)");
        auto it = regs.find(reg.id());
        assert(it != regs.end() && "Reading uninitialized register");
        assert(!it->second.isUnset() && "Reading uninitialized register");
        assert(!it->second.isUsed() && "Double use of register");
        return RegContent{ it->second.takeContent() };
    }

    void setReg(const Reg& reg, RegContent cont) {
        assert(reg.id() != 0 && "Use of register 0 (invalid)");
        assert((!regs.contains(reg.id()) || regs.at(reg.id()).isUnset() || regs.at(reg.id()).isUsed()) && "Double assignment of register");
        regs[reg.id()] = std::move(cont);
    }

    RegContent getPoolConst(int index) {
        assert(index >= 0 && static_cast<size_t>(index) < func.constPool.size());
        return std::visit([&](const auto& value) -> RegContent {
            if constexpr (std::is_same_v<std::decay_t<decltype(value)>, std::unique_ptr<Function>>) {
                return RegContent{ RawValue{ Code{ value.get(), root } } };
            }
            assert(false && "Invalid constant type in pool");
            return RegContent{ Used{} };
        }, func.constPool[index].value);
    }
};


inline void printState(const Frame& frame) {
    std::cout << "  Register state:\n";

    auto valStr = [](const Value& value) -> std::string {
        if (std::holds_alternative<JSValue>(value.val)) {
            return "<js-value tag=" + std::to_string(JS_VALUE_GET_NORM_TAG(std::get<JSValue>(value.val))) + ">";
        }
        return "<closure>";
    };

    auto rawStr = [&](const RawValue& raw) -> std::string {
        return std::visit([&](const auto& value) -> std::string {
            using T = std::decay_t<decltype(value)>;
            if constexpr (std::is_same_v<T, int32_t>) {
                return "i32:" + std::to_string(value);
            }
            else if constexpr (std::is_same_v<T, double>) {
                return "f64:" + std::to_string(value);
            }
            else if constexpr (std::is_same_v<T, bool>) {
                return std::string("bool:") + (value ? "true" : "false");
            }
            else if constexpr (std::is_same_v<T, EnumValue>) {
                return std::string(enumInfo(value.domain).name) + "." + std::string(enumMemberName(value));
            }
            else if constexpr (std::is_same_v<T, Code>) {
                return "<code>";
            }
        }, raw.v);
    };

    for (const auto& [id, content] : frame.regs) {
        std::cout << "    _" << id << ": " << std::flush;
        if (content.isUnset()) {
            std::cout << "Unset" << std::endl;
        }
        else if (content.isUsed()) {
            std::cout << "Used" << std::endl;
        }
        else if (content.isValue()) {
            std::cout << "Value(" << std::flush << valStr(content.getValue()) << ")" << std::endl;
        }
        else if (content.isSlot()) {
            auto slot = content.getSlot();
            std::cout << "Slot(" << (slot.val->isGlobal() ? "global" : "local") << ", " << slot.val.get() << ")" << std::endl;
        }
        else if (content.isRaw()) {
            std::cout << "Raw(" << rawStr(content.getRaw()) << ")" << std::endl;
        }
    }
}


inline void evalConstInit(Frame& f, const ConstInit& init) {
    JSContext* ctx = f.ctx;
    RegContent content = std::visit(overloaded{
        [&](int32_t value) -> RegContent { return RegContent{ Value(JS_NewInt32(ctx, value)) }; },
        [&](double value) -> RegContent { return RegContent{ Value(JS_NewFloat64(ctx, value)) }; },
        [&](bool value) -> RegContent { return RegContent{ Value(JS_NewBool(ctx, value)) }; },
        [&](const std::string& value) -> RegContent { return RegContent{ Value(JS_NewString(ctx, value.c_str())) }; },
        [&](PoolConst value) -> RegContent { return f.getPoolConst(value.id); },
        [](RawI32Const value) -> RegContent { return RegContent{ RawValue{ value.v } }; },
        [](RawF64Const value) -> RegContent { return RegContent{ RawValue{ value.v } }; },
        [](RawBoolConst value) -> RegContent { return RegContent{ RawValue{ value.v } }; },
        [](EnumValue value) -> RegContent {
            return RegContent{ RawValue{ value } };
        },
        [&](WellKnownSymbol symbol) -> RegContent {
            return RegContent{ Value(JS_AtomToValue(ctx, quickjs_atoms::wellKnownSymbolAtom(symbol))) };
        },
    }, init.value);
    f.setReg(init.reg, std::move(content));
}


inline void moveRegs(Frame& f, const std::vector<Reg>& from, const std::vector<Reg>& to) {
    assert(from.size() == to.size());
    for (size_t i = 0; i < from.size(); i++) {
        f.setReg(to[i], f.getReg(from[i]));
    }
}


struct PrimitiveBackend {
    using Handler = std::optional<ExecResult> (*)(Frame&, const Operation&, std::vector<RegContent>&, std::vector<RegContent>&);

    static std::optional<ExecResult> CreateLocal(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        JSValue isConstVal = args[0].takeJSValue(f.ctx);
        bool isConst = JS_ToBool(f.ctx, isConstVal);
        JS_FreeValue(f.ctx, isConstVal);
        res.emplace_back(Slot::make(f.ctx, Value(JS_UNINITIALIZED), isConst));
        return std::nullopt;
    }

    static std::optional<ExecResult> CreateUndefined(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        res.emplace_back(Value(JS_UNDEFINED));
        return std::nullopt;
    }

    static std::optional<ExecResult> BitNot(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        int32_t operand;
        JSValue operandVal = args[0].takeJSValue(f.ctx);
        int conversionResult = JS_ToInt32(f.ctx, &operand, operandVal);
        JS_FreeValue(f.ctx, operandVal);
        if (conversionResult) {
            JSValue exc = JS_GetException(f.ctx);
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(Value(exc));
            res.emplace_back(RawValue{ true });
        }
        else {
            res.emplace_back(Value(JS_NewInt32(f.ctx, ~operand)));
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(RawValue{ false });
        }
        return std::nullopt;
    }

    static std::optional<ExecResult> UnMinus(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        int32_t exception = 0;
        JSValue operand = args[0].takeJSValue(f.ctx);
        JSValue num = quickjs_ops::toNumber(f.ctx, operand, &exception);
        JS_FreeValue(f.ctx, operand);
        if (exception) {
            JSValue exc = JS_GetException(f.ctx);
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(Value(exc));
            res.emplace_back(RawValue{ true });
            return std::nullopt;
        }
        switch (JS_VALUE_GET_NORM_TAG(num)) {
            case JS_TAG_INT: res.emplace_back(Value(JS_NewInt32(f.ctx, -JS_VALUE_GET_INT(num)))); break;
            case JS_TAG_FLOAT64: res.emplace_back(Value(JS_NewFloat64(f.ctx, -JS_VALUE_GET_FLOAT64(num)))); break;
            default: assert(false && "Unexpected type after conversion to number"); break;
        }
        JS_FreeValue(f.ctx, num);
        res.emplace_back(Value(JS_UNDEFINED));
        res.emplace_back(RawValue{ false });
        return std::nullopt;
    }

    static std::optional<ExecResult> Load(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        auto slot = args[0].getSlot();
        Value val = slot.load();
        if (std::holds_alternative<JSValue>(val.val) && JS_IsException(std::get<JSValue>(val.val))) {
            JSValue exc = JS_GetException(f.ctx);
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(slot);
            res.emplace_back(Value(exc));
            res.emplace_back(RawValue{ true });
        }
        else {
            res.emplace_back(std::move(val));
            res.emplace_back(slot);
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(RawValue{ false });
        }
        return std::nullopt;
    }

    static std::optional<ExecResult> Dup(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        if (args[0].isSlot()) {
            auto slot = args[0].getSlot();
            res.emplace_back(slot);
            res.emplace_back(slot);
        }
        else if (args[0].isValue()) {
            auto value = args[0].takeValue();
            res.emplace_back(value);
            res.emplace_back(value.dup(f.ctx));
        }
        else {
            auto raw = args[0].getRaw();
            res.emplace_back(raw);
            res.emplace_back(std::move(raw));
        }
        return std::nullopt;
    }

    static std::optional<ExecResult> Kill(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        if (args[0].isValue()) {
            auto value = args[0].takeValue();
            value.free(f.ctx);
        }
        return std::nullopt;
    }

    static std::optional<ExecResult> CreateGlobalSlot(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        JSValue ident = args[0].takeJSValue(f.ctx);
        if (!JS_IsString(ident)) {
            assert(false && "Exception during CreateGlobalSlot (identifier is not a string)");
        }
        size_t len;
        const char* name = JS_ToCStringLen(f.ctx, &len, ident);
        if (name == nullptr) {
            assert(false && "Exception during CreateGlobalSlot (failed to convert identifier to C string)");
        }
        std::string nameStr(name, len);
        JS_FreeCString(f.ctx, name);
        JS_FreeValue(f.ctx, ident);

        JSValue kindVal = args[1].takeJSValue(f.ctx);
        int32_t kind = 0;
        JS_ToInt32(f.ctx, &kind, kindVal);
        JS_FreeValue(f.ctx, kindVal);
        bool isConst = (kind == 2);
        res.emplace_back(Slot::makeGlobal(f.ctx, nameStr, isConst));
        return std::nullopt;
    }

    static std::optional<ExecResult> GetGlobalRef(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        JSValue ident = args[0].takeJSValue(f.ctx);
        if (!JS_IsString(ident)) {
            assert(false && "Exception during GetGlobalRef (identifier is not a string)");
        }
        size_t len;
        const char* name = JS_ToCStringLen(f.ctx, &len, ident);
        if (name == nullptr) {
            assert(false && "Exception during GetGlobalRef (failed to convert identifier to C string)");
        }
        std::string nameStr(name, len);
        JS_FreeCString(f.ctx, name);
        JS_FreeValue(f.ctx, ident);
        res.emplace_back(Slot::makeGlobal(f.ctx, nameStr));
        return std::nullopt;
    }

    static std::optional<ExecResult> Div(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        int32_t exception = 0;
        JSValue lhs = args[0].takeJSValue(f.ctx);
        JSValue rhs = args[1].takeJSValue(f.ctx);
        JSValue result = quickjs_ops::div(f.ctx, lhs, rhs, &exception);
        JS_FreeValue(f.ctx, lhs);
        JS_FreeValue(f.ctx, rhs);
        if (exception) {
            JSValue exc = JS_GetException(f.ctx);
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(Value(exc));
            res.emplace_back(RawValue{ true });
        }
        else {
            res.emplace_back(Value(result));
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(RawValue{ false });
        }
        return std::nullopt;
    }

    static std::optional<ExecResult> Rem(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        int32_t exception = 0;
        JSValue lhs = args[0].takeJSValue(f.ctx);
        JSValue rhs = args[1].takeJSValue(f.ctx);
        JSValue result = quickjs_ops::rem(f.ctx, lhs, rhs, &exception);
        JS_FreeValue(f.ctx, lhs);
        JS_FreeValue(f.ctx, rhs);
        if (exception) {
            JSValue exc = JS_GetException(f.ctx);
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(Value(exc));
            res.emplace_back(RawValue{ true });
        }
        else {
            res.emplace_back(Value(result));
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(RawValue{ false });
        }
        return std::nullopt;
    }

    static std::optional<ExecResult> Pow(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        int32_t exception = 0;
        JSValue lhs = args[0].takeJSValue(f.ctx);
        JSValue rhs = args[1].takeJSValue(f.ctx);
        JSValue result = quickjs_ops::pow(f.ctx, lhs, rhs, &exception);
        JS_FreeValue(f.ctx, lhs);
        JS_FreeValue(f.ctx, rhs);
        if (exception) {
            JSValue exc = JS_GetException(f.ctx);
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(Value(exc));
            res.emplace_back(RawValue{ true });
        }
        else {
            res.emplace_back(Value(result));
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(RawValue{ false });
        }
        return std::nullopt;
    }

    static std::optional<ExecResult> Bitwise(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        int32_t lhs;
        int32_t rhs;
        JSValue lhsVal = args[0].takeJSValue(f.ctx);
        JSValue rhsVal = args[1].takeJSValue(f.ctx);
        int conversionResult = JS_ToInt32(f.ctx, &lhs, lhsVal);
        if (!conversionResult) {
            conversionResult = JS_ToInt32(f.ctx, &rhs, rhsVal);
        }
        JS_FreeValue(f.ctx, lhsVal);
        JS_FreeValue(f.ctx, rhsVal);
        if (conversionResult) {
            JSValue exc = JS_GetException(f.ctx);
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(Value(exc));
            res.emplace_back(RawValue{ true });
            return std::nullopt;
        }
        switch (op.op) {
            case Opcode::LShift: res.emplace_back(Value(JS_NewInt32(f.ctx, lhs << (static_cast<uint32_t>(rhs) % 32)))); break;
            case Opcode::RShift: res.emplace_back(Value(JS_NewInt32(f.ctx, lhs >> (static_cast<uint32_t>(rhs) % 32)))); break;
            case Opcode::URShift: res.emplace_back(Value(JS_NewUint32(f.ctx, static_cast<uint32_t>(lhs) >> (static_cast<uint32_t>(rhs) % 32)))); break;
            case Opcode::BitAnd: res.emplace_back(Value(JS_NewInt32(f.ctx, lhs & rhs))); break;
            case Opcode::BitOr: res.emplace_back(Value(JS_NewInt32(f.ctx, lhs | rhs))); break;
            case Opcode::BitXor: res.emplace_back(Value(JS_NewInt32(f.ctx, lhs ^ rhs))); break;
            default: assert(false); break;
        }
        res.emplace_back(Value(JS_UNDEFINED));
        res.emplace_back(RawValue{ false });
        return std::nullopt;
    }

    static std::optional<ExecResult> Eq(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        int32_t exception = 0;
        JSValue lhs = args[0].takeJSValue(f.ctx);
        JSValue rhs = args[1].takeJSValue(f.ctx);
        bool result = quickjs_ops::equal(f.ctx, lhs, rhs, &exception);
        JS_FreeValue(f.ctx, lhs);
        JS_FreeValue(f.ctx, rhs);
        if (exception) {
            JSValue exc = JS_GetException(f.ctx);
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(Value(exc));
            res.emplace_back(RawValue{ true });
        }
        else {
            res.emplace_back(Value(JS_NewBool(f.ctx, result)));
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(RawValue{ false });
        }
        return std::nullopt;
    }

    static std::optional<ExecResult> Neq(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        int32_t exception = 0;
        JSValue lhs = args[0].takeJSValue(f.ctx);
        JSValue rhs = args[1].takeJSValue(f.ctx);
        bool result = quickjs_ops::equal(f.ctx, lhs, rhs, &exception);
        JS_FreeValue(f.ctx, lhs);
        JS_FreeValue(f.ctx, rhs);
        if (exception) {
            JSValue exc = JS_GetException(f.ctx);
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(Value(exc));
            res.emplace_back(RawValue{ true });
        }
        else {
            res.emplace_back(Value(JS_NewBool(f.ctx, !result)));
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(RawValue{ false });
        }
        return std::nullopt;
    }

    static std::optional<ExecResult> BoolNot(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        JSValue operand = args[0].takeJSValue(f.ctx);
        res.emplace_back(Value(JS_NewBool(f.ctx, !JS_ToBool(f.ctx, operand))));
        JS_FreeValue(f.ctx, operand);
        return std::nullopt;
    }

    static std::optional<ExecResult> StrictEqual(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        int32_t exception = 0;
        JSValue lhs = args[0].takeJSValue(f.ctx);
        JSValue rhs = args[1].takeJSValue(f.ctx);
        bool result = quickjs_ops::strictEqual(f.ctx, lhs, rhs, &exception);
        JS_FreeValue(f.ctx, lhs);
        JS_FreeValue(f.ctx, rhs);
        res.emplace_back(Value(JS_NewBool(f.ctx, op.op == Opcode::StrictEq ? result : !result)));
        return std::nullopt;
    }

    static std::optional<ExecResult> Compare(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        int32_t exception = 0;
        JSValue lhs = args[0].takeJSValue(f.ctx);
        JSValue rhs = args[1].takeJSValue(f.ctx);
        bool result = false;
        switch (op.op) {
            case Opcode::Gt: result = quickjs_ops::greater(f.ctx, lhs, rhs, &exception); break;
            case Opcode::Gte: result = quickjs_ops::greaterEq(f.ctx, lhs, rhs, &exception); break;
            case Opcode::Lt: result = quickjs_ops::less(f.ctx, lhs, rhs, &exception); break;
            case Opcode::Lte: result = quickjs_ops::lessEq(f.ctx, lhs, rhs, &exception); break;
            default: assert(false); break;
        }
        JS_FreeValue(f.ctx, lhs);
        JS_FreeValue(f.ctx, rhs);
        if (exception) {
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(Value(JS_GetException(f.ctx)));
            res.emplace_back(RawValue{ true });
        }
        else {
            res.emplace_back(Value(JS_NewBool(f.ctx, result)));
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(RawValue{ false });
        }
        return std::nullopt;
    }

    static std::optional<ExecResult> GetMember(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        JSValue obj = args[0].takeJSValue(f.ctx);
        JSValue id = args[1].takeJSValue(f.ctx);
        JSAtom atom = JS_ValueToAtom(f.ctx, id);
        JSValue prop = JS_GetProperty(f.ctx, obj, atom);
        JS_FreeValue(f.ctx, obj);
        JS_FreeValue(f.ctx, id);
        JS_FreeAtom(f.ctx, atom);
        if (JS_IsException(prop)) {
            JSValue exc = JS_GetException(f.ctx);
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(Value(exc));
            res.emplace_back(RawValue{ true });
        }
        else {
            res.emplace_back(Value(prop));
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(RawValue{ false });
        }
        return std::nullopt;
    }

    static std::optional<ExecResult> Store(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        auto val = args[0].takeValue();
        auto slot = args[1].getSlot();
        if (slot.val->isConst() && slot.val->isInitialized()) {
            val.free(f.ctx);
            JS_ThrowTypeError(f.ctx, "assignment to constant variable");
            JSValue exc = JS_GetException(f.ctx);
            res.emplace_back(slot);
            res.emplace_back(Value(exc));
            res.emplace_back(RawValue{ true });
            return std::nullopt;
        }
        if (slot.val->isGlobal() && !std::holds_alternative<JSValue>(val.val)) {
            val = Value(val.toJSValue(f.ctx));
        }
        slot.store(val);
        slot.val->markInitialized();
        res.emplace_back(slot);
        res.emplace_back(Value(JS_UNDEFINED));
        res.emplace_back(RawValue{ false });
        return std::nullopt;
    }

    static std::optional<ExecResult> SetMember(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        JSValue obj = args[0].takeJSValue(f.ctx);
        JSValue id = args[1].takeJSValue(f.ctx);
        JSValue val = args[2].takeJSValue(f.ctx);
        JSAtom atom = JS_ValueToAtom(f.ctx, id);
        JS_FreeValue(f.ctx, id);
        JSValue exVal = JS_UNDEFINED;
        bool hadEx = false;
        if (JS_SetProperty(f.ctx, obj, atom, val) < 0) {
            exVal = JS_GetException(f.ctx);
            hadEx = true;
        }
        JS_FreeValue(f.ctx, obj);
        JS_FreeAtom(f.ctx, atom);
        res.emplace_back(Value(exVal));
        res.emplace_back(RawValue{ hadEx });
        return std::nullopt;
    }

    static std::optional<ExecResult> Call(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        assert(args[0].isValue() && "Call target must be value or closure");
        if (std::holds_alternative<Closure>(args[0].getValue().val)) {
            Closure closure = std::get<Closure>(args[0].takeValue().val);
            std::vector<RegContent> callArgs;
            for (size_t i = 1; i < args.size(); i++) {
                callArgs.push_back(RegContent{ args[i].takeContent() });
            }
            f.state = RunState::Suspended;
            return ExecResult{ Calls{
                Callee{ std::move(closure) },
                Operands{ std::move(callArgs) }
            }};
        }
        JSValue resVal = JS_UNDEFINED;
        JSValue exVal = JS_UNDEFINED;
        bool hadEx = false;
        JSValue jsFn = args[0].takeJSValue(f.ctx);
        std::vector<JSValue> callArgs;
        for (size_t i = 1; i < args.size(); i++) {
            callArgs.push_back(args[i].takeJSValue(f.ctx));
        }
        resVal = JS_Call(f.ctx, jsFn, JS_UNDEFINED, callArgs.size(), callArgs.data());
        JS_FreeValue(f.ctx, jsFn);
        if (JS_IsException(resVal)) {
            resVal = JS_UNDEFINED;
            exVal = JS_GetException(f.ctx);
            hadEx = true;
        }
        for (auto arg : callArgs) {
            JS_FreeValue(f.ctx, arg);
        }
        res.emplace_back(Value(resVal));
        res.emplace_back(Value(exVal));
        res.emplace_back(RawValue{ hadEx });
        return std::nullopt;
    }

    static std::optional<ExecResult> CallMethod(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        JSValue obj = args[0].takeJSValue(f.ctx);
        JSValue method = args[1].takeJSValue(f.ctx);
        JSValue resVal = JS_UNDEFINED;
        JSValue exVal = JS_UNDEFINED;
        bool hadEx = false;
        if (JS_IsException(method)) {
            resVal = JS_UNDEFINED;
            exVal = JS_GetException(f.ctx);
            hadEx = true;
        }
        else {
            std::vector<JSValue> callArgs;
            for (size_t i = 2; i < args.size(); i++) {
                callArgs.push_back(args[i].takeJSValue(f.ctx));
            }
            resVal = JS_Call(f.ctx, method, obj, callArgs.size(), callArgs.data());
            for (auto arg : callArgs) {
                JS_FreeValue(f.ctx, arg);
            }
            if (JS_IsException(resVal)) {
                resVal = JS_UNDEFINED;
                exVal = JS_GetException(f.ctx);
                hadEx = true;
            }
        }
        JS_FreeValue(f.ctx, obj);
        JS_FreeValue(f.ctx, method);
        res.emplace_back(Value(resVal));
        res.emplace_back(Value(exVal));
        res.emplace_back(RawValue{ hadEx });
        return std::nullopt;
    }

    static std::optional<ExecResult> Construct(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        JSValue ctor = args[0].takeJSValue(f.ctx);
        std::vector<JSValue> callArgs;
        for (size_t i = 1; i < args.size(); i++) {
            callArgs.push_back(args[i].takeJSValue(f.ctx));
        }
        JSValue resVal = JS_CallConstructor(f.ctx, ctor, callArgs.size(), callArgs.data());
        JSValue exVal = JS_UNDEFINED;
        bool hadEx = false;
        JS_FreeValue(f.ctx, ctor);
        for (auto arg : callArgs) {
            JS_FreeValue(f.ctx, arg);
        }
        if (JS_IsException(resVal)) {
            resVal = JS_UNDEFINED;
            exVal = JS_GetException(f.ctx);
            hadEx = true;
        }
        res.emplace_back(Value(resVal));
        res.emplace_back(Value(exVal));
        res.emplace_back(RawValue{ hadEx });
        return std::nullopt;
    }

    static std::optional<ExecResult> Await(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        assert(f.func.isAsync && "Await executed in non-async function");
        JSValue awaitable = args[0].takeJSValue(f.ctx);
        freeOperands(f.ctx, args);
        f.state = RunState::Suspended;
        return ExecResult{ Awaiting{ awaitable } };
    }

    static std::optional<ExecResult> MakeClosure(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        auto code = args[0].getRawAs<Code>();
        std::vector<Slot> capturedVars;
        for (size_t i = 1; i < args.size(); i++) {
            capturedVars.push_back(args[i].getSlot());
        }
        res.emplace_back(Value{ Closure{ code, std::move(capturedVars) } });
        return std::nullopt;
    }

    static std::optional<ExecResult> IsObject(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        const auto value = args[0].getValue();
        bool object = std::holds_alternative<Closure>(value.val) || JS_IsObject(std::get<JSValue>(value.val));
        res.emplace_back(args[0].takeContent());
        res.emplace_back(RawValue{ object });
        return std::nullopt;
    }

    static std::optional<ExecResult> IsCallable(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        const auto value = args[0].getValue();
        bool callable = std::holds_alternative<Closure>(value.val) || JS_IsFunction(f.ctx, std::get<JSValue>(value.val));
        res.emplace_back(args[0].takeContent());
        res.emplace_back(RawValue{ callable });
        return std::nullopt;
    }

    static std::optional<ExecResult> CreateError(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        const auto kind = static_cast<ErrorKind>(args[0].getEnum().member);
        JSValue message = args[1].takeJSValue(f.ctx);
        JSValue error = JS_UNDEFINED;
        switch (kind) {
            case ErrorKind::Error:
                error = JS_NewError(f.ctx);
                break;
            case ErrorKind::TypeError:
                JS_ThrowTypeError(f.ctx, "%s", "");
                error = JS_GetException(f.ctx);
                break;
            case ErrorKind::RangeError:
                JS_ThrowRangeError(f.ctx, "%s", "");
                error = JS_GetException(f.ctx);
                break;
            case ErrorKind::ReferenceError:
                JS_ThrowReferenceError(f.ctx, "%s", "");
                error = JS_GetException(f.ctx);
                break;
            case ErrorKind::SyntaxError:
                JS_ThrowSyntaxError(f.ctx, "%s", "");
                error = JS_GetException(f.ctx);
                break;
        }
        if (JS_IsException(error)) {
            JS_FreeValue(f.ctx, message);
            error = JS_GetException(f.ctx);
        }
        else if (JS_DefinePropertyValueStr(f.ctx, error, "message", message, JS_PROP_WRITABLE | JS_PROP_CONFIGURABLE) < 0) {
            JS_FreeValue(f.ctx, error);
            error = JS_GetException(f.ctx);
        }
        res.emplace_back(Value(error));
        return std::nullopt;
    }

    static std::optional<ExecResult> StringConcat(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        JSValue lhs = args[0].takeJSValue(f.ctx);
        JSValue rhs = args[1].takeJSValue(f.ctx);
        assert(JS_IsString(lhs) && JS_IsString(rhs) && "StringConcat requires string operands");
        int32_t exception = 0;
        JSValue result = quickjs_ops::stringConcat(f.ctx, lhs, rhs, &exception);
        JS_FreeValue(f.ctx, lhs);
        JS_FreeValue(f.ctx, rhs);
        if (exception) {
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(Value(JS_GetException(f.ctx)));
            res.emplace_back(RawValue{ true });
        }
        else {
            res.emplace_back(Value(result));
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(RawValue{ false });
        }
        return std::nullopt;
    }

    static std::optional<ExecResult> NumericToString(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        JSValue input = args[0].takeJSValue(f.ctx);
        assert((op.op == Opcode::NumberToString ? JS_IsNumber(input) : JS_IsBigInt(f.ctx, input)) && "NumericToString requires the matching numeric type");
        JSValue result = JS_ToString(f.ctx, input);
        JS_FreeValue(f.ctx, input);
        if (JS_IsException(result)) {
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(Value(JS_GetException(f.ctx)));
            res.emplace_back(RawValue{ true });
        }
        else {
            res.emplace_back(Value(result));
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(RawValue{ false });
        }
        return std::nullopt;
    }

    static std::optional<ExecResult> StringToNumber(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        JSValue input = args[0].takeJSValue(f.ctx);
        assert(JS_IsString(input) && "StringToNumber requires a string");
        double number;
        int failed = JS_ToFloat64(f.ctx, &number, input);
        JS_FreeValue(f.ctx, input);
        if (failed) {
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(Value(JS_GetException(f.ctx)));
            res.emplace_back(RawValue{ true });
        }
        else {
            res.emplace_back(Value(JS_NewFloat64(f.ctx, number)));
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(RawValue{ false });
        }
        return std::nullopt;
    }

    static std::optional<ExecResult> BigIntArithmetic(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        JSValue lhs = args[0].takeJSValue(f.ctx);
        JSValue rhs = args[1].takeJSValue(f.ctx);
        assert(JS_IsBigInt(f.ctx, lhs) && JS_IsBigInt(f.ctx, rhs) && "BigInt arithmetic requires BigInt operands");
        std::string_view source;
        switch (op.op) {
            case Opcode::BigIntAdd: source = "(a, b) => a + b"; break;
            case Opcode::BigIntSub: source = "(a, b) => a - b"; break;
            case Opcode::BigIntMul: source = "(a, b) => a * b"; break;
            default: std::abort();
        }
        JSValue function = JS_Eval(f.ctx, source.data(), source.size(), "<bigint_arithmetic>", JS_EVAL_TYPE_GLOBAL);
        JSValue result = function;
        if (!JS_IsException(function)) {
            JSValue operands[] = { lhs, rhs };
            result = JS_Call(f.ctx, function, JS_UNDEFINED, 2, operands);
            JS_FreeValue(f.ctx, function);
        }
        JS_FreeValue(f.ctx, lhs);
        JS_FreeValue(f.ctx, rhs);
        if (JS_IsException(result)) {
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(Value(JS_GetException(f.ctx)));
            res.emplace_back(RawValue{ true });
        }
        else {
            res.emplace_back(Value(result));
            res.emplace_back(Value(JS_UNDEFINED));
            res.emplace_back(RawValue{ false });
        }
        return std::nullopt;
    }

    static std::optional<ExecResult> GetTag(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        Tag tag = getTag(args[0].getValue());
        res.emplace_back(args[0].takeContent());
        res.emplace_back(RawValue{ tag });
        return std::nullopt;
    }

    static std::optional<ExecResult> EnumEq(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        if (!args[0].isEnum() || !args[1].isEnum()) {
            throw IRGenError("EnumEq requires enum operands");
        }
        auto lhs = args[0].getEnum();
        auto rhs = args[1].getEnum();
        if (lhs.domain != rhs.domain) {
            throw IRGenError("EnumEq requires operands from the same enum domain");
        }
        res.emplace_back(RawValue{ enumEqual(lhs, rhs) });
        return std::nullopt;
    }

    static std::optional<ExecResult> UnboxI32(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        JSValue operand = args[0].takeJSValue(f.ctx);
        assert(JS_VALUE_GET_NORM_TAG(operand) == JS_TAG_INT && "UnboxI32 requires value with runtime tag Int");
        int32_t payload = JS_VALUE_GET_INT(operand);
        JS_FreeValue(f.ctx, operand);
        res.emplace_back(RawValue{ payload });
        return std::nullopt;
    }

    static std::optional<ExecResult> UnboxF64(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        JSValue operand = args[0].takeJSValue(f.ctx);
        assert(JS_VALUE_GET_NORM_TAG(operand) == JS_TAG_FLOAT64 && "UnboxF64 requires value with runtime tag Float64");
        double payload = JS_VALUE_GET_FLOAT64(operand);
        JS_FreeValue(f.ctx, operand);
        res.emplace_back(RawValue{ payload });
        return std::nullopt;
    }

    static std::optional<ExecResult> BoxI32(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        int32_t payload = args[0].getI32();
        res.emplace_back(Value(JS_NewInt32(f.ctx, payload)));
        return std::nullopt;
    }

    static std::optional<ExecResult> BoxF64(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        double payload = args[0].getF64();
        res.emplace_back(Value(__JS_NewFloat64(f.ctx, payload)));
        return std::nullopt;
    }

    static std::optional<ExecResult> AddI32(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        int32_t lhs = args[0].getI32();
        int32_t rhs = args[1].getI32();
        int64_t r64 = static_cast<int64_t>(lhs) + static_cast<int64_t>(rhs);
        int32_t result = static_cast<int32_t>(r64);
        res.emplace_back(RawValue{ result });
        res.emplace_back(RawValue{ result != r64 });
        return std::nullopt;
    }

    static std::optional<ExecResult> SubI32(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        int32_t lhs = args[0].getI32();
        int32_t rhs = args[1].getI32();
        int64_t r64 = static_cast<int64_t>(lhs) - static_cast<int64_t>(rhs);
        int32_t result = static_cast<int32_t>(r64);
        res.emplace_back(RawValue{ result });
        res.emplace_back(RawValue{ result != r64 });
        return std::nullopt;
    }

    static std::optional<ExecResult> MulI32(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        int32_t lhs = args[0].getI32();
        int32_t rhs = args[1].getI32();
        int64_t r64 = static_cast<int64_t>(lhs) * static_cast<int64_t>(rhs);
        int32_t result = static_cast<int32_t>(r64);
        res.emplace_back(RawValue{ result });
        res.emplace_back(RawValue{ result != r64 || (r64 == 0 && (lhs | rhs) < 0) });
        return std::nullopt;
    }

    static std::optional<ExecResult> AddF64(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        double lhs = args[0].getF64();
        double rhs = args[1].getF64();
        res.emplace_back(RawValue{ lhs + rhs });
        return std::nullopt;
    }

    static std::optional<ExecResult> SubF64(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        double lhs = args[0].getF64();
        double rhs = args[1].getF64();
        res.emplace_back(RawValue{ lhs - rhs });
        return std::nullopt;
    }

    static std::optional<ExecResult> MulF64(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        double lhs = args[0].getF64();
        double rhs = args[1].getF64();
        res.emplace_back(RawValue{ lhs * rhs });
        return std::nullopt;
    }

    static std::optional<ExecResult> I32ToF64(Frame& f, const Operation& op, std::vector<RegContent>& args, std::vector<RegContent>& res) {
        int32_t payload = args[0].getI32();
        res.emplace_back(RawValue{ static_cast<double>(payload) });
        return std::nullopt;
    }
};


// nullopt to continue, value to pause execution
inline std::optional<ExecResult> evalOperation(Frame& f, const Operation& op) {
    std::vector<RegContent> args;
    for (const auto& arg : op.args) {
        args.push_back(f.getReg(arg));
    }

    if (const Function* body = opcodeBody(op.op)) {
        f.state = RunState::Suspended;
        return ExecResult{ Calls{ Callee{ body }, Operands{ std::move(args) } } };
    }

    std::vector<RegContent> res;
    auto handler = primitiveHandler<PrimitiveBackend>(op.op);
    if (!handler) {
        freeOperands(f.ctx, args);
        throw IRGenError("No CFG body or interpreter primitive for '" + std::string(opInfo(op.op).name) + "'");
    }
    if (auto pause = handler(f, op, args, res)) {
        return pause;
    }

    freeOperands(f.ctx, args);
    for (size_t i = 0; i < op.res.size(); i++) {
        f.setReg(op.res[i], std::move(res[i]));
    }
    return std::nullopt;
}


inline ExecResult execute(Frame& f) {
    assert(f.state == RunState::Runnable && "Executing a frame that is not runnable");
    while (true) {
        for (; f.pc < f.block->instructions.size(); f.pc++) {
            const auto& insn = f.block->instructions[f.pc];
            if constexpr (traceEnabled) {
                std::cout << "  Executing instruction " << f.pc << "\n";
                printState(f);
            }
            if (insn->isOperation()) {
                if (auto pause = evalOperation(f, insn->asOperation())) {
                    return std::move(*pause);
                }
            }
            else {
                evalConstInit(f, insn->asConstInit());
            }
        }
        if constexpr (traceEnabled) {
            std::cout << "  Terminator\n";
            printState(f);
        }
        const auto& terminator = f.block->terminator;
        switch (terminator.type) {
            case Terminator::Type::Jump:
                moveRegs(f, terminator.args, terminator.target->args);
                f.block = terminator.target;
                f.pc = 0;
                break;
            case Terminator::Type::Branch: {
                auto condContent = f.getReg(terminator.value);
                bool condition;
                if (condContent.isBool()) {
                    condition = condContent.getBool();
                }
                else {
                    assert(condContent.isValue() && "Branch condition must be a raw bool or a value");
                    JSValue condVal = condContent.takeValue().toJSValue(f.ctx);
                    condition = JS_ToBool(f.ctx, condVal);
                    JS_FreeValue(f.ctx, condVal);
                }
                BasicBlockPtr target = condition ? terminator.target : terminator.other;
                moveRegs(f, terminator.args, target->args);
                f.block = target;
                f.pc = 0;
            } break;
            case Terminator::Type::Exit: {
                std::vector<RegContent> out;
                out.reserve(terminator.args.size());
                for (const auto& arg : terminator.args) {
                    out.push_back(f.getReg(arg));
                }
                f.state = RunState::Finished;
                return ExecResult{ Exited{ Operands{ std::move(out) } } };
            }
            case Terminator::Type::None:
                assert(false && "Invalid terminator");
                break;
        }
    }
}


inline void deliverResults(Frame& f, std::vector<RegContent>& values) {
    assert(f.state == RunState::Suspended && "Delivering results to a running frame");
    const auto& op = f.block->instructions[f.pc]->asOperation();
    assert(values.size() == op.res.size() && "Result count must match the paused operation");
    for (size_t i = 0; i < values.size(); i++) {
        assert(!op.res[i].void_() && "Delivered result cannot target a void register");
        f.setReg(op.res[i], std::move(values[i]));
    }
    values.clear();
    f.pc++;
    f.state = RunState::Runnable;
}


inline void deliverAwait(Frame& f, JSValue value, bool rejected) {
    std::vector<RegContent> values;
    values.emplace_back(Value(rejected ? JS_UNDEFINED : value));
    values.emplace_back(Value(rejected ? value : JS_UNDEFINED));
    values.emplace_back(RawValue{ rejected });
    deliverResults(f, values);
}


inline JSValue startAsync(JSContext* ctx, const Function& func, std::shared_ptr<Function> root, std::vector<Value> argValues, std::span<const Slot> capturedVars);


struct Interp {
    JSContext* ctx;
    std::list<Frame> stack;

    explicit Interp(JSContext* ctx_) : ctx(ctx_) {}

    Frame& top() { return stack.back(); }

    void pushClosureFrame(const Function& func, std::shared_ptr<Function> root, std::vector<Value> argValues, std::span<const Slot> capturedVars) {
        assert(capturedVars.size() == func.closureCount);
        assert(func.entry->args.size() == func.argCount + func.closureCount);
        stack.emplace_back(ctx, std::move(root), func);
        Frame& f = stack.back();
        for (size_t i = 0; i < func.argCount; i++) {
            Value arg = i < argValues.size() ? std::move(argValues[i]) : Value(JS_UNDEFINED);
            f.setReg(func.entry->args[i], RegContent{ Slot::make(ctx, std::move(arg)) });
        }
        for (size_t i = func.argCount; i < argValues.size(); i++) {
            argValues[i].free(ctx);
        }
        for (size_t i = 0; i < capturedVars.size(); i++) {
            f.setReg(func.entry->args[func.argCount + i], RegContent{ capturedVars[i] });
        }
    }

    void pushBodyFrame(const Function& body, std::vector<RegContent> operands) {
        assert(body.entry && "Body must have an entry block");
        assert(operands.size() == body.entry->args.size() && "Body operand count must match its entry arity");
        stack.emplace_back(ctx, nullptr, body);
        Frame& f = stack.back();
        for (size_t i = 0; i < operands.size(); i++) {
            f.setReg(body.entry->args[i], std::move(operands[i]));
        }
    }

    void pushCallee(Calls& call) {
        if (auto* body = std::get_if<const Function*>(&call.callee)) {
            pushBodyFrame(**body, call.args.take());
            return;
        }

        const auto& closure = std::get<Closure>(call.callee);
        std::vector<RegContent> operands = call.args.take();
        std::vector<Value> argValues;
        argValues.reserve(operands.size());
        for (auto& operand : operands) {
            argValues.push_back(operand.takeValue());
        }

        const Function& func = *closure.code.code;
        if (!func.isAsync) {
            pushClosureFrame(func, closure.code.root, std::move(argValues), closure.capturedVars);
            return;
        }

        JSValue promise = startAsync(ctx, func, closure.code.root, std::move(argValues), closure.capturedVars);
        std::vector<RegContent> results;
        if (JS_IsException(promise)) {
            results.emplace_back(Value(JS_UNDEFINED));
            results.emplace_back(Value(JS_GetException(ctx)));
            results.emplace_back(RawValue{ true });
        }
        else {
            results.emplace_back(Value(promise));
            results.emplace_back(Value(JS_UNDEFINED));
            results.emplace_back(RawValue{ false });
        }
        deliverResults(stack.back(), results);
    }

    std::variant<Exited, Awaiting> run() {
        while (true) {
            ExecResult result = execute(stack.back());
            if (auto* exited = std::get_if<Exited>(&result)) {
                if (stack.size() == 1) {
                    return std::move(*exited);
                }
                std::vector<RegContent> out = exited->args.take();
                stack.pop_back();
                deliverResults(stack.back(), out);
            }
            else if (auto* awaiting = std::get_if<Awaiting>(&result)) {
                assert(stack.size() == 1 && "Await suspended a nested frame");
                return std::move(*awaiting);
            }
            else {
                pushCallee(std::get<Calls>(result));
            }
        }
    }
};


struct AwaitResult {
    JSValue value;
    bool rejected;
};


struct AsyncTask : std::enable_shared_from_this<AsyncTask> {
    Interp interp;
    JSValue resolve = JS_UNDEFINED;
    JSValue reject = JS_UNDEFINED;

    explicit AsyncTask(JSContext* ctx) : interp(ctx) {}

    ~AsyncTask() {
        JS_FreeValue(interp.ctx, resolve);
        JS_FreeValue(interp.ctx, reject);
    }

    void step(std::optional<AwaitResult> settled = std::nullopt) {
        while (true) {
            if (settled) {
                deliverAwait(interp.top(), settled->value, settled->rejected);
                settled.reset();
            }
            auto result = interp.run();
            if (auto* exited = std::get_if<Exited>(&result)) {
                settle(exited->args.take());
                return;
            }
            JSValue awaitable = std::get<Awaiting>(result).take();
            if (attachAwaitHandlers(awaitable)) {
                return;
            }
            settled = AwaitResult{ JS_GetException(interp.ctx), true };
        }
    }

    void settle(std::vector<RegContent> exitArgs) {
        JSContext* ctx = interp.ctx;
        assert(exitArgs.size() == 3 && "JS function Exit must carry (res, ex, hadEx)");
        bool hadException = exitArgs[2].getBool();
        JSValue value = exitArgs[hadException ? 1 : 0].takeValue().toJSValue(ctx);
        freeRegContent(ctx, exitArgs[hadException ? 0 : 1]);

        JSValue callback = JS_DupValue(ctx, hadException ? reject : resolve);
        JSValue result = JS_Call(ctx, callback, JS_UNDEFINED, 1, &value);
        JS_FreeValue(ctx, value);
        JS_FreeValue(ctx, callback);
        if (JS_IsException(result)) {
            JS_FreeValue(ctx, JS_GetException(ctx));
        }
        JS_FreeValue(ctx, result);
    }

    JSValue normalizeAwaitable(JSValue awaitable) {
        JSContext* ctx = interp.ctx;
        JSValue global = JS_GetGlobalObject(ctx);
        JSValue promiseCtor = JS_GetPropertyStr(ctx, global, "Promise");
        JS_FreeValue(ctx, global);
        JSValue resolveFn = JS_GetPropertyStr(ctx, promiseCtor, "resolve");
        JSValue normalized = JS_Call(ctx, resolveFn, promiseCtor, 1, &awaitable);
        JS_FreeValue(ctx, resolveFn);
        JS_FreeValue(ctx, promiseCtor);
        JS_FreeValue(ctx, awaitable);
        return normalized;
    }

    bool attachAwaitHandlers(JSValue awaitable) {
        JSContext* ctx = interp.ctx;
        JSValue normalized = normalizeAwaitable(awaitable);
        if (JS_IsException(normalized)) {
            return false;
        }
        FunctionFactory ff{ ContextRef(ctx) };
        auto self = shared_from_this();
        auto onFulfilled = ff.newFunction([self, ctx](ValueWeak settled) {
            self->step(AwaitResult{ JS_DupValue(ctx, settled.getVal()), false });
        });
        auto onRejected = ff.newFunction([self, ctx](ValueWeak rejected) {
            self->step(AwaitResult{ JS_DupValue(ctx, rejected.getVal()), true });
        });
        JSValue handlers[] = {
            JS_DupValue(ctx, onFulfilled.getVal()),
            JS_DupValue(ctx, onRejected.getVal())
        };
        JSValue thenFn = JS_GetPropertyStr(ctx, normalized, "then");
        JSValue result = JS_Call(ctx, thenFn, normalized, 2, handlers);
        JS_FreeValue(ctx, handlers[0]);
        JS_FreeValue(ctx, handlers[1]);
        JS_FreeValue(ctx, thenFn);
        JS_FreeValue(ctx, normalized);
        if (JS_IsException(result)) {
            JS_FreeValue(ctx, result);
            return false;
        }
        JS_FreeValue(ctx, result);
        return true;
    }
};


inline JSValue startAsync(JSContext* ctx, const Function& func, std::shared_ptr<Function> root,
                          std::vector<Value> argValues, std::span<const Slot> capturedVars) {
    auto [promise, resolve, reject] = jac::Promise::create(ContextRef(ctx));
    auto task = std::make_shared<AsyncTask>(ctx);
    task->interp.pushClosureFrame(func, std::move(root), std::move(argValues), capturedVars);
    task->resolve = resolve.loot().second;
    task->reject = reject.loot().second;
    task->step();
    return promise.loot().second;
}


inline std::vector<Value> dupArgs(JSContext* ctx, int argc, JSValueConst* argv) {
    std::vector<Value> values;
    for (int i = 0; i < argc; i++) {
        values.push_back(Value(JS_DupValue(ctx, argv[i])));
    }
    return values;
}


inline JSValue finishJs(JSContext* ctx, std::vector<RegContent> exitArgs) {
    assert(exitArgs.size() == 3 && "JS function Exit must carry (res, ex, hadEx)");
    bool hadException = exitArgs[2].getBool();
    JSValue value = exitArgs[hadException ? 1 : 0].takeValue().toJSValue(ctx);
    freeRegContent(ctx, exitArgs[hadException ? 0 : 1]);
    if (hadException) {
        JS_Throw(ctx, value);
        return JS_EXCEPTION;
    }
    return value;
}


inline JSValue runSync(JSContext* ctx, const Function& func, std::shared_ptr<Function> root,
                       JSValueConst thisVal, int argc, JSValueConst* argv, std::span<const Slot> capturedVars = {}) {
    Interp interp(ctx);
    interp.pushClosureFrame(func, std::move(root), dupArgs(ctx, argc, argv), capturedVars);
    auto result = interp.run();
    assert(std::holds_alternative<Exited>(result) && "Synchronous function suspended on await");
    return finishJs(ctx, std::get<Exited>(result).args.take());
}


inline JSValue runAsync(JSContext* ctx, const Function& func, std::shared_ptr<Function> root,
                        JSValueConst thisVal, int argc, JSValueConst* argv, std::span<const Slot> capturedVars = {}) {
    return startAsync(ctx, func, std::move(root), dupArgs(ctx, argc, argv), capturedVars);
}


struct ClosureWrapper {
    Closure c;

    jac::Value operator()(ContextRef ctx, ValueWeak thisVal, std::vector<ValueWeak> args) {
        std::vector<JSValue> jsArgs;
        jsArgs.reserve(args.size());
        for (ValueWeak& arg : args) {
            jsArgs.push_back(arg.getVal());
        }

        if (!c.code.code->isAsync) {
            JSValue res = runSync(ctx, *c.code.code, c.code.root, thisVal.getVal(), jsArgs.size(), jsArgs.data(), c.capturedVars);
            return jac::Value(ctx, res);
        }

        JSValue res = runAsync(ctx, *c.code.code, c.code.root, thisVal.getVal(), jsArgs.size(), jsArgs.data(), c.capturedVars);
        return jac::Value(ctx, res);
    }

    static JSValue mkJs(ContextRef ctx, Closure c) {
        ClosureWrapper w(std::move(c));
        jac::FunctionFactory ff(ctx);
        jac::Value v = ff.newFunctionThisVariadic(std::move(w));
        return v.loot().second;
    }
};


inline JSValue Value::toJSValue(JSContext* ctx) const {
    if (std::holds_alternative<JSValue>(val)) {
        return std::get<JSValue>(val);
    }
    return ClosureWrapper::mkJs(ctx, std::get<Closure>(val));
}


}  // namespace jac::cfg::interp
