#pragma once

#include <cassert>
#include <cstddef>
#include <cstdint>


namespace jac::cfg {


enum class Tag {
    Int,
    Float64,
    Bool,
    Undefined,
    Null,
    String,
    Object,
    Symbol,
    BigInt,
    Exception,
    Uninitialized,
    Closure,
    Other,
};


enum class Opcode {
#define JAC_CFG_OP(name, ...) name,
#include "instructions.def"
#undef JAC_CFG_OP
};


inline constexpr size_t OPCODE_COUNT = 0
#define JAC_CFG_OP(...) + 1
#include "instructions.def"
#undef JAC_CFG_OP
;


}  // namespace jac::cfg
