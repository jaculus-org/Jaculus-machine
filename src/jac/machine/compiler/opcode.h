#pragma once

#include <cassert>
#include <cstddef>
#include <cstdint>
#include "enum.h"


namespace jac::cfg {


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
