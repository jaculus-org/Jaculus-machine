#pragma once

#include <array>
#include <string_view>

#include "opcode.h"


namespace jac::cfg {


template<typename Backend>
inline constexpr auto primitiveHandlers = std::to_array<typename Backend::Handler>({
#define JAC_CFG_OP(name, args, results, body, primitive)                      \
    []() constexpr -> typename Backend::Handler {                             \
        if constexpr (std::string_view{#primitive} == "None") return nullptr; \
        else return &Backend::primitive;                                      \
    }(),
#include "instructions.def"
#undef JAC_CFG_OP
});


template<typename Backend>
constexpr typename Backend::Handler primitiveHandler(Opcode op) {
    return primitiveHandlers<Backend>[static_cast<size_t>(op)];
}


}  // namespace jac::cfg
