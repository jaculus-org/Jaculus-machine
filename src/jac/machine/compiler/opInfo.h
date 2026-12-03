#pragma once

#include <array>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <stdexcept>
#include <string_view>

#include "opcode.h"


namespace jac::cfg {


inline constexpr uint8_t VARIADIC = 0xFF;


struct OpInfo {
    std::string_view name;
    uint8_t argCount;
    uint8_t resCount;
};


namespace detail {


inline constexpr auto OP_INFO = std::to_array<OpInfo>({
#define JAC_CFG_OP(name, args, results, body, primitive) \
    {#name, args, results},
#include "instructions.def"
#undef JAC_CFG_OP
});


static_assert(OP_INFO.size() == OPCODE_COUNT);


}  // namespace detail


inline constexpr const OpInfo& opInfo(Opcode op) {
    auto index = static_cast<size_t>(op);
    if (index >= detail::OP_INFO.size()) {
        throw std::out_of_range("Invalid cfg opcode");
    }
    return detail::OP_INFO[index];
}


inline constexpr std::optional<Opcode> findOpcode(std::string_view name) {
    for (size_t i = 0; i < detail::OP_INFO.size(); ++i) {
        if (detail::OP_INFO[i].name == name) {
            return static_cast<Opcode>(i);
        }
    }
    return std::nullopt;
}


}  // namespace jac::cfg
