#pragma once

#include <array>
#include <cstddef>
#include <optional>
#include <string_view>


namespace jac::cfg {


enum class WellKnownSymbol {
#define JAC_CFG_SYMBOL(name, property) name,
#include "wellKnownSymbols.def"
#undef JAC_CFG_SYMBOL
};


namespace detail {

inline constexpr auto WELL_KNOWN_SYMBOL_NAMES = std::to_array<std::string_view>({
#define JAC_CFG_SYMBOL(name, property) #property,
#include "wellKnownSymbols.def"
#undef JAC_CFG_SYMBOL
});

} // namespace detail

inline constexpr size_t WELL_KNOWN_SYMBOL_COUNT = detail::WELL_KNOWN_SYMBOL_NAMES.size();

constexpr std::string_view wellKnownSymbolName(WellKnownSymbol symbol) {
    return detail::WELL_KNOWN_SYMBOL_NAMES.at(static_cast<size_t>(symbol));
}

constexpr std::optional<WellKnownSymbol> findWellKnownSymbol(std::string_view name) {
    for (size_t i = 0; i < WELL_KNOWN_SYMBOL_COUNT; ++i) {
        if (detail::WELL_KNOWN_SYMBOL_NAMES[i] == name) {
            return static_cast<WellKnownSymbol>(i);
        }
    }
    return std::nullopt;
}


} // namespace jac::cfg
