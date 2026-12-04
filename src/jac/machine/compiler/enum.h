#pragma once

#include <array>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <stdexcept>
#include <string_view>

namespace jac::cfg {

#define MEMBER(name) name
#define JAC_CFG_ENUM(name, ...) enum class name { __VA_ARGS__ };
#include "enums.def"
#undef JAC_CFG_ENUM
#undef MEMBER

enum class EnumDomain {
#define JAC_CFG_ENUM(name, ...) name,
#include "enums.def"
#undef JAC_CFG_ENUM
};

struct EnumInfo {
    std::string_view name;
    std::span<const std::string_view> members;
};

namespace detail {

#define MEMBER(name) #name
#define JAC_CFG_ENUM(name, ...) \
    inline constexpr auto name##Members = std::to_array<std::string_view>({__VA_ARGS__});
#include "enums.def"
#undef JAC_CFG_ENUM
#undef MEMBER

inline constexpr auto ENUM_INFO = std::to_array<EnumInfo>({
#define JAC_CFG_ENUM(name, ...) {#name, name##Members},
#include "enums.def"
#undef JAC_CFG_ENUM
});

} // namespace detail

inline constexpr size_t ENUM_DOMAIN_COUNT = detail::ENUM_INFO.size();

constexpr const EnumInfo& enumInfo(EnumDomain domain) {
    auto index = static_cast<size_t>(domain);
    if (index >= ENUM_DOMAIN_COUNT) {
        throw std::out_of_range("Invalid CFG enum domain");
    }
    return detail::ENUM_INFO[index];
}

constexpr std::optional<EnumDomain> findEnumDomain(std::string_view name) {
    for (size_t i = 0; i < ENUM_DOMAIN_COUNT; ++i) {
        if (detail::ENUM_INFO[i].name == name) {
            return static_cast<EnumDomain>(i);
        }
    }
    return std::nullopt;
}

struct EnumValue {
    EnumDomain domain;
    uint32_t member;

#define JAC_CFG_ENUM(name, ...) \
    constexpr EnumValue(name value) : domain(EnumDomain::name), member(static_cast<uint32_t>(value)) {}
#include "enums.def"
#undef JAC_CFG_ENUM

private:
    constexpr EnumValue(EnumDomain domain_, uint32_t member_) : domain(domain_), member(member_) {}
    friend constexpr std::optional<EnumValue> findEnumValue(EnumDomain domain, std::string_view name);
};

constexpr std::string_view enumMemberName(EnumValue value) {
    auto members = enumInfo(value.domain).members;
    if (value.member >= members.size()) {
        throw std::out_of_range("Invalid CFG enum member");
    }
    return members[value.member];
}

constexpr std::optional<EnumValue> findEnumValue(EnumDomain domain, std::string_view name) {
    auto members = enumInfo(domain).members;
    for (size_t i = 0; i < members.size(); ++i) {
        if (members[i] == name) {
            return EnumValue{domain, static_cast<uint32_t>(i)};
        }
    }
    return std::nullopt;
}

constexpr bool enumEqual(EnumValue lhs, EnumValue rhs) {
    if (lhs.domain != rhs.domain) {
        throw std::invalid_argument("Cannot compare different CFG enum domains");
    }
    return lhs.member == rhs.member;
}

} // namespace jac::cfg
