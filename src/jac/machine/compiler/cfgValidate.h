#pragma once

#include <cstddef>
#include <optional>

#include "cfg.h"


namespace jac::cfg {


void validateCfg(const Function& function, std::optional<size_t> expectedExitCount = std::nullopt);


}  // namespace jac::cfg
