#pragma once

#include "cfg.h"
#include "opInfo.h"


namespace jac::cfg {


// Returns the cached CFG body, or nullptr.
const Function* opcodeBody(Opcode opcode);

Function parseOpcodeBody(Opcode opcode, std::string_view source);


}  // namespace jac::cfg
