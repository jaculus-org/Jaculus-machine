#include "opBodies.h"

#include <array>
#include <map>
#include <optional>
#include <string>
#include <utility>

#include "cfgText.h"
#include "cfgValidate.h"


namespace jac::cfg {


namespace {


#include "opBodiesData.h"


}  // namespace


Function parseOpcodeBody(Opcode opcode, std::string_view source) {
    const auto& info = opInfo(opcode);
    auto prefix = "CFG body for '" + std::string(info.name) + "': ";
    if (info.argCount == VARIADIC || info.resCount == VARIADIC) {
        throw IRGenError(prefix + "variadic opcode bodies are not supported");
    }

    std::string error;
    text::Parser parser(source, [&](int line, int column, const std::string& message) {
        error = message + " at " + std::to_string(line) + ":" + std::to_string(column);
    });
    auto parsed = parser.parse();
    if (!parsed) {
        throw IRGenError(prefix + error);
    }

    try {
        auto body = text::toCfg(*parsed);
        if (!body.entry || body.argCount != info.argCount || body.closureCount != 0 || body.isAsync) {
            throw IRGenError("expected a synchronous body with " + std::to_string(info.argCount) +
                             " inputs and no closure captures");
        }
        validateCfg(body, info.resCount);
        return body;
    }
    catch (const IRGenError& e) {
        throw IRGenError(prefix + e.what());
    }
}


const Function* opcodeBody(Opcode opcode) {
    opInfo(opcode);
    static const std::map<Opcode, Function> bodies = [] {
        std::map<Opcode, Function> result;
        for (const auto& [op, source] : opcodeSources) {
            if (source) {
                result.emplace(op, parseOpcodeBody(op, *source));
            }
        }
        return result;
    }();

    auto it = bodies.find(opcode);
    return it == bodies.end() ? nullptr : &it->second;
}


}  // namespace jac::cfg
