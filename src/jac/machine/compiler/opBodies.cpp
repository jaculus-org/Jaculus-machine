#include "opBodies.h"

#include <array>
#include <map>
#include <optional>
#include <string>
#include <utility>

#include "cfgText.h"


namespace jac::cfg {


namespace {


#include "opBodiesData.h"


void checkInstructions(const Function& function) {
    for (const auto& block : function.blocks) {
        for (const auto& instruction : block->instructions) {
            auto* op = std::get_if<Operation>(&instruction->op);
            if (!op) {
                continue;
            }
            const auto& info = opInfo(op->op);
            size_t minimumArgs = op->op == Opcode::CallMethod ? 2 : 1;
            bool validArgs = info.argCount == VARIADIC
                ? op->args.size() >= minimumArgs
                : op->args.size() == info.argCount;
            if (!validArgs || (info.resCount != VARIADIC && op->res.size() != info.resCount)) {
                throw IRGenError("Invalid operand or result count for '" + std::string(info.name) + "'");
            }
        }
    }
    for (const auto& constant : function.constPool) {
        checkInstructions(*std::get<std::unique_ptr<Function>>(constant.value));
    }
}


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
        for (const auto& block : body.blocks) {
            if (block->terminator.type == Terminator::Exit && block->terminator.args.size() != info.resCount) {
                throw IRGenError("expected " + std::to_string(info.resCount) + " exit results");
            }
        }
        checkInstructions(body);
        return body;
    }
    catch (const IRGenError& e) {
        throw IRGenError(prefix + e.what());
    }
}


const Function* opcodeBody(Opcode opcode) {
    (void)opInfo(opcode);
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
