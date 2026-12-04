#include "cfgValidate.h"

#include <set>
#include <map>
#include <string>


namespace jac::cfg {


void validateCfg(const Function& function, std::optional<size_t> expectedExitCount) {
    auto fail = [&](const std::string& message) {
        throw IRGenError("CFG '" + function.name() + "': " + message);
    };

    std::set<const BasicBlock*> blocks;
    for (const auto& block : function.blocks) {
        if (!block) {
            fail("null block");
        }
        blocks.insert(block.get());
    }
    if (function.entry) {
        if (!blocks.contains(function.entry)) {
            fail("entry block does not belong to the function");
        }
        if (function.entry->args.size() != function.argCount + function.closureCount) {
            fail("signature does not match entry block parameters");
        }
    }
    else if (!blocks.empty() || function.argCount || function.closureCount) {
        fail("missing entry block");
    }

    std::set<const RegInfo*> definitions;
    std::set<RegId> registerIds;
    std::map<const BasicBlock*, std::set<BasicBlockPtr>> predecessors;
    for (const auto& block : function.blocks) {
        std::set<const RegInfo*> available;
        auto define = [&](const Reg& reg, InstructionPtr assignment = nullptr) {
            if (!reg || !definitions.insert(reg.get()).second) {
                fail("invalid or duplicate register definition");
            }
            if (reg.id() == 0 || !registerIds.insert(reg.id()).second) {
                fail("zero or duplicate register ID");
            }
            if (reg->assign != assignment) {
                fail("incorrect register definition backlink");
            }
            available.insert(reg.get());
        };
        auto use = [&](const Reg& reg, auto* consumer) {
            if (!reg || !available.erase(reg.get())) {
                fail("register is undefined in this block or used more than once");
            }
            const auto* backlink = std::get_if<decltype(consumer)>(&reg->use);
            if (!backlink || *backlink != consumer) {
                fail("incorrect register use backlink");
            }
        };
        for (const auto& arg : block->args) {
            define(arg);
        }
        for (const auto& instruction : block->instructions) {
            if (!instruction) {
                fail("null instruction");
            }
            if (const auto* op = std::get_if<Operation>(&instruction->op)) {
                if (static_cast<size_t>(op->op) >= OPCODE_COUNT) {
                    fail("unknown opcode");
                }
                const auto& info = opInfo(op->op);
                size_t minimumArgs = op->op == Opcode::CallMethod ? 2 : 1;
                bool validArgs = info.argCount == VARIADIC
                               ? op->args.size() >= minimumArgs
                               : op->args.size() == info.argCount;
                if (!validArgs || (info.resCount != VARIADIC && op->res.size() != info.resCount)) {
                    fail("invalid operand or result count for '" + std::string(info.name) + "'");
                }
                for (const auto& arg : op->args) {
                    use(arg, instruction.get());
                }
                for (const auto& result : op->res) {
                    define(result, instruction.get());
                }
            }
            else {
                const auto& constant = std::get<ConstInit>(instruction->op);
                if (const auto* pool = std::get_if<PoolConst>(&constant.value)) {
                    if (pool->id < 0 || static_cast<size_t>(pool->id) >= function.constPool.size()) {
                        fail("invalid pool constant reference");
                    }
                }
                define(constant.reg, instruction.get());
            }
            if (instruction->parentBlock != block.get()) {
                fail("incorrect instruction parent block");
            }
        }

        const auto& term = block->terminator;
        auto successor = [&](BasicBlockPtr target) {
            if (!target || !blocks.contains(target)) {
                fail("successor block does not belong to the function");
            }
            if (target->args.size() != term.args.size()) {
                fail("successor argument count does not match its block parameters");
            }
            predecessors[target].insert(block.get());
        };
        switch (term.type) {
            case Terminator::Jump:
                if (term.value || term.other) {
                    fail("invalid jump terminator");
                }
                successor(term.target);
                break;
            case Terminator::Branch:
                use(term.value, block.get());
                successor(term.target);
                successor(term.other);
                break;
            case Terminator::Exit:
                if (term.value || term.target || term.other) {
                    fail("invalid exit terminator");
                }
                if (expectedExitCount && term.args.size() != *expectedExitCount) {
                    fail("expected " + std::to_string(*expectedExitCount) + " exit results");
                }
                break;
            default:
                fail("block has no valid terminator");
        }

        for (const auto& arg : term.args) {
            use(arg, block.get());
        }
        if (!available.empty()) {
            fail("unused register; discard values explicitly with Kill");
        }
    }

    for (const auto& block : function.blocks) {
        if (block->predecessors != predecessors[block.get()]) {
            fail("incorrect block predecessors");
        }
    }

    for (const auto& constant : function.constPool) {
        const auto& nested = std::get<std::unique_ptr<Function>>(constant.value);
        if (!nested) {
            fail("null function in constant pool");
        }
        validateCfg(*nested);
    }
}


}  // namespace jac::cfg
