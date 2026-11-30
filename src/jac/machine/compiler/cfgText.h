#pragma once

#include <functional>
#include <unordered_map>

#include "cfg.h"


namespace jac::cfg::text {

struct FuncId { std::string name; };
struct BBLId { std::string name; };
struct RegId { std::string name; };
struct PoolConstId { std::string name; };

struct Metadata;
struct Entries {
    std::unordered_map<std::string, Metadata> entries;
};

struct Metadata {
    std::variant<int32_t, double, bool, std::nullptr_t, std::string, FuncId, BBLId, RegId, PoolConstId, std::vector<Metadata>, Entries> value;
};

struct DefinitionNode {
    RegId id;
    std::optional<Entries> annotations;
};

struct SuccessorNode {
    BBLId id;
    std::optional<Entries> annotations;
};

struct InstructionNode {
    std::string name;
    std::vector<RegId> args;
    std::vector<DefinitionNode> results;
    std::optional<Entries> attributes;
    std::optional<Entries> annotations;
};

struct TerminatorNode {
    Terminator::Type type;
    std::optional<RegId> condition;
    std::vector<SuccessorNode> successors;
    std::vector<RegId> args;
    std::optional<Entries> annotations;
};

struct BlockNode {
    BBLId id;
    std::vector<DefinitionNode> args;
    std::optional<Entries> attributes;
    std::optional<Entries> annotations;
    std::vector<InstructionNode> instructions;
    TerminatorNode terminator;
};

struct CfgNode;
struct PoolNode {
    PoolConstId id;
    std::unique_ptr<CfgNode> value;
};

struct CfgNode {
    FuncId id;
    std::optional<Entries> attributes;
    std::optional<Entries> annotations;
    std::vector<PoolNode> pool;
    std::vector<BlockNode> blocks;
};

struct CfgContent {
    CfgNode data;
};

struct ParseError : std::runtime_error {
    using std::runtime_error::runtime_error;
};

struct Parser {
    std::string_view _input;
    std::function<void(int, int, std::string)> _report;

    std::string_view::iterator _pos;
    int _line = 1;
    int _column = 1;

    Parser(std::string_view input, std::function<void(int, int, std::string)> report):
        _input(input), _report(report), _pos(input.begin()) {}

    std::optional<CfgContent> parse();

    void report(std::string message) {
        _report(_line, _column, message);
    }
    [[noreturn]] void fail(std::string message) {
        report(message);
        throw ParseError(message);
    }

    bool isAtEnd() const {
        return _pos == _input.end();
    }

    char advance() {
        if (isAtEnd()) {
            return '\0';
        }

        char c = *_pos;
        if (c == '\n') {
            _line++;
            _column = 1;
        }
        else {
            _column++;
        }
        ++_pos;

        return c;
    }

    char peek(int offset = 0) const {
        if (_pos + offset < _input.end()) {
            return *(_pos + offset);
        }
        return '\0';
    }

    bool match(char c) {
        if (peek() == c) {
            advance();
            return true;
        }
        return false;
    }
};


struct Successor {
    const Terminator* terminator;
    size_t index;
};

using AnnotationSite = std::variant<const Function*, const BasicBlock*, const Instruction*, const RegInfo*, const Terminator*, Successor>;
struct Identifiers {
    std::unordered_map<const Function*, FuncId> functions;
    std::unordered_map<const BasicBlock*, BBLId> blocks;
    std::unordered_map<const RegInfo*, RegId> registers;
    std::unordered_map<const Constant*, PoolConstId> pool;

    FuncId id(const Function* value) const { return functions.at(value); }
    BBLId id(const BasicBlock* value) const { return blocks.at(value); }
    RegId id(const RegInfo* value) const { return registers.at(value); }
    PoolConstId id(const Constant* value) const { return pool.at(value); }
};

using Annotate = std::function<std::optional<Entries>(const AnnotationSite&, const Identifiers&)>;

void printCfg(const CfgContent& cfg, std::ostream& os);
void printCfg(const Function& cfg, std::ostream& os, const Annotate& annotate = {});

CfgContent fromCfg(const Function& cfg, const Annotate& annotate = {});
Function toCfg(const CfgContent& cfg);


}  // namespace jac::cfg::text
