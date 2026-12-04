#include "cfgText.h"
#include "cfgValidate.h"
#include <cctype>
#include <charconv>
#include <cmath>
#include <limits>
#include <set>
#include <variant>


namespace jac::cfg::text {


using Name = std::string;


void ws(Parser& parser) {
    do {
        if (parser.match('#')) {
            while (!parser.isAtEnd() && parser.peek() != '\n') {
                parser.advance();
            }
        }
        while (!parser.isAtEnd() && std::isspace(static_cast<unsigned char>(parser.peek()))) {
            parser.advance();
        }
    } while (parser.peek() == '#');
}

bool isNameStart(char c) {
    return (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || c == '_';
}

bool isDigit(char c) {
    return c >= '0' && c <= '9';
}

bool isNameChar(char c) {
    return isNameStart(c) || isDigit(c) || c == '.';
}

std::optional<Name> tokName(Parser& parser, char prefix = '\0') {
    if (prefix != '\0') {
        if (!parser.match(prefix)) {
            return std::nullopt;
        }
    }

    char c = parser.peek();
    if (!isNameStart(c)) {
        if (prefix != '\0') {
            parser.fail(std::string("Expected identifier after prefix"));
        }
        else {
            return std::nullopt;
        }
    }

    auto start = parser._pos;
    while (isNameChar(parser.peek())) {
        parser.advance();
    }

    return {{ start, parser._pos }};
}

std::variant<double, int32_t, std::monostate> tokNumber(Parser& parser) {
    char c = parser.peek();
    if (!isDigit(c) && c != '+' && c != '-') {
        return std::monostate{};
    }

    bool hasDot = false;
    auto start = parser._pos;

    bool negative = parser.match('-');
    bool hasSign = negative || parser.match('+');
    if (!isDigit(parser.peek())) {
        if (!hasSign) {
            parser.fail("Expected sign before inf or nan");
        }

        if (auto word = tokName(parser)) {
            if (*word == "inf") {
                return negative ? -std::numeric_limits<double>::infinity() : std::numeric_limits<double>::infinity();
            }
            else if (*word == "nan") {
                return std::copysign(std::numeric_limits<double>::quiet_NaN(), negative ? -1.0 : 1.0);
            }
        }

        parser.fail("Invalid number format");
    }

    while ((c = parser.peek()) && (isDigit(c) || c == '.')) {
        if (c == '.') {
            if (hasDot) {
                parser.fail("Invalid number format");
            }
            hasDot = true;
        }
        parser.advance();
    }

    bool hasExponent = parser.match('e') || parser.match('E');
    if (hasExponent) {
        if (!parser.match('-')) {
            parser.match('+');
        }
        if (!isDigit(parser.peek())) {
            parser.fail("Expected exponent digits");
        }
        while (isDigit(parser.peek())) {
            parser.advance();
        }
    }

    if (*start == '+') {
        ++start;
    }
    const char* begin = std::to_address(start);
    const char* end = std::to_address(parser._pos);
    if (hasDot || hasExponent) {
        double value;
        auto result = std::from_chars(begin, end, value);
        if (result.ec == std::errc{} && result.ptr == end) {
            return value;
        }
    }
    else {
        int32_t value;
        auto result = std::from_chars(begin, end, value);
        if (result.ec == std::errc{} && result.ptr == end) {
            return value;
        }
    }
    parser.fail("Invalid number format");
}

std::optional<std::string> unescapeString(Parser& parser, std::string_view text) {
    int length = 0;
    for (char c : text) {
        if (c != '\\') {
            length += 1;
        }
    }

    std::string str;
    str.reserve(length);

    for (auto it = text.begin(); it != text.end(); ++it) {
        if (*it != '\\') {
            str.push_back(*it);
            continue;
        }
        else {
            ++it;
            if (it == text.end()) {
                parser.fail("Invalid escape sequence");
            }
            char c = *it;
            switch (c) {
                case 'b':  str.push_back('\b');  break;
                case 'f':  str.push_back('\f');  break;
                case 'n':  str.push_back('\n');  break;
                case 'r':  str.push_back('\r');  break;
                case 't':  str.push_back('\t');  break;
                case 'v':  str.push_back('\v');  break;
                case '0':  str.push_back('\0');  break;
                case 'x': {
                    const auto first = it + 1;
                    if (text.end() - first < 2) {
                        parser.fail("Expected two hexadecimal digits");
                    }
                    unsigned int byte;
                    auto result = std::from_chars(&*first, &*first + 2, byte, 16);
                    if (result.ec != std::errc{} || result.ptr != &*first + 2) {
                        parser.fail("Expected two hexadecimal digits");
                    }
                    str.push_back(static_cast<char>(byte));
                    it += 2;
                    break;
                }
                case '\'':  case '"':  case '\\':
                    str.push_back(c);
                    break;
                default:
                    parser.fail("Invalid escape sequence");
            }
        }
    }

    return str;
}

std::optional<std::string> tokString(Parser& parser) {
    std::string_view::iterator start = parser._pos;

    if (!parser.match('"')) {
        return std::nullopt;
    }

    while (!parser.isAtEnd()) {
        char c = parser.advance();
        if (c == '"') {
            return unescapeString(parser, std::string_view(start + 1, parser._pos - 1));
        }
        if (c == '\\') {
            if (parser.isAtEnd()) {
                break;
            }
            parser.advance();
        }
        if (static_cast<unsigned char>(c) < 0x20) {
            break;
        }
    }

    parser.fail("Unterminated string literal");
    __builtin_unreachable();
}

std::variant<bool, std::nullptr_t, std::monostate> tokBoolOrNull(Parser& parser) {
    auto word = tokName(parser, '!');
    if (!word) {
        return std::monostate{};
    }
    if (*word == "true") {
        return true;
    }
    else if (*word == "false") {
        return false;
    }
    else if (*word == "null") {
        return nullptr;
    }
    else {
        parser.fail("Expected boolean or null");
    }

    __builtin_unreachable();
}

auto tokFunc(Parser& parser) { return tokName(parser, '@'); }
auto tokBBL(Parser& parser) { return tokName(parser, '^'); }
auto tokReg(Parser& parser) { return tokName(parser, '%'); }

auto tokPoolConst(Parser& parser) { return tokName(parser, '$'); }

void tokKeyword(Parser& parser, std::string_view expected) {
    ws(parser);
    auto name = tokName(parser);
    if (!name || *name != expected) {
        parser.fail("Expected '" + std::string(expected) + "'");
    }
}

// end tokens


Entries parseEntriesRest(Parser& parser, char closing = '}');
std::optional<Metadata> tryParseMetadata(Parser& parser) {
    ws(parser);
    if (auto num = tokNumber(parser); !std::holds_alternative<std::monostate>(num)) {
        return std::visit([](auto&& arg) -> Metadata {
            if constexpr (std::is_same_v<std::decay_t<decltype(arg)>, std::monostate>) {
                __builtin_unreachable();
            }
            else {
                return { arg };
            }
        }, num);
    }
    if (auto str = tokString(parser)) {
        return {{ *str }};
    }
    if (auto boolOrNull = tokBoolOrNull(parser); !std::holds_alternative<std::monostate>(boolOrNull)) {
        return std::visit([](auto&& arg) -> Metadata {
            if constexpr (std::is_same_v<std::decay_t<decltype(arg)>, std::monostate>) {
                __builtin_unreachable();
            }
            else {
                return { arg };
            }
        }, boolOrNull);
    }
    if (auto func = tokFunc(parser)) {
        return {{ FuncId{ *func } }};
    }
    if (auto bbl = tokBBL(parser)) {
        return {{ BBLId{ *bbl } }};
    }
    if (auto reg = tokReg(parser)) {
        return {{ RegId{ *reg } }};
    }
    if (auto poolConst = tokPoolConst(parser)) {
        return {{ PoolConstId{ *poolConst } }};
    }
    if (parser.match('[')) {
        std::vector<Metadata> vec;

        ws(parser);
        if (parser.match(']')) {
            return {{ std::move(vec) }};
        }
        do {
            auto elem = tryParseMetadata(parser);
            if (!elem) {
                parser.fail("Expected metadata element in array");
            }
            vec.push_back(std::move(*elem));
            ws(parser);
        } while (parser.match(','));
        if (!parser.match(']')) {
            parser.fail("Expected ',' or ']' in array");
        }
        return {{ std::move(vec) }};
    }
    if (parser.match('{')) {
        auto entries = parseEntriesRest(parser);
        return {{ std::move(entries) }};
    }

    return std::nullopt;
}

Entries parseEntriesRest(Parser& parser, char closing) {
    Entries entries;

    ws(parser);
    if (parser.match(closing)) {
        return entries;
    }
    do {
        ws(parser);
        auto name = tokName(parser);
        if (!name) {
            parser.fail("Expected entry name");
        }
        ws(parser);
        if (!parser.match('=')) {
            parser.fail("Expected '=' after entry name");
        }
        ws(parser);
        auto value = tryParseMetadata(parser);
        if (!value) {
            parser.fail("Expected metadata value after '='");
        }
        entries.entries[*name] = std::move(*value);

        ws(parser);
    } while (parser.match(','));

    if (!parser.match(closing)) {
        parser.fail(std::string("Expected ',' or '") + closing + "' in entries");
    }

    return entries;
}

std::optional<Entries> tryParseAttributes(Parser& parser) {
    ws(parser);
    if (!parser.match('[')) {
        return std::nullopt;
    }
    return parseEntriesRest(parser, ']');
}

std::optional<Entries> tryParseAnnotations(Parser& parser) {
    ws(parser);
    if (!parser.match('!')) {
        return std::nullopt;
    }
    if (!parser.match('{')) {
        parser.fail("Expected '{' after '!'");
    }
    return parseEntriesRest(parser);
}

std::vector<RegId> parseRegs(Parser& parser) {
    std::vector<RegId> regs;

    ws(parser);
    auto reg = tokReg(parser);
    if (!reg) {
        return regs;
    }
    regs.push_back({ *reg });
    ws(parser);
    while (parser.match(',')) {
        ws(parser);
        reg = tokReg(parser);
        if (!reg) {
            parser.fail("Expected register after ','");
        }
        regs.push_back({ *reg });
        ws(parser);
    }

    return regs;
}

std::optional<DefinitionNode> tryParseDefinition(Parser& parser) {
    ws(parser);
    auto reg = tokReg(parser);
    if (!reg) {
        return std::nullopt;
    }
    return DefinitionNode{ { *reg }, tryParseAnnotations(parser) };
}

SuccessorNode parseSuccessor(Parser& parser) {
    ws(parser);
    auto bbl = tokBBL(parser);
    if (!bbl) {
        parser.fail("Expected BBL identifier");
    }
    return { { std::move(*bbl) }, tryParseAnnotations(parser) };
}

auto parseBraced(Parser& parser, char open, char close, auto parseInside) {
    ws(parser);
    if (!parser.match(open)) {
        parser.fail(std::string("Expected '") + open + "'");
    }
    ws(parser);
    auto result = parseInside(parser);
    ws(parser);
    if (!parser.match(close)) {
        parser.fail(std::string("Expected '") + close + "'");
    }
    return result;
}

TerminatorNode parseTerminator(Parser& parser) {
    ws(parser);
    auto name = tokName(parser);
    if (!name) {
        parser.fail("Invalid terminator");
    }

    TerminatorNode term;
    if (*name == "jump") {
        term.type = Terminator::Jump;
        term.successors.push_back(parseSuccessor(parser));
        term.args = parseBraced(parser, '(', ')', parseRegs);
    }
    else if (*name == "if") {
        term.type = Terminator::Branch;
        term.condition = parseBraced(parser, '(', ')', [](Parser& p) {
            auto reg = tokReg(p);
            if (!reg) {
                p.fail("Expected register for condition");
            }
            return RegId{ *reg };
        });
        term.successors = parseBraced(parser, '(', ')', [](Parser& p) {
            std::vector<SuccessorNode> successors;
            successors.push_back(parseSuccessor(p));
            ws(p);
            if (!p.match(',')) {
                p.fail("Expected ',' between true and false successors");
            }
            successors.push_back(parseSuccessor(p));
            return successors;
        });
        term.args = parseBraced(parser, '(', ')', parseRegs);
    }
    else if (*name == "exit") {
        term.type = Terminator::Exit;
        term.args = parseBraced(parser, '(', ')', parseRegs);
    }
    else {
        parser.fail("Unknown terminator type: " + *name);
    }

    term.annotations = tryParseAnnotations(parser);
    ws(parser);
    if (!parser.match(';')) {
        parser.fail("Expected ';' after terminator");
    }
    return term;
}

std::vector<DefinitionNode> parseDefinitions(Parser& parser) {
    std::vector<DefinitionNode> definitions;

    ws(parser);
    if (parser.peek() != '%') {
        return definitions;
    }
    do {
        auto definition = tryParseDefinition(parser);
        if (!definition) {
            parser.fail("Expected register definition");
        }
        definitions.push_back(std::move(*definition));
        ws(parser);
    } while (parser.match(','));

    return definitions;
}

std::optional<std::vector<DefinitionNode>> tryParseResults(Parser& parser) {
    ws(parser);
    if (parser.match('(')) {
        auto results = parseDefinitions(parser);
        ws(parser);
        if (!parser.match(')')) {
            parser.fail("Expected ')' after results");
        }
        return results;
    }
    else {
        auto result = tryParseDefinition(parser);
        if (!result) {
            return std::nullopt;
        }
        return std::vector<DefinitionNode>{ std::move(*result) };
    }
}

auto parseInstruction(Parser& parser) {
    auto results = tryParseResults(parser);
    if (results) {
        ws(parser);
        if (!parser.match('<') || !parser.match('-')) {
            parser.fail("Expected '<-' after results");
        }
    }
    ws(parser);
    auto name = tokName(parser);
    if (!name) {
        parser.fail("Expected instruction name");
    }
    auto regs = parseRegs(parser);
    auto attributes = tryParseAttributes(parser);
    auto annotations = tryParseAnnotations(parser);
    ws(parser);
    if (!parser.match(';')) {
        parser.fail("Expected ';' after instruction");
    }

    return InstructionNode{
        .name = std::move(*name),
        .args = std::move(regs),
        .results = results ? std::move(*results) : std::vector<DefinitionNode>{},
        .attributes = std::move(attributes),
        .annotations = std::move(annotations),
    };
}

BlockNode parseBlock(Parser& parser) {
    tokKeyword(parser, "block");
    ws(parser);
    auto bbl = tokBBL(parser);
    if (!bbl) {
        parser.fail("Expected BBL identifier");
    }
    auto args = parseBraced(parser, '(', ')', parseDefinitions);
    auto attributes = tryParseAttributes(parser);
    auto annotations = tryParseAnnotations(parser);
    ws(parser);
    if (!parser.match('{')) {
        parser.fail("Expected '{'");
    }
    std::vector<InstructionNode> instructions;
    ws(parser);
    while (!parser.isAtEnd() && !parser.match('}')) {
        instructions.push_back(parseInstruction(parser));
        ws(parser);
    }
    auto terminator = parseTerminator(parser);
    return BlockNode{
        .id = { std::move(*bbl) },
        .args = std::move(args),
        .attributes = std::move(attributes),
        .annotations = std::move(annotations),
        .instructions = std::move(instructions),
        .terminator = std::move(terminator),
    };
}

CfgNode parseCfg(Parser& parser);

PoolNode parsePool(Parser& parser) {
    tokKeyword(parser, "pool");
    ws(parser);
    auto poolConst = tokPoolConst(parser);
    if (!poolConst) {
        parser.fail("Expected pool constant identifier");
    }
    ws(parser);
    if (!parser.match('=')) {
        parser.fail("Expected '='");
    }
    auto cfg = parseCfg(parser);
    ws(parser);
    if (!parser.match(';')) {
        parser.fail("Expected ';' after pool definition");
    }
    return PoolNode{
        .id = { std::move(*poolConst) },
        .value = std::make_unique<CfgNode>(std::move(cfg)),
    };
}

CfgNode parseCfg(Parser& parser) {
    tokKeyword(parser, "cfg");
    ws(parser);
    auto func = tokFunc(parser);
    if (!func) {
        parser.fail("Expected function identifier");
    }
    auto attributes = tryParseAttributes(parser);
    auto annotations = tryParseAnnotations(parser);
    ws(parser);
    if (!parser.match('{')) {
        parser.fail("Expected '{'");
    }

    CfgNode cfg;
    cfg.id = { std::move(*func) };
    cfg.attributes = std::move(attributes);
    cfg.annotations = std::move(annotations);
    ws(parser);
    while (parser.peek() == 'p') {
        cfg.pool.push_back(parsePool(parser));
        ws(parser);
    }
    while (!parser.isAtEnd() && parser.peek() != '}') {
        cfg.blocks.push_back(parseBlock(parser));
        ws(parser);
    }
    if (!parser.match('}')) {
        parser.fail("Expected '}' at end of cfg");
    }
    return cfg;
}

std::optional<CfgContent> Parser::parse() {
    try {
        auto cfg = parseCfg(*this);
        ws(*this);
        if (!isAtEnd()) {
            fail("Unexpected input after CFG");
        }
        return CfgContent{ std::move(cfg) };
    }
    catch (const ParseError&) {
        return std::nullopt;
    }
}



namespace {

void printList(std::ostream& os, const auto& items, auto printItem) {
    bool first = true;
    for (const auto& item : items) {
        if (!first) {
            os << ", ";
        }
        first = false;
        printItem(item);
    }
}

void printString(std::ostream& os, std::string_view value) {
    os << '"';
    for (unsigned char c : value) {
        switch (c) {
            case '"': os << "\\\""; break;
            case '\\': os << "\\\\"; break;
            case '\0': os << "\\0"; break;
            case '\b': os << "\\b"; break;
            case '\f': os << "\\f"; break;
            case '\n': os << "\\n"; break;
            case '\r': os << "\\r"; break;
            case '\t': os << "\\t"; break;
            case '\v': os << "\\v"; break;
            default:
                if (c < 0x20 || c == 0x7f) {
                    constexpr std::string_view hex = "0123456789abcdef";
                    os << "\\x" << hex[c >> 4] << hex[c & 0xf];
                }
                else {
                    os << static_cast<char>(c);
                }
        }
    }
    os << '"';
}

void printEntries(std::ostream& os, const Entries& entries);

void printValue(std::ostream& os, const Metadata& metadata) {
    std::visit([&]<typename T>(const T& value) {
        if constexpr (std::is_same_v<T, int32_t>) {
            os << std::to_string(value);
        }
        else if constexpr (std::is_same_v<T, double>) {
            if (std::isnan(value)) {
                os << (std::signbit(value) ? "-nan" : "+nan");
            }
            else if (std::isinf(value)) {
                os << (std::signbit(value) ? "-inf" : "+inf");
            }
            else {
                char buffer[64];
                auto result = std::to_chars(buffer, buffer + sizeof(buffer), value);
                if (result.ec != std::errc{}) {
                    throw IRGenError("Could not format CFG floating-point value");
                }
                std::string_view number(buffer, result.ptr);
                os << number;
                if (number.find_first_of(".eE") == std::string_view::npos) {
                    os << ".0";
                }
            }
        }
        else if constexpr (std::is_same_v<T, bool>) {
            os << (value ? "!true" : "!false");
        }
        else if constexpr (std::is_same_v<T, std::nullptr_t>) {
            os << "!null";
        }
        else if constexpr (std::is_same_v<T, std::string>) {
            printString(os, value);
        }
        else if constexpr (std::is_same_v<T, FuncId>) {
            os << '@' << value.name;
        }
        else if constexpr (std::is_same_v<T, BBLId>) {
            os << '^' << value.name;
        }
        else if constexpr (std::is_same_v<T, RegId>) {
            os << '%' << value.name;
        }
        else if constexpr (std::is_same_v<T, PoolConstId>) {
            os << '$' << value.name;
        }
        else if constexpr (std::is_same_v<T, std::vector<Metadata>>) {
            os << '[';
            printList(os, value, [&](const auto& item) { printValue(os, item); });
            os << ']';
        }
        else if constexpr (std::is_same_v<T, Entries>) {
            os << '{';
            printEntries(os, value);
            os << '}';
        }
    }, metadata.value);
}

void printEntries(std::ostream& os, const Entries& entries) {
    std::vector<const decltype(entries.entries)::value_type*> sorted;
    for (const auto& entry : entries.entries) {
        sorted.push_back(&entry);
    }
    std::sort(sorted.begin(), sorted.end(), [](auto a, auto b) { return a->first < b->first; });
    printList(os, sorted, [&](auto entry) {
        os << entry->first << '=';
        printValue(os, entry->second);
    });
}

void printProperties(std::ostream& os, const std::optional<Entries>& entries,
                     std::string_view opening, char closing) {
    if (entries) {
        os << opening;
        printEntries(os, *entries);
        os << closing;
    }
}

void printAnnotations(std::ostream& os, const std::optional<Entries>& annotations) {
    printProperties(os, annotations, " !{", '}');
}

void printDefinitions(std::ostream& os, const std::vector<DefinitionNode>& definitions) {
    printList(os, definitions, [&](const auto& def) {
        os << '%' << def.id.name;
        printAnnotations(os, def.annotations);
    });
}

void printRegs(std::ostream& os, const std::vector<RegId>& regs) {
    printList(os, regs, [&](const auto& reg) { os << '%' << reg.name; });
}

void printTerminator(std::ostream& os, const TerminatorNode& term) {
    auto printSuccessor = [&](const SuccessorNode& successor) {
        os << '^' << successor.id.name;
        printAnnotations(os, successor.annotations);
    };
    switch (term.type) {
        case Terminator::Jump:
            os << "jump ";
            printSuccessor(term.successors.at(0));
            break;
        case Terminator::Branch:
            os << "if (%" << term.condition.value().name << ")(";
            printList(os, term.successors, printSuccessor);
            os << ')';
            break;
        case Terminator::Exit:
            os << "exit";
            break;
        case Terminator::None:
            throw IRGenError("CFG block has no terminator");
    }
    os << '(';
    printRegs(os, term.args);
    os << ')';
    printAnnotations(os, term.annotations);
    os << ";\n";
}

void printNode(std::ostream& os, const CfgNode& node, const std::string& indent) {
    os << "cfg @" << node.id.name;
    printProperties(os, node.attributes, " [", ']');
    printAnnotations(os, node.annotations);
    os << " {\n";

    const auto childIndent = indent + "    ";
    for (const auto& constant : node.pool) {
        os << childIndent << "pool $" << constant.id.name << " = ";
        printNode(os, *constant.value, childIndent);
        os << ";\n";
    }
    for (const auto& block : node.blocks) {
        os << childIndent << "block ^" << block.id.name << '(';
        printDefinitions(os, block.args);
        os << ')';
        printProperties(os, block.attributes, " [", ']');
        printAnnotations(os, block.annotations);
        os << " {\n";
        for (const auto& instruction : block.instructions) {
            os << childIndent << "    ";
            if (!instruction.results.empty()) {
                const bool tuple = instruction.results.size() > 1;
                if (tuple) {
                    os << '(';
                }
                printDefinitions(os, instruction.results);
                os << (tuple ? ") <- " : " <- ");
            }
            os << instruction.name;
            if (!instruction.args.empty()) {
                os << ' ';
                printRegs(os, instruction.args);
            }
            printProperties(os, instruction.attributes, " [", ']');
            printAnnotations(os, instruction.annotations);
            os << ";\n";
        }
        os << childIndent << "} ";
        printTerminator(os, block.terminator);
    }
    os << indent << '}';
}

using BlockNames = std::unordered_map<const BasicBlock*, BBLId>;

PoolConstId poolId(size_t index) {
    return { "pool" + std::to_string(index) };
}

InstructionNode encodeInstruction(const Instruction& instruction, auto define, auto use) {
    InstructionNode node;
    if (const auto* op = std::get_if<Operation>(&instruction.op)) {
        node.name = opInfo(op->op).name;
        for (const auto& arg : op->args) {
            node.args.push_back(use(arg));
        }
        for (const auto& result : op->res) {
            node.results.push_back(define(result));
        }
    }
    else {
        const auto& init = std::get<ConstInit>(instruction.op);
        node.name = "const";
        node.results.push_back(define(init.reg));
        std::string type;
        Metadata value = std::visit([&]<typename T>(const T& constant) -> Metadata {
            if constexpr (std::is_same_v<T, PoolConst>) {
                type = "pool";
                return { poolId(constant.id) };
            }
            else if constexpr (std::is_same_v<T, EnumValue>) {
                type = "enum." + std::string(enumInfo(constant.domain).name);
                return { std::string(enumMemberName(constant)) };
            }
            else if constexpr (std::is_same_v<T, WellKnownSymbol>) {
                type = "js.symbol";
                return { std::string(wellKnownSymbolName(constant)) };
            }
            else if constexpr (std::is_same_v<T, RawI32Const>) {
                type = "raw.i32";
                return { constant.v };
            }
            else if constexpr (std::is_same_v<T, RawF64Const>) {
                type = "raw.f64";
                return { constant.v };
            }
            else if constexpr (std::is_same_v<T, RawBoolConst>) {
                type = "raw.bool";
                return { constant.v };
            }
            else {
                if constexpr (std::is_same_v<T, int32_t>) type = "js.i32";
                else if constexpr (std::is_same_v<T, double>) type = "js.f64";
                else if constexpr (std::is_same_v<T, bool>) type = "js.bool";
                else if constexpr (std::is_same_v<T, std::string>) type = "js.string";
                return { constant };
            }
        }, init.value);
        node.attributes = Entries{ {{ "type", Metadata{std::move(type)} }, { "value", std::move(value) }} };
    }
    return node;
}

BlockNode encodeBlock(const BasicBlock& block, const BlockNames& names) {
    BlockNode node;
    node.id = names.at(&block);
    std::unordered_map<const RegInfo*, RegId> registers;
    auto define = [&](const Reg& reg) -> DefinitionNode {
        RegId id{ "r" + std::to_string(registers.size()) };
        if (!reg || !registers.emplace(reg.get(), id).second) {
            throw IRGenError("Invalid CFG register definition");
        }
        return { std::move(id), std::nullopt };
    };
    auto use = [&](const Reg& reg) {
        auto it = registers.find(reg.get());
        if (it == registers.end()) {
            throw IRGenError("CFG register is not defined in its block");
        }
        return it->second;
    };

    for (const auto& arg : block.args) {
        node.args.push_back(define(arg));
    }
    for (const auto& instruction : block.instructions) {
        node.instructions.push_back(encodeInstruction(*instruction, define, use));
    }
    const auto& term = block.terminator;
    node.terminator.type = term.type;
    switch (term.type) {
        case Terminator::Branch:
            node.terminator.condition = use(term.value);
            node.terminator.successors = {{ names.at(term.target) }, { names.at(term.other) }};
            break;
        case Terminator::Jump:
            node.terminator.successors = {{ names.at(term.target) }};
            break;
        case Terminator::Exit:
            break;
        case Terminator::None:
            throw IRGenError("CFG block has no terminator");
    }
    for (const auto& arg : term.args) {
        node.terminator.args.push_back(use(arg));
    }
    return node;
}

int32_t encodeCount(size_t count) {
    if (count > static_cast<size_t>(std::numeric_limits<int32_t>::max())) {
        throw IRGenError("CFG signature count is out of range");
    }
    return static_cast<int32_t>(count);
}

CfgNode encodeFunction(const Function& fn) {
    CfgNode node;
    node.attributes = Entries{ {
        { "async", Metadata{ fn.isAsync } },
        { "argCount", Metadata{ encodeCount(fn.argCount) } },
        { "closureCount", Metadata{ encodeCount(fn.closureCount) } },
    } };
    if (!fn._name.empty() && isNameStart(fn._name.front()) &&
        std::all_of(fn._name.begin(), fn._name.end(), isNameChar)) {
        node.id = { fn._name };
    }
    else {
        node.id = { "function" };
        node.attributes->entries.emplace("name", Metadata{ fn._name });
    }

    BlockNames names;
    for (const auto& block : fn.blocks) {
        names.emplace(block.get(), BBLId{ "b" + std::to_string(names.size()) });
    }
    if (!fn.blocks.empty() && fn.entry != fn.blocks.front().get()) {
        const auto entry = names.find(fn.entry);
        if (entry == names.end()) {
            throw IRGenError("CFG entry block is not owned by its function");
        }
        node.attributes->entries.emplace("entry", Metadata{ entry->second });
    }
    for (size_t i = 0; i < fn.constPool.size(); ++i) {
        const auto& nested = std::get<std::unique_ptr<Function>>(fn.constPool[i].value);
        if (!nested) {
            throw IRGenError("CFG pool contains an empty function constant");
        }
        node.pool.push_back({ poolId(i), std::make_unique<CfgNode>(encodeFunction(*nested)) });
    }
    for (const auto& block : fn.blocks) {
        node.blocks.push_back(encodeBlock(*block, names));
    }
    return node;
}

using PoolIndices = std::unordered_map<std::string, int>;
using Registers = std::unordered_map<std::string, Reg>;

struct BlockBinding {
    BasicBlockPtr block;
    Registers registers;
};

using Blocks = std::unordered_map<std::string, BlockBinding>;

Reg defineRegister(Registers& registers, const DefinitionNode& def) {
    auto reg = Reg::createTmp();
    if (!registers.emplace(def.id.name, reg).second) {
        throw IRGenError("Duplicate CFG register definition '%" + def.id.name + "'");
    }
    return reg;
}

const Metadata* attribute(const std::optional<Entries>& attributes, const std::string& key) {
    if (!attributes) {
        return nullptr;
    }
    auto it = attributes->entries.find(key);
    return it == attributes->entries.end() ? nullptr : &it->second;
}

template<typename T>
const T& requireType(const Metadata& metadata, const std::string& key) {
    if (const auto* value = std::get_if<T>(&metadata.value)) {
        return *value;
    }
    throw IRGenError("Invalid CFG attribute '" + key + "'");
}

template<typename T>
T readAttribute(const std::optional<Entries>& attributes, const std::string& key, T fallback) {
    if (auto value = attribute(attributes, key)) {
        return requireType<T>(*value, key);
    }
    return fallback;
}

const auto& lookup(const auto& map, const std::string& name, std::string_view kind) {
    auto it = map.find(name);
    if (it == map.end()) {
        throw IRGenError("Unknown CFG " + std::string(kind) + " '" + name + "'");
    }
    return it->second;
}

using ConstValue = decltype(ConstInit::value);

ConstValue decodeConstant(const InstructionNode& instruction, const PoolIndices& pool) {
    const auto* value = attribute(instruction.attributes, "value");
    if (!value) {
        throw IRGenError("CFG constant requires a 'value' attribute");
    }
    const auto* representation = attribute(instruction.attributes, "type");
    if (!representation) {
        throw IRGenError("CFG constant requires a 'type' attribute");
    }
    const auto type = requireType<std::string>(*representation, "type");
    if (type == "js.i32") {
        return requireType<int32_t>(*value, "value");
    }
    if (type == "js.f64") {
        return requireType<double>(*value, "value");
    }
    if (type == "js.bool") {
        return requireType<bool>(*value, "value");
    }
    if (type == "js.string") {
        return requireType<std::string>(*value, "value");
    }
    if (type == "js.symbol") {
        const auto name = requireType<std::string>(*value, "value");
        if (const auto symbol = findWellKnownSymbol(name)) {
            return *symbol;
        }
        throw IRGenError("Unknown CFG well-known symbol '" + name + "'");
    }
    if (type == "pool") {
        return PoolConst{ lookup(pool, requireType<PoolConstId>(*value, "value").name, "pool constant") };
    }
    if (type == "raw.i32") {
        return RawI32Const{ requireType<int32_t>(*value, "value") };
    }
    if (type == "raw.f64") {
        return RawF64Const{ requireType<double>(*value, "value") };
    }
    if (type == "raw.bool") {
        return RawBoolConst{ requireType<bool>(*value, "value") };
    }
    if (!type.starts_with("enum.")) {
        throw IRGenError("Unknown CFG constant type '" + type + "'");
    }
    const auto domainName = type.substr(5);
    const auto domain = findEnumDomain(domainName);
    if (!domain) {
        throw IRGenError("Unknown CFG enum domain '" + domainName + "'");
    }
    const auto memberName = requireType<std::string>(*value, "value");
    const auto member = findEnumValue(*domain, memberName);
    if (!member) {
        throw IRGenError("Unknown CFG enum member '" + domainName + "." + memberName + "'");
    }
    return *member;
}

Opcode decodeOpcode(const std::string& name) {
    if (auto op = findOpcode(name)) {
        return *op;
    }
    throw IRGenError("Unknown CFG opcode '" + name + "'");
}

void decodeBlock(const BlockNode& node, Blocks& blocks, const PoolIndices& pool) {
    auto& [block, registers] = blocks.at(node.id.name);
    BasicBlockBuilder builder(block);
    auto define = [&](const DefinitionNode& def) {
        return defineRegister(registers, def);
    };

    std::set<RegInfo*> used;
    auto use = [&](const RegId& id) {
        auto reg = lookup(registers, id.name, "register");
        if (!used.insert(reg.get()).second) {
            throw IRGenError("Multiple uses of CFG register '%" + id.name + "'");
        }
        return reg;
    };
    auto useAll = [&](const std::vector<RegId>& ids) {
        std::vector<Reg> regs;
        for (const auto& id : ids) {
            regs.push_back(use(id));
        }
        return regs;
    };

    for (const auto& instruction : node.instructions) {
        if (instruction.name == "const") {
            if (!instruction.args.empty() || instruction.results.size() != 1) {
                throw IRGenError("CFG constants require one result and no register operands");
            }
            builder.pushInstruction(Instruction{ ConstInit{
                define(instruction.results.front()), decodeConstant(instruction, pool),
            } });
        }
        else {
            Operation op{ decodeOpcode(instruction.name), useAll(instruction.args), {} };
            for (const auto& result : instruction.results) {
                op.res.push_back(define(result));
            }
            builder.pushInstruction(Instruction{ std::move(op) });
        }
    }

    const auto& term = node.terminator;
    auto successor = [&](size_t index) {
        const auto& name = term.successors[index].id.name;
        auto* target = lookup(blocks, name, "block").block;
        if (target->args.size() != term.args.size()) {
            throw IRGenError("CFG successor argument count does not match its block parameters");
        }
        target->predecessors.insert(block);
        return target;
    };

    switch (term.type) {
        case Terminator::Jump:
            if (term.successors.size() != 1 || term.condition) {
                throw IRGenError("Invalid CFG jump terminator");
            }
            builder.term() = Terminator::jump(successor(0), useAll(term.args));
            break;
        case Terminator::Branch:
            if (term.successors.size() != 2 || !term.condition) {
                throw IRGenError("Invalid CFG branch terminator");
            }
            builder.term() = Terminator::branch(use(*term.condition), successor(0), successor(1), useAll(term.args));
            break;
        case Terminator::Exit:
            if (!term.successors.empty() || term.condition) {
                throw IRGenError("Invalid CFG exit terminator");
            }
            builder.term() = Terminator::exit(useAll(term.args));
            break;
        case Terminator::None:
            throw IRGenError("CFG block has no terminator");
    }
    builder.fixTerminatorRegUses();
}

Function decodeFunction(const CfgNode& node) {
    Function fn;
    fn._name = readAttribute(node.attributes, "name", node.id.name);
    fn.isAsync = readAttribute(node.attributes, "async", false);

    PoolIndices pool;
    for (const auto& item : node.pool) {
        if (!pool.emplace(item.id.name, encodeCount(fn.constPool.size())).second) {
            throw IRGenError("Duplicate CFG pool constant '$" + item.id.name + "'");
        }
        if (!item.value) {
            throw IRGenError("CFG pool contains an empty function constant");
        }
        fn.constPool.push_back({ std::make_unique<Function>(decodeFunction(*item.value)) });
    }

    Blocks blocks;
    for (const auto& item : node.blocks) {
        auto block = std::make_unique<BasicBlock>();
        auto [binding, inserted] = blocks.emplace(item.id.name, BlockBinding{ block.get(), {} });
        if (!inserted) {
            throw IRGenError("Duplicate CFG block '^" + item.id.name + "'");
        }
        for (const auto& arg : item.args) {
            block->args.push_back(defineRegister(binding->second.registers, arg));
        }
        fn.blocks.push_back(std::move(block));
    }
    if (auto entry = attribute(node.attributes, "entry")) {
        fn.entry = lookup(blocks, requireType<BBLId>(*entry, "entry").name, "entry block").block;
    }
    else if (!fn.blocks.empty()) {
        fn.entry = fn.blocks.front().get();
    }
    for (const auto& item : node.blocks) {
        decodeBlock(item, blocks, pool);
    }

    const auto entryArgs = fn.entry ? fn.entry->args.size() : 0;
    const auto captures = readAttribute(node.attributes, "closureCount", int32_t{0});
    if (captures < 0 || static_cast<size_t>(captures) > entryArgs) {
        throw IRGenError("Invalid CFG closure count");
    }
    fn.closureCount = captures;
    const auto parameters = entryArgs - fn.closureCount;
    if (auto count = attribute(node.attributes, "argCount")) {
        const auto declared = requireType<int32_t>(*count, "argCount");
        if (declared < 0 || static_cast<size_t>(declared) != parameters) {
            throw IRGenError("CFG signature does not match entry block parameters");
        }
    }
    fn.argCount = parameters;
    validateCfg(fn);
    return fn;
}

void collectIdentifiers(const Function& fn, const CfgNode& node, Identifiers& ids) {
    ids.functions.emplace(&fn, node.id);
    auto block = fn.blocks.begin();
    for (const auto& item : node.blocks) {
        const auto& native = **block++;
        ids.blocks.emplace(&native, item.id);
        for (size_t i = 0; i < item.args.size(); ++i) {
            ids.registers.emplace(native.args[i].get(), item.args[i].id);
        }
        for (size_t i = 0; i < item.instructions.size(); ++i) {
            auto results = native.instructions[i]->res();
            for (size_t r = 0; r < results.size(); ++r) {
                ids.registers.emplace(results[r].get(), item.instructions[i].results[r].id);
            }
        }
    }
    for (size_t i = 0; i < node.pool.size(); ++i) {
        ids.pool.emplace(&fn.constPool[i], node.pool[i].id);
        collectIdentifiers(*std::get<std::unique_ptr<Function>>(fn.constPool[i].value), *node.pool[i].value, ids);
    }
}

void annotateFunction(const Function& fn, CfgNode& node, const Annotate& annotate, const Identifiers& ids) {
    node.annotations = annotate(&fn, ids);
    auto block = fn.blocks.begin();
    for (auto& item : node.blocks) {
        const auto& native = **block++;
        item.annotations = annotate(&native, ids);
        for (size_t i = 0; i < item.args.size(); ++i) {
            item.args[i].annotations = annotate(native.args[i].get(), ids);
        }
        for (size_t i = 0; i < item.instructions.size(); ++i) {
            item.instructions[i].annotations = annotate(native.instructions[i].get(), ids);
            auto results = native.instructions[i]->res();
            for (size_t r = 0; r < results.size(); ++r) {
                item.instructions[i].results[r].annotations = annotate(results[r].get(), ids);
            }
        }
        item.terminator.annotations = annotate(&native.terminator, ids);
        for (size_t i = 0; i < item.terminator.successors.size(); ++i) {
            item.terminator.successors[i].annotations = annotate(Successor{&native.terminator, i}, ids);
        }
    }
    for (size_t i = 0; i < node.pool.size(); ++i) {
        annotateFunction(*std::get<std::unique_ptr<Function>>(fn.constPool[i].value), *node.pool[i].value, annotate, ids);
    }
}

}  // namespace

void printCfg(const CfgContent& cfg, std::ostream& os) {
    printNode(os, cfg.data, "");
    os << '\n';
}

void printCfg(const Function& cfg, std::ostream& os, const Annotate& annotate) {
    printCfg(fromCfg(cfg, annotate), os);
}

CfgContent fromCfg(const Function& cfg, const Annotate& annotate) {
    CfgContent result{ encodeFunction(cfg) };
    if (annotate) {
        Identifiers ids;
        collectIdentifiers(cfg, result.data, ids);
        annotateFunction(cfg, result.data, annotate, ids);
    }
    return result;
}

Function toCfg(const CfgContent& cfg) {
    return decodeFunction(cfg.data);
}

}  // namespace jac::cfg::text
