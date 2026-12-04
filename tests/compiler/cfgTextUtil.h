#pragma once

#include <filesystem>
#include <fstream>
#include <optional>
#include <string>
#include <string_view>

#include <jac/machine/compiler/cfgText.h>
#include <jac/machine/compiler/cfgValidate.h>


namespace cfgRunnerText {


inline bool isInput(const std::filesystem::path& path) {
    return path.extension() == ".jc";
}


inline void checkFunction(const jac::cfg::Function& function) {
    if (!function.entry) {
        throw jac::cfg::IRGenError("CFG function requires an entry block");
    }
    jac::cfg::validateCfg(function, 3);
    for (const auto& constant : function.constPool) {
        checkFunction(*std::get<std::unique_ptr<jac::cfg::Function>>(constant.value));
    }
}


inline std::optional<jac::cfg::Function> parse(std::string_view text, std::string& error) {
    jac::cfg::text::Parser parser(text, [&](int line, int column, const std::string& message) {
        error = message + " at " + std::to_string(line) + ":" + std::to_string(column);
    });
    auto node = parser.parse();
    if (!node) {
        return std::nullopt;
    }

    try {
        auto function = jac::cfg::text::toCfg(*node);
        checkFunction(function);
        if (function.closureCount != 0) {
            throw jac::cfg::IRGenError("Top-level CFG cannot require closure captures");
        }
        return function;
    }
    catch (const jac::cfg::IRGenError& e) {
        error = e.what();
        return std::nullopt;
    }
}


inline void dump(const jac::cfg::Function& function, const std::filesystem::path& input,
                 const std::filesystem::path& directory) {
    std::filesystem::create_directories(directory);
    auto path = directory / (input.stem().string() + ".jc");
    if (std::filesystem::exists(path) && std::filesystem::equivalent(input, path)) {
        path = directory / (input.stem().string() + ".dump.jc");
        if (std::filesystem::exists(path) && std::filesystem::equivalent(input, path)) {
            throw std::runtime_error("CFG text dump path refers to the input file");
        }
    }
    std::ofstream file(path);
    if (!file) {
        throw std::runtime_error("Failed to open " + path.string() + " for CFG text dump");
    }
    jac::cfg::text::printCfg(jac::cfg::text::fromCfg(function), file);
    file.close();
    if (!file) {
        throw std::runtime_error("Failed to write " + path.string() + " for CFG text dump");
    }
}


}  // namespace cfgRunnerText
