#pragma once

#include <array>
#include <quickjs.h>

#include "wellKnownSymbols.h"


namespace jac::quickjs_atoms {


enum : JSAtom {
    Null = JS_ATOM_NULL,
#define DEF(name, string) Atom_##name,
#include <quickjs-atom.h>
#undef DEF
};

inline constexpr auto WELL_KNOWN_SYMBOL_ATOMS = std::to_array<JSAtom>({
#define JAC_CFG_SYMBOL(name, property) Atom_Symbol_##property,
#include "wellKnownSymbols.def"
#undef JAC_CFG_SYMBOL
});

constexpr JSAtom wellKnownSymbolAtom(cfg::WellKnownSymbol symbol) {
    return WELL_KNOWN_SYMBOL_ATOMS[static_cast<size_t>(symbol)];
}


} // namespace jac::quickjs_atoms
