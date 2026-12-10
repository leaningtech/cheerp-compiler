//===-- Cheerp/AddressSpaces.h - Cheerp-specific address spaces -----------===//
//
//                     Cheerp: The C++ compiler for the Web
//
// This file is distributed under the Apache License v2.0 with LLVM Exceptions.
// See LICENSE.TXT for details.
//
// Copyright 2011-2025 Leaning Technologies
//
//===----------------------------------------------------------------------===//

#ifndef _CHEERP_ADDRESS_SPACES_H
#define _CHEERP_ADDRESS_SPACES_H

#include "llvm/ADT/Triple.h"

namespace cheerp {

enum class CheerpAS {
	Default = 0,
	Client = 1,
	GenericJS = 2,
	ByteLayout = 2,
	Wasm = 4,
};

inline CheerpAS getCheerpFunctionAS(CheerpAS DataAS) {
	switch (DataAS) {
	case CheerpAS::GenericJS:
		return CheerpAS::Client;
	default:
		return DataAS;
	}
}
inline unsigned getCheerpFunctionAS(unsigned DataAS) {
	return static_cast<unsigned>(getCheerpFunctionAS(static_cast<CheerpAS>(DataAS)));
}

inline CheerpAS getCheerpDataAS(CheerpAS FnAS) {
	switch (FnAS) {
	case CheerpAS::Client:
		return CheerpAS::GenericJS;
	default:
		return FnAS;
	}
}
inline unsigned getCheerpDataAS(unsigned FnAS) {
	return static_cast<unsigned>(getCheerpDataAS(static_cast<CheerpAS>(FnAS)));
}

// The address space of the data and of the functions of a section
inline unsigned getCheerpDataASForSection(bool AsmJS) {
	return static_cast<unsigned>(AsmJS ? CheerpAS::Wasm : CheerpAS::GenericJS);
}
inline unsigned getCheerpFunctionASForSection(bool AsmJS) {
	return static_cast<unsigned>(AsmJS ? CheerpAS::Wasm : CheerpAS::Client);
}

// The address spaces of the default section of a target: what both sections
// share lives there, and so does what the runtime library defines
inline unsigned getCheerpDefaultDataAS(const llvm::Triple& T) {
	return getCheerpDataASForSection(T.isCheerpWasm());
}
inline unsigned getCheerpDefaultFunctionAS(const llvm::Triple& T) {
	return getCheerpFunctionASForSection(T.isCheerpWasm());
}

} // namespace cheerp

#endif // _CHEERP_ADDRESS_SPACES_H
