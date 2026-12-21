//===-- Cheerp/IdenticalCodeFolding.cpp - Remove duplicate functions/globals --===//
//
//                     Cheerp: The C++ compiler for the Web
//
// This file is distributed under the Apache License v2.0 with LLVM Exceptions.
// See LICENSE.TXT for details.
//
// Copyright 2017-2023 Leaning Technologies
//
//===----------------------------------------------------------------------===//

#pragma once

#include "llvm/ADT/DenseMap.h"
#include "llvm/IR/DataLayout.h"
#include "llvm/IR/Module.h"
#include "llvm/IR/PassManager.h"
#include "llvm/Cheerp/LinearMemoryHelper.h"
#include "llvm/ADT/Hashing.h"
#include "llvm/ADT/SmallSet.h"

#include <unordered_map>

namespace cheerp
{
class GlobalDepsAnalyzer;

struct pair_hash {
	template <class T1, class T2>
	std::size_t operator () (const std::pair<T1,T2> &p) const {
		auto h1 = std::hash<T1>{}(p.first);
		auto h2 = std::hash<T2>{}(p.second);
		return llvm::hashing::detail::hash_16_bytes(h1, h2);
	}
};

/**
 * Determine which globals (variables and functions) can be folded since they
 * are identical.
 */
class IdenticalCodeFolding
{
public:
	IdenticalCodeFolding();

	bool runOnModule(llvm::Module&);

private:
	// Maps each instruction of the first function to the equivalent one in the second
	typedef llvm::DenseMap<const llvm::Instruction*, const llvm::Instruction*> EquivalentInstructions;
	EquivalentInstructions equivalentInstructions;
	uint64_t hashFunction(llvm::Function& F);

	bool equivalentFunction(const llvm::Function* A, const llvm::Function* B);
	bool equivalentCallee(const llvm::Function* A, const llvm::Function* B);
	bool equivalentBlock(const llvm::BasicBlock* A, const llvm::BasicBlock* B);
	bool equivalentInstruction(const llvm::Instruction* A, const llvm::Instruction* B);
	bool hasSameMetadata(const llvm::Instruction* A, const llvm::Instruction* B);
	bool equivalentOperand(const llvm::Value* A, const llvm::Value* B);
	bool equivalentConstant(const llvm::Constant* A, const llvm::Constant* B);
	bool equivalentType(const llvm::Type* A, const llvm::Type* B);
	bool equivalentGep(const llvm::GetElementPtrInst* A, const llvm::GetElementPtrInst* B);
	bool ignoreInstruction(const llvm::Instruction* I);
	bool hasSameIntegerBitWidth(const llvm::Type* A, const llvm::Type* B);
	bool isStaticIndirectFunction(const llvm::Value* A);
	bool isFunctionExternal(const llvm::Function* F);

	void mergeTBAA(llvm::Function* F, llvm::Function* G);
	void mergeTwoFunctions(llvm::Function* F, llvm::Function* G);

	const llvm::DataLayout *DL;

	std::unordered_map<std::pair<const llvm::Function*, const llvm::Function*>, bool, pair_hash> functionEquivalence;
	std::unordered_map<const llvm::Function*, bool> externalFunctionMapping;
	std::vector<llvm::Function*> deleteList;
};

class HashAccumulator64 {
	uint64_t hash;
public:
	HashAccumulator64() {
		// Initialize to random constant, so the state isn't zero.
		hash = 0x6acaa36bef8325c5ULL;
	}
	void add(uint64_t value) {
		hash = llvm::hashing::detail::hash_16_bytes(hash, value);
	}
	uint64_t getHash() {
		return hash;
	}
};

class IdenticalCodeFoldingPass : public llvm::PassInfoMixin<IdenticalCodeFoldingPass> {
public:
	llvm::PreservedAnalyses run(llvm::Module& M, llvm::ModuleAnalysisManager& MAM);
	static bool isRequired() { return true;}
};


}
