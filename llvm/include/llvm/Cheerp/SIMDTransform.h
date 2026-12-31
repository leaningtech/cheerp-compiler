//===-- SIMDTransform.h - Cheerp helper -------------------------===//
//
//                     Cheerp: The C++ compiler for the Web
//
// This file is distributed under the Apache License v2.0 with LLVM Exceptions.
// See LICENSE.TXT for details.
//
// Copyright 2022-2023 Leaning Technologies
//
//===----------------------------------------------------------------------===//

#ifndef CHEERP_SIMD_TRANSFORM_H
#define CHEERP_SIMD_TRANSFORM_H

#include "llvm/ADT/DenseMap.h"
#include "llvm/IR/PassManager.h"
#include "llvm/IR/Instructions.h"
#include "llvm/IR/IntrinsicInst.h"

namespace cheerp{

using namespace llvm;

class SIMDTransformPass : public llvm::PassInfoMixin<SIMDTransformPass> {
private:
	bool lowerExtractOrInsert(llvm::Instruction& I);
	bool lowerReduceIntrinsic(llvm::IntrinsicInst& I);
	bool lowerBinaryIntrinsic(llvm::IntrinsicInst& I);
	bool lowerUnaryIntrinsic(llvm::IntrinsicInst& I);
	bool lowerIntrinsic(llvm::Instruction& I);
	bool lowerBitShift(llvm::Instruction& I);
	bool lowerSplat(llvm::Instruction& I);
	bool lowerGeneralUnsupportedVectorOperation(llvm::Instruction& I);
	bool lowerVectorToScalarBitcast(Instruction& I);
	bool lowerSaturatingIntrinsic(llvm::IntrinsicInst& I);
	bool lowerCast(llvm::CastInst& I);
	bool needsCastLowering(const llvm::CastInst& I);
	bool isVariableExtractOrInsert(llvm::Instruction& I);
	std::vector<llvm::Instruction*> deleteList;
	// One slot for each vector type, a vector is spilled there to access an element by a variable index
	llvm::DenseMap<llvm::Type*, llvm::AllocaInst*> extractInsertAllocas;
public:
	PreservedAnalyses run(llvm::Function& F, FunctionAnalysisManager& FAM);
	static bool isRequired() { return true;}
};

}
#endif
