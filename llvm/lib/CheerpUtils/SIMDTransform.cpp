//===-- SIMDTransform.cpp - Cheerp helper -------------------------===//
//
//                     Cheerp: The C++ compiler for the Web
//
// This file is distributed under the Apache License v2.0 with LLVM Exceptions.
// See LICENSE.TXT for details.
//
// Copyright 2022-2023 Leaning Technologies
//
//===----------------------------------------------------------------------===//

#include "llvm/Cheerp/SIMDTransform.h"
#include "llvm/Cheerp/GlobalDepsAnalyzer.h"
#include "llvm/Cheerp/LinearMemoryHelper.h"
#include "llvm/IR/Instruction.h"
#include "llvm/IR/BasicBlock.h"
#include "llvm/IR/InstIterator.h"
#include "llvm/IR/Verifier.h"
#include "llvm/IR/IRBuilder.h"

using namespace llvm;

namespace cheerp
{

bool SIMDTransformPass::lowerExtractOrInsert(Instruction& I)
{
	bool extract = I.getOpcode() == Instruction::ExtractElement;
	Function* F = I.getFunction();
	Value* vec = I.getOperand(0);
	assert(vec->getType()->isVectorTy());
	Type* elementType = cast<VectorType>(vec->getType())->getElementType();
	Value *variableOp = extract ? I.getOperand(1) : I.getOperand(2);
	IRBuilder<> Builder(&I);
	AllocaInst*& extractInsertAlloca = extractInsertAllocas[vec->getType()];
	if (extractInsertAlloca == nullptr)
	{
		Builder.SetInsertPoint(F->getEntryBlock().getFirstNonPHI());
		extractInsertAlloca = Builder.CreateAlloca(vec->getType());
		Builder.SetInsertPoint(&I);
	}
	Value* indexes[] = { variableOp };
	Value* bitcast = Builder.CreateBitCast(extractInsertAlloca, elementType->getPointerTo());
	Value* gep = Builder.CreateInBoundsGEP(elementType, bitcast, indexes);
	Builder.CreateStore(vec, extractInsertAlloca);
	Value* load;
	if (extract)
		load = Builder.CreateLoad(elementType, gep);
	else
	{
		Builder.CreateStore(I.getOperand(1), gep);
		load = Builder.CreateLoad(vec->getType(), extractInsertAlloca);
	}
	I.replaceAllUsesWith(load);
	deleteList.push_back(&I);
	return false;
}

bool SIMDTransformPass::lowerReduceIntrinsic(IntrinsicInst& I)
{
	// Reduce intrinsics are either a simple binary operation done multiple times,
	// or an intrinsic done multiple times. None are supported in SIMD. We extract
	// all of the elements, and do the operations on the elements.
	Intrinsic::ID id = I.getIntrinsicID();
	bool fBinOp = (id == Intrinsic::vector_reduce_fadd || id == Intrinsic::vector_reduce_fmul);
	Value* vecOp = fBinOp ? I.getOperand(1) : I.getOperand(0);
	const FixedVectorType* vecType = cast<FixedVectorType>(vecOp->getType());
	const unsigned amount = vecType->getNumElements();
	Type* elType = vecType->getElementType();
	IRBuilder<> Builder(&I);
	SmallVector<Value*, 16> values;
	for (unsigned i = 0; i < amount; i++)
		values.push_back(Builder.CreateExtractElement(vecOp, i));
	Value* total = fBinOp ? I.getOperand(0) : values[0];
	bool binop = (id == Intrinsic::vector_reduce_fadd || id == Intrinsic::vector_reduce_fmul ||
				id == Intrinsic::vector_reduce_add || id == Intrinsic::vector_reduce_mul ||
				id == Intrinsic::vector_reduce_and || id == Intrinsic::vector_reduce_or ||
				id == Intrinsic::vector_reduce_xor);
	if (binop)
	{
		Instruction::BinaryOps opcode;
		if (id == Intrinsic::vector_reduce_fadd)
			opcode = Instruction::FAdd;
		else if (id == Intrinsic::vector_reduce_fmul)
			opcode = Instruction::FMul;
		else if (id == Intrinsic::vector_reduce_add)
			opcode = Instruction::Add;
		else if (id == Intrinsic::vector_reduce_mul)
			opcode = Instruction::Mul;
		else if (id == Intrinsic::vector_reduce_and)
			opcode = Instruction::And;
		else if (id == Intrinsic::vector_reduce_or)
			opcode = Instruction::Or;
		else if (id == Intrinsic::vector_reduce_xor)
			opcode = Instruction::Xor;
		unsigned start = fBinOp ? 0 : 1;
		for (unsigned i = start; i < amount; i++)
			total = Builder.CreateBinOp(opcode, total, values[i]);
	}
	else
	{
		Intrinsic::ID loweredID;
		if (id == Intrinsic::vector_reduce_smax)
			loweredID = Intrinsic::smax;
		else if (id == Intrinsic::vector_reduce_smin)
			loweredID = Intrinsic::smin;
		else if (id == Intrinsic::vector_reduce_umax)
			loweredID = Intrinsic::umax;
		else if (id == Intrinsic::vector_reduce_umin)
			loweredID = Intrinsic::umin;
		else if (id == Intrinsic::vector_reduce_fmax)
			loweredID = Intrinsic::maxnum;
		else if (id == Intrinsic::vector_reduce_fmin)
			loweredID = Intrinsic::minnum;
		else
			llvm::report_fatal_error("Unrecognized intrinsic");
		std::vector<Type *> argTypes = { elType };
		Function* intrinsic = Intrinsic::getDeclaration(I.getModule(), loweredID, argTypes);
		for (unsigned i = 1; i < amount; i++)
			total = Builder.CreateCall(intrinsic, {total, values[i]});
	}
	I.replaceAllUsesWith(total);
	deleteList.push_back(&I);
	return false;
}

bool SIMDTransformPass::lowerBinaryIntrinsic(IntrinsicInst& I)
{
	// Lower this to extract elements on both input vectors.
	// Then do the intrinsic on the individual elements.
	// Then insert element into a result vector.
	Intrinsic::ID id = I.getIntrinsicID();
	const FixedVectorType* vecType = cast<FixedVectorType>(I.getType());
	Type* elType = vecType->getElementType();
	const unsigned amount = vecType->getNumElements();
	IRBuilder<> Builder(&I);
	std::vector<Type *> argTypes = { elType };
	Function* intrinsic = Intrinsic::getDeclaration(I.getModule(), id, argTypes);
	Value* newVector = UndefValue::get(I.getType());
	for (unsigned i = 0; i < amount; i++)
	{
		Value* extract1 = Builder.CreateExtractElement(I.getOperand(0), i);
		Value* extract2 = Builder.CreateExtractElement(I.getOperand(1), i);
		Value* call = Builder.CreateCall(intrinsic, {extract1, extract2});
		newVector = Builder.CreateInsertElement(newVector, call, i);
	}
	I.replaceAllUsesWith(newVector);
	deleteList.push_back(&I);
	return false;
}

bool SIMDTransformPass::lowerUnaryIntrinsic(IntrinsicInst& I)
{
	// Lower this to extract every element, do the intrinsic on
	// the individual elements, and insert into a result vector.
	Intrinsic::ID id = I.getIntrinsicID();
	const FixedVectorType* vecType = cast<FixedVectorType>(I.getType());
	Type* elType = vecType->getElementType();
	const unsigned amount = vecType->getNumElements();
	IRBuilder<> Builder(&I);
	std::vector<Type *> argTypes = { elType };
	Function* intrinsic = Intrinsic::getDeclaration(I.getModule(), id, argTypes);
	Value* newVector = UndefValue::get(I.getType());
	for (unsigned i = 0; i < amount; i++)
	{
		Value* extract = Builder.CreateExtractElement(I.getOperand(0), i);
		Value* call = Builder.CreateCall(intrinsic, {extract});
		newVector = Builder.CreateInsertElement(newVector, call, i);
	}
	I.replaceAllUsesWith(newVector);
	deleteList.push_back(&I);
	return false;
}

bool SIMDTransformPass::lowerIntrinsic(Instruction& I)
{
	// This function will pick up on intrinsics that are not supported
	// by Wasm SIMD and lower them.
	IntrinsicInst& ii = cast<IntrinsicInst>(I);
	switch (ii.getIntrinsicID())
	{
		case Intrinsic::vector_reduce_fadd:
		case Intrinsic::vector_reduce_fmul:
		case Intrinsic::vector_reduce_add:
		case Intrinsic::vector_reduce_mul:
		case Intrinsic::vector_reduce_and:
		case Intrinsic::vector_reduce_or:
		case Intrinsic::vector_reduce_xor:
		case Intrinsic::vector_reduce_smax:
		case Intrinsic::vector_reduce_smin:
		case Intrinsic::vector_reduce_umax:
		case Intrinsic::vector_reduce_umin:
		case Intrinsic::vector_reduce_fmax:
		case Intrinsic::vector_reduce_fmin:
			return lowerReduceIntrinsic(ii);
		case Intrinsic::smax:
		case Intrinsic::smin:
		case Intrinsic::umax:
		case Intrinsic::umin:
		{
			// Max and min intrinsics are not supported for i64x2 vectors.
			if (!ii.getType()->isVectorTy())
				return false;
			const FixedVectorType* vecType = cast<FixedVectorType>(ii.getType());
			if (!vecType->getElementType()->isIntegerTy(64))
				return false;
			return lowerBinaryIntrinsic(ii);
		}
		case Intrinsic::sadd_sat:
		case Intrinsic::ssub_sat:
			if (!ii.getType()->isVectorTy())
				return false;
			return lowerSaturatingIntrinsic(ii);
		case Intrinsic::pow:
		case Intrinsic::copysign:
		case Intrinsic::minnum:
		case Intrinsic::maxnum:
			if (!ii.getType()->isVectorTy())
				return false;
			return lowerBinaryIntrinsic(ii);
		case Intrinsic::round:
		case Intrinsic::sin:
		case Intrinsic::cos:
		case Intrinsic::exp:
		case Intrinsic::exp2:
		case Intrinsic::log:
		case Intrinsic::log10:
		case Intrinsic::log2:
			if (!ii.getType()->isVectorTy())
				return false;
			return lowerUnaryIntrinsic(ii);
	}
	return false;
}

bool SIMDTransformPass::lowerBitShift(Instruction& I)
{
	// This function will lower bit shift operations that take a vector as their second operand,
	// since WebAssembly does not support this.
	Value* secondOp = I.getOperand(1);
	if (!secondOp->getType()->isVectorTy())
		return false;
	const FixedVectorType* vecType = cast<FixedVectorType>(I.getType());
	if (getVectorBitwidth(vecType) > 128)
		return false;

	Intrinsic::ID intrID;
	unsigned opcode = I.getOpcode();
	if (opcode == Instruction::Shl)
		intrID = Intrinsic::cheerp_wasm_shl;
	else if (opcode == Instruction::AShr)
		intrID = Intrinsic::cheerp_wasm_shr_s;
	else
		intrID = Intrinsic::cheerp_wasm_shr_u;
	assert(isa<ConstantDataVector>(secondOp) || isa<Instruction>(secondOp));
	IRBuilder<> Builder(&I);
	const ConstantDataVector* cdv = dyn_cast<ConstantDataVector>(secondOp);
	const CallInst* callInst = dyn_cast<CallInst>(secondOp);
	if (cdv && cdv->isSplat())
	{
		ConstantInt* splatValue = cast<ConstantInt>(cdv->getSplatValue());
		ConstantInt* shiftValue = Builder.getInt32(splatValue->getZExtValue());
		std::vector<Type *> argTypes = { I.getType(), I.getType(), shiftValue->getType() };
		Function* intrinsic = Intrinsic::getDeclaration(I.getModule(), intrID, argTypes);
		CallInst* ci = Builder.CreateCall(intrinsic, {I.getOperand(0), shiftValue});
		I.replaceAllUsesWith(ci);
		deleteList.push_back(&I);
	}
	else if (callInst && callInst->getIntrinsicID() == Intrinsic::cheerp_wasm_splat)
	{
		std::vector<Type *> argTypes = { I.getType(), I.getType(), callInst->getOperand(0)->getType() };
		Function* intrinsic = Intrinsic::getDeclaration(I.getModule(), intrID, argTypes);
		CallInst* ci = Builder.CreateCall(intrinsic, {I.getOperand(0), callInst->getOperand(0) });
		I.replaceAllUsesWith(ci);
		deleteList.push_back(&I);
		if (secondOp->hasOneUse())
			deleteList.push_back(cast<Instruction>(secondOp));
	}
	else
		// General lower case.
		return lowerGeneralUnsupportedVectorOperation(I);
	return false;
}

bool SIMDTransformPass::lowerSplat(Instruction &I)
{
	// Try to see if this instruction was originally a splat.
	// We know this if we find a shufflevector instruction, that has a zero mask, and it's first operand
	// is an insert element used only once, which inserts into the first element of a vector.
	const ShuffleVectorInst& svi = cast<ShuffleVectorInst>(I);
	const FixedVectorType* vecType = cast<FixedVectorType>(svi.getType());
	if (getVectorBitwidth(vecType) > 128)
		return false;
	if (svi.isZeroEltSplat())
	{
		Value* firstOp = svi.getOperand(0);
		if (!firstOp->hasOneUse())
			return false;
		if (const InsertElementInst* iei = dyn_cast<InsertElementInst>(firstOp))
		{
			if (const ConstantInt* index = dyn_cast<ConstantInt>(iei->getOperand(2)))
			{
				if (index->getZExtValue() != 0)
					return false;
				IRBuilder<> Builder((Instruction*)iei);
				std::vector<Type *> argTypes { iei->getType(), iei->getOperand(1)->getType() };
				Function* splatIntrinsic = Intrinsic::getDeclaration(I.getModule(), Intrinsic::cheerp_wasm_splat, argTypes);
				CallInst* ci = Builder.CreateCall(splatIntrinsic, { iei->getOperand(1) });
				I.replaceAllUsesWith(ci);
				deleteList.push_back(&I);
				deleteList.push_back((Instruction*)firstOp);
			}
		}
	}
	return false;
}

bool SIMDTransformPass::lowerGeneralUnsupportedVectorOperation(Instruction& I)
{
	// This function will lower instructions that are not defined to be done on 2 vectors in SIMD.
	// It will extract values 1 by 1 from both vectors, do the operation, and store the results.
	unsigned opcode = I.getOpcode();
	IRBuilder<> Builder(&I);
	Value* firstOp = I.getOperand(0);
	Value* secondOp = I.getOperand(1);
	const FixedVectorType* vecType = cast<FixedVectorType>(I.getType());
	int amount = vecType->getNumElements();
	Value* newVector = UndefValue::get(I.getType());
	for (int i = 0; i < amount; i++)
	{
		Value* subOp1 = Builder.CreateExtractElement(firstOp, i);
		Value* subOp2 = Builder.CreateExtractElement(secondOp, i);
		Value* shiftedValue = Builder.CreateBinOp((Instruction::BinaryOps)opcode, subOp1, subOp2);
		newVector = Builder.CreateInsertElement(newVector, shiftedValue, i);
	}
	I.replaceAllUsesWith(newVector);
	deleteList.push_back(&I);
	return false;
}

bool SIMDTransformPass::lowerVectorToScalarBitcast(Instruction& I)
{
	// This function will lower a bitcast from a vector to a scalar type.
	// The result has the bits that the vector has in memory, so the first element is in the lowest bits.
	IRBuilder<> Builder(&I);
	Value* srcVec = I.getOperand(0);
	const FixedVectorType* vecType = cast<FixedVectorType>(srcVec->getType());
	const unsigned num = vecType->getNumElements();
	const unsigned elementBits = vecType->getScalarSizeInBits();
	Type* destType = I.getType();
	// The elements are assembled as an integer, a floating point result is cast from it at the end
	IntegerType* intType = Builder.getIntNTy(destType->getPrimitiveSizeInBits());
	assert(num * elementBits == intType->getBitWidth());

	Value* newValue = nullptr;
	for (unsigned i = 0; i < num; i++)
	{
		Value* element = Builder.CreateExtractElement(srcVec, i);
		if (!element->getType()->isIntegerTy())
			element = Builder.CreateBitCast(element, Builder.getIntNTy(elementBits));
		element = Builder.CreateZExt(element, intType);
		if (i != 0)
			element = Builder.CreateShl(element, i * elementBits);
		newValue = newValue ? Builder.CreateOr(newValue, element) : element;
	}
	if (destType != intType)
		newValue = Builder.CreateBitCast(newValue, destType);
	// Replace the uses of the bitcast with the newly created value.
	I.replaceAllUsesWith(newValue);
	deleteList.push_back(&I);
	return false;
}

bool SIMDTransformPass::lowerSaturatingIntrinsic(IntrinsicInst& I)
{
	// The unsigned ones are expanded later with a comparison and a select, which is fine
	// for vectors too. We expand the signed ones here, with operations on the whole vector.
	// NOTE: Wasm SIMD has saturating opcodes for 8-bit and 16-bit lanes, the writer does not use them
	const bool isAdd = I.getIntrinsicID() == Intrinsic::sadd_sat;
	const unsigned width = I.getType()->getScalarSizeInBits();
	IRBuilder<> Builder(&I);
	Value* a = I.getOperand(0);
	Value* b = I.getOperand(1);
	Value* zero = Constant::getNullValue(I.getType());
	Value* signedMin = ConstantInt::get(I.getType(), APInt::getSignedMinValue(width));
	Value* signedMax = ConstantInt::get(I.getType(), APInt::getSignedMaxValue(width));
	Value* res = isAdd ? Builder.CreateAdd(a, b) : Builder.CreateSub(a, b);
	// An addition overflows if both operands have the sign that the result does not have.
	// A subtraction overflows if the operands have different signs, and the result
	// does not have the sign of the first.
	Value* overflow = isAdd ?
		Builder.CreateAnd(Builder.CreateXor(a, res), Builder.CreateXor(b, res)) :
		Builder.CreateAnd(Builder.CreateXor(a, b), Builder.CreateXor(a, res));
	overflow = Builder.CreateICmpSLT(overflow, zero);
	Value* saturated = Builder.CreateSelect(Builder.CreateICmpSLT(a, zero), signedMin, signedMax);
	Value* newValue = Builder.CreateSelect(overflow, saturated, res);
	I.replaceAllUsesWith(newValue);
	deleteList.push_back(&I);
	return false;
}

bool SIMDTransformPass::needsCastLowering(const CastInst& I)
{
	// Wasm SIMD converts between floating point and 32-bit integers only, the writer
	// extends and truncates narrower integers around the conversion
	if (!I.getType()->isVectorTy())
		return false;
	switch (I.getOpcode())
	{
		case Instruction::FPToSI:
		case Instruction::FPToUI:
			return I.getType()->getScalarSizeInBits() > 32;
		case Instruction::SIToFP:
		case Instruction::UIToFP:
			return I.getOperand(0)->getType()->getScalarSizeInBits() > 32;
		default:
			return false;
	}
}

bool SIMDTransformPass::lowerCast(CastInst& I)
{
	// Extract every element, convert it on its own, and insert it into a result vector
	const FixedVectorType* vecType = cast<FixedVectorType>(I.getType());
	const unsigned amount = vecType->getNumElements();
	IRBuilder<> Builder(&I);
	Value* newVector = UndefValue::get(I.getType());
	for (unsigned i = 0; i < amount; i++)
	{
		Value* extract = Builder.CreateExtractElement(I.getOperand(0), i);
		Value* converted = Builder.CreateCast(I.getOpcode(), extract, vecType->getElementType());
		newVector = Builder.CreateInsertElement(newVector, converted, i);
	}
	I.replaceAllUsesWith(newVector);
	deleteList.push_back(&I);
	return false;
}

bool SIMDTransformPass::isVariableExtractOrInsert(Instruction& I)
{
	return (I.getOpcode() == Instruction::ExtractElement && !isa<ConstantInt>(I.getOperand(1))) || 
			(I.getOpcode() == Instruction::InsertElement && !isa<ConstantInt>(I.getOperand(2)));
}

PreservedAnalyses SIMDTransformPass::run(Function& F, FunctionAnalysisManager& FAM)
{
	extractInsertAllocas.clear();
	deleteList.clear();
	bool needToBreak = false;
	for (auto it = F.begin(); it != F.end(); it++)
	{
		BasicBlock& BB = *it;
		for (Instruction& I: BB)
		{
			// This will find certain instructions that do not allow variables as lane indexes and
			// instead use a store and a load.
			if (isVariableExtractOrInsert(I))
				needToBreak = lowerExtractOrInsert(I);
			else if (isa<IntrinsicInst>(I))
				needToBreak = lowerIntrinsic(I);
			else if ((I.getOpcode() == Instruction::Shl || I.getOpcode() == Instruction::AShr ||
					I.getOpcode() == Instruction::LShr) && I.getType()->isVectorTy())
				needToBreak = lowerBitShift(I);
			else if (I.getOpcode() == Instruction::ShuffleVector)
				needToBreak = lowerSplat(I);
			else if ((I.getOpcode() == Instruction::SDiv || I.getOpcode() == Instruction::UDiv ||
					I.getOpcode() == Instruction::URem || I.getOpcode() == Instruction::SRem)
					&& I.getType()->isVectorTy())
				needToBreak = lowerGeneralUnsupportedVectorOperation(I);
			// There is no multiplication of 8-bit lanes in Wasm SIMD
			else if (I.getOpcode() == Instruction::Mul && I.getType()->isVectorTy() &&
					I.getType()->getScalarSizeInBits() == 8)
				needToBreak = lowerGeneralUnsupportedVectorOperation(I);
			else if (isa<CastInst>(I) && needsCastLowering(cast<CastInst>(I)))
				needToBreak = lowerCast(cast<CastInst>(I));
			else if (isa<BitCastInst>(I) && I.getOperand(0)->getType()->isVectorTy()
					&& !I.getType()->isVectorTy())
				needToBreak = lowerVectorToScalarBitcast(I);
			if (needToBreak)
				break ;
		}
	}
	for (Instruction* I: deleteList)
		I->eraseFromParent();
	if (deleteList.empty())
		return PreservedAnalyses::all();
	PreservedAnalyses PA;
	PA.preserve<cheerp::GlobalDepsAnalysis>();
	PA.preserve<cheerp::LinearMemoryAnalysis>();
	return PA;
}

}
