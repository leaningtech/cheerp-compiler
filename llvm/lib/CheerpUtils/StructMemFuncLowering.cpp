//===-- StructMemFuncLowering.cpp - Cheerp helper -------------------------===//
//
//                     Cheerp: The C++ compiler for the Web
//
// This file is distributed under the Apache License v2.0 with LLVM Exceptions.
// See LICENSE.TXT for details.
//
// Copyright 2014-2023 Leaning Technologies
//
//===----------------------------------------------------------------------===//

#include "llvm/InitializePasses.h"
#include "llvm/Cheerp/CommandLine.h"
#include "llvm/Cheerp/StructMemFuncLowering.h"
#include "llvm/Cheerp/Utility.h"
#include "llvm/Analysis/InstructionSimplify.h"
#include "llvm/IR/Instructions.h"
#include "llvm/IR/Intrinsics.h"
#include "llvm/IR/IntrinsicInst.h"
#include "llvm/IR/MDBuilder.h"
#include "llvm/Support/raw_ostream.h"

using namespace llvm;

const unsigned INLINE_WRITE_LOOP_MAX = 128;

// NOTE: In linear memory the mem intrinsics that are not expanded become calls to the libc functions,
//       whose length is a 32-bit size_t. Optimizations may still create them with an i64 length.
static void truncateLengthToI32(CallInst* CI)
{
	Value* size = CI->getArgOperand(2);
	if(size->getType()->isIntegerTy(32))
		return;
	IRBuilder<> IRB(CI);
	CI->setArgOperand(2, IRB.CreateTrunc(size, IRB.getInt32Ty()));
	SmallVector<Type*, 3> overloadTypes;
	overloadTypes.push_back(CI->getArgOperand(0)->getType());
	if(isa<MemTransferInst>(CI))
		overloadTypes.push_back(CI->getArgOperand(1)->getType());
	overloadTypes.push_back(IRB.getInt32Ty());
	Function* F = CI->getCalledFunction();
	CI->setCalledFunction(Intrinsic::getDeclaration(F->getParent(), F->getIntrinsicID(), overloadTypes));
}

uint32_t StructMemFuncLowering::computeElemAlign(uint32_t baseAlign, uint32_t baseOffset)
{
	uint32_t ret = baseAlign;
	while(baseOffset % ret != 0)
		ret /= 2;
	return ret;
}

void StructMemFuncLowering::createMemFunc(IRBuilder<>* IRB, Value* baseDst, Value* baseSrc, Type* containingType, size_t size,
						SmallVector<Value*, 8>& indexes)
{
	Value* src = IRB->CreateGEP(containingType, baseSrc, indexes);
	Value* dst = IRB->CreateGEP(containingType, baseDst, indexes);
	assert(!cast<GetElementPtrInst>(src)->getResultElementType()->isArrayTy());
	// Create a type safe memcpy
	IRB->CreateMemCpy(dst, MaybeAlign(), src, MaybeAlign(), size, false, NULL, NULL, NULL, NULL, llvm::IRBuilderBase::CheerpTypeInfo(cast<GetElementPtrInst>(src)->getResultElementType()));
}

static Value* rawPointer(IRBuilder<>* IRB, Value* element, uint32_t offset, Type* type)
{
	unsigned AS = element->getType()->getPointerAddressSpace();
	if(offset != 0)
	{
		Type* int8Type = IRB->getInt8Ty();
		element = IRB->CreateBitCast(element, int8Type->getPointerTo(AS));
		element = IRB->CreateConstGEP1_32(int8Type, element, offset);
	}
	return IRB->CreateBitCast(element, type->getPointerTo(AS));
}

void StructMemFuncLowering::copyValue(IRBuilder<>* IRB, Type* type, Value* dst, Value* src, uint32_t align, SmallVector<Metadata*, 8>& aliasScopes, MDNode* aliasDomain)
{
	Instruction* element = IRB->CreateAlignedLoad(type, src, MaybeAlign(align));
	MDNode* newAliasScope = NULL;
	if(aliasDomain)
	{
		// This store can only alias the current element, but no other element
		element->setMetadata(LLVMContext::MD_noalias, MDNode::get(IRB->getContext(), aliasScopes));
	}
	Instruction* store = IRB->CreateAlignedStore(element, dst, MaybeAlign(align));
	if(aliasDomain)
	{
		MDBuilder MDB(IRB->getContext());
		newAliasScope = MDB.createAnonymousAliasScope(aliasDomain, "MemCpy");
		store->setMetadata(LLVMContext::MD_alias_scope, MDNode::get(IRB->getContext(), newAliasScope));
		aliasScopes.emplace_back(newAliasScope);
	}
}

void StructMemFuncLowering::createRawMemFunc(IRBuilder<>* IRB, Value* baseDst, Value* srcOrResetVal, bool isReset, Type* containingType, uint32_t baseAlign, uint32_t from, uint32_t to,
						SmallVector<Value*, 8>& indexes, SmallVector<Metadata*, 8>* aliasScopes, MDNode* aliasDomain)
{
	Value* elementDst = IRB->CreateGEP(containingType, baseDst, indexes);
	Value* elementSrc = isReset ? nullptr : IRB->CreateGEP(containingType, srcOrResetVal, indexes);
	// i64 can only be used in wasm mode
	const uint32_t maxSize = LinearOutput == Wasm ? 8 : 4;
	for(uint32_t offset = from; offset < to;)
	{
		// The widest integer that is aligned here and does not go past the end
		uint32_t size = std::min(maxSize, computeElemAlign(baseAlign, offset));
		while(size > to - offset)
			size /= 2;
		IntegerType* type = IntegerType::get(IRB->getContext(), size * 8);
		Value* dst = rawPointer(IRB, elementDst, offset, type);
		if(isReset)
			IRB->CreateAlignedStore(expandResetVal(IRB, srcOrResetVal, type), dst, MaybeAlign(size));
		else
			copyValue(IRB, type, dst, rawPointer(IRB, elementSrc, offset, type), size, *aliasScopes, aliasDomain);
		offset += size;
	}
}

void StructMemFuncLowering::recursiveCopy(IRBuilder<>* IRB, Value* baseDst, Value* baseSrc, Type* curType, Type* containingType,
						Type* indexType, uint32_t baseAlign, uint32_t extent, SmallVector<Value*, 8>& indexes, SmallVector<Metadata*, 8>& aliasScopes, MDNode* aliasDomain)
{
	// For aggregates we push a new index and overwrite it for each element
	if(StructType* ST=dyn_cast<StructType>(curType))
	{
		assert(baseDst->getType() == containingType->getPointerTo(baseDst->getType()->getPointerAddressSpace()));
		if (ST->hasByteLayout())
			return createMemFunc(IRB, baseDst, baseSrc, containingType, DL->getTypeAllocSize(curType), indexes);
		if(ST->getNumElements() == 0)
			return createRawMemFunc(IRB, baseDst, baseSrc, /*isReset*/false, containingType, baseAlign, 0, extent, indexes, &aliasScopes, aliasDomain);
		indexes.push_back(NULL);
		const StructLayout* SL = DL->getStructLayout(ST);
		for(uint32_t i=0;i<ST->getNumElements();i++)
		{
			indexes.back() = ConstantInt::get(indexType, i);
			uint32_t elemAlign = computeElemAlign(baseAlign, SL->getElementOffset(i));
			// The padding after an element is copied with it
			uint32_t elemExtent = 0;
			if(extent)
				elemExtent = (i + 1 < ST->getNumElements() ? SL->getElementOffset(i + 1) : extent) - SL->getElementOffset(i);
			recursiveCopy(IRB, baseDst, baseSrc, ST->getElementType(i), containingType, indexType, elemAlign, elemExtent, indexes, aliasScopes, aliasDomain);
		}
		indexes.pop_back();
	}
	else if(ArrayType* AT=dyn_cast<ArrayType>(curType))
	{
		Type* elementType = AT->getElementType();
		uint32_t elemSize = DL->getTypeAllocSize(elementType);
		uint32_t arraySize = elemSize * AT->getNumElements();
		indexes.push_back(NULL);
		if(AT->getNumElements() > 6)
		{
			// Create a loop instead of unrolling
			llvm::BasicBlock* prevBlock=IRB->GetInsertBlock();
			BasicBlock* arrayLoop=BasicBlock::Create(IRB->getContext(), "arrayloop", prevBlock->getParent());
			BasicBlock* afterLoop=BasicBlock::Create(IRB->getContext(), "afterloop", prevBlock->getParent());
			IRB->CreateBr(arrayLoop);
			IRB->SetInsertPoint(arrayLoop);
			llvm::PHINode* index=IRB->CreatePHI(indexType, 2);
			index->addIncoming(ConstantInt::get(indexType, 0), prevBlock);
			indexes.back() = index;
			recursiveCopy(IRB, baseDst, baseSrc, elementType, containingType, indexType, DL->getABITypeAlignment(elementType), extent ? elemSize : 0, indexes, aliasScopes, aliasDomain);
			Value* incrementedIndex = IRB->CreateAdd(index, ConstantInt::get(indexType, 1));
			index->addIncoming(incrementedIndex, IRB->GetInsertBlock());
			Value* finishedLooping=IRB->CreateICmp(CmpInst::ICMP_EQ, ConstantInt::get(indexType, AT->getNumElements()), incrementedIndex);
			IRB->CreateCondBr(finishedLooping, afterLoop, arrayLoop);
			IRB->SetInsertPoint(afterLoop);
		}
		else
		{
			for(uint32_t i=0;i<AT->getNumElements();i++)
			{
				indexes.back() = ConstantInt::get(indexType, i);
				uint32_t elemAlign = computeElemAlign(baseAlign, elemSize * i);
				recursiveCopy(IRB, baseDst, baseSrc, elementType, containingType, indexType, elemAlign, extent ? elemSize : 0, indexes, aliasScopes, aliasDomain);
			}
		}
		indexes.pop_back();
		// The padding after the array
		if(extent > arraySize)
			createRawMemFunc(IRB, baseDst, baseSrc, /*isReset*/false, containingType, baseAlign, arraySize, extent, indexes, &aliasScopes, aliasDomain);
	}
	else
	{
		assert(baseSrc->getType() == containingType->getPointerTo(baseSrc->getType()->getPointerAddressSpace()));
		assert(baseSrc->getType() == baseDst->getType());
		Type* loadType = GetElementPtrInst::getIndexedType(containingType, indexes);
		// With padding after the value, copy both as integers: usually a single wider one
		if(extent > DL->getTypeStoreSize(loadType))
			return createRawMemFunc(IRB, baseDst, baseSrc, /*isReset*/false, containingType, baseAlign, 0, extent, indexes, &aliasScopes, aliasDomain);

		Value* elementSrc = IRB->CreateGEP(containingType, baseSrc, indexes);
		Value* elementDst = IRB->CreateGEP(containingType, baseDst, indexes);
		assert(loadType->getPointerTo(elementSrc->getType()->getPointerAddressSpace()) == elementSrc->getType());
		copyValue(IRB, loadType, elementDst, elementSrc, baseAlign, aliasScopes, aliasDomain);
	}
}

Value* StructMemFuncLowering::expandResetVal(IRBuilder<>* IRB, Value* resetVal, IntegerType* IT)
{
	int bitWidth = IT->getBitWidth();
	// We need to expand the resetVal 8-bit value to the right size
	Value* expandedResetVal = IRB->CreateZExtOrTrunc(resetVal,IT);
	Value* computedResetVal = expandedResetVal;
	for(int i=8;i<bitWidth;i+=8)
	{
		computedResetVal=IRB->CreateShl(computedResetVal, 8);
		computedResetVal=IRB->CreateOr(computedResetVal, expandedResetVal);
	}
	return computedResetVal;
}

void StructMemFuncLowering::recursiveReset(IRBuilder<>* IRB, Value* baseDst, Value* resetVal, Type* curType, Type* containingType,
						Type* indexType, uint32_t baseAlign, uint32_t extent, SmallVector<Value*, 8>& indexes)
{
	// With padding after a value, reset both as integers: usually a single wider one
	if(!curType->isAggregateType() && extent > DL->getTypeStoreSize(curType))
		return createRawMemFunc(IRB, baseDst, resetVal, /*isReset*/true, containingType, baseAlign, 0, extent, indexes, nullptr, nullptr);
	// For aggregates we push a new index and overwrite it for each element
	if(StructType* ST=dyn_cast<StructType>(curType))
	{
		if(ST->getNumElements() == 0)
			return createRawMemFunc(IRB, baseDst, resetVal, /*isReset*/true, containingType, baseAlign, 0, extent, indexes, nullptr, nullptr);
		indexes.push_back(NULL);
		const StructLayout* SL = DL->getStructLayout(ST);
		for(uint32_t i=0;i<ST->getNumElements();i++)
		{
			indexes.back() = ConstantInt::get(indexType, i);
			uint32_t elemAlign = computeElemAlign(baseAlign, SL->getElementOffset(i));
			// The padding after an element is reset with it
			uint32_t elemExtent = 0;
			if(extent)
				elemExtent = (i + 1 < ST->getNumElements() ? SL->getElementOffset(i + 1) : extent) - SL->getElementOffset(i);
			recursiveReset(IRB, baseDst, resetVal, ST->getElementType(i), containingType, indexType, elemAlign, elemExtent, indexes);
		}
		indexes.pop_back();
	}
	else if(ArrayType* AT=dyn_cast<ArrayType>(curType))
	{
		Type* elementType = AT->getElementType();
		uint32_t elemSize = DL->getTypeAllocSize(elementType);
		uint32_t arraySize = elemSize * AT->getNumElements();
		indexes.push_back(NULL);
		if(AT->getNumElements() > 6)
		{
			// Create a loop instead of unrolling
			llvm::BasicBlock* prevBlock=IRB->GetInsertBlock();
			BasicBlock* arrayLoop=BasicBlock::Create(IRB->getContext(), "arrayloop", prevBlock->getParent());
			BasicBlock* afterLoop=BasicBlock::Create(IRB->getContext(), "afterloop", prevBlock->getParent());
			IRB->CreateBr(arrayLoop);
			IRB->SetInsertPoint(arrayLoop);
			llvm::PHINode* index=IRB->CreatePHI(indexType, 2);
			index->addIncoming(ConstantInt::get(indexType, 0), prevBlock);
			indexes.back() = index;
			recursiveReset(IRB, baseDst, resetVal, elementType, containingType, indexType, DL->getABITypeAlignment(elementType), extent ? elemSize : 0, indexes);
			Value* incrementedIndex = IRB->CreateAdd(index, ConstantInt::get(indexType, 1));
			index->addIncoming(incrementedIndex, IRB->GetInsertBlock());
			Value* finishedLooping=IRB->CreateICmp(CmpInst::ICMP_EQ, ConstantInt::get(indexType, AT->getNumElements()), incrementedIndex);
			IRB->CreateCondBr(finishedLooping, afterLoop, arrayLoop);
			IRB->SetInsertPoint(afterLoop);
		}
		else
		{
			for(uint32_t i=0;i<AT->getNumElements();i++)
			{
				indexes.back() = ConstantInt::get(indexType, i);
				uint32_t elemAlign = computeElemAlign(baseAlign, elemSize * i);
				recursiveReset(IRB, baseDst, resetVal, elementType, containingType, indexType, elemAlign, extent ? elemSize : 0, indexes);
			}
		}
		indexes.pop_back();
		// The padding after the array
		if(extent > arraySize)
			createRawMemFunc(IRB, baseDst, resetVal, /*isReset*/true, containingType, baseAlign, arraySize, extent, indexes, nullptr, nullptr);
	}
	else if(IntegerType* IT=dyn_cast<IntegerType>(curType))
	{
		Value* computedResetVal = expandResetVal(IRB, resetVal, IT);
		assert(containingType->getPointerTo(baseDst->getType()->getPointerAddressSpace()) == baseDst->getType());
		Value* elementDst = IRB->CreateGEP(containingType, baseDst, indexes);
		IRB->CreateAlignedStore(computedResetVal, elementDst, MaybeAlign(baseAlign));
	}
	else if(FixedVectorType* VT = dyn_cast<FixedVectorType>(curType))
	{
		int bitWidth = cheerp::getVectorBitwidth(VT);
		assert(bitWidth == 128);

		// Create a vector from this 8-bit value
		Value* computedResetVal;
		if (ConstantInt* ci = dyn_cast<ConstantInt>(resetVal))
			computedResetVal = ConstantDataVector::getSplat(16, ci);
		else
		{
			// Create a vector from splatting the resetValue
			std::vector<Type*> argTypes = { curType, resetVal->getType() };
			BasicBlock* BB = IRB->GetInsertBlock();
			Function* splatIntrinsic = Intrinsic::getDeclaration(BB->getModule(), Intrinsic::cheerp_wasm_splat, argTypes);
			computedResetVal = IRB->CreateCall(splatIntrinsic, { resetVal });
		}
		assert(containingType->getPointerTo(baseDst->getType()->getPointerAddressSpace()) == baseDst->getType());
		Value* elementDst = IRB->CreateGEP(containingType, baseDst, indexes);
		IRB->CreateAlignedStore(computedResetVal, elementDst, MaybeAlign(baseAlign));
	}
	else if(curType->isFloatTy() || curType->isDoubleTy())
	{
		// Only constant values are supported
		// TODO: Stop non constant in the frontend
		uint8_t constResetVal = cast<ConstantInt>( resetVal )->getZExtValue();
		int bytesNum = curType->isFloatTy() ? 4 : 8;
		uint64_t floatConstant = 0;
		for(int i=0;i<bytesNum;i++)
		{
			floatConstant <<= 8;
			floatConstant |= constResetVal;
		}
		Value* floatResetVal = NULL;
		if(curType->isFloatTy())
			floatResetVal = ConstantFP::get(curType->getContext(), APFloat(APFloat::IEEEsingle(), floatConstant));
		else
			floatResetVal = ConstantFP::get(curType->getContext(), APFloat(APFloat::IEEEdouble(), floatConstant));
		assert(containingType->getPointerTo(baseDst->getType()->getPointerAddressSpace()) == baseDst->getType());
		Value* elementDst = IRB->CreateGEP(containingType, baseDst, indexes);
		IRB->CreateAlignedStore(floatResetVal, elementDst, MaybeAlign(baseAlign));
	}
	else if(PointerType* PT=dyn_cast<PointerType>(curType))
	{
		// Only constant NULL is supported
		// TODO: Stop non constant in the frontend
		assert(cast<ConstantInt>( resetVal )->getZExtValue() == 0);
		assert(containingType->getPointerTo(baseDst->getType()->getPointerAddressSpace()) == baseDst->getType());
		Value* elementDst = IRB->CreateGEP(containingType, baseDst, indexes);
		IRB->CreateAlignedStore(ConstantPointerNull::get(PT), elementDst, MaybeAlign(baseAlign));
	}
	else
	{
		assert(false && "Unexpected type while unrolling memset");
	}
}

// Create a generalized loop, the index is either incremented until elementsCount is reached
// or decremented from elementsCount-1 to 0. IRB already inserts inside currentBlock.
void StructMemFuncLowering::createGenericLoop(IRBuilder<>* IRB, BasicBlock* previousBlock, BasicBlock* endBlock, BasicBlock* currentBlock,
						Type* pointedType, Value* dst, Value* src, Value* elementsCount, MODE mode, uint32_t baseAlign, bool asmjs, const bool isForward)
{
	Type* int32Type = IntegerType::get(previousBlock->getContext(), 32);
	const bool needsLoop = !isa<ConstantInt>(elementsCount) || cast<ConstantInt>(elementsCount)->getZExtValue() != 1;

	Value* endPtr = NULL;

	//These are loop-invariants, so are moved to the end of the previous block
	{
		IRB->SetInsertPoint(previousBlock->getTerminator());
		if (needsLoop)
			endPtr = IRB->CreateInBoundsGEP(pointedType, dst, isForward ? elementsCount : ConstantInt::get(int32Type, 0));
		if (!isForward)
		{
			assert(mode == MEMMOVE);
			//Move src and dst past the end of the range (we copy backwards)
			src = IRB->CreateInBoundsGEP(pointedType, src, elementsCount);
			dst = IRB->CreateInBoundsGEP(pointedType, dst, elementsCount);
		}
		IRB->SetInsertPoint(currentBlock);
	}

	PHINode* srcPHI = NULL;
	PHINode* dstPHI = NULL;
	Value* srcVal = src;
	Value* dstVal = dst;
	unsigned AS = dst->getType()->getPointerAddressSpace();

	if(needsLoop)
	{
		if(mode != MEMSET)
		{
			srcPHI = IRB->CreatePHI(pointedType->getPointerTo(AS), 2);
			srcPHI->addIncoming(src, previousBlock);
			srcVal = srcPHI;
		}
		dstPHI = IRB->CreatePHI(pointedType->getPointerTo(AS), 2);
		dstPHI->addIncoming(dst, previousBlock);
		dstVal = dstPHI;
		baseAlign = DL->getABITypeAlignment(pointedType);
	}

	// Immediately decrement by one, so that we are accessing a valid elements
	if (!isForward)
	{
		srcVal = IRB->CreateInBoundsGEP(pointedType, srcVal, ConstantInt::get(int32Type, -1));
		dstVal = IRB->CreateInBoundsGEP(pointedType, dstVal, ConstantInt::get(int32Type, -1));
	}

	// In linear memory every byte of an element is copied or reset, also the padding of its type:
	// a union is typed as one of its members, and the padding of that one may be data of another
	const uint32_t extent = asmjs ? DL->getTypeAllocSize(pointedType) : 0;

	// Now, recursively descend into the object to copy all the values
	SmallVector<Value*, 8> indexes;
	indexes.push_back(ConstantInt::get(int32Type, 0));

	if (mode == MEMSET)
	{
		recursiveReset(IRB, dstVal, srcVal, pointedType, pointedType, int32Type, baseAlign, extent, indexes);
	}
	else
	{
		SmallVector<Metadata*, 8> aliasScopes;
		MDNode* newDomain = NULL;
		if(mode == MEMCPY)
		{
			MDBuilder MDB(IRB->getContext());
			newDomain = MDB.createAnonymousAliasScopeDomain("StructMemFuncLoweringDomain");
		}
		recursiveCopy(IRB, dstVal, srcVal, pointedType, pointedType, int32Type, baseAlign, extent, indexes, aliasScopes, newDomain);
	}

	if(needsLoop)
	{
		// Increment the pointer(s) now
		if (isForward)
		{
			if (mode != MEMSET)
				srcVal = IRB->CreateInBoundsGEP(pointedType, srcVal, ConstantInt::get(int32Type, 1));
			dstVal = IRB->CreateInBoundsGEP(pointedType, dstVal, ConstantInt::get(int32Type, 1));
		}

		// Close the loop for dst (and src)
		if(mode != MEMSET)
			srcPHI->addIncoming(srcVal, IRB->GetInsertBlock());
		dstPHI->addIncoming(dstVal, IRB->GetInsertBlock());

		// Check if we have finished, if not loop again
		Value* finishedLooping=IRB->CreateICmp(CmpInst::ICMP_EQ, endPtr, dstVal);
		IRB->CreateCondBr(finishedLooping, endBlock, currentBlock);
	}
	else
		IRB->CreateBr(endBlock);
}

// Create a forward loop, the index is incremented until elementsCount is reached. IRB already inserts inside currentBlock.
void StructMemFuncLowering::createForwardLoop(IRBuilder<>* IRB, BasicBlock* previousBlock, BasicBlock* endBlock, BasicBlock* currentBlock,
						Type* pointedType, Value* dst, Value* src, Value* elementsCount, MODE mode, uint32_t baseAlign, bool asmjs)
{
	createGenericLoop(IRB, previousBlock, endBlock, currentBlock, pointedType, dst, src, elementsCount, mode, baseAlign, asmjs, /*isForward*/true);
}

// Create a backward loop, the index is increment from elementsCount-1 to 0. IRB already inserts inside currentBlock.
void StructMemFuncLowering::createBackwardLoop(IRBuilder<>* IRB, BasicBlock* previousBlock, BasicBlock* endBlock, BasicBlock* currentBlock,
						Type* pointedType, Value* dst, Value* src, Value* elementsCount, uint32_t baseAlign, bool asmjs)
{
	createGenericLoop(IRB, previousBlock, endBlock, currentBlock, pointedType, dst, src, elementsCount, MODE::MEMMOVE, baseAlign, asmjs, /*isForward*/false);
}

bool StructMemFuncLowering::createLoops(llvm::BasicBlock& BB, llvm::BasicBlock* endLoop, llvm::Type* int32Type, llvm::Value* src, llvm::Value* dst, llvm::Value* size, llvm::Type* pointedType, MODE mode, uint32_t baseAlign, bool asmjs)
{
	assert(dst->getType() == src->getType() || mode==MEMSET);
	uint32_t byteSize = DL->getTypeAllocSize(pointedType);
	IRBuilder<> IRB(&BB);
	Value* fixedSize = IRB.CreateZExtOrTrunc(size, int32Type);
	Value* elementsCount=IRB.CreateUDiv(fixedSize, ConstantInt::get(int32Type, byteSize));
	Value* countIsZero=IRB.CreateICmp(CmpInst::ICMP_EQ, elementsCount, ConstantInt::get(int32Type, 0));
	// Handle the cases when countIsZero is a constant. This pass is the very last one in the LTO phase and inefficient code is left otherwise.
	ConstantInt* constantCondition = dyn_cast<ConstantInt>(countIsZero);
	if(constantCondition && !constantCondition->isZeroValue())
	{
		// Nothing to do
		return false;
	}
	BasicBlock* memfuncBody=BasicBlock::Create(BB.getContext(), "memfunc.body", BB.getParent());
	if(constantCondition && constantCondition->isZeroValue())
		IRB.CreateBr(memfuncBody);
	else
		IRB.CreateCondBr(countIsZero, endLoop, memfuncBody);
	IRB.SetInsertPoint(memfuncBody);
	if (mode == MEMMOVE)
	{
		// For memmove we need to check the relative ordering of src and dst and select a direction accordingly
		Value* srcAfterDst = IRB.CreateICmp(CmpInst::ICMP_UGE, src, dst);
		// Create two basic blocks, one is for the forward case, the other for the backward case
		BasicBlock* memmoveForward=BasicBlock::Create(BB.getContext(), "memmove.forward", BB.getParent());
		BasicBlock* memmoveBackward=BasicBlock::Create(BB.getContext(), "memmove.backward", BB.getParent());
		IRB.CreateCondBr(srcAfterDst, memmoveForward, memmoveBackward);
		// Do the forward side
		IRB.SetInsertPoint(memmoveForward);
		createForwardLoop(&IRB, memfuncBody, endLoop, memmoveForward, pointedType, dst, src, elementsCount, mode, baseAlign, asmjs);
		// Do the backward side
		IRB.SetInsertPoint(memmoveBackward);
		createBackwardLoop(&IRB, memfuncBody, endLoop, memmoveBackward, pointedType, dst, src, elementsCount, baseAlign, asmjs);
	}
	else //if(mode == MEMCPY || mode == MEMSET)
		createForwardLoop(&IRB, &BB, endLoop, memfuncBody, pointedType, dst, src, elementsCount, mode, baseAlign, asmjs);
	return true;
}

bool StructMemFuncLowering::runOnBlock(BasicBlock& BB, bool asmjs)
{
	BasicBlock::iterator it=BB.begin();
	BasicBlock::iterator itE=BB.end();
	for(;it!=itE;++it)
	{
		CallInst* CI=dyn_cast<CallInst>(it);
		if(!CI || !CI->getCalledFunction())
			continue;
		Function* F=CI->getCalledFunction();
		MODE mode = NONE;
		bool isInline = false;
		if(F->getIntrinsicID()==Intrinsic::memcpy)
			mode = MEMCPY;
		else if(F->getIntrinsicID()==Intrinsic::memcpy_inline)
		{
			mode = MEMCPY;
			isInline = true;
		}
		else if(F->getIntrinsicID()==Intrinsic::memmove)
			mode = MEMMOVE;
		else if(F->getIntrinsicID()==Intrinsic::memset)
			mode = MEMSET;
		else if(F->getIntrinsicID()==Intrinsic::memset_inline)
		{
			mode = MEMSET;
			isInline = true;
		}
		if(mode==NONE)
			continue;
		Type* pointedType = CI->getParamElementType(0);
		assert(pointedType);
		uint32_t alignInt = 0;
		//We want to decompose everything which is not a byte layout structure. memset is always decomposed.
		if(mode != MEMSET)
		{
			bool isByteLayout = isa<StructType>(pointedType) && cast<StructType>(pointedType)->hasByteLayout();
			if(isByteLayout && !isInline)
			{
				if(asmjs)
					truncateLengthToI32(CI);
				continue;
			}
			MemTransferInst* MTI = cast<MemTransferInst>(CI);
			alignInt = std::min(MTI->getSourceAlignment(), MTI->getDestAlignment());
		}
		else
		{
			alignInt = cast<MemSetInst>(CI)->getDestAlignment();
		}

		//We have a typed mem func on a struct
		//Decompose it in a loop
		Value* dst=CI->getOperand(0);
		//In MEMSET mode src is the value to be written
		Value* src=CI->getOperand(1);
		Value* size=CI->getOperand(2);

		// Remove address space casts to default address space
		if (AddrSpaceCastInst* ASCI = dyn_cast<AddrSpaceCastInst>(dst))
			if (ASCI->getDestAddressSpace() == 0)
				dst = ASCI->getPointerOperand();
		if (AddrSpaceCastInst* ASCI = dyn_cast<AddrSpaceCastInst>(src))
			if (ASCI->getDestAddressSpace() == 0)
				src = ASCI->getPointerOperand();

		unsigned AS = dst->getType()->getPointerAddressSpace();
		Type* int32Type = IntegerType::get(BB.getContext(), 32);
		assert(alignInt != 0);
		// Do not inline memory intrinsics with a large or non-constant size
		// argument, when in linear memory mode.
		// Prefer an untyped loop if we can use 8-byte wide unaligned load/store,
		// otherwise only use it if src/dst are non-type safe to begin with
		// A typed expansion might allow for better optimization of loads from the surrounding context
		ConstantInt *sizeConst = dyn_cast<ConstantInt>(size);
		bool useUntypedLoop = !WasmNoUnalignedMem || sizeConst == nullptr || sizeConst->getZExtValue() != DL->getTypeAllocSize(pointedType);
		if (!useUntypedLoop)
		{
			bool typeSafe = mode == MEMSET || dst->getType() == src->getType();
			if (!typeSafe)
				useUntypedLoop = true;
		}
		if (asmjs && useUntypedLoop) {
			// The inline variants always have a constant size and must always be expanded to a loop
			if (!sizeConst || (!isInline && sizeConst->getZExtValue() > INLINE_WRITE_LOOP_MAX))
			{
				truncateLengthToI32(CI);
				continue;
			}
			bool useUnaligned = LinearOutput == Wasm && !WasmNoUnalignedMem && mode != MEMMOVE;
			uint32_t effectiveAlignInt = alignInt;
			if(useUnaligned)
			{
				// In wasm unaligned memory accesses are allowed
				// NOTE: This would not be safe in MEMMOVE mode, we only have
				//       guaranteed non-overlap when the alignment is larger than the element size
				effectiveAlignInt = 0;
			}
			uint32_t sizeInt = sizeConst->getZExtValue();
			uint32_t elemSize = 1;
			if (!WasmNoSIMD && LinearOutput == Wasm && effectiveAlignInt % 16 == 0 && sizeInt >= 16) {
				if (mode == MEMSET)
					pointedType = FixedVectorType::get(IntegerType::get(BB.getContext(), 8), 16);
				else
					pointedType = FixedVectorType::get(IntegerType::get(BB.getContext(), 64), 2);
				elemSize = 16;
			}
			else if (LinearOutput == Wasm && effectiveAlignInt % 8 == 0 && sizeInt >= 8) {
				// i64 can only be used in wasm mode
				Type* int64Type = IntegerType::get(BB.getContext(), 64);
				pointedType = int64Type;
				elemSize = 8;
			} else if (effectiveAlignInt % 4 == 0 && sizeInt >= 4) {
				pointedType = int32Type;
				elemSize = 4;
			} else if (effectiveAlignInt % 2 == 0 && sizeInt >= 2) {
				pointedType = IntegerType::get(BB.getContext(), 16);
				elemSize = 2;
			} else {
				pointedType = IntegerType::get(BB.getContext(), 8);
			}
			// Unroll small loops
			// NOTE: Moving more than 1 element per iteration is only safe if there is no overlapping
			if(elemSize > 1 && mode != MEMMOVE && (sizeInt / elemSize <= 3)) {
				// Unrolling works by forging a virtual [N x pointedType] array for the memory
				pointedType = ArrayType::get(pointedType, sizeInt / elemSize);
				// The elem size is the whole array size, there may be an extra tail
				elemSize = sizeInt - (sizeInt % elemSize);
			}
			IRBuilder<> IRB(CI);
			dst = IRB.CreateBitCast(dst, pointedType->getPointerTo(AS));
			// In MEMSET mode src is the i8 value to write
			if(mode != MEMSET)
				src = IRB.CreateBitCast(src, pointedType->getPointerTo(AS));
			// We have found a good alignment above, check if we need to split the intrinsic to deal with an unaligned tail
			if(uint32_t tailSize = sizeInt % elemSize) {
				IRBuilder<> IRB(CI->getNextNode());
				uint32_t skipCount = sizeInt / elemSize;
				llvm::Value* tailDst = IRB.CreateGEP(pointedType, dst, ConstantInt::get(int32Type, skipCount));
				llvm::Value* tailSrc = src;
				if(mode != MEMSET)
					tailSrc = IRB.CreateGEP(pointedType, src, ConstantInt::get(int32Type, skipCount));
				uint32_t newAlign = alignInt;
				// The tail operation starts at a multiple of elemSize
				while(elemSize % newAlign != 0)
					newAlign /= 2;
				if(mode == MEMCPY)
					IRB.CreateMemCpy(tailDst, MaybeAlign(newAlign), tailSrc, MaybeAlign(newAlign), tailSize);
				else if(mode == MEMMOVE)
					IRB.CreateMemMove(tailDst, MaybeAlign(newAlign), tailSrc, MaybeAlign(newAlign), tailSize);
				else //if(mode == MEMSET)
					IRB.CreateMemSet(tailDst, tailSrc, tailSize, MaybeAlign(newAlign));
				size = ConstantInt::get(int32Type, sizeInt - tailSize);
			}
		}
		//First of all split the original block
		BasicBlock* endLoop = BB.splitBasicBlock(it);
		//Add the lower part of the block to be anaysized later on
		basicBlocks.push_back(endLoop);
		//Now BB is linked to endblock by an unconditional jump
		//Instead we need to check if we need to enter the loop
		Instruction* oldBranch = BB.getTerminator();
		if(createLoops(BB, endLoop, int32Type, src, dst, size, pointedType, mode, alignInt, asmjs)) {
			//Delete the old branch
			oldBranch->eraseFromParent();
		}
		CI->eraseFromParent();
		return true;
	}
	return false;
}

bool StructMemFuncLowering::runOnFunction(Function& F)
{
	DL = &F.getParent()->getDataLayout();
	assert(DL);
	for(BasicBlock& BB: F)
		basicBlocks.push_back(&BB);
	while(!basicBlocks.empty())
	{
		BasicBlock* BB = basicBlocks.pop_back_val();
		runOnBlock(*BB, F.getSection() == StringRef("asmjs"));
	}
	return true;
}

PreservedAnalyses StructMemFuncLoweringPass::run(Function& F, FunctionAnalysisManager& FAM)
{
	StructMemFuncLowering inner;
	if (inner.runOnFunction(F))
		return PreservedAnalyses::none();
	return PreservedAnalyses::all();
}
