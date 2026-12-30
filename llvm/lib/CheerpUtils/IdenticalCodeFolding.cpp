//===-- IdenticalCodeFolding.cpp - Remove duplicate functions/globals -----===//
//
//                     Cheerp: The C++ compiler for the Web
//
// This file is distributed under the Apache License v2.0 with LLVM Exceptions.
// See LICENSE.TXT for details.
//
// Copyright 2017-2023 Leaning Technologies
//
//===----------------------------------------------------------------------===//

#include "llvm/InitializePasses.h"
#include "llvm/Cheerp/IdenticalCodeFolding.h"
#include "llvm/Cheerp/GlobalDepsAnalyzer.h"
#include "llvm/Cheerp/InvokeWrapping.h"
#include "llvm/Cheerp/Registerize.h"
#include "llvm/IR/GlobalValue.h"
#include "llvm/IR/IRBuilder.h"
#include "llvm/Support/Debug.h"
#include "llvm/Support/raw_ostream.h"
#include "llvm/Transforms/Utils/BasicBlockUtils.h"

#include <unordered_map>

#define DEBUG_TYPE "IdenticalCodeFolding"
//#define DEBUG_VERBOSE 1

using namespace llvm;

namespace cheerp {

using namespace std;

IdenticalCodeFolding::IdenticalCodeFolding()
{
}

// This function is based on
// https://github.com/Microsoft/llvm/commit/6470102728c661adf204d0e361d30faa0a95667f
uint64_t IdenticalCodeFolding::hashFunction(llvm::Function& F)
{
	HashAccumulator64 hash;

	hash.add(F.isVarArg());
	hash.add(F.arg_size());

	SmallVector<BasicBlock*, 8> blocks;
	SmallSet<BasicBlock*, 16> visited;

	// Walk the blocks in the same order as equivalentFunction(), accumulating
	// the hash of the function "structure." (basic block and opcode sequence)
	blocks.push_back(&F.getEntryBlock());
	visited.insert(blocks[0]);
	while (!blocks.empty()) {
		const BasicBlock *BB = blocks.pop_back_val();

		// This random value acts as a block header, as otherwise the partition
		// of opcodes into blocks wouldn't affect the hash, only the order of
		// the opcodes.
		hash.add(45798);

		for (auto &Inst : *BB) {
			if (ignoreInstruction(&Inst))
				continue;
			hash.add(Inst.getOpcode());

			// In order to reduce the number of possible matches, hash the
			// GEP's constant integer indices.
			if (auto gep = dyn_cast<GetElementPtrInst>(&Inst)) {
				hash.add(gep->getNumIndices());
				if (!gep->hasAllConstantIndices())
					continue;
				for (unsigned i = 0; i < gep->getNumIndices(); i++)
					hash.add(cast<ConstantInt>(gep->idx_begin() + i)->getZExtValue());
			}
		}

		const Instruction *Term = BB->getTerminator();
		for (unsigned i = 0, e = Term->getNumSuccessors(); i != e; ++i) {
			if (!visited.insert(Term->getSuccessor(i)).second)
				continue;
			blocks.push_back(Term->getSuccessor(i));
		}
	}

	return hash.getHash();
}

// Returns true if the attribute sets are the same, except for the alignment and the dereferenceable size.
// NOTE: The function that replaces the other one keeps the lowest of each, see mergeTwoFunctions
static bool equivalentAttributes(LLVMContext& Ctx, AttributeSet A, AttributeSet B)
{
	AttributeMask ignored;
	ignored.addAttribute(Attribute::Alignment);
	ignored.addAttribute(Attribute::Dereferenceable);
	return A.removeAttributes(Ctx, ignored) == B.removeAttributes(Ctx, ignored);
}

bool IdenticalCodeFolding::equivalentFunction(const llvm::Function* A, const llvm::Function* B)
{
#if DEBUG_VERBOSE
	llvm::errs() << "function A: " << A->getName() << '\n';
	llvm::errs() << "function B: " << B->getName() << '\n';
#endif
	// Do not fold wasm/asmjs with generic JS functions.
	if (A->getSection() != StringRef("asmjs") || B->getSection() != StringRef("asmjs"))
		return false;

	// Mark the function pair as equivalent to deal with recursion. The
	// right equivalence value is set when |equivalentFunction()| returns.
	functionEquivalence[{A, B}] = true;

	if (!A || !B || A->isVarArg() != B->isVarArg() || A->arg_size() != B->arg_size())
		return false;

	// Do not fold functions that have inequivalent function parameter types.
	for (auto a = A->arg_begin(), b = B->arg_begin(); a != A->arg_end(); ++a, ++b) {
		if (!equivalentType(a->getType(), b->getType()))
			return false;
	}

	// Do not fold functions that have different return or parameter attributes.
	// The callers of a folded function are bound by the attributes of the function that replaces it.
	const AttributeList attrsA = A->getAttributes();
	const AttributeList attrsB = B->getAttributes();
	if (!equivalentAttributes(A->getContext(), attrsA.getRetAttrs(), attrsB.getRetAttrs()))
		return false;
	for (unsigned i = 0; i < A->arg_size(); i++) {
		if (!equivalentAttributes(A->getContext(), attrsA.getParamAttrs(i), attrsB.getParamAttrs(i)))
			return false;
	}

	// Do not fold functions that return different pointer types and are
	// exported from asmjs.
	// We need the correct return type to properly convert RAW pointers to REGULAR.
	if (((A->getReturnType()->isPointerTy() && A->getLinkage() == GlobalValue::ExternalLinkage)
		|| (B->getReturnType()->isPointerTy() && B->getLinkage() == GlobalValue::ExternalLinkage))
		&& A->getReturnType() != B->getReturnType())
		return false;

	if (((A->getReturnType()->isPointerTy() && isFunctionExternal(A))
		|| (B->getReturnType()->isPointerTy() && isFunctionExternal(B)))
		&& A->getReturnType() != B->getReturnType())
		return false;

	if (!equivalentType(A->getReturnType(), B->getReturnType()))
		return false;

	if (A->getCallingConv() != B->getCallingConv()) {
		return false;
	}
	if (A->empty() || B->empty())
		return A->empty() == B->empty();

	SmallVector<std::pair<const BasicBlock*, const BasicBlock*>, 8> blocks;
	SmallSet<const BasicBlock*, 16> visited;

	// Walk the blocks in the same order as hashFunction().
	blocks.push_back({&A->getEntryBlock(), &B->getEntryBlock()});
	visited.insert(&A->getEntryBlock());
	while (!blocks.empty()) {
		const auto& pair = blocks.pop_back_val();
		const BasicBlock* blockA = pair.first;
		const BasicBlock* blockB = pair.second;

		if (!equivalentBlock(blockA, blockB))
			return false;

		const Instruction *termA = blockA->getTerminator();
		const Instruction *termB = blockB->getTerminator();
		if (termA->getNumSuccessors() != termB->getNumSuccessors())
			return false;

		for (unsigned i = 0, e = termA->getNumSuccessors(); i != e; ++i) {
			if (!visited.insert(termA->getSuccessor(i)).second)
				continue;
			blocks.push_back({termA->getSuccessor(i), termB->getSuccessor(i)});
		}
	}

	return true;
}

bool IdenticalCodeFolding::equivalentCallee(const llvm::Function* A, const llvm::Function* B)
{
	auto key = std::make_pair(A, B);
	auto found = functionEquivalence.find(key);
	if (found != functionEquivalence.end())
		return found->second;

	// Save the instruction mapping of the callers while we compare the callees,
	// we still need it for the rest of the callers
	EquivalentInstructions callerInstructions;
	std::swap(callerInstructions, equivalentInstructions);
	const bool equivalent = equivalentFunction(A, B);
	std::swap(callerInstructions, equivalentInstructions);

	functionEquivalence[key] = equivalent;
	return equivalent;
}

bool IdenticalCodeFolding::equivalentBlock(const llvm::BasicBlock* A, const llvm::BasicBlock* B)
{
	// Count the number of instructions in both blocks, without counting
	// ignored instructions.
	size_t countA = 0, countB = 0;
	for (auto I = A->begin(); I != A->end(); ++I) {
		if (ignoreInstruction(&*I))
			continue;
		countA++;
	}
	for (auto I = B->begin(); I != B->end(); ++I) {
		if (ignoreInstruction(&*I))
			continue;
		countB++;
	}

	if (countA != countB)
		return false;

	BasicBlock::const_iterator IA = A->begin();
	BasicBlock::const_iterator IB = B->begin();
	while (IA != A->end() && IB != B->end())
	{
		// Skip ignoreable instructions.
		if (ignoreInstruction(&*IA)) {
			++IA;
			continue;
		} else if (ignoreInstruction(&*IB)) {
			++IB;
			continue;
		}

		// TODO: Skip inlineable instructions. (requires PointerAnalyzer)

		if (IA->use_empty() != IB->use_empty())
			return false;

		if (!equivalentInstruction(&*IA, &*IB))
			return false;

		++IA;
		++IB;
	}
	// If both iterators are at the end, the block is equivalent. Otherwise,
	// one of the blocks has more non-ignored instructions.
	assert(IA == A->end() && IB == B->end());
	return true;
}

// Metadata is a promise about the instruction, and the function that survives
// a fold runs for the callers of the other one too: two instantiations of a
// template access their fields with the TBAA tags of two different types, and
// the tags of one are wrong once it is inlined in a caller of the other. So we
// only fold instructions that promise the same, or whose promises
// mergeTwoFunctions can weaken to what holds for both.
bool IdenticalCodeFolding::hasSameMetadata(const llvm::Instruction* A, const llvm::Instruction* B)
{
	if (!A->hasMetadataOtherThanDebugLoc() && !B->hasMetadataOtherThanDebugLoc())
		return true;

	// Branch weights and loop hints only guide the optimizer, either function's will do.
	// Alias scopes are made anew at every inlining, so they never compare equal and
	// would stop the folding of most large functions: mergeTwoFunctions drops them
	// from the function that survives instead.
	// TBAA tags are the ones that differ between instantiations of a template: the
	// function that survives gets the most generic tag of the two, see mergeTBAA.
	auto isIgnored = [](unsigned kind) {
		return kind == LLVMContext::MD_prof || kind == LLVMContext::MD_loop ||
			kind == LLVMContext::MD_noalias || kind == LLVMContext::MD_alias_scope ||
			kind == LLVMContext::MD_tbaa;
	};

	// NOTE: Both lists are sorted by kind
	SmallVector<std::pair<unsigned, MDNode*>, 4> metadataA, metadataB;
	A->getAllMetadataOtherThanDebugLoc(metadataA);
	B->getAllMetadataOtherThanDebugLoc(metadataB);
	erase_if(metadataA, [&](const auto& md) { return isIgnored(md.first); });
	erase_if(metadataB, [&](const auto& md) { return isIgnored(md.first); });
	return metadataA == metadataB;
}

bool IdenticalCodeFolding::equivalentInstruction(const llvm::Instruction* A, const llvm::Instruction* B)
{
#if DEBUG_VERBOSE
	llvm::errs() << "IA: "; A->dump();
	llvm::errs() << "IB: "; B->dump();
#endif

	// Each instruction of A can only be equivalent to a single instruction of B.
	// Checking that operands compute the same value is not enough: two calls to
	// the same function are different values, and f(a, b) must not match f(b, a).
	auto known = equivalentInstructions.find(A);
	if (known != equivalentInstructions.end())
		return known->second == B;

	auto CacheAndReturn = [this,A,B](bool ret) {
		if (!ret)
			equivalentInstructions.erase(A);
		return ret;
	};

	if (!A || !B || A->getOpcode() != B->getOpcode())
		return CacheAndReturn(false);

	// Map the pair before visiting the operands to deal with recursion on PHIs.
	// The mapping is removed if the instructions turn out to be different.
	equivalentInstructions[A] = B;

	if (!hasSameMetadata(A, B))
		return CacheAndReturn(false);

	switch(A->getOpcode())
	{
		case Instruction::Alloca:
		{
			const AllocaInst* a = cast<AllocaInst>(A);
			const AllocaInst* b = cast<AllocaInst>(B);

			return CacheAndReturn(equivalentType(a->getAllocatedType(), b->getAllocatedType()) &&
				equivalentOperand(a->getArraySize(), b->getArraySize()) &&
				a->getAlign() == b->getAlign());
		}
		case Instruction::Unreachable:
		{
			return CacheAndReturn(true);
		}
		case Instruction::PtrToInt:
		case Instruction::IntToPtr:
		case Instruction::BitCast:
		case Instruction::Trunc:
		case Instruction::FPToSI:
		case Instruction::FPToUI:
		case Instruction::SIToFP:
		case Instruction::UIToFP:
		case Instruction::SExt:
		case Instruction::ZExt:
		case Instruction::FPTrunc:
		case Instruction::FPExt:
		case Instruction::FNeg:
		case Instruction::Freeze:
		{
			return CacheAndReturn(equivalentOperand(A->getOperand(0), B->getOperand(0)));
		}
		case Instruction::Add:
		case Instruction::And:
		case Instruction::AShr:
		case Instruction::LShr:
		case Instruction::Mul:
		case Instruction::Or:
		case Instruction::Shl:
		case Instruction::Sub:
		case Instruction::SDiv:
		case Instruction::UDiv:
		case Instruction::SRem:
		case Instruction::URem:
		case Instruction::Xor:
		case Instruction::FAdd:
		case Instruction::FDiv:
		case Instruction::FMul:
		case Instruction::FSub:
		case Instruction::FRem:
		{
			return CacheAndReturn(equivalentOperand(A->getOperand(0), B->getOperand(0)) &&
				equivalentOperand(A->getOperand(1), B->getOperand(1)));
		}
		case Instruction::FCmp:
		case Instruction::ICmp:
		{
			const CmpInst* a = cast<CmpInst>(A);
			const CmpInst* b = cast<CmpInst>(B);
			if(a->getPredicate() != b->getPredicate())
				return CacheAndReturn(false);
			return CacheAndReturn(equivalentOperand(A->getOperand(0), B->getOperand(0)) &&
				equivalentOperand(A->getOperand(1), B->getOperand(1)));
		}
		case Instruction::Br:
		{
			const BranchInst* a = cast<BranchInst>(A);
			const BranchInst* b = cast<BranchInst>(B);
			if (a->isConditional() != b->isConditional())
				return CacheAndReturn(false);

			return CacheAndReturn(!a->isConditional() ||
				equivalentOperand(a->getCondition(), b->getCondition()));
		}
		case Instruction::Switch:
		{
			const SwitchInst* a = cast<SwitchInst>(A);
			const SwitchInst* b = cast<SwitchInst>(B);
			return CacheAndReturn(equivalentOperand(a->getCondition(), b->getCondition()));
		}
		case Instruction::VAArg:
		{
			const VAArgInst* a = cast<VAArgInst>(A);
			const VAArgInst* b = cast<VAArgInst>(B);
			return CacheAndReturn(equivalentType(a->getType(), b->getType()) &&
				equivalentOperand(a->getPointerOperand(), b->getPointerOperand()));
		}
		case Instruction::Call:
		{
			const CallInst* ci = cast<CallInst>(A);
			const Function * calledFunc = ci->getCalledFunction();
			const Value * calledValue = ci->getCalledOperand();
			const FunctionType* fTy = ci->getFunctionType();
			if (ci->isInlineAsm())
			{
				// We only allow empty asm statements, but the result of one is the input
				// which is tied to the output: the constraints and the arguments matter
				if (calledValue != cast<CallInst>(B)->getCalledOperand())
					return CacheAndReturn(false);
				for (unsigned i = 0; i < fTy->getNumParams(); i++)
				{
					if (!equivalentOperand(ci->getOperand(i), B->getOperand(i)))
						return CacheAndReturn(false);
				}
				return CacheAndReturn(true);
			}

			if (calledFunc)
			{
				unsigned intrinsic = calledFunc->getIntrinsicID();

				if (!cast<CallInst>(B)->getCalledFunction() ||
					cast<CallInst>(B)->getCalledFunction()->getIntrinsicID() != intrinsic)
				{
					return CacheAndReturn(false);
				}

				switch (calledFunc->getIntrinsicID())
				{
					case Intrinsic::vaend:
					case Intrinsic::invariant_end:
					case Intrinsic::trap:
					case Intrinsic::stacksave:
					{
						return CacheAndReturn(true);
					}
					case Intrinsic::vastart:
					{
						return CacheAndReturn(equivalentOperand(A->getOperand(0), B->getOperand(0)));
					}
					case Intrinsic::not_intrinsic:
						break;
					case Intrinsic::cheerp_downcast:
					case Intrinsic::cheerp_virtualcast:
					{
						if (!equivalentType(A->getType(), B->getType()))
							return CacheAndReturn(false);
						[[clang::fallthrough]];
					}
					default:
					{
						for (unsigned int i=0; i<A->getNumOperands(); i++)
						{
							if (!equivalentOperand(A->getOperand(i), B->getOperand(i)))
								return CacheAndReturn(false);
						}
						return CacheAndReturn(true);
					}
					break;
				}
			}

			const Value* calledValueB = cast<CallInst>(B)->getCalledOperand();
			const FunctionType* fTyB = cast<CallInst>(B)->getFunctionType();

			if (fTy->getNumParams() != fTyB->getNumParams())
				return CacheAndReturn(false);

			for (auto opA = ci->op_begin(), opB = cast<CallInst>(B)->op_begin();
					opA != ci->op_begin() + fTy->getNumParams(); ++opA, ++opB)
			{
				if (!equivalentOperand(opA->get(), opB->get()))
					return CacheAndReturn(false);
			}

			if (calledFunc)
			{
				// Traverse into functions when name does not match.
				const Function* calledFuncB = cast<CallInst>(B)->getCalledFunction();
				if (calledFunc != calledFuncB) {
					const bool equivalent = equivalentCallee(calledFunc, calledFuncB);

					if (!equivalent)
						return CacheAndReturn(false);
				}
			}
			else if (isStaticIndirectFunction(calledValue) && isStaticIndirectFunction(calledValueB)) {
				calledFunc = cast<Function>(cast<ConstantExpr>(calledValue)->getOperand(0));
				auto calledFuncB = cast<Function>(cast<ConstantExpr>(calledValueB)->getOperand(0));
				// Traverse into functions when name does not match.
				if (calledFunc != calledFuncB) {
					const bool equivalent = equivalentCallee(calledFunc, calledFuncB);

#if DEBUG_VERBOSE
					llvm::errs() << "function equivalent: " << equivalent << "\n";
#endif
					if (!equivalent)
						return CacheAndReturn(false);
				}
			}
			else if (!equivalentOperand(calledValue, calledValueB)) {
				return CacheAndReturn(false);
			}

			return CacheAndReturn(ci->getType()->isVoidTy() == cast<CallInst>(B)->getType()->isVoidTy());
		}
		case Instruction::GetElementPtr:
		{
			const GetElementPtrInst* a = cast<GetElementPtrInst>(A);
			const GetElementPtrInst* b = cast<GetElementPtrInst>(B);
			return CacheAndReturn(equivalentGep(a, b));
		}
		case Instruction::Load:
		{
			const Value* ptrOpA = cast<LoadInst>(A)->getPointerOperand();
			const Value* ptrOpB = cast<LoadInst>(B)->getPointerOperand();
			return CacheAndReturn(equivalentType(A->getType(), B->getType()) &&
				equivalentOperand(ptrOpA, ptrOpB));
		}
		case Instruction::Store:
		{
			const Value* ptrOpA = cast<StoreInst>(A)->getPointerOperand();
			const Value* valOpA = cast<StoreInst>(A)->getValueOperand();
			const Value* ptrOpB = cast<StoreInst>(B)->getPointerOperand();
			const Value* valOpB = cast<StoreInst>(B)->getValueOperand();

			return CacheAndReturn(equivalentOperand(ptrOpA, ptrOpB) &&
				equivalentOperand(valOpA, valOpB) &&
				// When storing values with size less than 32-bit, truncate them.
				hasSameIntegerBitWidth(valOpA->getType(), valOpB->getType()));
		}
		case Instruction::Ret:
		{
			const Value* retValA = cast<ReturnInst>(A)->getReturnValue();
			const Value* retValB = cast<ReturnInst>(B)->getReturnValue();
			if(retValA && retValB)
				return CacheAndReturn(equivalentOperand(retValA, retValB));
			return CacheAndReturn(!retValA && !retValB);
		}
		case Instruction::Select:
		{
			const SelectInst* siA = cast<SelectInst>(A);
			const SelectInst* siB = cast<SelectInst>(B);
			return CacheAndReturn(equivalentOperand(siA->getTrueValue(), siB->getTrueValue()) &&
				equivalentOperand(siA->getFalseValue(), siB->getFalseValue()) &&
				equivalentOperand(siA->getCondition(), siB->getCondition()));
		}
		case Instruction::PHI:
		{
			const PHINode* a = cast<PHINode>(A);
			const PHINode* b = cast<PHINode>(B);

			if (a->getNumIncomingValues() != b->getNumIncomingValues())
				return CacheAndReturn(false);
			for (unsigned i = 0; i < a->getNumIncomingValues(); i++) {
				if (!equivalentOperand(a->getIncomingValue(i), b->getIncomingValue(i)))
					return CacheAndReturn(false);
			}
			return CacheAndReturn(true);
		}
		case Instruction::Invoke:
		{
			return CacheAndReturn(false);
		}
		case Instruction::InsertElement:
		{
			const InsertElementInst* a = cast<InsertElementInst>(A);
			const InsertElementInst* b = cast<InsertElementInst>(B);
			return CacheAndReturn(equivalentType(a->getType(), b->getType()) &&
				equivalentOperand(A->getOperand(0), B->getOperand(0)) &&
				equivalentOperand(A->getOperand(1), B->getOperand(1)) &&
				equivalentOperand(A->getOperand(2), B->getOperand(2)));
		}
		case Instruction::ExtractElement:
		{
			const ExtractElementInst* a = cast<ExtractElementInst>(A);
			const ExtractElementInst* b = cast<ExtractElementInst>(B);
			return CacheAndReturn(equivalentType(a->getType(), b->getType()) &&
				equivalentOperand(A->getOperand(0), B->getOperand(0)) &&
				equivalentOperand(A->getOperand(1), B->getOperand(1)));
		}
		case Instruction::ShuffleVector:
		{
			const ShuffleVectorInst* a = cast<ShuffleVectorInst>(A);
			const ShuffleVectorInst* b = cast<ShuffleVectorInst>(B);
			// The mask is not an operand
			return CacheAndReturn(equivalentType(a->getType(), b->getType()) &&
				equivalentOperand(A->getOperand(0), B->getOperand(0)) &&
				equivalentOperand(A->getOperand(1), B->getOperand(1)) &&
				a->getShuffleMask() == b->getShuffleMask());
		}
		case Instruction::InsertValue:
		{
			const InsertValueInst* a = cast<InsertValueInst>(A);
			const InsertValueInst* b = cast<InsertValueInst>(B);
			return CacheAndReturn(equivalentType(a->getType(), b->getType()) &&
				equivalentOperand(a->getAggregateOperand(), b->getAggregateOperand()) &&
				equivalentOperand(a->getInsertedValueOperand(), b->getInsertedValueOperand()) &&
				a->getIndices() == b->getIndices());
		}
		case Instruction::ExtractValue:
		{
			const ExtractValueInst* a = cast<ExtractValueInst>(A);
			const ExtractValueInst* b = cast<ExtractValueInst>(B);
			return CacheAndReturn(equivalentType(a->getType(), b->getType()) &&
				equivalentOperand(a->getAggregateOperand(), b->getAggregateOperand()) &&
				a->getIndices() == b->getIndices());
		}
		case Instruction::AtomicRMW:
		{
			const AtomicRMWInst* a = cast<AtomicRMWInst>(A);
			const AtomicRMWInst* b = cast<AtomicRMWInst>(B);
			return CacheAndReturn(equivalentType(a->getType(), b->getType()) &&
				a->getOperation() == b->getOperation() &&
				equivalentOperand(a->getPointerOperand(), b->getPointerOperand()) &&
				equivalentOperand(a->getValOperand(), b->getValOperand()));
		}
		case Instruction::AtomicCmpXchg:
		{
			const AtomicCmpXchgInst* a = cast<AtomicCmpXchgInst>(A);
			const AtomicCmpXchgInst* b = cast<AtomicCmpXchgInst>(B);
			return CacheAndReturn(equivalentType(a->getType(), b->getType()) &&
				a->getSuccessOrdering() == b->getSuccessOrdering() &&
				a->getFailureOrdering() == b->getFailureOrdering() &&
				equivalentOperand(a->getPointerOperand(), b->getPointerOperand()) &&
				equivalentOperand(a->getCompareOperand(), b->getCompareOperand()) &&
				equivalentOperand(a->getNewValOperand(), b->getNewValOperand()));
		}
		case Instruction::Fence:
		{
			const FenceInst* a = cast<FenceInst>(A);
			const FenceInst* b = cast<FenceInst>(B);
			return CacheAndReturn(a->getOrdering() == b->getOrdering() && a->getSyncScopeID() == b->getSyncScopeID());
		}
		default:
		{
#ifndef NDEBUG
			A->dump();
#endif
			llvm_unreachable("Unknown instruction");
		}
	}

	return CacheAndReturn(true);
}

bool IdenticalCodeFolding::equivalentOperand(const llvm::Value* A, const llvm::Value* B)
{
#if DEBUG_VERBOSE
	llvm::errs() << "OA: "; A->dump();
	llvm::errs() << "OB: "; B->dump();
#endif
	if (!A || !B)
		return false;

	if (!equivalentType(A->getType(), B->getType()))
		return false;

	if (isa<Constant>(A) || isa<Constant>(B)) {
		if (!isa<Constant>(A) || !isa<Constant>(B))
			return false;
		return equivalentConstant(cast<Constant>(A), cast<Constant>(B));
	}

	if (isa<Instruction>(A) || isa<Instruction>(B)) {
		if (!isa<Instruction>(A) || !isa<Instruction>(B))
			return false;
		return equivalentInstruction(cast<Instruction>(A), cast<Instruction>(B));
	}

	if (isa<Argument>(A) || isa<Argument>(B)) {
		const Argument* a = cast<Argument>(A);
		const Argument* b = cast<Argument>(B);
		if (!a || !b)
		    return false;
		return a->getArgNo() == b->getArgNo();
	}
	if (isa<MetadataAsValue>(A) || isa<MetadataAsValue>(B)) {
		return A == B;
	}

#ifndef NDEBUG
	A->dump();
	B->dump();
#endif
	llvm_unreachable("unknown operand");
}

bool IdenticalCodeFolding::equivalentConstant(const llvm::Constant* A, const llvm::Constant* B)
{
	if (!equivalentType(A->getType(), B->getType()))
		return false;

	if (isa<ConstantExpr>(A) || isa<ConstantExpr>(B)) {
		const auto CA = dyn_cast<ConstantExpr>(A);
		const auto CB = dyn_cast<ConstantExpr>(B);
		if (!CA || !CB)
			return false;

		if (CA->isCast() && CB->isCast())
			return equivalentOperand(A->getOperand(0), B->getOperand(0));

		return A == B;
	}

	if (isa<ConstantInt>(A) || isa<ConstantInt>(B)) {
		const ConstantInt* a = dyn_cast<ConstantInt>(A);
		const ConstantInt* b = dyn_cast<ConstantInt>(B);
		if (!a || !b)
		    return false;
		uint32_t bitsA = a->getBitWidth();
		uint32_t bitsB = b->getBitWidth();
		if (bitsA == 64)
			return bitsB == 64 && a->getSExtValue() == b->getSExtValue();
		if (bitsA == 32)
			return bitsB == 32 && a->getSExtValue() == b->getSExtValue();
		// TODO: check for bitsA == bitsB?
		return a->getZExtValue() == b->getZExtValue();
	}

	if (isa<ConstantFP>(A) || isa<ConstantFP>(B)) {
		const ConstantFP* a = dyn_cast<ConstantFP>(A);
		const ConstantFP* b = dyn_cast<ConstantFP>(B);
		if (!a || !b)
			return false;
		return a->isExactlyValue(b->getValueAPF());
	}

	if(isa<GlobalVariable>(A) || isa<GlobalVariable>(B)) {
		if (A == B)
			return true;

		const auto GA = dyn_cast<GlobalVariable>(A);
		const auto GB = dyn_cast<GlobalVariable>(B);
		if (!GA || !GB)
			return false;

		// Check if both are constant, since non-constant global variables
		// cannot be folded.
		if (!GA->isConstant() || !GB->isConstant())
			return false;

		if (!equivalentType(GA->getValueType(), GB->getValueType()))
			return false;

		// Without an initializer, the global variable is equivalent when the
		// element type matches.
		if (!GA->hasInitializer() || !GB->hasInitializer())
			return !GA->hasInitializer() && !GB->hasInitializer();

		const auto CDSA = dyn_cast<ConstantDataSequential>(A);
		const auto CDSB = dyn_cast<ConstantDataSequential>(B);
		if (CDSA || CDSB) {
			if (!CDSA || !CDSB || CDSA->getNumElements() != CDSB->getNumElements())
				return false;

			for(uint32_t i = 0; i < CDSA->getNumElements(); i++) {
				if (!equivalentConstant(CDSA->getElementAsConstant(i), CDSB->getElementAsConstant(i)))
					return false;
			}

			return true;
		}

		return false;
	}

	if(isa<ConstantPointerNull>(A) || isa<ConstantPointerNull>(B))
		return isa<ConstantPointerNull>(A) && isa<ConstantPointerNull>(B);

	if(isa<Function>(A) || isa<Function>(B)) {
		if (!isa<Function>(A) || !isa<Function>(B))
			return false;
		return cast<Function>(A)->getName() == cast<Function>(B)->getName();
	}

	if (isa<UndefValue>(A) || isa<UndefValue>(B))
		return isa<UndefValue>(A) && isa<UndefValue>(B);

	if (isa<ConstantVector>(A) || isa<ConstantVector>(B))
	{
		if (!isa<ConstantVector>(A) || !isa<ConstantVector>(B))
			return false;
		const ConstantVector* CVA = cast<ConstantVector>(A);
		const ConstantVector* CVB = cast<ConstantVector>(B);
		if (CVA->getType()->getNumElements() != CVB->getType()->getNumElements())
			return false;
		const unsigned amount = CVA->getType()->getNumElements();
		for (unsigned i = 0; i < amount; i++)
		{
			if (!equivalentOperand(A->getAggregateElement(i), B->getAggregateElement(i)))
				return false;
		}
		return true;
	}

	if (isa<ConstantDataVector>(A) || isa<ConstantDataVector>(B))
	{
		if (!isa<ConstantDataVector>(A) || !isa<ConstantDataVector>(B))
			return false;
		const ConstantDataVector* CDVA = cast<ConstantDataVector>(A);
		const ConstantDataVector* CDVB = cast<ConstantDataVector>(B);
		if (CDVA->getType()->getNumElements() != CDVB->getType()->getNumElements())
			return false;
		const unsigned amount = CDVA->getType()->getNumElements();
		for (unsigned i = 0; i < amount; i++)
		{
			if (!equivalentOperand(A->getAggregateElement(i), B->getAggregateElement(i)))
				return false;
		}
		return true;
	}

	if (isa<ConstantAggregateZero>(A) || isa<ConstantAggregateZero>(B))
	{
		if (!isa<ConstantAggregateZero>(A) || !isa<ConstantAggregateZero>(B))
			return false;
		const ConstantAggregateZero* ZA = cast<ConstantAggregateZero>(A);
		const ConstantAggregateZero* ZB = cast<ConstantAggregateZero>(B);
		if (ZA->getElementCount() != ZB->getElementCount())
			return false;
		if (ZA->getElementValue(0u) != ZB->getElementValue(0u))
			return false;
		return true;
	}

#ifndef NDEBUG
	A->dump();
	B->dump();
#endif
	llvm_unreachable("unknown constant");
}

bool IdenticalCodeFolding::equivalentType(const llvm::Type* A, const llvm::Type* B)
{
	if (!A || !B)
		return false;

#if DEBUG_VERBOSE
	llvm::errs() << "TA: "; A->dump();
	llvm::errs() << "TB: "; B->dump();
#endif

	if (A == B)
		return true;

	if (A->isArrayTy() && B->isArrayTy()) {
		const llvm::ArrayType* a = cast<ArrayType>(A);
		const llvm::ArrayType* b = cast<ArrayType>(B);
		if (a->getNumElements() != b->getNumElements())
			return false;
		return equivalentType(a->getElementType(), b->getElementType());
	}


	if (A->isStructTy() && B->isStructTy()) {
		const llvm::StructType* a = cast<StructType>(A);
		const llvm::StructType* b = cast<StructType>(B);
		if (a->getNumElements() != b->getNumElements())
			return false;

		for (unsigned i = 0; i < a->getNumElements(); i++) {
			if (!equivalentType(a->getElementType(i), b->getElementType(i)))
				return false;
		}

		return true;
	}

	if ((A->isPointerTy() || A->isIntegerTy(32)) &&
			(B->isPointerTy() || B->isIntegerTy(32)))
	{
		return true;
	}

	return false;
}

bool IdenticalCodeFolding::equivalentGep(const llvm::GetElementPtrInst* A, const llvm::GetElementPtrInst* B)
{
	struct GepListener: public LinearMemoryHelper::GepListener
	{
		GepListener() : offset(0) {}
		std::vector<std::pair<const llvm::Value*, uint32_t>> values;
		int64_t offset;
		void addValue(const llvm::Value* v, uint32_t size) override {
			values.emplace_back(v, size);
		}
		void addConst(int64_t v) override {
			offset += v;
		}
		bool isInlineable(const llvm::Value* p) override {
			return true;
		}
	};

	const llvm::Module& module = *A->getParent()->getParent()->getParent();
	GepListener gepListenerA;
	GepListener gepListenerB;
	const auto a = LinearMemoryHelper::compileGEP(&module, A, &gepListenerA, nullptr);
	const auto b = LinearMemoryHelper::compileGEP(&module, B, &gepListenerB, nullptr);

	if (gepListenerA.offset != gepListenerB.offset ||
		gepListenerA.values.size() != gepListenerB.values.size())
	{
		return false;
	}

	for (size_t i = 0; i < gepListenerA.values.size(); i++) {
		const auto pairA = gepListenerA.values[i];
		const auto pairB = gepListenerB.values[i];
		if (!equivalentOperand(pairA.first, pairB.first) ||
			pairA.second != pairB.second)
		{
			return false;
		}
	}

	return equivalentOperand(a, b);
}

bool IdenticalCodeFolding::hasSameIntegerBitWidth(const llvm::Type* A, const llvm::Type* B)
{
	if (!A || !B)
		return false;

	if (!A->isIntegerTy() && !B->isIntegerTy())
		return true;

	uint32_t bitsA = 0;
	if (A->isIntegerTy()) {
		bitsA = A->getIntegerBitWidth();
		if(bitsA == 1)
			bitsA = 8;
	} else if (A->isPointerTy()) {
		bitsA = 32;
	} else {
		return false;
	}

	uint32_t bitsB = 0;
	if (B->isIntegerTy()) {
		bitsB = B->getIntegerBitWidth();
		if(bitsB == 1)
			bitsB = 8;
	} else if (B->isPointerTy()) {
		bitsB = 32;
	} else {
		return false;
	}

	return bitsA == bitsB;
}

bool IdenticalCodeFolding::ignoreInstruction(const llvm::Instruction* I)
{
	if(const IntrinsicInst* II = dyn_cast<IntrinsicInst>(I))
	{
		// Skip some kind of intrinsics
		if(II->getIntrinsicID()==Intrinsic::dbg_declare ||
			II->getIntrinsicID()==Intrinsic::dbg_value ||
			II->getIntrinsicID()==Intrinsic::experimental_noalias_scope_decl)
		{
			return true;
		}
	}
	return false;
}

bool IdenticalCodeFolding::isStaticIndirectFunction(const llvm::Value* A)
{
	auto ce = dyn_cast<ConstantExpr>(A);
	return ce && ce->isCast() && isa<Function>(ce->getOperand(0));
}

bool IdenticalCodeFolding::isFunctionExternal(const llvm::Function* F)
{
	auto it = externalFunctionMapping.find(F);
	if (it != externalFunctionMapping.end())
		return it->second;

	for (const Use& U : F->uses())
	{
		const User* user = U.getUser();
		if (const Instruction* ci = dyn_cast<Instruction>(user))
		{
			if (ci->getFunction()->getSection() != StringRef("asmjs"))
			{
				externalFunctionMapping.emplace(F, true);
				return true;
			}
		}
	}
	externalFunctionMapping.emplace(F, false);
	return false;

}

bool IdenticalCodeFolding::runOnModule(llvm::Module& module)
{
	DL = &module.getDataLayout();

	// First, compute an hash of each function.
	std::unordered_map<uint64_t, std::vector<Function*>> functionHashes;
	for (Function& F : module.getFunctionList()) {
		if (F.isDeclaration() || F.getSection() != StringRef("asmjs"))
			continue;

		// Skip functions with special semantics, we really don't want to merge them with anything
		if (F.getName() == "malloc" || F.getName() == "calloc" ||
			F.getName() == "realloc" || F.getName() == "free" ||
			F.getName() == wasmNullptrName) {
			continue;
		}

		uint64_t hash = hashFunction(F);
		const auto& found = functionHashes.find(hash);
		if (found != functionHashes.end())
			found->second.push_back(&F);
		else
			functionHashes.insert({hash, {&F}});
	}

	// Second, compare the functions that have the same hash value.
	for (auto item : functionHashes) {
		auto& functions = item.second;

		if (functions.size() < 2)
			continue;

		LLVM_DEBUG(dbgs() << "group(" << functions.size() << "):");
		LLVM_DEBUG(
			for (auto& function: functions)
			{
				dbgs() << " " << function->getName();
			}
		);
		LLVM_DEBUG(dbgs() << "\n");

		std::unordered_map<Function*, Function*> fold;
		std::vector<std::pair<Function*, Function*>> foldOrder;

		// This will keep track of whether all the functions that have been deemed equal have the same return type.
		bool allCurrentSetOfSameType = true;
		externalFunctionMapping.clear();

		for (unsigned i = 0; i < functions.size(); i++) {
			assert(!fold.count(functions[i]));

			//TODO: even certain external name are foldable, taking care of recreating the right functions in the Writer
			if (functions[i]->getLinkage() == llvm::GlobalValue::ExternalLinkage)
				continue;

			for (unsigned j = 0; j < functions.size(); j++) {
				if (i == j || fold.count(functions[j]))
					continue;

				auto key = make_pair(functions[i], functions[j]);
				bool equivalent = false;
				auto found = functionEquivalence.find(key);
				if (found == functionEquivalence.end()) {
					// Reset the instruction mapping, we can never match against instructions
					// from other function pairs
					equivalentInstructions.clear();
					equivalent = equivalentFunction(functions[i], functions[j]);
					functionEquivalence[key] = equivalent;
				} else {
					equivalent = found->second;
				}

#if DEBUG_VERBOSE
				llvm::errs() << "function equivalent: " << equivalent << "\n";
#endif

				if (equivalent) {
					fold.insert({functions[i], functions[j]});
					foldOrder.push_back({functions[i], functions[j]});
					if (allCurrentSetOfSameType && functions[i]->getReturnType() != functions[j]->getReturnType())
						allCurrentSetOfSameType = false;
					break;
				}
			}
		}

		LLVM_DEBUG(dbgs() << "fold " << foldOrder.size() << " of " << functions.size() << '\n');
		assert(foldOrder.size() < functions.size());

		for (auto item : foldOrder) {
			// Replace all equivalent functions with the same replacement.
			Function* replacement = item.second;
			for (;;) {
				auto it = fold.find(replacement);
				if (it == fold.end())
					break;
				replacement = it->second;
			}

			if (!allCurrentSetOfSameType)
			{
				if (isFunctionExternal(item.first) || isFunctionExternal(replacement))
					continue;
			}

			mergeTwoFunctions(item.first, replacement);

			//TODO: move external name to metadata and it becames again possible to set _icf
			if (!replacement->getName().endswith("_icf") && (replacement->getLinkage() != llvm::GlobalValue::ExternalLinkage))
			{
				LLVM_DEBUG(dbgs() << "rename " << replacement->getName() <<
						" to " << replacement->getName() + "_icf" << '\n');
				replacement->setName(replacement->getName() + "_icf");
			}
		}
	}

	for (auto F : deleteList)
	{
		F->dropAllReferences();
		F->removeFromParent();
		delete F;
	}

	return true;
}

// Give every access of G the most generic TBAA tag of its own and of the
// matching access of F, which is none at all if the two types have nothing in
// common: equivalence does not compare the tags, see hasSameMetadata, and G is
// about to run for the callers of F.
void IdenticalCodeFolding::mergeTBAA(Function* F, Function* G)
{
	// The instructions that can have a TBAA tag, with the blocks in the order
	// of equivalentFunction()
	auto AccessesInOrder = [this](Function& F, SmallVectorImpl<Instruction*>& accesses) {
		SmallVector<BasicBlock*, 8> blocks;
		SmallSet<BasicBlock*, 16> visited;
		blocks.push_back(&F.getEntryBlock());
		visited.insert(blocks[0]);
		while (!blocks.empty()) {
			BasicBlock* BB = blocks.pop_back_val();
			for (Instruction& I : *BB) {
				// One function may have more of these than the other
				if (ignoreInstruction(&I))
					continue;
				// NOTE: The kinds that the verifier accepts a tag on
				switch (I.getOpcode()) {
					case Instruction::Load:
					case Instruction::Store:
					case Instruction::Call:
					case Instruction::Invoke:
					case Instruction::AtomicRMW:
					case Instruction::AtomicCmpXchg:
					case Instruction::VAArg:
						accesses.push_back(&I);
						break;
					default:
						break;
				}
			}
			Instruction* term = BB->getTerminator();
			for (unsigned i = 0, e = term->getNumSuccessors(); i != e; ++i) {
				if (visited.insert(term->getSuccessor(i)).second)
					blocks.push_back(term->getSuccessor(i));
			}
		}
	};

	// We pair the accesses alone, not every instruction as equivalentFunction()
	// did: merging other functions since then may have added casts around the
	// calls of F or G, which leaves the accesses where they were.
	SmallVector<Instruction*, 16> accessesF, accessesG;
	AccessesInOrder(*F, accessesF);
	AccessesInOrder(*G, accessesG);
	bool paired = accessesF.size() == accessesG.size();
	for (size_t i = 0; paired && i < accessesF.size(); i++)
		paired = accessesF[i]->getOpcode() == accessesG[i]->getOpcode();

	if (!paired) {
		// Not expected, but dropping every tag of G is always right
		for (Instruction* I : accessesG)
			I->setMetadata(LLVMContext::MD_tbaa, nullptr);
		return;
	}

	for (size_t i = 0; i < accessesF.size(); i++) {
		MDNode* tagF = accessesF[i]->getMetadata(LLVMContext::MD_tbaa);
		MDNode* tagG = accessesG[i]->getMetadata(LLVMContext::MD_tbaa);
		if (tagF != tagG)
			accessesG[i]->setMetadata(LLVMContext::MD_tbaa, MDNode::getMostGenericTBAA(tagF, tagG));
	}
}

// Merge two equivalent functions. Upon completion, function F is deleted.
void IdenticalCodeFolding::mergeTwoFunctions(Function *F, Function *G) {
	LLVM_DEBUG(dbgs() << "replace " << F->getName() << " with " << G->getName() << '\n');

	mergeTBAA(F, G);

	// Equivalence does not compare the alias scopes, see hasSameMetadata, so
	// the ones of G promise nothing to the callers of F
	for (BasicBlock& BB : *G) {
		for (Instruction& I : BB) {
			if (!I.hasMetadataOtherThanDebugLoc())
				continue;
			I.setMetadata(LLVMContext::MD_noalias, nullptr);
			I.setMetadata(LLVMContext::MD_alias_scope, nullptr);
		}
	}

	// NOTE: Different align and dereferenceable attributes are considered compatible, see equivalentAttributes.
	//       G must keep the lowest of each to be sound for the callers of F.
	LLVMContext& Ctx = G->getContext();
	AttributeList FAttrs = F->getAttributes();
	AttributeList GAttrs = G->getAttributes();
	for (unsigned index : GAttrs.indexes()) {
		AttributeSet FSet = FAttrs.getAttributes(index);
		AttributeSet GSet = GAttrs.getAttributes(index);
		MaybeAlign FAlign = FSet.getAlignment();
		MaybeAlign GAlign = GSet.getAlignment();
		GAttrs = GAttrs.removeAttributeAtIndex(Ctx, index, Attribute::Alignment);
		if (FAlign && GAlign)
			GAttrs = GAttrs.addAttributeAtIndex(Ctx, index, Attribute::getWithAlignment(Ctx, std::min(*FAlign, *GAlign)));
		uint64_t bytes = std::min(FSet.getDereferenceableBytes(), GSet.getDereferenceableBytes());
		GAttrs = GAttrs.removeAttributeAtIndex(Ctx, index, Attribute::Dereferenceable);
		if (bytes)
			GAttrs = GAttrs.addAttributeAtIndex(Ctx, index, Attribute::getWithDereferenceableBytes(Ctx, bytes));
	}
	G->setAttributes(GAttrs);

	// Replace F with G is all uses, special case direct call and then do a bulk replace for the rest
	SmallVector<CallBase*, 4> directCalls;

	for (const Use &U : F->uses()) {
		User *FU = U.getUser();
		if (!isa<CallInst>(FU) && !isa<InvokeInst>(FU))
			continue;
		CallBase* CS = cast<CallBase>(FU);
		if (CS->isCallee(&U))
			directCalls.push_back(CS);
	}

	FunctionType* FType = F->getFunctionType();
	FunctionType* GType = G->getFunctionType();

	bool isAsmJS = F->getSection() == StringRef("asmjs");
	assert(FType->getNumParams() == GType->getNumParams());
	for (CallBase* CS: directCalls) {
		// BitCasts in call sites causes spurious indirect call
		// Avoid this problem by bitcasting parameters and return values as appropriate
		CS->setCalledOperand(ConstantExpr::getBitCast(G, CS->getCalledOperand()->getType()));

		replaceCallOfBitCastWithBitCastOfCall(*CS, /*mayFail*/ false, /*performPtrIntConversions*/ isAsmJS);
	}
	if(!F->use_empty()){
		Value* replacement = G;
		if (F->getType() != G->getType()) {
			llvm::IRBuilder<> builder(F->getContext());
			replacement = builder.CreateBitCast(G, F->getType(), "icf");
		}

		F->replaceAllUsesWith(replacement);
	}
	deleteList.push_back(F);
}

PreservedAnalyses IdenticalCodeFoldingPass::run(Module& M, ModuleAnalysisManager& MAM)
{
	IdenticalCodeFolding inner;
	if (!inner.runOnModule(M))
		return PreservedAnalyses::all();
	PreservedAnalyses PA;
	PA.preserve<InvokeWrappingAnalysis>();
	PA.preserve<RegisterizeAnalysis>();
	PA.preserve<GlobalDepsAnalysis>();
	return PA;
}

}

