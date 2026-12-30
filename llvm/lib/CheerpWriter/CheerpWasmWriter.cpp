//===-- CheerpWasmWriter.cpp - The Cheerp JavaScript generator ------------===//
//
//                     Cheerp: The C++ compiler for the Web
//
// This file is distributed under the Apache License v2.0 with LLVM Exceptions.
// See LICENSE.TXT for details.
//
// Copyright 2017-2023 Leaning Technologies
//
//===----------------------------------------------------------------------===//

#include <algorithm>
#include <limits>

#include "CFGStackifier.h"
#include "llvm/IR/Dominators.h"
#include "llvm/Analysis/LoopInfo.h"
#include "llvm/Cheerp/BuiltinInstructions.h"
#include "llvm/Cheerp/CommandLine.h"
#include "llvm/Cheerp/PHIHandler.h"
#include "llvm/Cheerp/NameGenerator.h"
#include "llvm/Cheerp/WasmWriter.h"
#include "llvm/Cheerp/Writer.h"
#include "llvm/IR/InlineAsm.h"
#include "llvm/IR/IntrinsicsWebAssembly.h"
#include "llvm/IR/ProfDataUtils.h"
#include "llvm/IR/Type.h"
#include "llvm/Support/LEB128.h"

using namespace cheerp;
using namespace llvm;
using namespace std;

//#define WASM_DUMP_SECTIONS 1
//#define WASM_DUMP_SECTION_DATA 1
//#define WASM_DUMP_METHODS 1
//#define WASM_DUMP_METHOD_DATA 1
//#define STRESS_DEFERRED 1

static uint32_t COMPILE_METHOD_LIMIT = 1000000;

static inline void encodeF32(float f, WasmBuffer& stream)
{
	stream.write(reinterpret_cast<const char*>(&f), sizeof(float));
}

static inline void encodeF64(double f, WasmBuffer& stream)
{
	stream.write(reinterpret_cast<const char*>(&f), sizeof(double));
}

static inline void encodeRegisterKind(Registerize::REGISTER_KIND regKind, WasmBuffer& stream)
{
	switch(regKind)
	{
		case Registerize::DOUBLE:
			encodeULEB128(0x7c, stream);
			break;
		case Registerize::FLOAT:
			encodeULEB128(0x7d, stream);
			break;
		case Registerize::INTEGER:
			encodeULEB128(0x7f, stream);
			break;
		case Registerize::INTEGER64:
			encodeULEB128(0x7e, stream);
			break;
		case Registerize::OBJECT:
			encodeULEB128(0x6f, stream);
			break;
		case Registerize::VECTOR:
			encodeULEB128(0x7b, stream);
			break;
	}
}

static uint32_t getValType(const Type* t)
{
	if (t->isIntegerTy(64))
		return 0x7e;
	else if (t->isIntegerTy() || TypeSupport::isRawPointer(t, true))
		return 0x7f;
	else if (t->isFloatTy())
		return 0x7d;
	else if (t->isDoubleTy())
		return 0x7c;
	else if (t->isPointerTy())
		return 0x6f;
	else if (t->isVectorTy())
		return 0x7b;
	else
	{
#ifndef NDEBUG
		llvm::errs() << "Unsupported type ";
		t->dump();
#endif
		llvm_unreachable("Unsuppored type");
	}
}

static void encodeValType(const Type* t, WasmBuffer& stream)
{
	encodeULEB128(getValType(t), stream);
}

static void encodeLiteralType(const Type* t, WasmBuffer& stream)
{
	if (t->isIntegerTy(64))
		encodeULEB128(0x42, stream);
	else if (t->isIntegerTy() || TypeSupport::isRawPointer(t, true))
		encodeULEB128(0x41, stream);
	else if(t->isFloatTy())
		encodeULEB128(0x43, stream);
	else if(t->isDoubleTy())
		encodeULEB128(0x44, stream);
	else
	{
#ifndef NDEBUG
		llvm::errs() << "Unsupported type: ";
		t->dump();
#endif
		llvm_unreachable("Unsuppored type");
	}
}

std::string string_to_hex(StringRef input)
{
	static const char* const lut = "0123456789abcdef";
	size_t len = input.size();

	std::string output;
	output.reserve(2 * len);
	for (size_t i = 0; i < len; ++i)
	{
		const unsigned char c = input[i];
		output.push_back(lut[c >> 4]);
		output.push_back(lut[c & 15]);
		if ((i & 1) == 1 && (i + 1) < len)
			output.push_back(' ');
	}
	return output;
}

enum class BranchHint
{
	Likely,
	Unlikely,
	Neutral,
};

static BranchHint shouldBranchBeHinted(const llvm::BranchInst* bi, const bool IfNot)
{
	uint64_t weight_false = 0;
	uint64_t weight_true = 0;
	if (extractBranchWeights(*bi, weight_true, weight_false))
	{
		if (IfNot)
			std::swap(weight_false, weight_true);

		const uint64_t total = weight_true + weight_false;
		if (total == 0)
			return BranchHint::Neutral;

		auto isConvenientToHint = [](uint64_t part, uint64_t total) -> bool {
			return (part*1.0 / total) > 0.8;
		};

		if (isConvenientToHint(weight_true, total))
			return BranchHint::Likely;

		if (isConvenientToHint(weight_false, total))
			return BranchHint::Unlikely;
	}
	return BranchHint::Neutral;
}

Section::Section(uint32_t sectionId, const char* sectionName, CheerpWasmWriter* writer)
	: hasName(sectionName), name(hasName ? (sectionName) : ""), sectionId(sectionId), writer(writer)
{
	// Custom sections have a section name.
	if (!sectionId) {
		encodeULEB128(strlen(sectionName), *this);
		(*this) << sectionName;
	}
}
void Section::encode()
{
	assert(state == State::GENERATING);

#if WASM_DUMP_SECTIONS
	uint64_t start = writer->stream.tell();
	if (hasName)
		llvm::errs() << name << " ";
	else
		llvm::errs() << "unnamed section ";
	llvm::errs() << "id=" << sectionId << " ";
	llvm::errs() << "start=" << start << " ";
	llvm::errs() << "end=" << start + tell() << " ";
	llvm::errs() << "size=" << tell() << "\n";
#if WASM_DUMP_SECTION_DATA
	llvm::errs() << "section: " << string_to_hex(str()) << '\n';
#endif
#endif
	encodeULEB128(sectionId, writer->stream);

	encodeULEB128(tell(), writer->stream);
	writer->stream << str();

	state = State::ENCODED;
}

void Section::discard()
{
	assert(state == State::GENERATING);
	state = State::DISCARDED;
}

Section::~Section()
{
	assert(state == State::ENCODED || state == State::DISCARDED);
}

enum ConditionRenderMode {
	NormalCondition = 0,
	InvertCondition
};

uint32_t CheerpWasmWriter::findDepth(const Value* v) const
{
	// Must be an instruction
	const Instruction* I = dyn_cast<Instruction>(v);
	if(!I)
		return -1;
	if(isInlineable(*I))
	{
		if(I->getNumOperands() < 1)
			return -1;
		uint32_t res = findDepth(I->getOperand(0));
		if(I->isCommutative())
		{
			assert(I->getNumOperands() == 2);
			res = std::min(res, findDepth(I->getOperand(1)));
		}
		return res;
	}
	else
	{
		return teeLocals.findDepth(v);
	}
}

void CheerpWasmWriter::filterNop(SmallVectorImpl<char>& buf, std::function<void(uint32_t, char)> filterCallback) const
{
	assert(buf.back() == 0x0b);
	nopLocations.push_back(buf.size());
	std::sort(nopLocations.begin(), nopLocations.end());
	uint32_t nopIndex = 0;
	uint32_t old = 0;
	uint32_t curr = 0;
	while (old < buf.size())
	{
		if (nopLocations[nopIndex] <= old)
		{
			//TODO: improve/justify the logic here
			if (buf[old] == 0x01)
			{
				while (buf[old] == 0x01)
				{
					++old;
				}
			}
			else if (buf[old] == (char)WasmInvalidOpcode::BRANCH_LIKELY || buf[old] == (char)WasmInvalidOpcode::BRANCH_UNLIKELY)
			{
				filterCallback(curr, buf[old]);
				++old;
			}
			++nopIndex;
			continue;
		}
		buf[curr] = buf[old];
		++curr;
		++old;
	}
	buf.resize(curr);
	assert(buf.back() == 0x0b);
}

void CheerpWasmWriter::encodeBinOp(const llvm::Instruction& I, WasmBuffer& code)
{
	switch (I.getOpcode()) {
		case Instruction::URem:
		case Instruction::UDiv:
			compileUnsignedInteger(code, I.getOperand(0));
			compileUnsignedInteger(code, I.getOperand(1));
			break;
		case Instruction::SRem:
		case Instruction::SDiv:
			compileSignedInteger(code, I.getOperand(0), /*forComparison*/ false);
			compileSignedInteger(code, I.getOperand(1), /*forComparison*/ false);
			break;
		case Instruction::LShr:
			compileUnsignedInteger(code, I.getOperand(0));
			compileOperand(code, I.getOperand(1));
			break;
		case Instruction::AShr:
			compileSignedInteger(code, I.getOperand(0), /*forComparison*/ false);
			compileOperand(code, I.getOperand(1));
			break;
		case Instruction::FSub:
			if (I.getOperand(0) == ConstantFP::getZeroValueForNegation(I.getOperand(0)->getType()))
			{
				//Wasm has an operator negate on floating point
				//(-0.0) - something -> neg(something)
				//Note that this transformation is safe only for negative zero
				compileOperand(code, I.getOperand(1));
				const Type* t = I.getType();
				if (t->isFloatTy())
					encodeInst(WasmOpcode::F32_NEG, code);
				else if (t->isDoubleTy())
					encodeInst(WasmOpcode::F64_NEG, code);
				//We just encoded the operation, so now we can return
				return;
			}
			else
			{
				compileOperand(code, I.getOperand(0));
				compileOperand(code, I.getOperand(1));
				break;
			}
		default:
			if(I.isCommutative())
			{
				// Favor tee_local from the current candidate's stack
				if (findDepth(I.getOperand(0)) > findDepth(I.getOperand(1)))
				{
					compileOperand(code, I.getOperand(1));
					compileOperand(code, I.getOperand(0));
					// Go out of the switch
					break;
				}
				// Fallthrough
			}
			compileOperand(code, I.getOperand(0));
			compileOperand(code, I.getOperand(1));
			break;
	}

	const Type* t = I.getType();

	if (t->isVectorTy())
	{
		const Type *et = dyn_cast<VectorType>(t)->getElementType();
		if (I.getOpcode() == Instruction::Mul)
		{
			if (et->isIntegerTy(32))
				encodeInst(WasmSIMDOpcode::I32x4_MUL, code);
			else if (et->isIntegerTy(64))
				encodeInst(WasmSIMDOpcode::I64x2_MUL, code);
			else if (et->isIntegerTy(16))
				encodeInst(WasmSIMDOpcode::I16x8_MUL, code);
			else
				llvm::report_fatal_error("unsupported bit width for vector integer mul");
			return ;
		}
		else if (I.getOpcode() == Instruction::Add)
		{
			if (et->isIntegerTy(32))
				encodeInst(WasmSIMDOpcode::I32x4_ADD, code);
			else if (et->isIntegerTy(64))
				encodeInst(WasmSIMDOpcode::I64x2_ADD, code);
			else if (et->isIntegerTy(16))
				encodeInst(WasmSIMDOpcode::I16x8_ADD, code);
			else if (et->isIntegerTy(8))
				encodeInst(WasmSIMDOpcode::I8x16_ADD, code);
			else
				llvm::report_fatal_error("unsupported bit width for vector integer add");
			return ;
		}
		else if (I.getOpcode() == Instruction::Sub)
		{
			if (et->isIntegerTy(32))
				encodeInst(WasmSIMDOpcode::I32x4_SUB, code);
			else if (et->isIntegerTy(64))
				encodeInst(WasmSIMDOpcode::I64x2_SUB, code);
			else if (et->isIntegerTy(16))
				encodeInst(WasmSIMDOpcode::I16x8_SUB, code);
			else if (et->isIntegerTy(8))
				encodeInst(WasmSIMDOpcode::I8x16_SUB, code);
			else
				llvm::report_fatal_error("unsupported bit width for vector integer sub");
			return ;
		}
		else if (I.getOpcode() == Instruction::FMul)
		{
			if (et->isFloatTy())
				encodeInst(WasmSIMDOpcode::F32x4_MUL, code);
			else if (et->isDoubleTy())
				encodeInst(WasmSIMDOpcode::F64x2_MUL, code);
			else
				llvm::report_fatal_error("unsupported format for vector float mul");
			return ;
		}
		else if (I.getOpcode() == Instruction::FAdd)
		{
			if (et->isFloatTy())
				encodeInst(WasmSIMDOpcode::F32x4_ADD, code);
			else if (et->isDoubleTy())
				encodeInst(WasmSIMDOpcode::F64x2_ADD, code);
			else
				llvm::report_fatal_error("unsupported format for vector float add");
			return ;
		}
		else if (I.getOpcode() == Instruction::FSub)
		{
			if (et->isFloatTy())
				encodeInst(WasmSIMDOpcode::F32x4_SUB, code);
			else if (et->isDoubleTy())
				encodeInst(WasmSIMDOpcode::F64x2_SUB, code);
			else
				llvm::report_fatal_error("unsupported format for vector float sub");
			return ;
		}
		else if (I.getOpcode() == Instruction::FDiv)
		{
			if (et->isFloatTy())
				encodeInst(WasmSIMDOpcode::F32x4_DIV, code);
			else if (et->isDoubleTy())
				encodeInst(WasmSIMDOpcode::F64x2_DIV, code);
			else
				llvm::report_fatal_error("unsupported format for vector float div");
			return ;
		}
		else if (I.getOpcode() == Instruction::Xor)
		{
			encodeInst(WasmSIMDOpcode::V128_XOR, code);
			return ;
		}
		else if (I.getOpcode() == Instruction::Or)
		{
			encodeInst(WasmSIMDOpcode::V128_OR, code);
			return ;
		}
		else if (I.getOpcode() == Instruction::And)
		{
			encodeInst(WasmSIMDOpcode::V128_AND, code);
			return ;
		}
		llvm::errs() << "Opcode is: " << I.getOpcodeName() << "\n";
		llvm::report_fatal_error("unhandled vector op");
		return ;
	}

	switch (I.getOpcode())
	{
#define BINOPI(Ty, name) \
		case Instruction::Ty: \
		{ \
			assert(t->isIntegerTy() || t->isPointerTy()); \
			if (t->isIntegerTy(64)) { \
				encodeInst(WasmOpcode::I64_##name, code); \
			} \
			else { \
				encodeInst(WasmOpcode::I32_##name, code); \
			} \
			return; \
		}
		BINOPI( Add,   ADD)
		BINOPI( Sub,   SUB)
		BINOPI( Mul,   MUL)
		BINOPI(SDiv, DIV_S)
		BINOPI(UDiv, DIV_U)
		BINOPI(SRem, REM_S)
		BINOPI(URem, REM_U)
		BINOPI( And,   AND)
		BINOPI(  Or,    OR)
		BINOPI( Xor,   XOR)
		BINOPI( Shl,   SHL)
		BINOPI(AShr, SHR_S)
		BINOPI(LShr, SHR_U)
#undef BINOPI

#define BINOPF(Ty, name) \
		case Instruction::Ty: \
		{ \
			if (t->isFloatTy()) { \
				encodeInst(WasmOpcode::F32_##name, code); \
				return; \
			} \
			else if (t->isDoubleTy()) { \
				encodeInst(WasmOpcode::F64_##name, code); \
				return; \
			} \
			else { \
				llvm_unreachable("unsupported type"); \
			} \
			break; \
		}
		BINOPF(FAdd,   ADD)
		BINOPF(FSub,   SUB)
		BINOPF(FMul,   MUL)
		BINOPF(FDiv,   DIV)
#undef BINOPF
		default:
		{
#ifndef NDEBUG
			I.dump();
#endif
			llvm_unreachable("unknown binop instruction");
		}
	}

#ifndef NDEBUG
	I.dump();
#endif
	llvm_unreachable("unknown type for binop instruction");
}

void CheerpWasmWriter::encodeInst(WasmOpcode opcode, WasmBuffer& code)
{
	code << static_cast<char>(opcode);
}

void CheerpWasmWriter::encodeInst(WasmS32Opcode opcode, int32_t immediate, WasmBuffer& code)
{
	code << static_cast<char>(opcode);
	encodeSLEB128(immediate, code);
}

void CheerpWasmWriter::encodeInst(WasmS64Opcode opcode, int64_t immediate, WasmBuffer& code)
{
	code << static_cast<char>(opcode);
	encodeSLEB128(immediate, code);
}

void CheerpWasmWriter::encodeInst(WasmU32Opcode opcode, uint32_t immediate, WasmBuffer& code)
{
	code << static_cast<char>(opcode);
	encodeULEB128(immediate, code);
}

void CheerpWasmWriter::encodeInst(WasmU32U32Opcode opcode, uint32_t i1, uint32_t i2, WasmBuffer& code)
{
	code << static_cast<char>(opcode);
	encodeULEB128(i1, code);
	encodeULEB128(i2, code);
}

void CheerpWasmWriter::encodeInst(WasmFCU32Opcode opcode, uint32_t immediate, WasmBuffer& code)
{
	code << static_cast<char>(WasmOpcode::FC);
	encodeULEB128(static_cast<uint64_t>(opcode), code);
	encodeULEB128(immediate, code);
}

void CheerpWasmWriter::encodeInst(WasmFCU32U32Opcode opcode, uint32_t i1, uint32_t i2, WasmBuffer& code)
{
	code << static_cast<char>(WasmOpcode::FC);
	encodeULEB128(static_cast<uint64_t>(opcode), code);
	encodeULEB128(i1, code);
	encodeULEB128(i2, code);
}

void CheerpWasmWriter::encodeInst(WasmSIMDOpcode opcode, WasmBuffer& code)
{
	code << static_cast<char>(WasmOpcode::SIMD);
	encodeULEB128(static_cast<uint64_t>(opcode), code);
}

void CheerpWasmWriter::encodeInst(WasmSIMDU32Opcode opcode, uint32_t immediate, WasmBuffer& code)
{
	code << static_cast<char>(WasmOpcode::SIMD);
	encodeULEB128(static_cast<uint64_t>(opcode), code);
	encodeULEB128(immediate, code);
}

void CheerpWasmWriter::encodeInst(WasmSIMDU32U32Opcode opcode, uint32_t i1, uint32_t i2, WasmBuffer& code)
{
	code << static_cast<char>(WasmOpcode::SIMD);
	encodeULEB128(static_cast<uint64_t>(opcode), code);
	encodeULEB128(i1, code);
	encodeULEB128(i2, code);
}

void CheerpWasmWriter::encodeInst(WasmSIMDU32U32U32Opcode opcode, uint32_t i1, uint32_t i2, uint32_t i3, WasmBuffer& code)
{
	code << static_cast<char>(WasmOpcode::SIMD);
	encodeULEB128(static_cast<uint64_t>(opcode), code);
	encodeULEB128(i1, code);
	encodeULEB128(i2, code);
	encodeULEB128(i3, code);
}

void CheerpWasmWriter::encodeInst(WasmThreadsU32Opcode opcode, uint32_t immediate, WasmBuffer& code)
{
	code << static_cast<char>(WasmOpcode::Threads);
	encodeULEB128(static_cast<uint64_t>(opcode), code);
	encodeULEB128(immediate, code);
}

void CheerpWasmWriter::encodeInst(WasmThreadsU32U32Opcode opcode, uint32_t i1, uint32_t i2, WasmBuffer& code)
{
	code << static_cast<char>(WasmOpcode::Threads);
	encodeULEB128(static_cast<uint64_t>(opcode), code);
	encodeULEB128(i1, code);
	encodeULEB128(i2, code);
}

void CheerpWasmWriter::encodeInst(WasmInvalidOpcode opcode, WasmBuffer& code)
{
	nopLocations.push_back(code.tell());
	code << static_cast<char>(opcode);
}

void CheerpWasmWriter::encodeVectorConstantZero(WasmBuffer& code)
{
	code << static_cast<char>(WasmOpcode::SIMD);
	encodeULEB128(static_cast<uint64_t>(WasmSIMDOpcode::V128_CONST), code);
	for (int i = 0; i < 16; i++)
		code << static_cast<char>(0);
}

void CheerpWasmWriter::encodeConstantDataVector(WasmBuffer& code, const llvm::ConstantDataVector* cdv)
{
	char bytes[16];
	memset(bytes, 0, 16);
	const unsigned amount = cdv->getNumElements();
	const unsigned fakeWidth = 128 / amount;
	unsigned offset = 0;
	if (cdv->getElementType()->isIntegerTy(32))
	{
		for (unsigned i = 0; i < amount; i++)
		{
			support::endian::write32le(bytes + offset, cdv->getElementAsInteger(i));
			offset += fakeWidth / 8;
		}
	}
	else if (cdv->getElementType()->isIntegerTy(64))
	{
		support::endian::write64le(bytes, cdv->getElementAsInteger(0));
		support::endian::write64le(bytes + 8, cdv->getElementAsInteger(1));
	}
	else if (cdv->getElementType()->isIntegerTy(8))
	{
		for (unsigned i = 0; i < amount; i++)
		{
			bytes[offset] = cdv->getElementAsInteger(i);
			offset += fakeWidth / 8;
		}
	}
	else if (cdv->getElementType()->isIntegerTy(16))
	{
		for (unsigned i = 0; i < amount; i++)
		{
			support::endian::write16le(bytes + offset, cdv->getElementAsInteger(i));
			offset += fakeWidth / 8;
		}
	}
	else if (cdv->getElementType()->isFloatTy())
	{
		for (unsigned i = 0; i < amount; i++)
		{
			float floatElement = cdv->getElementAsFloat(i);
			uint32_t intReinterpret = *reinterpret_cast<uint32_t*>(&floatElement);
			support::endian::write32le(bytes + offset, intReinterpret);
			offset += fakeWidth / 8;
		}
	}
	else if (cdv->getElementType()->isDoubleTy())
	{
		for (unsigned i = 0; i < 2; i++)
		{
			double doubleElement = cdv->getElementAsDouble(i);
			uint64_t intReinterpret = *reinterpret_cast<uint64_t*>(&doubleElement);
			support::endian::write64le(bytes + i * 8, intReinterpret);
		}
	}
	else
		llvm::report_fatal_error("unhandled type for encode vector constant");

	code << static_cast<char>(WasmOpcode::SIMD);
	encodeULEB128(static_cast<uint64_t>(WasmSIMDOpcode::V128_CONST), code);
	for (int i = 0; i < 16; i++)
		code << bytes[i];
}

void CheerpWasmWriter::encodeConstantVector(WasmBuffer& code, const llvm::ConstantVector* cv)
{
	// A vector with fewer than 128 bits keeps each element in the low bits of a lane of 128 / N bits
	const FixedVectorType* vecType = cv->getType();
	const unsigned num = vecType->getNumElements();
	const unsigned laneBytes = 16 / num;
	const unsigned elementBits = targetData.getTypeSizeInBits(vecType->getElementType());
	char bytes[16];
	memset(bytes, 0, 16);
	for (unsigned i = 0; i < num; i++)
	{
		const Constant* element = cv->getAggregateElement(i);
		uint64_t bits = 0;
		if (const ConstantInt* ci = dyn_cast<ConstantInt>(element))
		{
			// A boolean is true when the whole lane is set
			if (elementBits == 1)
				bits = ci->isZero() ? 0 : ~0ull;
			else
				bits = ci->getZExtValue();
		}
		else if (const ConstantFP* cf = dyn_cast<ConstantFP>(element))
			bits = cf->getValueAPF().bitcastToAPInt().getZExtValue();
		else if (isa<ConstantPointerNull>(element) || isa<UndefValue>(element))
			bits = 0;
		else if (const GlobalVariable* gv = dyn_cast<GlobalVariable>(element))
			bits = linearHelper.getGlobalVariableAddress(gv);
		else if (const Function* f = dyn_cast<Function>(element))
		{
			if (linearHelper.functionHasAddress(f))
			{
				bits = linearHelper.getFunctionAddress(f);
				assert(bits && "function address is zero (aka nullptr conflict)");
			}
			else
			{
				// When dealing with indirectly used undefined functions forward them to the null function
				// TODO: This improve the robustness of the compiler, but it might generate unexpected behavor
				//       if the address is ever explicitly compared to 0
				assert(f->empty());
			}
		}
		else
			llvm::report_fatal_error("Unimplemented type for encodeConstantVector");
		const unsigned elementBytes = elementBits == 1 ? laneBytes : elementBits / 8;
		for (unsigned j = 0; j < elementBytes; j++)
			bytes[i * laneBytes + j] = bits >> (j * 8);
	}
	code << static_cast<char>(WasmOpcode::SIMD);
	encodeULEB128(static_cast<uint64_t>(WasmSIMDOpcode::V128_CONST), code);
	for (int i = 0; i < 16; i++)
		code << bytes[i];
}

void CheerpWasmWriter::encodeExtractLane(WasmBuffer& code, const llvm::ExtractElementInst& eei)
{
	const FixedVectorType* vecType = cast<FixedVectorType>(eei.getVectorOperandType());
	const unsigned num = vecType->getNumElements();
	const Type* elementType = vecType->getElementType();
	assert(isa<ConstantInt>(eei.getIndexOperand()));
	uint64_t index = (dyn_cast<ConstantInt>(eei.getIndexOperand()))->getZExtValue();
	if (getVectorBitwidth(vecType) != 128 && !elementType->isIntegerTy(1))
	{
		// We need to recalculate the index if the vector is not 128 bits in size.
		const unsigned scaleFactor = 128 / getVectorBitwidth(vecType);
		index *= scaleFactor;
	}
	compileOperand(code, eei.getVectorOperand());
	if (elementType->isIntegerTy(1))
	{
		// A comparison sets the bits of the elements which it compares, the rest of
		// the lane is not defined. The low byte of the lane is always valid.
		encodeInst(WasmSIMDU32Opcode::I8x16_EXTRACT_LANE_U, index * (16 / num), code);
		encodeInst(WasmS32Opcode::I32_CONST, 1, code);
		encodeInst(WasmOpcode::I32_AND, code);
	}
	else if (elementType->isIntegerTy(32) || elementType->isPointerTy())
		encodeInst(WasmSIMDU32Opcode::I32x4_EXTRACT_LANE, index, code);
	else if (elementType->isIntegerTy(64))
		encodeInst(WasmSIMDU32Opcode::I64x2_EXTRACT_LANE, index, code);
	else if (elementType->isIntegerTy(16))
		encodeInst(WasmSIMDU32Opcode::I16x8_EXTRACT_LANE_U, index, code);
	else if (elementType->isIntegerTy(8))
		encodeInst(WasmSIMDU32Opcode::I8x16_EXTRACT_LANE_U, index, code);
	else if (elementType->isFloatTy())
		encodeInst(WasmSIMDU32Opcode::F32x4_EXTRACT_LANE, index, code);
	else if (elementType->isDoubleTy())
		encodeInst(WasmSIMDU32Opcode::F64x2_EXTRACT_LANE, index, code);
	else
		llvm::report_fatal_error("unhandled type for extract element");
}

void CheerpWasmWriter::encodeReplaceLane(WasmBuffer& code, const llvm::InsertElementInst& iei)
{
	const FixedVectorType* vecType = cast<FixedVectorType>(iei.getType());
	const unsigned num = vecType->getNumElements();
	const Type* elementType = vecType->getElementType();
	assert(isa<ConstantInt>(iei.getOperand(2)));
	uint64_t index = (cast<ConstantInt>(iei.getOperand(2)))->getZExtValue();
	if (getVectorBitwidth(vecType) != 128 && !elementType->isIntegerTy(1))
	{
		// We need to recalculate the index if the vector is not 128 bits in size.
		const unsigned scaleFactor = 128 / getVectorBitwidth(vecType);
		index *= scaleFactor;
	}
	compileOperand(code, iei.getOperand(0));
	compileOperand(code, iei.getOperand(1));
	if (elementType->isIntegerTy(32) || elementType->isPointerTy() || (elementType->isIntegerTy(1) && num == 4))
		encodeInst(WasmSIMDU32Opcode::I32x4_REPLACE_LANE, index, code);
	else if (elementType->isIntegerTy(64) || (elementType->isIntegerTy(1) && num == 2))
	{
		// If the insert is from a boolean value, extend to i64 first.
		if (elementType->isIntegerTy(1))
			encodeInst(WasmOpcode::I64_EXTEND_S_I32, code);
		encodeInst(WasmSIMDU32Opcode::I64x2_REPLACE_LANE, index, code);
	}
	else if (elementType->isIntegerTy(16) || (elementType->isIntegerTy(1) && num == 8))
		encodeInst(WasmSIMDU32Opcode::I16x8_REPLACE_LANE, index, code);
	else if (elementType->isIntegerTy(8) || (elementType->isIntegerTy(1) && num == 16))
		encodeInst(WasmSIMDU32Opcode::I8x16_REPLACE_LANE, index, code);
	else if (elementType->isFloatTy())
		encodeInst(WasmSIMDU32Opcode::F32x4_REPLACE_LANE, index, code);
	else if (elementType->isDoubleTy())
		encodeInst(WasmSIMDU32Opcode::F64x2_REPLACE_LANE, index, code);
	else
		llvm::report_fatal_error("unhandled type for insert element");
}

void CheerpWasmWriter::encodeVectorElementMask(WasmBuffer& code, unsigned numElements, unsigned elementWidth)
{
	// A vector with fewer than 128 bits keeps each element in the low bits of a
	// lane of 128 / numElements bits. The rest of the lane is not defined, like
	// the high part of the local of a small integer. This clears the bits of
	// each lane above elementWidth, for the users which read more than the element.
	const unsigned laneWidth = 128 / numElements;
	if (elementWidth >= laneWidth)
		return;
	// We need to create a vector to function as a mask. This will be a vector with 16 bytes.
	unsigned currentWidth = 0;
	SmallVector<uint8_t, 16> mask;
	for (unsigned i = 0; i < 16; i++)
	{
		// The elements take whole bytes, except for a boolean which keeps the low bit
		uint8_t maskByte = 0;
		if (elementWidth == 1)
			maskByte = currentWidth == 0 ? 0x01 : 0;
		else if (currentWidth < elementWidth)
			maskByte = 0xff;
		mask.push_back(maskByte);
		currentWidth = (currentWidth + 8) % laneWidth;
	}
	Value* maskVector = ConstantDataVector::get(module.getContext(), mask);
	const ConstantDataVector* cdv = cast<ConstantDataVector>(maskVector);
	encodeConstantDataVector(code, cdv);
	encodeInst(WasmSIMDOpcode::V128_AND, code);
}

void CheerpWasmWriter::encodeVectorSignExtension(WasmBuffer& code, unsigned laneWidth, unsigned elementWidth)
{
	// Sign extend the low elementWidth bits of every lane of laneWidth bits. These are
	// the lanes of the shifts, they can be narrower than the lanes of the vector.
	if (elementWidth >= laneWidth)
		return;
	WasmSIMDOpcode shl, shr;
	if (laneWidth == 8)
	{
		shl = WasmSIMDOpcode::I8x16_SHL;
		shr = WasmSIMDOpcode::I8x16_SHR_S;
	}
	else if (laneWidth == 16)
	{
		shl = WasmSIMDOpcode::I16x8_SHL;
		shr = WasmSIMDOpcode::I16x8_SHR_S;
	}
	else if (laneWidth == 32)
	{
		shl = WasmSIMDOpcode::I32x4_SHL;
		shr = WasmSIMDOpcode::I32x4_SHR_S;
	}
	else
	{
		assert(laneWidth == 64);
		shl = WasmSIMDOpcode::I64x2_SHL;
		shr = WasmSIMDOpcode::I64x2_SHR_S;
	}
	encodeInst(WasmS32Opcode::I32_CONST, laneWidth - elementWidth, code);
	encodeInst(shl, code);
	encodeInst(WasmS32Opcode::I32_CONST, laneWidth - elementWidth, code);
	encodeInst(shr, code);
}

void CheerpWasmWriter::encodeVectorBooleanExtension(WasmBuffer& code, const llvm::Value* boolVector, unsigned neededWidth)
{
	// A comparison only sets the bits of the elements that it compares. This makes
	// sure that the low neededWidth bits of every lane are set for true.
	if (const CmpInst* ci = dyn_cast<CmpInst>(boolVector))
	{
		Type* elementType = cast<FixedVectorType>(ci->getOperand(0)->getType())->getElementType();
		const unsigned comparedWidth = targetData.getTypeSizeInBits(elementType);
		if (comparedWidth >= neededWidth)
			return;
	}
	// No element is narrower than 8 bits, so the low byte of the lane is always valid
	encodeVectorSignExtension(code, neededWidth, 8);
}

void CheerpWasmWriter::encodeVectorBitCast(WasmBuffer& code, const llvm::FixedVectorType* srcType, const llvm::FixedVectorType* destType)
{
	// With the same number of elements the lanes are the same. With 128 bits
	// every lane is full, and the cast is free as well.
	if (srcType->getNumElements() == destType->getNumElements())
		return;
	if (getVectorBitwidth(srcType) == 128)
		return;
	// Otherwise the elements sit in lanes of a different size: we pack the bits
	// of the source in the low part of the vector, as for a store, then spread
	// them over the lanes of the destination, as for a load.
	encodeStoringShuffle(code, srcType);
	encodeLoadingShuffle(code, destType);
}

void CheerpWasmWriter::encodeVectorIntToFP(WasmBuffer& code, const llvm::CastInst& ci, bool isSigned)
{
	const FixedVectorType* srcType = cast<FixedVectorType>(ci.getSrcTy());
	const FixedVectorType* destType = cast<FixedVectorType>(ci.getDestTy());
	const unsigned srcWidth = srcType->getScalarSizeInBits();
	// Wasm only converts from 32-bit lanes, SIMDTransform expands the conversions from 64-bit integers
	if (srcWidth > 32)
	{
		llvm::errs() << ci << "\n";
		llvm::report_fatal_error("Instruction not supported");
	}
	// The elements are in the low bits of 32-bit or 64-bit lanes, and the conversion
	// reads 32-bit lanes: extend the elements to that size.
	if (isSigned)
		encodeVectorSignExtension(code, 32, srcWidth);
	else if (srcWidth < 32)
		encodeVectorElementMask(code, 4, srcWidth);
	if (destType->getElementType()->isFloatTy())
	{
		encodeInst(isSigned ? WasmSIMDOpcode::F32x4_CONVERT_I32x4_S : WasmSIMDOpcode::F32x4_CONVERT_I32x4_U, code);
	}
	else
	{
		assert(destType->getElementType()->isDoubleTy());
		// The conversion takes the two low 32-bit lanes, our elements are in 64-bit lanes
		encodeStoringShuffle(code, FixedVectorType::get(Type::getInt32Ty(module.getContext()), 2));
		encodeInst(isSigned ? WasmSIMDOpcode::F64x2_CONVERT_LOW_I32x4_S : WasmSIMDOpcode::F64x2_CONVERT_LOW_I32x4_U, code);
	}
}

void CheerpWasmWriter::encodeVectorFPToInt(WasmBuffer& code, const llvm::CastInst& ci, bool isSigned)
{
	const FixedVectorType* srcType = cast<FixedVectorType>(ci.getSrcTy());
	const FixedVectorType* destType = cast<FixedVectorType>(ci.getDestTy());
	const unsigned destWidth = destType->getScalarSizeInBits();
	// Wasm only converts to 32-bit lanes, SIMDTransform expands the conversions to 64-bit integers
	if (destWidth > 32)
	{
		llvm::errs() << ci << "\n";
		llvm::report_fatal_error("Instruction not supported");
	}
	// NOTE: These saturate where the scalar opcodes trap. An out of range value is undefined in LLVM.
	if (srcType->getElementType()->isFloatTy())
	{
		encodeInst(isSigned ? WasmSIMDOpcode::I32x4_TRUNC_SAT_F32x4_S : WasmSIMDOpcode::I32x4_TRUNC_SAT_F32x4_U, code);
	}
	else
	{
		assert(srcType->getElementType()->isDoubleTy());
		encodeInst(isSigned ? WasmSIMDOpcode::I32x4_TRUNC_SAT_F64x2_S_ZERO : WasmSIMDOpcode::I32x4_TRUNC_SAT_F64x2_U_ZERO, code);
		// The results are in the two low 32-bit lanes, move them to the 64-bit lanes
		encodeLoadingShuffle(code, FixedVectorType::get(Type::getInt32Ty(module.getContext()), 2));
	}
}

void CheerpWasmWriter::encodeLoadingShuffle(WasmBuffer& code, const llvm::FixedVectorType* vecType)
{
	// This function will encode a shuffle instruction that is used to support vectors
	// smaller than 128 bits. Only the first bits are loaded, and need to be shuffled
	// to the correct spots in the vector.
	encodeVectorConstantZero(code);
	encodeInst(WasmSIMDOpcode::I8x16_SHUFFLE, code);

	const unsigned num = vecType->getNumElements();
	const Type* elementType = vecType->getElementType();
	const unsigned elementWidth = elementType->isPointerTy() ? 32 : vecType->getScalarSizeInBits();
	const unsigned fakeWidth = 128 / num;
	unsigned currentWidth = 0;
	unsigned index = 0;
	for (unsigned i = 0; i < 16; i++)
	{
		if (currentWidth < elementWidth)
			code << static_cast<char>(index++);
		else
			code << static_cast<char>(8);
		currentWidth = (currentWidth + 8) % fakeWidth;
	}
}

void CheerpWasmWriter::encodeStoringShuffle(WasmBuffer& code, const llvm::FixedVectorType* vecType)
{
	// This function will encode a shuffle instruction that is used to support vector
	// smaller than 128 bits. It will shuffle the elements from the various lanes into
	// a single bigger lane, so they can be stored all at once.
	encodeVectorConstantZero(code);
	encodeInst(WasmSIMDOpcode::I8x16_SHUFFLE, code);

	const unsigned num = vecType->getNumElements();
	const Type* elementType = vecType->getElementType();
	const unsigned elementWidth = elementType->isPointerTy() ? 32 : vecType->getScalarSizeInBits();
	const unsigned fakeLaneWidth = 16 / num;
	unsigned elementsHandled = 0;
	unsigned currentWidth = 0;
	for (unsigned i = 0; i < 16; i++)
	{
		if (elementsHandled < num)
		{
			unsigned laneNum = elementsHandled * fakeLaneWidth + (currentWidth / 8);
			code << static_cast<char>(laneNum);
			currentWidth += 8;
			if (currentWidth == elementWidth)
			{
				currentWidth = 0;
				elementsHandled++;
			}
		}
		else
			code << static_cast<char>(15);
	}
}

void CheerpWasmWriter::encodeBranchHint(const llvm::BranchInst* BI, const bool IfNot, WasmBuffer& code)
{
	if(!WasmBranchHints)
		return;
	auto branchHint = shouldBranchBeHinted(BI, IfNot);

	if (branchHint == BranchHint::Likely)
		encodeInst(WasmInvalidOpcode::BRANCH_LIKELY, code);
	else if (branchHint == BranchHint::Unlikely)
		encodeInst(WasmInvalidOpcode::BRANCH_UNLIKELY, code);
}

void CheerpWasmWriter::encodePredicate(const llvm::Type* ty, const llvm::CmpInst::Predicate predicate, WasmBuffer& code)
{
	assert(ty->isIntegerTy() || ty->isPointerTy() || ty->isVectorTy());
	const Type* elementType = nullptr;
	unsigned num = 0;
	bool booleanCompare = false;
	if (ty->isVectorTy())
	{
		const FixedVectorType* vecType = cast<FixedVectorType>(ty);
		elementType = vecType->getElementType();
		num = vecType->getNumElements();
		booleanCompare = elementType->isIntegerTy(1);
		if (elementType->isIntegerTy(64) || (booleanCompare && num == 2))
		{
			if (predicate == CmpInst::ICMP_EQ)
				encodeInst(WasmSIMDOpcode::I64x2_EQ, code);
			else if (predicate == CmpInst::ICMP_NE)
				encodeInst(WasmSIMDOpcode::I64x2_NE, code);
			else if (predicate == CmpInst::ICMP_SLT)
				encodeInst(WasmSIMDOpcode::I64x2_LT_S, code);
			else if (predicate == CmpInst::ICMP_SGT)
				encodeInst(WasmSIMDOpcode::I64x2_GT_S, code);
			else if (predicate == CmpInst::ICMP_SLE)
				encodeInst(WasmSIMDOpcode::I64x2_LE_S, code);
			else if (predicate == CmpInst::ICMP_SGE)
				encodeInst(WasmSIMDOpcode::I64x2_GE_S, code);
			else
				llvm::report_fatal_error("Unsupported predicate for 64-bit icmp");
			return ;
		}
	}
	switch(predicate)
	{
#define PREDICATE(Ty, name) \
		case CmpInst::ICMP_##Ty: \
			if (ty->isIntegerTy(64)) \
				encodeInst(WasmOpcode::I64_##name, code); \
			else if (ty->isVectorTy()) \
			{ \
				if (elementType->isIntegerTy(32) || elementType->isPointerTy() || (booleanCompare && num == 4)) \
					encodeInst(WasmSIMDOpcode::I32x4_##name, code); \
				else if (elementType->isIntegerTy(8) || (booleanCompare && num == 16))\
					encodeInst(WasmSIMDOpcode::I8x16_##name, code); \
				else if (elementType->isIntegerTy(16) || (booleanCompare && num == 8))\
					encodeInst(WasmSIMDOpcode::I16x8_##name, code); \
				else \
					assert(false); \
			} \
			else \
				encodeInst(WasmOpcode::I32_##name, code); \
			break;
		PREDICATE( EQ,   EQ);
		PREDICATE( NE,   NE);
		PREDICATE(SLT, LT_S);
		PREDICATE(ULT, LT_U);
		PREDICATE(SGT, GT_S);
		PREDICATE(UGT, GT_U);
		PREDICATE(SLE, LE_S);
		PREDICATE(ULE, LE_U);
		PREDICATE(SGE, GE_S);
		PREDICATE(UGE, GE_U);
#undef PREDICATE
		default:
			llvm::errs() << "Handle predicate " << predicate << "\n";
			llvm_unreachable("unknown predicate");
	}
}

void CheerpWasmWriter::encodeFuncId(WasmBuffer& code, const llvm::Function* F)
{
	uint32_t thisFunctionId = linearHelper.getFunctionIds().at(F);
	encodeInst(WasmS32Opcode::I32_CONST, thisFunctionId, code);
}

void CheerpWasmWriter::encodeFuncOffset(WasmBuffer& code)
{
	encodeInst(WasmS32Opcode::I32_CONST, code.tell(), code);
}

void CheerpWasmWriter::encodeLoad(llvm::Type* ty, uint32_t offset,
		Align align, WasmBuffer& code, bool signExtend, bool atomic)
{
	uint32_t alignBytes = Log2(std::min(align, targetData.getABITypeAlign(ty)));
	if(ty->isIntegerTy())
	{
		uint32_t bitWidth = targetData.getTypeStoreSizeInBits(ty);

		switch (bitWidth)
		{
			// Currently assume unsigned, like Cheerp. We may optimize
			// this be looking at a following sext or zext instruction.
			case 8:
				if (atomic)
				{
					assert(!signExtend);
					encodeInst(WasmThreadsU32U32Opcode::I32_ATOMIC_LOAD8_U, alignBytes, offset, code);
				}
				else if (signExtend)
					encodeInst(WasmU32U32Opcode::I32_LOAD8_S, alignBytes, offset, code);
				else
					encodeInst(WasmU32U32Opcode::I32_LOAD8_U, alignBytes, offset, code);
				break;
			case 16:
				if (atomic)
				{
					assert(!signExtend);
					encodeInst(WasmThreadsU32U32Opcode::I32_ATOMIC_LOAD16_U, alignBytes, offset, code);
				}
				else if (signExtend)
					encodeInst(WasmU32U32Opcode::I32_LOAD16_S, alignBytes, offset, code);
				else
					encodeInst(WasmU32U32Opcode::I32_LOAD16_U, alignBytes, offset, code);
				break;
			case 32:
				if (atomic)
					encodeInst(WasmThreadsU32U32Opcode::I32_ATOMIC_LOAD, alignBytes, offset, code);
				else
					encodeInst(WasmU32U32Opcode::I32_LOAD, alignBytes, offset, code);
				break;
			case 64:
				if (atomic)
					encodeInst(WasmThreadsU32U32Opcode::I64_ATOMIC_LOAD, alignBytes, offset, code);
				else
					encodeInst(WasmU32U32Opcode::I64_LOAD, alignBytes, offset, code);
				break;
			default:
				llvm::errs() << "bit width: " << bitWidth << '\n';
				llvm_unreachable("unknown integer bit width");
		}
	} else if (ty->isVectorTy()) {
		const FixedVectorType* vecTy = cast<FixedVectorType>(ty);
		const unsigned vectorBitwidth = getVectorBitwidth(vecTy);
		if (vectorBitwidth == 128)
			encodeInst(WasmSIMDU32U32Opcode::V128_LOAD, alignBytes, offset, code);
		else
		{
			if (vectorBitwidth == 64)
			{
				encodeInst(WasmSIMDU32U32Opcode::V128_LOAD64_ZERO, alignBytes, offset, code);
				encodeLoadingShuffle(code, vecTy);
			}
			else if (vectorBitwidth == 32)
			{
				encodeInst(WasmSIMDU32U32Opcode::V128_LOAD32_ZERO, alignBytes, offset, code);
				encodeLoadingShuffle(code, vecTy);
			}
			else if (vectorBitwidth == 16)
			{
				// There is no opcode equivalent for LOAD16_ZERO, so we have to use LOAD16_LANE
				// on a zeroed out vector.
				encodeVectorConstantZero(code);
				encodeInst(WasmSIMDU32U32U32Opcode::V128_LOAD16_LANE, alignBytes, offset, 0, code);
				encodeLoadingShuffle(code, vecTy);
			}
			else
				llvm::report_fatal_error("vector bitwidth not supported");
		}
	} else {
		assert(!atomic && "atomic loads only supported on integers");
		if (ty->isFloatTy())
			encodeInst(WasmU32U32Opcode::F32_LOAD, alignBytes, offset, code);
		else if (ty->isDoubleTy())
			encodeInst(WasmU32U32Opcode::F64_LOAD, alignBytes, offset, code);
		else
			encodeInst(WasmU32U32Opcode::I32_LOAD, alignBytes, offset, code);
	}
}

void CheerpWasmWriter::encodeStore(llvm::Type* ty, uint32_t offset,
		Align align, WasmBuffer& code, bool atomic)
{
	uint32_t alignBytes = Log2(std::min(align, targetData.getABITypeAlign(ty)));
	if(ty->isIntegerTy())
	{
		uint32_t bitWidth = targetData.getTypeStoreSizeInBits(ty);

		switch (bitWidth)
		{
			case 8:
				if (atomic)
					encodeInst(WasmThreadsU32U32Opcode::I32_ATOMIC_STORE8, alignBytes, offset, code);
				else
					encodeInst(WasmU32U32Opcode::I32_STORE8, alignBytes, offset, code);
				break;
			case 16:
				if (atomic)
					encodeInst(WasmThreadsU32U32Opcode::I32_ATOMIC_STORE16, alignBytes, offset, code);
				else
					encodeInst(WasmU32U32Opcode::I32_STORE16, alignBytes, offset, code);
				break;
			case 32:
				if (atomic)
					encodeInst(WasmThreadsU32U32Opcode::I32_ATOMIC_STORE, alignBytes, offset, code);
				else
					encodeInst(WasmU32U32Opcode::I32_STORE, alignBytes, offset, code);
				break;
			case 64:
				if (atomic)
					encodeInst(WasmThreadsU32U32Opcode::I64_ATOMIC_STORE, alignBytes, offset, code);
				else
					encodeInst(WasmU32U32Opcode::I64_STORE, alignBytes, offset, code);
				break;
			default:
				llvm::errs() << "bit width: " << bitWidth << '\n';
				llvm_unreachable("unknown integer bit width");
		}
	}
	else if (ty->isVectorTy())
	{
		assert(!atomic && "atomic stores only supported on integers");
		const FixedVectorType* vecType = cast<FixedVectorType>(ty);
		const unsigned vecWidth = getVectorBitwidth(vecType);
		if (vecWidth == 128)
			encodeInst(WasmSIMDU32U32Opcode::V128_STORE, alignBytes, offset, code);
		else if (vecWidth == 64)
		{
			encodeStoringShuffle(code, vecType);
			encodeInst(WasmSIMDU32U32U32Opcode::V128_STORE64_LANE, alignBytes, offset, 0, code);
		}
		else if (vecWidth == 32)
		{
			encodeStoringShuffle(code, vecType);
			encodeInst(WasmSIMDU32U32U32Opcode::V128_STORE32_LANE, alignBytes, offset, 0, code);
		}
		else if (vecWidth == 16)
		{
			encodeStoringShuffle(code, vecType);
			encodeInst(WasmSIMDU32U32U32Opcode::V128_STORE16_LANE, alignBytes, offset, 0, code);
		}
		else
		{
			llvm::errs() << "bit width: " << vecWidth << "\n";
			llvm_unreachable("unknown vector bit width");
		}
	}
	else
	{
		assert(!atomic && "atomic stores only supported on integers");
		if (ty->isFloatTy())
			encodeInst(WasmU32U32Opcode::F32_STORE, alignBytes, offset, code);
		else if (ty->isDoubleTy())
			encodeInst(WasmU32U32Opcode::F64_STORE, alignBytes, offset, code);
		else
			encodeInst(WasmU32U32Opcode::I32_STORE, alignBytes, offset, code);
	}
}

void CheerpWasmWriter::encodeWasmIntrinsic(WasmBuffer& code, const llvm::Function* F)
{
	const auto& builtin = TypedBuiltinInstr::getMathTypedBuiltin(*F);

	assert(TypedBuiltinInstr::isValidWasmMathBuiltin(builtin) && "Only proper Wasm builtin can be emitted");

	encodeInst(TypedBuiltinInstr::opcodeWasmBuiltin(builtin),code);
}

//Return whether explicit assigment to the phi is needed
//Also insert the relevant instruction into getLocalDone when needed
bool CheerpWasmWriter::requiresExplicitAssigment(const Instruction* phi, const Value* incoming)
{
	const Instruction* incomingInst=getUniqueIncomingInst(incoming, PA);
	if(!incomingInst)
		return true;
	assert(!isInlineable(*incomingInst));
	const bool isSameRegister = (registerize.getRegisterId(phi, 0, EdgeContext::emptyContext())
			== registerize.getRegisterId(incomingInst, 0, edgeContext));
	if (isSameRegister)
		getLocalDone.insert(incomingInst);
	return !isSameRegister;
}

int CheerpWasmWriter::gainOfHandlingPhiOnTheEdge(const PHINode* phi, const Value* incoming) const
{
	const Instruction* incomingInst=getUniqueIncomingInst(incoming, PA);
	if(!incomingInst)
		return 2;
	assert(!isInlineable(*incomingInst));
	const bool isSameRegister = (registerize.getRegisterId(phi, 0, EdgeContext::emptyContext())
			== registerize.getRegisterId(incomingInst, 0, edgeContext));

	return (isSameRegister ? -2 : +2);
}

int CheerpWasmWriter::gainOfHandlingPhiOnTheEdge(const PHINode* phi) const
{
	int res = -2;
	for (unsigned int i = 0; i<phi->getNumIncomingValues(); i++)
	{
		res += gainOfHandlingPhiOnTheEdge(phi, phi->getIncomingValue(i));
	}
	return res;
}

void CheerpWasmWriter::compilePHIOfBlockFromOtherBlock(WasmBuffer& code, const BasicBlock* to, const BasicBlock* from, const PHINode* phiHandledAsResult)
{
	class WriterPHIHandler: public PHIHandlerUsingStack
	{
	public:
		WriterPHIHandler(CheerpWasmWriter& w, WasmBuffer& c, const BasicBlock* from)
			:PHIHandlerUsingStack(w.PA),writer(w), code(c), fromBB(from)
		{
		}
		~WriterPHIHandler()
		{
		}
	private:
		CheerpWasmWriter& writer;
		WasmBuffer& code;
		const BasicBlock* fromBB;
		void handlePHIStackGroup(const std::vector<InstElem>& phiToHandle) override
		{
			using ValueElem = std::pair<const Value*, uint32_t>;
			using PHIElem = std::pair<const PHINode*, uint32_t>;
			std::vector<std::pair<ValueElem, std::vector<PHIElem>>> toProcessOrdered;
			std::map<ValueElem, std::vector<PHIElem>> toProcessMap;
			for (const auto& phiEl : phiToHandle)
			{
				const auto* phi = cast<PHINode>(phiEl.instruction);
				assert(phiEl.ptrIdx == 0);
				uint32_t elemIdx = phiEl.structIdx;
				const Value* incoming = phi->getIncomingValueForBlock(fromBB);
				// We can avoid assignment from the same register if no pointer kind conversion is required
				if(!writer.requiresExplicitAssigment(phi, incoming))
					continue;
				// We can leave undefined values undefined
				if (isa<UndefValue>(incoming))
					continue;

				auto it = toProcessMap.find({incoming, elemIdx});
				if(it == toProcessMap.end())
				{
					it = toProcessMap.insert(it, {{incoming, elemIdx}, {}});
					toProcessOrdered.push_back({{incoming,elemIdx}, {}});
				}
				it->second.emplace_back(phi, elemIdx);
			}

			//Note that any process order works, as long as it's deterministic
			//So reordering for leaving on the stack whatever is needed also works
			for (auto& [incomingElem, phis] : toProcessOrdered)
			{
				// 1) Put the value on the stack
				if(incomingElem.first->getType()->isStructTy())
				{
					writer.compileAggregateElem(code, incomingElem.first, incomingElem.second);
				}
				else
				{
					writer.compileOperand(code, incomingElem.first);
				}
				phis = std::move(toProcessMap[incomingElem]);
			}

			writer.teeLocals.removeConsumed();

			while (!toProcessOrdered.empty())
			{
				auto incomingElem = toProcessOrdered.back().first;
				const auto& phiVector  = toProcessOrdered.back().second;

				for (const auto& [phi, elemIdx] : phiVector)
				{
					// 2) Save the value in the phi
					uint32_t reg = writer.registerize.getRegisterId(phi, elemIdx, EdgeContext::emptyContext());
					uint32_t local = writer.localMap.at(reg);
					if (phiVector.back() == PHIElem{phi, elemIdx})
					{
						if (toProcessOrdered.size() == 1)
							writer.teeLocals.addCandidate(incomingElem.first, /*isInstructionAssigment*/false, local, code.tell());
						writer.encodeInst(WasmU32Opcode::SET_LOCAL, local, code);
					}
					else
						writer.encodeInst(WasmU32Opcode::TEE_LOCAL, local, code);
				}
				toProcessOrdered.pop_back();
			}
			if (!hasToSkipPHIs())
				writer.teeLocals.instructionStart(code);
		}
	};

	WriterPHIHandler phiHandler(*this, code, from);
	if (phiHandledAsResult)
	{
		//Put the relevant incoming value on the stack, to be used as result from a Wasm generalized block
		compileOperand(code, phiHandledAsResult->getIncomingValueForBlock(from));
		//Inform phiHanlder that will have to skip that PHINode
		phiHandler.skipPHI(phiHandledAsResult);
	}
	phiHandler.runOnEdge(registerize, from, to);
}

const char* CheerpWasmWriter::getTypeString(const Type* t)
{
	if (t->isIntegerTy() || TypeSupport::isRawPointer(t, true))
		return "i32";
	else if(t->isFloatTy())
		return "f32";
	else if(t->isDoubleTy())
		return "f64";
	else if(t->isPointerTy())
		return "anyref";
	else
	{
#ifndef NDEBUG
		llvm::errs() << "Unsupported type ";
		t->dump();
#endif
		llvm_unreachable("Unsuppored type");
	}
}

void CheerpWasmWriter::compileGEP(WasmBuffer& code, const llvm::User* gep_inst, bool standalone)
{
	const auto I = dyn_cast<Instruction>(gep_inst);
	if (I && !isInlineable(*I)) {
		if (!standalone) {
			compileGetLocal(code, I, 0);
			return;
		}
	}

	WasmGepWriter gepWriter(*this, code);
	const llvm::Value *p = linearHelper.compileGEP(gep_inst, &gepWriter, &PA);
	if(const GlobalVariable* GV = dyn_cast<GlobalVariable>(p))
	{
		if(WasmSharedModule || GV->isThreadLocal())
			gepWriter.addValue(p, 1);
		else
			gepWriter.addConst(linearHelper.getGlobalVariableAddress(GV));
	}
	else if(!isa<ConstantPointerNull>(p))
		gepWriter.addValue(p, 1);

	//compileValues should encode the pointer completely
	const uint32_t offset = gepWriter.compileValues(/*positiveOffsetAllowed*/false);
	assert(offset == 0);
}

void CheerpWasmWriter::encodeBranchTable(WasmBuffer& code, std::vector<uint32_t> table, int32_t defaultBlock)
{
	encodeInst(WasmOpcode::BR_TABLE, code);
	encodeULEB128(table.size(), code);
	for (auto label : table)
		encodeULEB128(label, code);
	encodeULEB128(defaultBlock, code);
}

void CheerpWasmWriter::compileSignedInteger(WasmBuffer& code, const llvm::Value* v, bool forComparison)
{
	uint32_t shiftAmount = std::max(32-(int)v->getType()->getIntegerBitWidth(), 0);
	if(const ConstantInt* C = dyn_cast<ConstantInt>(v))
	{
		int64_t value = C->getSExtValue();
		if(forComparison)
			value <<= shiftAmount;
		if (v->getType()->isIntegerTy(64))
			encodeInst(WasmS64Opcode::I64_CONST, value, code);
		else
			encodeInst(WasmS32Opcode::I32_CONST, value, code);
		return;
	}

	compileOperand(code, v);

	if (shiftAmount == 0)
		return;

	if (forComparison)
	{
		// When comparing two signed values we can avoid the right shift
		encodeInst(WasmS32Opcode::I32_CONST, shiftAmount, code);
		encodeInst(WasmOpcode::I32_SHL, code);
	}
	else
	{
		encodeInst(WasmS32Opcode::I32_CONST, shiftAmount, code);
		encodeInst(WasmOpcode::I32_SHL, code);
		encodeInst(WasmS32Opcode::I32_CONST, shiftAmount, code);
		encodeInst(WasmOpcode::I32_SHR_S, code);
	}
}

void CheerpWasmWriter::compileUnsignedInteger(WasmBuffer& code, const llvm::Value* v)
{
	if(const ConstantInt* C = dyn_cast<ConstantInt>(v))
	{
		if (v->getType()->isIntegerTy(64))
			encodeInst(WasmS64Opcode::I64_CONST, C->getZExtValue(), code);
		else
			encodeInst(WasmS32Opcode::I32_CONST, C->getZExtValue(), code);
		return;
	}

	compileOperand(code, v);

	uint32_t initialSize = v->getType()->getIntegerBitWidth();
	if(initialSize < 32 && needsUnsignedTruncation(v, /*asmjs*/true))
	{
		encodeInst(WasmS32Opcode::I32_CONST, getMaskForBitWidth(initialSize), code);
		encodeInst(WasmOpcode::I32_AND, code);
	}
}

void CheerpWasmWriter::compileTypedZero(WasmBuffer& code, const llvm::Type* t)
{
	if (t->isVectorTy())
	{
		encodeVectorConstantZero(code);
		return;
	}

	// Encode a literal f64, f32, i64 or i32 zero as the return value.
	encodeLiteralType(t, code);
	if (t->isDoubleTy()) {
		encodeF64(0., code);
	} else if (t->isFloatTy()) {
		encodeF32(0.f, code);
	} else {
		encodeSLEB128(0, code);
	}
}

void CheerpWasmWriter::compileThreadLocalLoad(WasmBuffer& code, const llvm::GlobalVariable* GV)
{
	assert(GV->isThreadLocal());
	int32_t offset = linearHelper.getThreadLocalOffset(GV);
	encodeInst(WasmU32Opcode::GET_GLOBAL, THREAD_POINTER_GLOBAL, code);
	encodeInst(WasmS32Opcode::I32_CONST, offset, code);
	encodeInst(WasmOpcode::I32_ADD, code);

}

void CheerpWasmWriter::compileConstantExpr(WasmBuffer& code, const ConstantExpr* ce)
{
	switch(ce->getOpcode())
	{
		case Instruction::Add:
		{
			compileOperand(code, ce->getOperand(0));
			compileOperand(code, ce->getOperand(1));
			encodeInst(WasmOpcode::I32_ADD, code);
			break;
		}
		case Instruction::And:
		{
			compileOperand(code, ce->getOperand(0));
			compileOperand(code, ce->getOperand(1));
			encodeInst(WasmOpcode::I32_AND, code);
			break;
		}
		case Instruction::Or:
		{
			compileOperand(code, ce->getOperand(0));
			compileOperand(code, ce->getOperand(1));
			encodeInst(WasmOpcode::I32_OR, code);
			break;
		}
		case Instruction::Sub:
		{
			compileOperand(code, ce->getOperand(0));
			compileOperand(code, ce->getOperand(1));
			encodeInst(WasmOpcode::I32_SUB, code);
			break;
		}
		case Instruction::GetElementPtr:
		{
			compileGEP(code, ce);
			break;
		}
		case Instruction::BitCast:
		case Instruction::AddrSpaceCast:
		{
			assert(ce->getOperand(0)->getType()->isPointerTy());
			compileOperand(code, ce->getOperand(0));
			break;
		}
		case Instruction::IntToPtr:
		{
			compileOperand(code, ce->getOperand(0));
			break;
		}
		case Instruction::ICmp:
		{
			CmpInst::Predicate p = (CmpInst::Predicate)ce->getPredicate();
			compileICmp(ce->getOperand(0), ce->getOperand(1), p, code);
			break;
		}
		case Instruction::PtrToInt:
		{
			compileOperand(code, ce->getOperand(0));
			break;
		}
		case Instruction::Select:
		{
			compileOperand(code, ce->getOperand(1));
			compileOperand(code, ce->getOperand(2));
			compileCondition(code, ce->getOperand(0), /*booleanInvert*/false);
			if (ce->getOperand(0)->getType()->isVectorTy())
				encodeInst(WasmSIMDOpcode::V128_BITSELECT, code);
			else
				encodeInst(WasmOpcode::SELECT, code);
			break;
		}
		case Instruction::ZExt:
		{
			compileUnsignedInteger(code, ce->getOperand(0));
			if (ce->getType()->isIntegerTy(64))
			{
				assert(!ce->getOperand(0)->getType()->isIntegerTy(64));
				encodeInst(WasmOpcode::I64_EXTEND_I32_U, code);
			}
			break;
		}

		default:
			compileTypedZero(code, ce->getType());
			llvm::errs() << "warning: Unsupported constant expr " << ce->getOpcodeName() << '\n';
	}
}

static uint32_t getSLEBEncodingLength(int64_t val)
{
	uint8_t tmp[100];
	return encodeSLEB128(val, tmp);
}

static uint32_t getULEBEncodingLength(int64_t val)
{
	uint8_t tmp[100];
	return encodeULEB128(val, tmp);
}

void CheerpWasmWriter::compileFloatToText(WasmBuffer& code, const APFloat& f, uint32_t precision)
{
	if(f.isInfinity())
	{
		if(f.isNegative())
			code << '-';
		code << "inf";
	}
	else if(f.isNaN())
	{
		code << "nan";
	}
	else
	{
		char buf[40];
		// TODO: Figure out the right amount of hexdigits
		unsigned charCount = f.convertToHexString(buf, precision, false, APFloat::roundingMode::NearestTiesToEven);
		(void)charCount;
		assert(charCount < 40);
		code << buf;
	}
}

void CheerpWasmWriter::compileConstant(WasmBuffer& code, const Constant* c, bool forGlobalInit)
{
	if (hasPutTeeLocalOnStack(code, c))
		return;
	if(const ConstantExpr* CE = dyn_cast<ConstantExpr>(c))
	{
		compileConstantExpr(code, CE);
	}
	else if(const ConstantInt* i=dyn_cast<ConstantInt>(c))
	{
		assert(i->getType()->isIntegerTy() && i->getBitWidth() <= 64);
		if (i->getBitWidth() == 64) {
			encodeInst(WasmS64Opcode::I64_CONST, i->getSExtValue(), code);
		} else if (i->getBitWidth() == 32)
			encodeInst(WasmS32Opcode::I32_CONST, i->getSExtValue(), code);
		else
			encodeInst(WasmS32Opcode::I32_CONST, i->getZExtValue(), code);
	}
	else if(const ConstantFP* f=dyn_cast<ConstantFP>(c))
	{
		encodeLiteralType(c->getType(), code);
		if (c->getType()->isDoubleTy()) {
			encodeF64(f->getValueAPF().convertToDouble(), code);
		} else {
			assert(c->getType()->isFloatTy());
			encodeF32(f->getValueAPF().convertToFloat(), code);
		}
	}
	else if(const ConstantAggregateZero* caz = dyn_cast<ConstantAggregateZero>(c))
	{
		assert(caz->getType()->isVectorTy());
		encodeVectorConstantZero(code);
	}
	else if (const ConstantDataVector* cdv = dyn_cast<ConstantDataVector>(c))
		encodeConstantDataVector(code, cdv);
	else if (const ConstantVector* cv = dyn_cast<ConstantVector>(c))
		encodeConstantVector(code, cv);
	else if(const GlobalVariable* GV = dyn_cast<GlobalVariable>(c))
	{
		if(WasmSharedModule)
		{
			if(GV->isConstant())
			{
				// Constants are placed in a single block
				encodeInst(WasmU32Opcode::GET_GLOBAL, CONSTANT_MEMORY_BASE_GLOBAL, code);
				uint32_t address = linearHelper.getGlobalVariableAddress(GV);
				encodeInst(WasmS32Opcode::I32_CONST, address - linearHelper.getGlobalsStart(), code);
				encodeInst(WasmOpcode::I32_ADD, code);
			}
			else
			{
				// Other variables have a slot assigned to each of them
				auto it = exportedGlobalsIds.find(GV);
				assert(it != exportedGlobalsIds.end());
				encodeInst(WasmU32Opcode::GET_GLOBAL, it->second, code);
			}
		}
		else if (GV->isThreadLocal())
		{
			compileThreadLocalLoad(code, GV);
		}
		else
		{
			uint32_t address = linearHelper.getGlobalVariableAddress(GV);
			encodeInst(WasmS32Opcode::I32_CONST, address, code);
		}
	}
	else if(isa<ConstantPointerNull>(c))
	{
		encodeInst(WasmS32Opcode::I32_CONST, 0, code);
	}
	else if(isa<Function>(c))
	{
		const Function* F = cast<Function>(c);
		if (linearHelper.functionHasAddress(F))
		{
			uint32_t addr = linearHelper.getFunctionAddress(F);
			if (!addr)
				llvm::errs() << "function name: " << c->getName() << '\n';
			assert(addr && "function address is zero (aka nullptr conflict)");
			encodeInst(WasmS32Opcode::I32_CONST, addr, code);
			if(WasmSharedModule)
			{
				encodeInst(WasmU32Opcode::GET_GLOBAL, TABLE_BASE_GLOBAL, code);
				encodeInst(WasmOpcode::I32_ADD, code);
			}
		}
		else
		{
			// When dealing with indirectly used undefined functions forward them to the null function
			// TODO: This improve the robustness of the compiler, but it might generate unexpected behavor
			//       if the address is ever explicitly compared to 0
			assert(F->empty());
			encodeInst(WasmS32Opcode::I32_CONST, 0, code);
		}
	}
	else if (isa<UndefValue>(c))
	{
		compileTypedZero(code, c->getType());
	}
	else
	{
#ifndef NDEBUG
		c->dump();
#endif
		llvm::report_fatal_error("Cannot handle this constant");
	}
}

void CheerpWasmWriter::compileGetLocal(WasmBuffer& code, const llvm::Instruction* I, uint32_t elemIdx)
{
	compileInstructionAndSet(code, *I);
	if (hasPutTeeLocalOnStack(code, I))
	{
		//Successfully find a candidate to transform in tee local
		return;
	}
	uint32_t idx = registerize.getRegisterId(I, elemIdx, edgeContext);
	uint32_t localId = localMap.at(idx);
	getLocalDone.insert(I);
	encodeInst(WasmU32Opcode::GET_LOCAL, localId, code);
}

void CheerpWasmWriter::compileAggregateElem(WasmBuffer& code, const llvm::Value* v, uint32_t elemIdx)
{
	assert(v->getType()->isAggregateType());
	if(auto* I = dyn_cast<Instruction>(v))
	{
		compileGetLocal(code, I, elemIdx);
	}
	else if(auto* C = dyn_cast<Constant>(v))
	{
		// This covers ConstantStruct, ConstantAggregateZero and undef
		compileOperand(code, C->getAggregateElement(elemIdx));
	}
	else
	{
#ifndef NDEBUG
		v->dump();
#endif
		report_fatal_error("unsupported aggregate");
	}
}

void CheerpWasmWriter::compileOperand(WasmBuffer& code, const llvm::Value* v)
{
	if(const Constant* c=dyn_cast<Constant>(v))
	{
		auto it = globalizedConstants.find(c);
		if(it != globalizedConstants.end())
			encodeInst(WasmU32Opcode::GET_GLOBAL, it->second.first, code);
		else
			compileConstant(code, c, /*forGlobalInit*/false);
	}
	else if(const Instruction* it=dyn_cast<Instruction>(v))
	{
		if(isInlineable(*it)) {
			compileInlineInstruction(code, *it);
		} else {
			compileGetLocal(code, it, 0);
		}
	}
	else if(const Argument* arg=dyn_cast<Argument>(v))
	{
		if (hasPutTeeLocalOnStack(code, arg))
			return;
		uint32_t local = arg->getArgNo();
		encodeInst(WasmU32Opcode::GET_LOCAL, local, code);
	}
	else
	{
#ifndef NDEBUG
		v->dump();
#endif
		assert(false);
	}
}

const char* CheerpWasmWriter::getIntegerPredicate(llvm::CmpInst::Predicate p)
{
	switch(p)
	{
		case CmpInst::ICMP_EQ:
			return "eq";
		case CmpInst::ICMP_NE:
			return "ne";
		case CmpInst::ICMP_SGE:
			return "ge_s";
		case CmpInst::ICMP_SGT:
			return "gt_s";
		case CmpInst::ICMP_SLE:
			return "le_s";
		case CmpInst::ICMP_SLT:
			return "lt_s";
		case CmpInst::ICMP_UGE:
			return "ge_u";
		case CmpInst::ICMP_UGT:
			return "gt_u";
		case CmpInst::ICMP_ULE:
			return "le_u";
		case CmpInst::ICMP_ULT:
			return "lt_u";
		default:
			llvm::errs() << "Handle predicate " << p << "\n";
			break;
	}
	return "";
}

bool CheerpWasmWriter::isSignedLoad(const Value* V) const
{
	const LoadInst* LI = dyn_cast<LoadInst>(V);
	if(!LI)
		return false;
	if(GlobalVariable* ptrGV = dyn_cast<GlobalVariable>(LI->getOperand(0)))
	{
		auto it = globalizedGlobalsIDs.find(ptrGV);
		if(it != globalizedGlobalsIDs.end())
			return false;
	}
	// Wasm has no sign-extending atomic loads, the sign extension must be done explicitly
	if(needsAtomicAccess(*LI))
		return false;
	// NOTE: load8_s/load16_s sign-extend from the access width, so narrower integers (e.g. i2) need explicit sign extension
	if(!LI->getType()->isIntegerTy(8) && !LI->getType()->isIntegerTy(16))
		return false;
	// There is no point in sign-extending a load without users
	if(LI->use_empty())
		return false;
	for(const User* U: LI->users())
	{
		const Instruction* userI = cast<Instruction>(U);
		if(userI->getOpcode() == Instruction::SExt)
			continue;
		else if(userI->getOpcode() == Instruction::ICmp && cast<ICmpInst>(userI)->isSigned())
			continue;
		else
			return false;
	}
	return true;
}

void CheerpWasmWriter::compileICmp(const Value* op0, const Value* op1, const CmpInst::Predicate p,
		WasmBuffer& code)
{
	bool useEqz = false;
	if(p == CmpInst::ICMP_EQ)
	{
		// Move the constant on op1 to simplify the logic below
		if(isa<Constant>(op0))
			std::swap(op0, op1);
		if(isa<Constant>(op1) && cast<Constant>(op1)->isNullValue())
			useEqz = true;
	}
	if(op0->getType()->isPointerTy())
	{
		compileOperand(code, op0);
		if(useEqz)
		{
			encodeInst(WasmOpcode::I32_EQZ, code);
			return;
		}
		compileOperand(code, op1);
	}
	else if (op0->getType()->isVectorTy())
	{
		// Wasm SIMD has no unsigned comparison of 64-bit lanes. Flipping the sign bit of
		// both operands moves the unsigned range onto the signed one and keeps the order,
		// so we can use the signed comparison.
		const bool flipSignBit = CmpInst::isUnsigned(p) && op0->getType()->getScalarSizeInBits() == 64;
		auto encodeSignBitFlip = [&]()
		{
			code << static_cast<char>(WasmOpcode::SIMD);
			encodeULEB128(static_cast<uint64_t>(WasmSIMDOpcode::V128_CONST), code);
			for (int i = 0; i < 16; i++)
				code << static_cast<char>(i % 8 == 7 ? 0x80 : 0);
			encodeInst(WasmSIMDOpcode::V128_XOR, code);
		};
		compileOperand(code, op0);
		if (flipSignBit)
			encodeSignBitFlip();
		compileOperand(code, op1);
		if (flipSignBit)
			encodeSignBitFlip();
		encodePredicate(op0->getType(), flipSignBit ? ICmpInst::getSignedPredicate(p) : p, code);
		return ;
	}
	else if(CmpInst::isSigned(p))
	{
		bool isOp0Signed = isSignedLoad(op0);
		bool isOp1Signed = isSignedLoad(op1);
		// Only use the "forComparison" trick if neither operands are signed loads
		bool useForComparison = !isOp0Signed && !isOp1Signed;
		if(isOp0Signed)
			compileOperand(code, op0);
		else
			compileSignedInteger(code, op0, useForComparison);
		if(isOp1Signed)
			compileOperand(code, op1);
		else
			compileSignedInteger(code, op1, useForComparison);
	}
	else if (CmpInst::isUnsigned(p) || !op0->getType()->isIntegerTy(32))
	{
		compileUnsignedInteger(code, op0);
		if(useEqz)
		{
			if (op0->getType()->isIntegerTy(64))
				encodeInst(WasmOpcode::I64_EQZ, code);
			else
				encodeInst(WasmOpcode::I32_EQZ, code);
			return;
		}
		compileUnsignedInteger(code, op1);
	}
	else
	{
		compileSignedInteger(code, op0, true);
		if(useEqz)
		{
			if (op0->getType()->isIntegerTy(64))
				encodeInst(WasmOpcode::I64_EQZ, code);
			else
				encodeInst(WasmOpcode::I32_EQZ, code);
			return;
		}
		compileSignedInteger(code, op1, true);
	}
	encodePredicate(op0->getType(), p, code);
}

void CheerpWasmWriter::compileICmp(const ICmpInst& ci, const CmpInst::Predicate p,
		WasmBuffer& code)
{
	compileICmp(ci.getOperand(0), ci.getOperand(1), p, code);
}

void CheerpWasmWriter::compileFCmp(const Value* lhs, const Value* rhs, CmpInst::Predicate p, WasmBuffer& code)
{
	Type* ty = lhs->getType();
	assert(ty->isDoubleTy() || ty->isFloatTy() || ty->isVectorTy());
	assert(ty == rhs->getType());

	if (p == CmpInst::FCMP_ORD)
	{
		// Check if both operands are equal to itself. A nan-value is
		// never equal to itself. Use a logical and operator for the
		// resulting comparison.
		compileOperand(code, lhs);
		compileOperand(code, lhs);
		if (ty->isVectorTy())
		{
			if (ty->isDoubleTy())
				encodeInst(WasmSIMDOpcode::F64x2_EQ, code);
			else
				encodeInst(WasmSIMDOpcode::F32x4_EQ, code);
		}
		else if (ty->isDoubleTy())
			encodeInst(WasmOpcode::F64_EQ, code);
		else
			encodeInst(WasmOpcode::F32_EQ, code);

		compileOperand(code, rhs);
		compileOperand(code, rhs);
		if (ty->isVectorTy())
		{
			if (ty->isDoubleTy())
				encodeInst(WasmSIMDOpcode::F64x2_EQ, code);
			else
				encodeInst(WasmSIMDOpcode::F32x4_EQ, code);
		}
		else if (ty->isDoubleTy())
			encodeInst(WasmOpcode::F64_EQ, code);
		else
			encodeInst(WasmOpcode::F32_EQ, code);

		if (ty->isVectorTy())
			encodeInst(WasmSIMDOpcode::V128_AND, code);
		else
			encodeInst(WasmOpcode::I32_AND, code);
	} else if (p == CmpInst::FCMP_UNO) {
		// Check if at least one operand is not equal to itself.
		// A nan-value is never equal to itself. Use a logical
		// or operator for the resulting comparison.
		compileOperand(code, lhs);
		compileOperand(code, lhs);
		if (ty->isVectorTy())
		{
			if (ty->isDoubleTy())
				encodeInst(WasmSIMDOpcode::F64x2_NE, code);
			else
				encodeInst(WasmSIMDOpcode::F32x4_NE, code);
		}
		else if (ty->isDoubleTy())
			encodeInst(WasmOpcode::F64_NE, code);
		else
			encodeInst(WasmOpcode::F32_NE, code);

		compileOperand(code, rhs);
		compileOperand(code, rhs);
		if (ty->isVectorTy())
		{
			if (ty->isDoubleTy())
				encodeInst(WasmSIMDOpcode::F64x2_NE, code);
			else
				encodeInst(WasmSIMDOpcode::F32x4_NE, code);
		}
		else if (ty->isDoubleTy())
			encodeInst(WasmOpcode::F64_NE, code);
		else
			encodeInst(WasmOpcode::F32_NE, code);

		if (ty->isVectorTy())
			encodeInst(WasmSIMDOpcode::V128_OR, code);
		else
			encodeInst(WasmOpcode::I32_OR, code);
	} else if (p == CmpInst::FCMP_ONE || p == CmpInst::FCMP_UEQ) {
		// Check whether either is bigger than the other
		// If there is a NaN operad, both will fail
		// If there are different, both will fail
		// So the answer will be true only for FCMP_ONE
		// (to be flipped in the case of FCMP_UEQ)
		compileOperand(code, lhs);
		compileOperand(code, rhs);
		if (ty->isDoubleTy())
			encodeInst(WasmOpcode::F64_LT, code);
		else
			encodeInst(WasmOpcode::F32_LT, code);

		compileOperand(code, lhs);
		compileOperand(code, rhs);
		if (ty->isDoubleTy())
			encodeInst(WasmOpcode::F64_GT, code);
		else
			encodeInst(WasmOpcode::F32_GT, code);

		encodeInst(WasmOpcode::I32_OR, code);

		//Invert
		if (p == CmpInst::FCMP_UEQ)
			encodeInst(WasmOpcode::I32_EQZ, code);
	} else {
		compileOperand(code, lhs);
		compileOperand(code, rhs);
		// It is much more efficient to invert the predicate if we need to check for unorderedness
		bool invertForUnordered = CmpInst::isUnordered(p);
		if(invertForUnordered)
			p = CmpInst::getInversePredicate(p);
		assert(!CmpInst::isUnordered(p));
		const Type* elementType = nullptr;
		if (ty->isVectorTy())
			elementType = cast<VectorType>(ty)->getElementType();
		switch(p)
		{
#define PREDICATE(Ty, name) \
			case CmpInst::FCMP_O##Ty: \
				if (ty->isDoubleTy()) \
					encodeInst(WasmOpcode::F64_##name, code); \
				else if (ty->isVectorTy()) \
					if (elementType->isFloatTy()) \
						encodeInst(WasmSIMDOpcode::F32x4_##name, code); \
					else \
						encodeInst(WasmSIMDOpcode::F64x2_##name, code); \
				else \
					encodeInst(WasmOpcode::F32_##name, code); \
				break;
			PREDICATE(EQ, EQ)
			PREDICATE(NE, NE)
			PREDICATE(LT, LT)
			PREDICATE(GT, GT)
			PREDICATE(LE, LE)
			PREDICATE(GE, GE)
#undef PREDICATE
			default:
				llvm::errs() << "Handle predicate " << p << "\n";
				break;
		}
		if(invertForUnordered)
		{
			// Invert result
			if (ty->isVectorTy())
				encodeInst(WasmSIMDOpcode::V128_NOT, code);
			else
				encodeInst(WasmOpcode::I32_EQZ, code);
		}
	}
}

void CheerpWasmWriter::compileDowncast(WasmBuffer& code, const CallBase* callV)
{
	assert(callV->arg_size() == 2);
	assert(callV->getCalledFunction()->getIntrinsicID() == Intrinsic::cheerp_downcast ||
		callV->getCalledFunction()->getIntrinsicID() == Intrinsic::cheerp_virtualcast);

	const Value* src = callV->getOperand(0);
	const Value* offset = callV->getOperand(1);

	Type* t = callV->getParamElementType(0);

	compileOperand(code, src);

	if(!TypeSupport::isClientType(t) &&
			(!isa<ConstantInt>(offset) || !cast<ConstantInt>(offset)->isNullValue()))
	{
		compileOperand(code, offset);
		encodeInst(WasmOpcode::I32_ADD, code);
	}
}

uint32_t CheerpWasmWriter::compileLoadStorePointer(WasmBuffer& code, const Value* ptrOp)
{
	uint32_t offset = 0;
	if(isa<Instruction>(ptrOp) && isInlineable(*cast<Instruction>(ptrOp))) {
		// Calling compileGEP is safe on any instruction
		WasmGepWriter gepWriter(*this, code);
		auto p = linearHelper.compileGEP(ptrOp, &gepWriter, &PA);
		if(const GlobalVariable* GV = dyn_cast<GlobalVariable>(p))
		{
			if(WasmSharedModule || GV->isThreadLocal())
				gepWriter.addValue(p, 1);
			else
				gepWriter.addConst(linearHelper.getGlobalVariableAddress(GV));
		}
		else if(isa<IntToPtrInst>(p) && isa<ConstantInt>(cast<IntToPtrInst>(p)->getOperand(0)) && isInlineable(*cast<Instruction>(p)))
			gepWriter.addConst(cast<ConstantInt>(cast<IntToPtrInst>(p)->getOperand(0))->getSExtValue());
		else
			gepWriter.addValue(p, 1);

		//compileValues returs the offset yet to be handled
		offset = gepWriter.compileValues(/*positiveOffsetAllowed*/true);
	} else {
		const Constant* C = dyn_cast<Constant>(ptrOp);
		// A thread local global, or a constant offset from one, is relative to the thread
		// pointer: its static address is the same for all threads
		APInt tlsOffset(32, 0);
		const GlobalVariable* tlsGV = C ? dyn_cast<GlobalVariable>(C->stripAndAccumulateConstantOffsets(targetData, tlsOffset, /*AllowNonInbounds*/true)) : nullptr;
		if (tlsGV && tlsGV->isThreadLocal())
		{
			compileThreadLocalLoad(code, tlsGV);
			// An access before the start of the global would be undefined behaviour,
			// and the offset of a load or store is unsigned
			assert(!tlsOffset.isNegative());
			offset = tlsOffset.getZExtValue();
		}
		else if (!WasmSharedModule && C && !globalizedConstants.count(C))
		{
			struct AddrListener: public LinearMemoryHelper::ByteListener
			{
				uint32_t addr;
				uint32_t off;
				AddrListener():addr(0),off(0)
				{
				}
				void addByte(uint8_t b) override
				{
					addr |= b << off;
					off += 8;
				}
				void addRelocation(const llvm::GlobalVariable* GV, uint32_t offset) override
				{
					llvm_unreachable("Relocations unsupported in addrListener");
				}
			};
			AddrListener addrListener;
			linearHelper.compileConstantAsBytes(C, /* asmjs */ true, &addrListener);
			encodeInst(WasmS32Opcode::I32_CONST, 0, code);
			offset = addrListener.addr;
		}
		else
		{
			compileOperand(code, ptrOp);
		}
	}
	return offset;
}

void CheerpWasmWriter::compileLoad(WasmBuffer& code, const LoadInst& li, bool signExtend)
{
	const Value* ptrOp=li.getPointerOperand();
	auto* Ty = li.getType();
	auto* STy = dyn_cast<StructType>(Ty);
	for(const auto& ie: getInstElems(&li, PA))
	{
		// 1) The pointer
		uint32_t offset = compileLoadStorePointer(code, ptrOp);
		if(STy)
		{
			Ty = STy->getElementType(ie.structIdx);
			const StructLayout* SL = targetData.getStructLayout(STy);
			int64_t elementOffset =  SL->getElementOffset(ie.structIdx);
			offset += elementOffset;
		}
		// 2) Load
		encodeLoad(Ty, offset, li.getAlign(), code, signExtend, needsAtomicAccess(li));
	}
}

void CheerpWasmWriter::compileStore(WasmBuffer& code, const StoreInst& si)
{
	const Value* ptrOp=si.getPointerOperand();
	const Value* valOp=si.getValueOperand();
	auto* Ty = valOp->getType();
	auto* STy = dyn_cast<StructType>(Ty);
	for(const auto& ie: getInstElems(&si, PA))
	{
		// 1) The pointer
		uint32_t offset = compileLoadStorePointer(code, ptrOp);
		if(STy)
		{
			Ty = STy->getElementType(ie.structIdx);
			const StructLayout* SL = targetData.getStructLayout(STy);
			int64_t elementOffset =  SL->getElementOffset(ie.structIdx);
			offset += elementOffset;
		}
		// Special case writing 0 to floats/double
		if(Ty->isFloatingPointTy() && isa<Constant>(valOp) && cast<Constant>(valOp)->isNullValue())
		{
			if(Ty->isFloatTy())
			{
				encodeInst(WasmS32Opcode::I32_CONST, 0, code);
				encodeInst(WasmU32U32Opcode::I32_STORE, 0x2, offset, code);
			}
			else
			{
				assert(Ty->isDoubleTy());
				encodeInst(WasmS64Opcode::I64_CONST, 0, code);
				encodeInst(WasmU32U32Opcode::I64_STORE, 0x3, offset, code);
			}
			return;
		}
		// 2) The value
		if(STy)
		{
			compileAggregateElem(code, valOp, ie.structIdx);
		}
		else
		{
			compileOperand(code, valOp);
		}
		// 3) Store
		// When storing values with size less than 32-bit we need to truncate them
		bool atomic = needsAtomicAccess(si);
		encodeStore(Ty, offset, si.getAlign(), code, atomic);
	}
}

bool CheerpWasmWriter::compileInstruction(WasmBuffer& code, const Instruction& I)
{
	switch(I.getOpcode())
	{
		case Instruction::GetElementPtr:
		{
			compileGEP(code, &I, true);
			break;
		}
		default:
			return compileInlineInstruction(code, I);
	}
	return false;
}

bool CheerpWasmWriter::isTailCall(const CallInst& ci) const
{
	if(!WasmReturnCalls || !ci.isTailCall())
		return false;
	const ReturnInst* ret = dyn_cast<ReturnInst>(ci.getParent()->getTerminator());
	return ret && getTailPositionCall(*ret) == &ci;
}

bool CheerpWasmWriter::isReturnPartOfTailCall(const Instruction& ti) const
{
	return WasmReturnCalls && getTailPositionCall(cast<ReturnInst>(ti));
}

void CheerpWasmWriter::checkAndSanitizeDependencies(InstructionToDependenciesMap& dependencies) const
{
	for (auto& pair : dependencies)
	{
		assert(pair.first->getParent() == currentBB);
		pair.second.erase(pair.first);
		for (const auto& I : pair.second)
		{
			assert(!isInlineable(*I));
			assert(I->getParent() == currentBB);
		}
	}
}

void CheerpWasmWriter::flushGeneric(WasmBuffer& code, const Instruction& I, const InstructionToDependenciesMap& dependencies)
{
	const auto it = dependencies.find(&I);
	if (it == dependencies.end())
		return;

	const bool needsSubStack = teeLocals.needsSubStack(code);
	if (needsSubStack)
		teeLocals.addIndentation(code);
	for (const auto& x : it->second)
		compileInstructionAndSet(code, *x);
	if (needsSubStack)
		teeLocals.decreaseIndentation(code, false);
}

void CheerpWasmWriter::flushMemoryDependencies(WasmBuffer& code, const Instruction& I)
{
	flushGeneric(code, I, memoryDependencies);
}

void CheerpWasmWriter::flushSetLocalDependencies(WasmBuffer& code, const Instruction& I)
{
	flushGeneric(code, I, localsDependencies);
}

bool CheerpWasmWriter::compileInlineInstruction(WasmBuffer& code, const Instruction& I)
{
	switch(I.getOpcode())
	{
		case Instruction::Alloca:
		{
			llvm::report_fatal_error("Allocas in wasm should be removed in the AllocaLowering pass. This is a bug");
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
		{
			encodeBinOp(I, code);
			break;
		}
		case Instruction::FNeg:
		{
			compileOperand(code, I.getOperand(0));
			const Type* t = I.getType();
			if (t->isFloatTy())
				encodeInst(WasmOpcode::F32_NEG, code);
			else if (t->isDoubleTy())
				encodeInst(WasmOpcode::F64_NEG, code);
			else if (t->isVectorTy())
			{
				const Type* et = dyn_cast<VectorType>(t)->getElementType();
				if (et->isFloatTy())
					encodeInst(WasmSIMDOpcode::F32x4_NEG, code);
				else if (et->isDoubleTy())
					encodeInst(WasmSIMDOpcode::F64x2_NEG, code);
			}
			break;
		}
		case Instruction::BitCast:
		{
			if (I.getType()->isVectorTy())
			{
				const BitCastInst& bci = cast<BitCastInst>(I);
				const FixedVectorType* destVecTy = cast<FixedVectorType>(bci.getDestTy());
				if (bci.getSrcTy()->isVectorTy())
				{
					const FixedVectorType* srcVecTy = cast<FixedVectorType>(bci.getSrcTy());
					compileOperand(code, I.getOperand(0));
					encodeVectorBitCast(code, srcVecTy, destVecTy);
					break;
				}

				// If this is a bitcast from a non-pointer value to a vector, we have to encode it
				// as with a load on a smaller-than-128 bits vector. We load the value into a vector
				// and then apply a shuffle mask.
				const unsigned vecWidth = getVectorBitwidth(destVecTy);
				encodeVectorConstantZero(code);
				compileOperand(code, I.getOperand(0));
				// Encode the correct replace lane with index 0
				if (vecWidth == 64)
					encodeInst(WasmSIMDU32Opcode::I64x2_REPLACE_LANE, 0, code);
				else if (vecWidth == 32)
					encodeInst(WasmSIMDU32Opcode::I32x4_REPLACE_LANE, 0, code);
				else if (vecWidth == 16)
					encodeInst(WasmSIMDU32Opcode::I16x8_REPLACE_LANE, 0, code);
				else
					llvm::report_fatal_error("Incorrect bitwidth for bitcast to vector");
				encodeLoadingShuffle(code, destVecTy);
				break;
			}
			else if (I.getOperand(0)->getType()->isVectorTy())
				assert(false && "Bitcasting from vector to integer not supported yet");
			Value* operand = I.getOperand(0);
			compileOperand(code, operand);
			if(I.getType()->isIntegerTy())
			{
				uint32_t bitWidth = I.getType()->getIntegerBitWidth();
				if(bitWidth == 32)
				{
					assert(operand->getType()->isFloatTy());
					encodeInst(WasmOpcode::I32_REINTERPRET_F32, code);
				}
				else
				{
					assert(bitWidth == 64);
					assert(operand->getType()->isDoubleTy());
					encodeInst(WasmOpcode::I64_REINTERPRET_F64, code);
				}
			}
			else if(I.getType()->isFloatTy())
			{
				assert(operand->getType()->isIntegerTy(32));
				encodeInst(WasmOpcode::F32_REINTERPRET_I32, code);
			}
			else if(I.getType()->isDoubleTy())
			{
				assert(operand->getType()->isIntegerTy(64));
				encodeInst(WasmOpcode::F64_REINTERPRET_I64, code);
			}
			break;
		}
		case Instruction::AddrSpaceCast:
		{
			compileOperand(code, I.getOperand(0));
			break;
		}
		case Instruction::Br:
			break;
		case Instruction::VAArg:
		{
			const VAArgInst& vi=cast<VAArgInst>(I);

			// Load the current argument
			compileOperand(code, vi.getPointerOperand());
			encodeInst(WasmU32U32Opcode::I32_LOAD, 0x2, 0x0, code);
			// TODO: is this load always 8-byte aligned?
			encodeLoad(vi.getType(), 0, targetData.getABITypeAlign(vi.getType()), code, /*signExtend*/false, /*atomic*/false);

			// Move varargs pointer to next argument
			compileOperand(code, vi.getPointerOperand());
			compileOperand(code, vi.getPointerOperand());
			encodeInst(WasmU32U32Opcode::I32_LOAD, 0x2, 0x0, code);
			encodeInst(WasmS32Opcode::I32_CONST, 8, code);
			encodeInst(WasmOpcode::I32_ADD, code);
			encodeInst(WasmU32U32Opcode::I32_STORE, 0x2, 0x0, code);
			break;
		}
		case Instruction::Call:
		{
			const CallInst& ci = cast<CallInst>(I);
			const Function * calledFunc = ci.getCalledFunction();
			const Value * calledValue = ci.getCalledOperand();
			const FunctionType* fTy = ci.getFunctionType();
			if (ci.isInlineAsm())
			{
				const InlineAsm* ia = cast<InlineAsm>(calledValue);
				if (!ia->getAsmString().empty())
					llvm::report_fatal_error("Cheerp: Only empty inline asm statements are supported in wasm output");
				// Empty inline asm statements are only used as compiler barriers. Their
				// operands are never inlined, so they are computed before the statement
				// and there is nothing to render for the statement itself.
				if (ci.getType()->isVoidTy())
					return true;
				// An output which is tied to an input ("+r" in the source) gives back
				// the value of that input, since an empty statement does not change it.
				// With a single output the arguments are the inputs, in the order of the
				// constraints. With more than one the result is a struct, and no barrier
				// we have seen is written that way.
				const InlineAsm::ConstraintInfoVector constraints = ia->ParseConstraints();
				if (!ci.getType()->isStructTy() && constraints[0].hasMatchingInput())
					compileOperand(code, ci.getOperand(constraints[0].MatchingInput - 1));
				else
				{
					// The result is undefined with no tied input, leave a placeholder
					compileTypedZero(code, ci.getType());
				}
				return false;
			}

			// NOTE: If 'useTailCall' the code _must_ use return_call or insert a return
			//       Returns are not otherwise added in such cases
			const bool useTailCall = isTailCall(ci);
			bool skipFirstParam = false;
			if (calledFunc)
			{
				unsigned intrinsicId = calledFunc->getIntrinsicID();
				switch (intrinsicId)
				{
					case Intrinsic::trap:
					{
						encodeInst(WasmOpcode::UNREACHABLE, code);
						// NOTE: No point in adding a return even if 'useTailCall' is true
						return true;
					}
					case Intrinsic::frameaddress:
					{
						// There is no frame pointer, the address of the current frame is the stack pointer
						if (!cast<ConstantInt>(ci.getOperand(0))->isZero())
							llvm::report_fatal_error("Cheerp: __builtin_frame_address is only supported for the current frame");
						[[fallthrough]];
					}
					case Intrinsic::stacksave:
					{
						encodeInst(WasmU32Opcode::GET_GLOBAL, STACK_TOP_GLOBAL, code);
						if(useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::stackrestore:
					{
						compileOperand(code, ci.getOperand(0));
						encodeInst(WasmU32Opcode::SET_GLOBAL, STACK_TOP_GLOBAL, code);
						if(useTailCall)
							encodeInst(WasmOpcode::RETURN, code);
						return true;
					}
					case Intrinsic::cheerp_get_thread_pointer:
					{
						encodeInst(WasmU32Opcode::GET_GLOBAL, THREAD_POINTER_GLOBAL, code);
						if(useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::cheerp_set_thread_pointer:
					{
						compileOperand(code, ci.getOperand(0));
						encodeInst(WasmU32Opcode::SET_GLOBAL, THREAD_POINTER_GLOBAL, code);
						if(useTailCall)
							encodeInst(WasmOpcode::RETURN, code);
						return true;
					}
					case Intrinsic::cheerp_atomic_wait:
					{
						compileOperand(code, ci.getOperand(0));
						compileOperand(code, ci.getOperand(1));
						compileOperand(code, ci.getOperand(2));
						encodeInst(WasmThreadsU32U32Opcode::MEMORY_ATOMIC_WAIT32, 0x2, 0, code);
						return false;
					}
					case Intrinsic::cheerp_atomic_notify:
					{
						compileOperand(code, ci.getOperand(0));
						compileOperand(code, ci.getOperand(1));
						encodeInst(WasmThreadsU32U32Opcode:: MEMORY_ATOMIC_NOTIFY, 0x2, 0, code);
						return false;
					}
					case Intrinsic::get_dynamic_area_offset:
					{
						// The stack pointer is the same as the address of the most recent alloca, so 0 offset
						compileUnsignedInteger(code, ConstantInt::get(ci.getType(), 0));
						return false;
					}
					case Intrinsic::vastart:
					{
						llvm::report_fatal_error("Vastart in wasm should be removed in the AllocaLowering pass. This is a bug");
					}
					case Intrinsic::vacopy:
					{
						compileOperand(code, ci.getOperand(0));
						compileOperand(code, ci.getOperand(1));
						encodeInst(WasmU32U32Opcode::I32_LOAD, 0x2, 0x0, code);
						encodeInst(WasmU32U32Opcode::I32_STORE, 0x2, 0x0, code);
						if(useTailCall)
							encodeInst(WasmOpcode::RETURN, code);
						return true;
					}
					case Intrinsic::vaend:
					{
						// Do nothing.
						if(useTailCall)
							encodeInst(WasmOpcode::RETURN, code);
						return true;
					}
					case Intrinsic::cheerp_downcast:
					case Intrinsic::cheerp_virtualcast:
					{
						compileDowncast(code, &ci);
						if(useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::cheerp_downcast_current:
					{
						compileOperand(code, ci.getOperand(0));
						if(useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::cheerp_upcast_collapsed:
					{
						compileOperand(code, ci.getOperand(0));
						if(useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::cheerp_cast_user:
					case Intrinsic::cheerp_typed_ptrcast:
					{
						if(ci.use_empty())
							return true;
						compileOperand(code, ci.getOperand(0));
						// NOTE: If there are no uses this cannot be a tail-call (the user would have been the return)
						if(useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::cheerp_grow_memory:
					{
						compileOperand(code, ci.getOperand(0));
						if(useWasmLoader && !WasmResizableMemory)
						{
							uint32_t importedId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::GROW_MEM);
							if(useTailCall)
							{
								encodeInst(WasmU32Opcode::RETURN_CALL, importedId, code);
								return true;
							}
							else
								encodeInst(WasmU32Opcode::CALL, importedId, code);
						}
						else
						{
							encodeInst(WasmS32Opcode::GROW_MEMORY, 0, code);
							if(useTailCall)
							{
								encodeInst(WasmOpcode::RETURN, code);
								return true;
							}
						}
						return false;
					}
					case Intrinsic::cheerp_memory_init:
					{
						llvm::ConstantInt *constInt = cast<llvm::ConstantInt>(ci.getOperand(0));
						uint32_t chunkId = constInt->getZExtValue();
						const auto& chunk = linearHelper.getGlobalDataChunk(chunkId);
						const llvm::GlobalVariable* GV = chunk.globalVar;
						assert(GV);
						uint32_t baseAddress = linearHelper.getGlobalVariableAddress(GV);
						auto it = exportedGlobalsIds.find(GV);
						if(WasmSharedModule)
						{
							// Constants should be unconditionally initialized, they
							// can't be stored in another module
							if(GV->isConstant())
							{
								encodeInst(WasmU32Opcode::GET_GLOBAL, CONSTANT_MEMORY_BASE_GLOBAL, code);
								encodeInst(WasmS32Opcode::I32_CONST, chunk.address - linearHelper.getGlobalsStart(), code);
								encodeInst(WasmOpcode::I32_ADD, code);
							}
							else
							{
								encodeInst(WasmU32Opcode::GET_GLOBAL, it->second, code);
								// Only initialize globals after the current heapStart mark, stored in an imported global
								encodeInst(WasmU32Opcode::GET_GLOBAL, GLOBAL_MEMORY_BASE_GLOBAL, code);
								encodeInst(WasmOpcode::I32_GE_U, code);
								encodeInst(WasmU32Opcode::IF, 0x40, code);
								assert(it != exportedGlobalsIds.end());
								encodeInst(WasmU32Opcode::GET_GLOBAL, it->second, code);
								uint32_t chunkOffset = chunk.address - baseAddress;
								if(chunkOffset)
								{
									encodeInst(WasmS32Opcode::I32_CONST, chunkOffset, code);
									encodeInst(WasmOpcode::I32_ADD, code);
								}
							}
						}
						else
						{
							compileOperand(code, ci.getOperand(1));
						}
						compileOperand(code, ci.getOperand(2));
						compileOperand(code, ci.getOperand(3));
						// The second immediate for MEMORY_INIT is the memory index.
						// As there is currently no support for multiple memories, this has to be 0.
						encodeInst(WasmFCU32U32Opcode::MEMORY_INIT, chunkId, 0, code);
						if(WasmSharedModule)
						{
							for(const auto& reloc: chunk.relocations)
							{
								// If relocations are used then a chunk should never span different containers
								assert(GV == reloc.containerGlobal);
								uint32_t containerOffset = reloc.containerOffset;
								if(GV->isConstant())
								{
									encodeInst(WasmU32Opcode::GET_GLOBAL, CONSTANT_MEMORY_BASE_GLOBAL, code);
									containerOffset += baseAddress - linearHelper.getGlobalsStart();
								}
								else
								{
									encodeInst(WasmU32Opcode::GET_GLOBAL, it->second, code);
								}
								uint32_t usedOffset = reloc.usedOffset;
								if(reloc.usedGlobal == nullptr)
								{
									encodeInst(WasmU32Opcode::GET_GLOBAL, TABLE_BASE_GLOBAL, code);
								}
								else
								{
									if(reloc.usedGlobal->isConstant())
									{
										encodeInst(WasmU32Opcode::GET_GLOBAL, CONSTANT_MEMORY_BASE_GLOBAL, code);
										usedOffset += linearHelper.getGlobalVariableAddress(reloc.usedGlobal) - linearHelper.getGlobalsStart();
									}
									else
									{
										auto usedIt = exportedGlobalsIds.find(reloc.usedGlobal);
										assert(usedIt != exportedGlobalsIds.end());
										encodeInst(WasmU32Opcode::GET_GLOBAL, usedIt->second, code);
									}
								}
								if(usedOffset)
								{
									encodeInst(WasmS32Opcode::I32_CONST, usedOffset, code);
									encodeInst(WasmOpcode::I32_ADD, code);
								}
								encodeInst(WasmU32U32Opcode::I32_STORE, 0x2, containerOffset, code);
							}
							if(!GV->isConstant())
								encodeInst(WasmOpcode::END, code);
						}
						return true;
					}
					case Intrinsic::cheerp_data_drop:
					{
						llvm::ConstantInt *constInt = cast<llvm::ConstantInt>(ci.getOperand(0));
						encodeInst(WasmFCU32Opcode::DATA_DROP, constInt->getZExtValue(), code);
						return true;
					}
					case Intrinsic::flt_rounds:
					{
						// Rounding mode 1: nearest
						encodeInst(WasmS32Opcode::I32_CONST, 1, code);
						if(useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::abs:
					{
						//Implementing ( X >= 0 ) ? X : -X
						//Note that abs takes 2 arguments, the actual value (X) + a flag that dictates
						//what the output should be for X == INT_MIN (=-2^31).
						//Since in one case it's -2^31 and the other in Undefined, we consider both
						//at the same time rendering -2^31 (note that it's surprisingly a negative value)
						auto* operand = ci.op_begin()->get();
						const llvm::Type* type = calledFunc->getReturnType();
						const bool isI64 = type->isIntegerTy(64);

						if (type->isVectorTy())
						{
							const llvm::Type* elementType = cast<VectorType>(type)->getElementType();
							compileOperand(code, operand);
							if (elementType->isIntegerTy(8))
								encodeInst(WasmSIMDOpcode::I8x16_ABS, code);
							else if (elementType->isIntegerTy(16))
								encodeInst(WasmSIMDOpcode::I16x8_ABS, code);
							else if (elementType->isIntegerTy(32))
								encodeInst(WasmSIMDOpcode::I32x4_ABS, code);
							else if (elementType->isIntegerTy(64))
								encodeInst(WasmSIMDOpcode::I64x2_ABS, code);
							else
								assert(false && "Unsupported bit width for integer abs");
							if (useTailCall)
							{
								encodeInst(WasmOpcode::RETURN, code);
								return true;
							}
							return false;
						}

						//Put on the stack the operand
						compileOperand(code, operand);

						//Put on the stack the negation of the operand
						compileTypedZero(code, type);
						compileSignedInteger(code, operand, /*forComparison*/false);
						encodeInst(isI64 ? WasmOpcode::I64_SUB : WasmOpcode::I32_SUB, code);

						//Do the comparison between operand and 0
						compileSignedInteger(code, operand, /*forComparison*/true);
						compileTypedZero(code, type);
						encodePredicate(type, CmpInst::ICMP_SGE, code);

						//Select
						encodeInst(WasmOpcode::SELECT, code);

						if(useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::memmove:
					{
						assert(ci.getArgOperand(2)->getType()->isIntegerTy(32));
						compileOperand(code, ci.op_begin()->get());
						compileOperand(code, (ci.op_begin() + 1)->get());
						compileOperand(code, (ci.op_begin() + 2)->get());
						llvm::Function* f = module.getFunction("memmove");
						uint32_t functionId = linearHelper.getFunctionIds().at(f);
						encodeInst(WasmU32Opcode::CALL, functionId, code);
						encodeInst(WasmOpcode::DROP, code);
						// NOTE: Cannot tail call, the return type is different
						if(useTailCall)
							encodeInst(WasmOpcode::RETURN, code);
						return true;
					}
					case Intrinsic::memcpy:
					{
						assert(ci.getArgOperand(2)->getType()->isIntegerTy(32));
						compileOperand(code, ci.op_begin()->get());
						compileOperand(code, (ci.op_begin() + 1)->get());
						compileOperand(code, (ci.op_begin() + 2)->get());
						llvm::Function* f = module.getFunction("memcpy");
						uint32_t functionId = linearHelper.getFunctionIds().at(f);
						encodeInst(WasmU32Opcode::CALL, functionId, code);
						encodeInst(WasmOpcode::DROP, code);
						// NOTE: Cannot tail call, the return type is different
						if(useTailCall)
							encodeInst(WasmOpcode::RETURN, code);
						return true;
					}
					case Intrinsic::memset:
					{
						assert(ci.getArgOperand(2)->getType()->isIntegerTy(32));
						compileOperand(code, ci.op_begin()->get());
						compileOperand(code, (ci.op_begin() + 1)->get());
						compileOperand(code, (ci.op_begin() + 2)->get());
						llvm::Function* f = module.getFunction("memset");
						uint32_t functionId = linearHelper.getFunctionIds().at(f);
						encodeInst(WasmU32Opcode::CALL, functionId, code);
						encodeInst(WasmOpcode::DROP, code);
						// NOTE: Cannot tail call, the return type is different
						if(useTailCall)
							encodeInst(WasmOpcode::RETURN, code);
						return true;
					}
					case Intrinsic::eh_typeid_for:
					{
						auto& local = landingPadTable.getLocalTypeIdMap(currentFun);
						int id = local.getTypeIdFor(ci.getOperand(0), linearHelper);
						encodeInst(WasmS32Opcode::I32_CONST, id, code);
						return false;
					}
					case Intrinsic::wasm_shuffle:
					{
						compileOperand(code, ci.getOperand(0));
						compileOperand(code, ci.getOperand(1));
						encodeInst(WasmSIMDOpcode::I8x16_SHUFFLE, code);
						assert(ci.getNumOperands() > 17);
						for (int i = 2; i < 18; i++)
						{
							const Value* v = ci.getOperand(i);
							assert(isa<ConstantInt>(v));
							const ConstantInt *num = dyn_cast<ConstantInt>(v);
							code << static_cast<char>(num->getZExtValue());
						}
						if (useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::wasm_swizzle:
					{
						compileOperand(code, ci.getOperand(0));
						compileOperand(code, ci.getOperand(1));
						encodeInst(WasmSIMDOpcode::I8x16_SWIZZLE, code);
						if (useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::wasm_anytrue:
					{
						compileOperand(code, ci.getOperand(0));
						encodeInst(WasmSIMDOpcode::V128_ANY_TRUE, code);
						if (useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::wasm_bitselect:
					{
						compileOperand(code, ci.getOperand(0));
						compileOperand(code, ci.getOperand(1));
						compileOperand(code, ci.getOperand(2));
						encodeInst(WasmSIMDOpcode::V128_BITSELECT, code);
						if (useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::minimum:
					{
						assert(ci.getOperand(0)->getType()->isVectorTy());
						Type* et = cast<VectorType>(ci.getOperand(0)->getType())->getElementType();
						assert(et->isFloatTy() || et->isDoubleTy());
						compileOperand(code, ci.getOperand(0));
						compileOperand(code, ci.getOperand(1));
						if (et->isFloatTy())
							encodeInst(WasmSIMDOpcode::F32x4_MIN, code);
						else
							encodeInst(WasmSIMDOpcode::F64x2_MIN, code);
						if (useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::maximum:
					{
						assert(ci.getOperand(0)->getType()->isVectorTy());
						Type *et = cast<VectorType>(ci.getOperand(0)->getType())->getElementType();
						assert(et->isFloatTy() || et->isDoubleTy());
						compileOperand(code, ci.getOperand(0));
						compileOperand(code, ci.getOperand(1));
						if (et->isFloatTy())
							encodeInst(WasmSIMDOpcode::F32x4_MAX, code);
						else
							encodeInst(WasmSIMDOpcode::F64x2_MAX, code);
						if (useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::wasm_avgr_unsigned:
					{
						assert(ci.getOperand(0)->getType()->isVectorTy());
						Type *et = cast<VectorType>(ci.getOperand(0)->getType())->getElementType();
						assert(et->isIntegerTy(8) || et->isIntegerTy(16));
						compileOperand(code, ci.getOperand(0));
						compileOperand(code, ci.getOperand(1));
						if (et->isIntegerTy(8))
							encodeInst(WasmSIMDOpcode::I8x16_AVGR_U, code);
						else
							encodeInst(WasmSIMDOpcode::I16x8_AVGR_U, code);
						if (useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::cheerp_wasm_shl:
					{
						assert(ci.getOperand(0)->getType()->isVectorTy());
						Type* et = cast<VectorType>(ci.getOperand(0)->getType())->getElementType();
						compileOperand(code, ci.getOperand(0));
						compileOperand(code, ci.getOperand(1));
						if (et->isIntegerTy(8))
							encodeInst(WasmSIMDOpcode::I8x16_SHL, code);
						else if (et->isIntegerTy(16))
							encodeInst(WasmSIMDOpcode::I16x8_SHL, code);
						else if (et->isIntegerTy(32))
							encodeInst(WasmSIMDOpcode::I32x4_SHL, code);
						else if (et->isIntegerTy(64))
							encodeInst(WasmSIMDOpcode::I64x2_SHL, code);
						else
							llvm::report_fatal_error("Unsupported bitwidth for vector shl");
						if (useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::cheerp_wasm_shr_s:
					{
						Type* et = cast<VectorType>(ci.getOperand(0)->getType())->getElementType();
						compileOperand(code, ci.getOperand(0));
						compileOperand(code, ci.getOperand(1));
						if (et->isIntegerTy(8))
							encodeInst(WasmSIMDOpcode::I8x16_SHR_S, code);
						else if (et->isIntegerTy(16))
							encodeInst(WasmSIMDOpcode::I16x8_SHR_S, code);
						else if (et->isIntegerTy(32))
							encodeInst(WasmSIMDOpcode::I32x4_SHR_S, code);
						else if (et->isIntegerTy(64))
							encodeInst(WasmSIMDOpcode::I64x2_SHR_S, code);
						else
							llvm::report_fatal_error("Unsupported bitwidth for vector shr_s");
						if (useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::cheerp_wasm_shr_u:
					{
						Type* et = cast<VectorType>(ci.getOperand(0)->getType())->getElementType();
						compileOperand(code, ci.getOperand(0));
						compileOperand(code, ci.getOperand(1));
						if (et->isIntegerTy(8))
							encodeInst(WasmSIMDOpcode::I8x16_SHR_U, code);
						else if (et->isIntegerTy(16))
							encodeInst(WasmSIMDOpcode::I16x8_SHR_U, code);
						else if (et->isIntegerTy(32))
							encodeInst(WasmSIMDOpcode::I32x4_SHR_U, code);
						else if (et->isIntegerTy(64))
							encodeInst(WasmSIMDOpcode::I64x2_SHR_U, code);
						else
							llvm::report_fatal_error("Unsupported bitwidth for vector shr_u");
						if (useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::cheerp_wasm_splat:
					{
						Type* ty = ci.getOperand(0)->getType();
						compileOperand(code, ci.getOperand(0));
						if (ty->isIntegerTy(8))
							encodeInst(WasmSIMDOpcode::I8x16_SPLAT, code);
						else if (ty->isIntegerTy(16))
							encodeInst(WasmSIMDOpcode::I16x8_SPLAT, code);
						else if (ty->isIntegerTy(32) || ty->isPointerTy())
							encodeInst(WasmSIMDOpcode::I32x4_SPLAT, code);
						else if (ty->isIntegerTy(64))
							encodeInst(WasmSIMDOpcode::I64x2_SPLAT, code);
						else if (ty->isFloatTy())
							encodeInst(WasmSIMDOpcode::F32x4_SPLAT, code);
						else if (ty->isDoubleTy())
							encodeInst(WasmSIMDOpcode::F64x2_SPLAT, code);
						else
							llvm::report_fatal_error("Unsupported type for splat");
						if (useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::umax:
					case Intrinsic::umin:
					case Intrinsic::smax:
					case Intrinsic::smin:
					{
						const FixedVectorType* vecType = cast<FixedVectorType>(ci.getOperand(0)->getType());
						Type* ty = vecType->getElementType();
						// These intrinsics are not supported for 64-bit integers.
						assert(!ty->isIntegerTy(64));
						compileOperand(code, ci.getOperand(0));
						compileOperand(code, ci.getOperand(1));
						switch (intrinsicId)
						{
#define MINMAX(Ty, name) \
							case Intrinsic::Ty: \
								if (ty->isIntegerTy(8)) \
									encodeInst(WasmSIMDOpcode::I8x16_##name, code); \
								else if (ty->isIntegerTy(16)) \
									encodeInst(WasmSIMDOpcode::I16x8_##name, code);\
								else \
									encodeInst(WasmSIMDOpcode::I32x4_##name, code); \
								break;
							MINMAX(umax, MAX_U);
							MINMAX(umin, MIN_U);
							MINMAX(smax, MAX_S);
							MINMAX(smin, MIN_S);
#undef MINMAX
							default:
								llvm::report_fatal_error("This should be unreachable");
						}
						if (useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
					case Intrinsic::threadlocal_address:
					{
						// We encode this as an offset from the thread pointer. The operand may
						// also be a constant offset from the global (an array decayed to its first
						// element): compileOperand handles both.
						compileOperand(code, I.getOperand(0));
						return false;
					}
					case Intrinsic::cheerp_locals_stack:
					{
						// TODO: We could significantly reduce how much space we allocate.
						//       Since locals are grouped by type it is possible to easily
						//       calculate each local offset even when packing them
						compileOperand(code, ci.getOperand(0));
						encodeInst(WasmS32Opcode::I32_CONST, (currentFun->arg_size() + localMap.size()) * 8, code);
						encodeInst(WasmOpcode::I32_SUB, code);
						// Keep the address in its reserved local, see compileLocalStore. CheerpOS needs
						// to find it when resuming execution, so the local is stored in its own slot
						encodeInst(WasmU32Opcode::TEE_LOCAL, localsStackReservedLocal, code);
						encodeInst(WasmU32Opcode::GET_LOCAL, localsStackReservedLocal, code);
						encodeInst(WasmU32U32Opcode::I32_STORE, 2, localsStackReservedLocal * 8, code);
						// Store everything that was assigned before the address of the locals stack was available
						for(const Argument& arg: currentFun->args())
						{
							if(registerize.isLiveAcrossCalls(&arg))
								compileLocalStore(code, &arg, /*stackIsEmpty*/false);
						}
						for(const Instruction* delayed: delayedLocalStores)
							compileLocalStore(code, delayed, /*stackIsEmpty*/false);
						delayedLocalStores.clear();
						encodeInst(WasmU32Opcode::GET_LOCAL, localsStackReservedLocal, code);
						return false;
					}
					case Intrinsic::cheerp_checked_load:
					{
						// The pointer address is encoded twice to make a local is available
						Type* loadType = ci.getType();
						compileOperand(code, ci.getOperand(0));
						encodeInst(WasmS32Opcode::I32_CONST, 0, code);
						encodeInst(WasmOpcode::I32_LT_S, code);
						encodeInst(WasmU32Opcode::IF, getValType(loadType), code);
							compileOperand(code, ci.getOperand(1));
							uint32_t checkedLoadId = 0;
							if(loadType->isIntegerTy(8))
								checkedLoadId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::CHECKED_LOAD_8);
							else if(loadType->isIntegerTy(16))
								checkedLoadId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::CHECKED_LOAD_16);
							else if(loadType->isIntegerTy(32) || loadType->isPointerTy())
								checkedLoadId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::CHECKED_LOAD_32);
							else if(loadType->isIntegerTy(64))
								checkedLoadId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::CHECKED_LOAD_64);
							else if(loadType->isFloatTy())
								checkedLoadId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::CHECKED_LOAD_F);
							else if(loadType->isDoubleTy())
								checkedLoadId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::CHECKED_LOAD_D);
							else
								report_fatal_error("Unsupported return type for checked load");
							// Leave the returned value on the stack
							encodeInst(WasmU32Opcode::CALL, checkedLoadId, code);
						encodeInst(WasmOpcode::ELSE, code);
							compileOperand(code, ci.getOperand(1));
							encodeLoad(loadType, 0, targetData.getABITypeAlign(loadType), code, false, false);
						encodeInst(WasmOpcode::END, code);
						return false;
					}
					case Intrinsic::cheerp_checked_store:
					{
						// Both pointer and value are encoded twice to make a local is available.
						// Render the value immediately and drop the result, it's not efficient
						// but the deffered logic interact poorly with the if/else structure
						compileOperand(code, ci.getOperand(2));
						encodeInst(WasmOpcode::DROP, code);
						Type* storeType = ci.getOperand(2)->getType();
						compileOperand(code, ci.getOperand(0));
						encodeInst(WasmS32Opcode::I32_CONST, 0, code);
						encodeInst(WasmOpcode::I32_LT_S, code);
						encodeInst(WasmU32Opcode::IF, 0x40, code);
							compileOperand(code, ci.getOperand(1));
							uint32_t checkedStoreId = 0;
							if(storeType->isIntegerTy(8))
								checkedStoreId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::CHECKED_STORE_8);
							else if(storeType->isIntegerTy(16))
								checkedStoreId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::CHECKED_STORE_16);
							else if(storeType->isIntegerTy(32) || storeType->isPointerTy())
								checkedStoreId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::CHECKED_STORE_32);
							else if(storeType->isIntegerTy(64))
								checkedStoreId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::CHECKED_STORE_64);
							else if(storeType->isFloatTy())
								checkedStoreId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::CHECKED_STORE_F);
							else if(storeType->isDoubleTy())
								checkedStoreId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::CHECKED_STORE_D);
							else
								report_fatal_error("Unsupported return type for checked store");
							compileOperand(code, ci.getOperand(3));
							// Leave the returned value on the stack
							encodeInst(WasmU32Opcode::CALL, checkedStoreId, code);
						encodeInst(WasmOpcode::ELSE, code);
							compileOperand(code, ci.getOperand(1));
							compileOperand(code, ci.getOperand(3));
							encodeStore(storeType, 0, targetData.getABITypeAlign(storeType), code, false);
						encodeInst(WasmOpcode::END, code);
						return false;
					}
					case Intrinsic::cheerp_func_id:
					{
						encodeFuncId(code, currentFun);
						return false;
					}
					case Intrinsic::cheerp_func_offset:
					{
						encodeFuncOffset(code);
						return false;
					}
					case Intrinsic::cheerp_pointer_element_type:
						return false;
					case Intrinsic::ctlz:
					case Intrinsic::cttz:
					case Intrinsic::ctpop:
					case Intrinsic::fabs:
					case Intrinsic::ceil:
					case Intrinsic::floor:
					case Intrinsic::trunc:
					case Intrinsic::minnum:
					case Intrinsic::maxnum:
					case Intrinsic::copysign:
					case Intrinsic::sqrt:
					{
						//Handled below inside if (isWasmIntrinsic(calledFunction))
						break;
					}
					case Intrinsic::roundeven:
					{
						// Only vectors get here, they are handled below
						break;
					}
					case Intrinsic::cos:
					case Intrinsic::exp:
					case Intrinsic::log:
					case Intrinsic::pow:
					case Intrinsic::sin:
					{
						if (globalDeps.getMathMode() != GlobalDepsAnalyzer::WASM_BUILTINS)
						{
							// Handled below
							break;
						}
						[[clang::fallthrough]];
					}
					default:
					{
						unsigned intrinsic = calledFunc->getIntrinsicID();
#ifndef NDEBUG
						if (intrinsic != Intrinsic::not_intrinsic)
							ci.dump();
#endif
						assert(intrinsic == Intrinsic::not_intrinsic);
					}
					break;
				}

				if (globalDeps.getMathMode() == GlobalDepsAnalyzer::WASM_BUILTINS)
				{
					StringRef ident = calledFunc->getName();
					BuiltinInstr::BUILTIN b = BuiltinInstr::BUILTIN::NONE;
					if(ident=="acos" || ident=="acosf")
					{
						b = BuiltinInstr::BUILTIN::ACOS_F;
					}
					else if(ident=="asin" || ident=="asinf")
					{
						b = BuiltinInstr::BUILTIN::ASIN_F;
					}
					else if(ident=="atan" || ident=="atanf")
					{
						b = BuiltinInstr::BUILTIN::ATAN_F;
					}
					else if(ident=="atan2" || ident=="atan2f")
					{
						b = BuiltinInstr::BUILTIN::ATAN2_F;
					}
					else if(ident=="cos" || ident=="cosf" || intrinsicId==Intrinsic::cos)
					{
						b = BuiltinInstr::BUILTIN::COS_F;
					}
					else if(ident=="exp" || ident=="expf" || intrinsicId==Intrinsic::exp)
					{
						b = BuiltinInstr::BUILTIN::EXP_F;
					}
					else if(ident=="log" || ident=="logf" || intrinsicId==Intrinsic::log)
					{
						b = BuiltinInstr::BUILTIN::LOG_F;
					}
					else if(ident=="pow" || ident=="powf" || intrinsicId==Intrinsic::pow)
					{
						b = BuiltinInstr::BUILTIN::POW_F;
					}
					else if(ident=="sin" || ident=="sinf" || intrinsicId==Intrinsic::sin)
					{
						b = BuiltinInstr::BUILTIN::SIN_F;
					}
					else if(ident=="tan" || ident=="tanf")
					{
						b = BuiltinInstr::BUILTIN::TAN_F;
					}

					if (b == BuiltinInstr::BUILTIN::SIN_F ||
						b == BuiltinInstr::BUILTIN::COS_F)
						b = BuiltinInstr::BUILTIN::NONE;

					if(b != BuiltinInstr::BUILTIN::NONE)
					{
						// We will use a builtin, do float conversion if needed
						bool floatType = calledFunc->getReturnType()->isFloatTy();
						for (auto op = ci.op_begin(); op != ci.op_begin() + fTy->getNumParams(); ++op)
						{
							compileOperand(code, op->get());
							if(floatType)
								encodeInst(WasmOpcode::F64_PROMOTE_F32, code);
						}
						uint32_t importedId = linearHelper.getBuiltinId(b);
						encodeInst(WasmU32Opcode::CALL, importedId, code);
						if(floatType)
							encodeInst(WasmOpcode::F32_DEMOTE_F64, code);
						// TODO: We could tail call if the type matches
						if(useTailCall)
						{
							encodeInst(WasmOpcode::RETURN, code);
							return true;
						}
						return false;
					}
				}
			}

			//This corrections is needed basically for ctlz / cttz since they have an extra parameters to be ignored
			const unsigned int endParam = fTy->getNumParams() - TypedBuiltinInstr::numExtraParameters(calledFunc);
			const unsigned int startParam = skipFirstParam ? 1 : 0;
			Value* lastParameter = nullptr;
			for (auto op = ci.op_begin() + startParam;
					op != ci.op_begin() + endParam; ++op)
			{
				lastParameter = op->get();
				compileOperand(code, lastParameter);
			}

			// Encode the position in the code to be used by CheerpOS to re-enter execution if needed.
			// NOTE: If the last paramter is the cheerp_func_offset intrinsic we can optimize the extra
			//       integer away. This is also expected by CheerpOS internally when skipping the first
			//       few instructions before the call.
			auto EncodeReenterPosition = [&]()
			{
				if(lastParameter != nullptr &&
					isa<IntrinsicInst>(lastParameter) &&
					cast<IntrinsicInst>(lastParameter)->getIntrinsicID() == Intrinsic::cheerp_func_offset)
				{
					encodeInst(WasmU32Opcode::TEE_LOCAL, localMap.back(), code);
				}
				else
				{
					encodeFuncOffset(code);
					encodeInst(WasmU32Opcode::SET_LOCAL, localMap.back(), code);
				}
			};
			if (calledFunc)
			{
				if (ci.getOperand(0)->getType()->isVectorTy())
				{
					Intrinsic::ID id = calledFunc->getIntrinsicID();
					if (id == Intrinsic::ctpop)
					{
						encodeInst(WasmSIMDOpcode::I8x16_POPCNT, code);
						return false;
					}
					else if (id == Intrinsic::fabs)
					{
						Type* et = cast<VectorType>(ci.getOperand(0)->getType())->getElementType();
						assert(et->isFloatTy() || et->isDoubleTy());
						if (et->isFloatTy())
							encodeInst(WasmSIMDOpcode::F32x4_ABS, code);
						else
							encodeInst(WasmSIMDOpcode::F64x2_ABS, code);
						return false;
					}
					else if (id == Intrinsic::sqrt)
					{
						Type* et = cast<FixedVectorType>(ci.getOperand(0)->getType())->getElementType();
						assert(et->isFloatTy() || et->isDoubleTy());
						if (et->isFloatTy())
							encodeInst(WasmSIMDOpcode::F32x4_SQRT, code);
						else
							encodeInst(WasmSIMDOpcode::F64x2_SQRT, code);
						return false;
					}
					else if (id == Intrinsic::ceil)
					{
						Type* et = cast<FixedVectorType>(ci.getOperand(0)->getType())->getElementType();
						assert(et->isFloatTy() || et->isDoubleTy());
						if (et->isFloatTy())
							encodeInst(WasmSIMDOpcode::F32x4_CEIL, code);
						else
							encodeInst(WasmSIMDOpcode::F64x2_CEIL, code);
						return false;
					}
					else if (id == Intrinsic::floor)
					{
						Type* et = cast<FixedVectorType>(ci.getOperand(0)->getType())->getElementType();
						assert(et->isFloatTy() || et->isDoubleTy());
						if (et->isFloatTy())
							encodeInst(WasmSIMDOpcode::F32x4_FLOOR, code);
						else
							encodeInst(WasmSIMDOpcode::F64x2_FLOOR, code);
						return false;
					}
					else if (id == Intrinsic::trunc)
					{
						Type* et = cast<FixedVectorType>(ci.getOperand(0)->getType())->getElementType();
						assert(et->isFloatTy() || et->isDoubleTy());
						if (et->isFloatTy())
							encodeInst(WasmSIMDOpcode::F32x4_TRUNC, code);
						else
							encodeInst(WasmSIMDOpcode::F64x2_TRUNC, code);
						return false;
					}
					else if (id == Intrinsic::roundeven)
					{
						Type* et = cast<FixedVectorType>(ci.getOperand(0)->getType())->getElementType();
						assert(et->isFloatTy() || et->isDoubleTy());
						if (et->isFloatTy())
							encodeInst(WasmSIMDOpcode::F32x4_NEAREST, code);
						else
							encodeInst(WasmSIMDOpcode::F64x2_NEAREST, code);
						return false;
					}
				}
				if (TypedBuiltinInstr::isWasmIntrinsic(calledFunc))
				{
					encodeWasmIntrinsic(code, calledFunc);
					if(useTailCall)
						encodeInst(WasmOpcode::RETURN, code);
					return useTailCall;
				}
				else if (linearHelper.getFunctionIds().count(calledFunc))
				{
					if(isCheerpOS)
						EncodeReenterPosition();
					uint32_t functionId = linearHelper.getFunctionIds().at(calledFunc);
					if (functionId < COMPILE_METHOD_LIMIT) {
						if(useTailCall)
							encodeInst(WasmU32Opcode::RETURN_CALL, functionId, code);
						else
							encodeInst(WasmU32Opcode::CALL, functionId, code);
					} else {
						encodeInst(WasmOpcode::UNREACHABLE, code);
						// Make sure that we leave a value on the stack anyway (old Edge's validation get unhappy otherwise)
						if(!fTy->getReturnType()->isVoidTy())
							compileTypedZero(code, fTy->getReturnType());
					}
				}
				else
				{
					llvm::errs() << "warning: Undefined function " << calledFunc->getName() << " called\n";
					encodeInst(WasmOpcode::UNREACHABLE, code);
					return true;
				}
			}
			else
			{
				if (linearHelper.getFunctionTables().count(fTy))
				{
					const auto& table = linearHelper.getFunctionTables().at(fTy);
					compileOperand(code, calledValue);
					if(isCheerpOS)
						EncodeReenterPosition();
					if(useTailCall)
						encodeInst(WasmU32U32Opcode::RETURN_CALL_INDIRECT, table.typeIndex, 0, code);
					else
						encodeInst(WasmU32U32Opcode::CALL_INDIRECT, table.typeIndex, 0, code);
				}
				else
				{
					encodeInst(WasmOpcode::UNREACHABLE, code);
					if(!fTy->getReturnType()->isVoidTy())
						compileTypedZero(code, fTy->getReturnType());
					return true;
				}
			}

			if(useTailCall || ci.getType()->isVoidTy())
				return true;
			break;
		}
		case Instruction::FCmp:
		{
			const CmpInst& ci = cast<CmpInst>(I);
			compileFCmp(ci.getOperand(0), ci.getOperand(1), ci.getPredicate(), code);
			break;
		}
		case Instruction::FRem:
		{
			// No FRem in wasm, implement manually
			// frem x, y -> fsub (x, fmul( ftrunc ( fdiv (x, y) ), y ) )
			compileOperand(code, I.getOperand(0));
			compileOperand(code, I.getOperand(0));
			compileOperand(code, I.getOperand(1));
#define BINOPF(name) \
			if (I.getType()->isFloatTy()) { \
				encodeInst(WasmOpcode::F32_##name, code); \
			} \
			else if (I.getType()->isDoubleTy()) { \
				encodeInst(WasmOpcode::F64_##name, code); \
			} else { \
				llvm_unreachable("unsupported type"); \
			}
			BINOPF(  DIV)
			BINOPF(TRUNC)
			compileOperand(code, I.getOperand(1));
			BINOPF(  MUL)
			BINOPF(  SUB)
#undef BINOPF
			break;
		}
		case Instruction::GetElementPtr:
		{
			compileGEP(code, &I);
			break;
		}
		case Instruction::ICmp:
		{
			const ICmpInst& ci = cast<ICmpInst>(I);
			ICmpInst::Predicate p = ci.getPredicate();
			compileICmp(ci, p, code);
			break;
		}
		case Instruction::ExtractValue:
		{
			const auto& EV = cast<ExtractValueInst>(I);
			assert(EV.getNumIndices() == 1);
			compileAggregateElem(code, EV.getAggregateOperand(), EV.getIndices()[0]);
			break;
		}
		case Instruction::InsertValue:
		{
			const auto& IV = cast<InsertValueInst>(I);
			assert(IV.getNumIndices() == 1);
			uint32_t newIdx = IV.getIndices()[0];
			for(const auto& ie: getInstElems(&IV, PA))
			{
				if(ie.structIdx == newIdx)
				{
					compileOperand(code, IV.getOperand(1));
				}
				else
				{
					compileAggregateElem(code, IV.getAggregateOperand(), ie.structIdx);
				}
			}
			break;
		}
		case Instruction::Load:
		{
			const LoadInst& li = cast<LoadInst>(I);
			if(GlobalVariable* ptrGV = dyn_cast<GlobalVariable>(li.getOperand(0)))
			{
				auto it = globalizedGlobalsIDs.find(ptrGV);
				if(it != globalizedGlobalsIDs.end())
				{
					// We can encode this as a get_global
					encodeInst(WasmU32Opcode::GET_GLOBAL, it->second, code);
					break;
				}
			}
			compileLoad(code, li, /*signExtend*/isSignedLoad(&li));
			break;
		}
		case Instruction::PtrToInt:
		{
			compileOperand(code, I.getOperand(0));
			if (I.getType()->isIntegerTy(64))
				encodeInst(WasmOpcode::I64_EXTEND_I32_U, code);
			break;
		}
		case Instruction::Store:
		{
			const StoreInst& si = cast<StoreInst>(I);
			const Value* ptrOp=si.getPointerOperand();
			const Value* valOp=si.getValueOperand();
			if(const GlobalVariable* ptrGV = dyn_cast<GlobalVariable>(ptrOp))
			{
				auto it = globalizedGlobalsIDs.find(ptrGV);
				if(it != globalizedGlobalsIDs.end())
				{
					// We can encode this as a set_global
					compileOperand(code, valOp);
					encodeInst(WasmU32Opcode::SET_GLOBAL, it->second, code);
					break;
				}
			}
			compileStore(code, si);
			break;
		}
		case Instruction::Switch:
			break;
		case Instruction::Trunc:
		{
			compileOperand(code, I.getOperand(0));
			if (I.getOperand(0)->getType()->isIntegerTy(64))
				encodeInst(WasmOpcode::I32_WRAP_I64, code);
			else if (const FixedVectorType* srcVecType = dyn_cast<FixedVectorType>(I.getOperand(0)->getType()))
			{
				// The source and the destination use the same lanes, and the part of the
				// lane above the element is not defined: there is nothing to do.
				// A vector of booleans has all the bits of the element set for true, like
				// the result of a comparison, so we extend the low bit to the element.
				if (I.getType()->getScalarSizeInBits() == 1)
					encodeVectorSignExtension(code, srcVecType->getScalarSizeInBits(), 1);
			}
			break;
		}
		case Instruction::Ret:
		{
			const ReturnInst& ri = cast<ReturnInst>(I);
			Value* retVal = ri.getReturnValue();
			if(retVal)
			{
				// NOTE: If the retValue is inlineable we must render it here
				//       If 'isReturnPartOfTailCall' return true then retVal must be a CallInst
				//       so blindly casting it to Instruction is safe
				if(isReturnPartOfTailCall(ri) && !isInlineable(*cast<Instruction>(retVal)))
					break;
				compileOperand(code, I.getOperand(0));
			}
			break;
		}
		case Instruction::Select:
		{
			const SelectInst& si = cast<SelectInst>(I);
			auto* Ty = si.getType();
			auto* STy = dyn_cast<StructType>(Ty);
			for(const auto& ie: getInstElems(&si, PA))
			{
				if(STy)
				{
					compileAggregateElem(code, si.getTrueValue(), ie.structIdx);
					compileAggregateElem(code, si.getFalseValue(), ie.structIdx);
				}
				else
				{
					compileOperand(code, si.getTrueValue());
					compileOperand(code, si.getFalseValue());
				}
				compileCondition(code, si.getCondition(), /*booleanInvert*/false);
				if (si.getCondition()->getType()->isVectorTy())
				{
					Type* elementType = cast<FixedVectorType>(Ty)->getElementType();
					encodeVectorBooleanExtension(code, si.getCondition(), targetData.getTypeSizeInBits(elementType));
					encodeInst(WasmSIMDOpcode::V128_BITSELECT, code);
				}
				else
					encodeInst(WasmOpcode::SELECT, code);
			}
			break;
		}
		case Instruction::SExt:
		{
			const Value* op = I.getOperand(0);
			compileOperand(code, op);
			if (const FixedVectorType* destVecType = dyn_cast<FixedVectorType>(I.getType()))
			{
				// The element is in the low bits of its lane. The shifts work on lanes
				// as wide as the destination element, the rest is not defined anyway.
				const unsigned srcWidth = op->getType()->getScalarSizeInBits();
				const unsigned destWidth = destVecType->getScalarSizeInBits();
				if (srcWidth == 1)
					encodeVectorBooleanExtension(code, op, destWidth);
				else
					encodeVectorSignExtension(code, destWidth, srcWidth);
				break;
			}
			if(!isSignedLoad(op))
			{
				uint32_t bitWidth = I.getOperand(0)->getType()->getIntegerBitWidth();
				if (bitWidth < 32)
				{
					encodeInst(WasmS32Opcode::I32_CONST, 32-bitWidth, code);
					encodeInst(WasmOpcode::I32_SHL, code);
					encodeInst(WasmS32Opcode::I32_CONST, 32-bitWidth, code);
					encodeInst(WasmOpcode::I32_SHR_S, code);
				}
			}
			// TODO convert directly to i64 without passing from i32
			if (I.getType()->isIntegerTy(64))
				encodeInst(WasmOpcode::I64_EXTEND_S_I32, code);
			break;
		}
		case Instruction::FPToSI:
		{
			if (I.getType()->isVectorTy())
			{
				compileOperand(code, I.getOperand(0));
				encodeVectorFPToInt(code, cast<CastInst>(I), true);
				break;
			}
			// Wasm opcodes traps on invalid values, we need to do an explicit check if requested
			if(!AvoidWasmTraps)
			{
				compileOperand(code, I.getOperand(0));
				if(I.getOperand(0)->getType()->isFloatTy())
				{
					if (I.getType()->isIntegerTy(64))
						encodeInst(WasmOpcode::I64_TRUNC_S_F32, code);
					else
						encodeInst(WasmOpcode::I32_TRUNC_S_F32, code);
				}
				else
				{
					if (I.getType()->isIntegerTy(64))
						encodeInst(WasmOpcode::I64_TRUNC_S_F64, code);
					else
						encodeInst(WasmOpcode::I32_TRUNC_S_F64, code);
				}
			}
			else if (I.getOperand(0)->getType()->isFloatTy())
			{
				int bits = I.getType()->getIntegerBitWidth();
				float threshold = bits == 64 ? (1ull << 63) : (1ull << 31);
				int typeVal = bits == 64 ? 0x7e : 0x7f;

				compileOperand(code, I.getOperand(0));
				encodeInst(WasmOpcode::F32_ABS, code);
				encodeInst(WasmOpcode::F32_CONST, code);
				encodeF32(threshold, code);
				// Use LT here, we are using the first invalid positive integer as the limit value
				encodeInst(WasmOpcode::F32_LT, code);
				encodeInst(WasmU32Opcode::IF, typeVal, code);
				compileOperand(code, I.getOperand(0));
				if (bits == 64)
					encodeInst(WasmOpcode::I64_TRUNC_S_F32, code);
				else
					encodeInst(WasmOpcode::I32_TRUNC_S_F32, code);
				encodeInst(WasmOpcode::ELSE, code);
				// We excluded the valid INT32_MIN in the range above, but in the undefined case we use it unconditionally
				if (bits == 64)
					encodeInst(WasmS64Opcode::I64_CONST, INT64_MIN, code);
				else
					encodeInst(WasmS32Opcode::I32_CONST, INT32_MIN, code);
				encodeInst(WasmOpcode::END, code);
			}
			else
			{
				int bits = I.getType()->getIntegerBitWidth();
				float threshold = bits == 64 ? (1ull << 63) : (1ull << 31);
				int typeVal = bits == 64 ? 0x7e : 0x7f;

				compileOperand(code, I.getOperand(0));
				encodeInst(WasmOpcode::F64_ABS, code);
				encodeInst(WasmOpcode::F32_CONST, code);
				encodeF32(threshold, code);
				encodeInst(WasmOpcode::F64_PROMOTE_F32, code);
				// Use LT here, we are using the first invalid positive integer as the limit value
				encodeInst(WasmOpcode::F64_LT, code);
				encodeInst(WasmU32Opcode::IF, typeVal, code);
				compileOperand(code, I.getOperand(0));
				if (bits == 64)
					encodeInst(WasmOpcode::I64_TRUNC_S_F64, code);
				else
					encodeInst(WasmOpcode::I32_TRUNC_S_F64, code);
				encodeInst(WasmOpcode::ELSE, code);
				// We excluded the valid INT32_MIN in the range above, but in the undefined case we use it unconditionally
				if (bits == 64)
					encodeInst(WasmS64Opcode::I64_CONST, INT64_MIN, code);
				else
					encodeInst(WasmS32Opcode::I32_CONST, INT32_MIN, code);
				encodeInst(WasmOpcode::END, code);
			}
			break;
		}
		case Instruction::FPToUI:
		{
			if (I.getType()->isVectorTy())
			{
				compileOperand(code, I.getOperand(0));
				encodeVectorFPToInt(code, cast<CastInst>(I), false);
				break;
			}
			// Wasm opcodes traps on invalid values, we need to do an explicit check if requested
			if(!AvoidWasmTraps)
			{
				compileOperand(code, I.getOperand(0));
				if(I.getOperand(0)->getType()->isFloatTy())
				{
					if (I.getType()->isIntegerTy(64))
						encodeInst(WasmOpcode::I64_TRUNC_U_F32, code);
					else
						encodeInst(WasmOpcode::I32_TRUNC_U_F32, code);
				}
				else
				{
					if (I.getType()->isIntegerTy(64))
						encodeInst(WasmOpcode::I64_TRUNC_U_F64, code);
					else
						encodeInst(WasmOpcode::I32_TRUNC_U_F64, code);
				}
			}
			else if (I.getOperand(0)->getType()->isFloatTy())
			{
				int bits = I.getType()->getIntegerBitWidth();
				float threshold = bits == 64 ? 18446744073709551616.0 : 4294967296.0;
				int typeVal = bits == 64 ? 0x7e : 0x7f;

				compileOperand(code, I.getOperand(0));
				encodeInst(WasmOpcode::F32_CONST, code);
				encodeF32(threshold, code);
				// Use LT here, we are using the first invalid positive integer as the limit value
				encodeInst(WasmOpcode::F32_LT, code);
				// Also compare against 0
				compileOperand(code, I.getOperand(0));
				encodeInst(WasmOpcode::F32_CONST, code);
				encodeF32(0, code);
				encodeInst(WasmOpcode::F32_GE, code);
				encodeInst(WasmOpcode::I32_AND, code);
				encodeInst(WasmU32Opcode::IF, typeVal, code);
				compileOperand(code, I.getOperand(0));
				if (bits == 64)
					encodeInst(WasmOpcode::I64_TRUNC_U_F32, code);
				else
					encodeInst(WasmOpcode::I32_TRUNC_U_F32, code);
				encodeInst(WasmOpcode::ELSE, code);
				if (bits == 64)
					encodeInst(WasmS64Opcode::I64_CONST, 0, code);
				else
					encodeInst(WasmS32Opcode::I32_CONST, 0, code);
				encodeInst(WasmOpcode::END, code);
			}
			else
			{
				int bits = I.getType()->getIntegerBitWidth();
				float threshold = bits == 64 ? 18446744073709551616.0 : 4294967296.0;
				int typeVal = bits == 64 ? 0x7e : 0x7f;

				compileOperand(code, I.getOperand(0));
				encodeInst(WasmOpcode::F32_CONST, code);
				encodeF32(threshold, code);
				encodeInst(WasmOpcode::F64_PROMOTE_F32, code);
				// Use LT here, we are using the first invalid positive integer as the limit value
				encodeInst(WasmOpcode::F64_LT, code);
				// Also compare against 0
				compileOperand(code, I.getOperand(0));
				encodeInst(WasmOpcode::F32_CONST, code);
				encodeF32(0, code);
				encodeInst(WasmOpcode::F64_PROMOTE_F32, code);
				encodeInst(WasmOpcode::F64_GE, code);
				encodeInst(WasmOpcode::I32_AND, code);
				encodeInst(WasmU32Opcode::IF, typeVal, code);
				compileOperand(code, I.getOperand(0));
				if (bits == 64)
					encodeInst(WasmOpcode::I64_TRUNC_U_F64, code);
				else
					encodeInst(WasmOpcode::I32_TRUNC_U_F64, code);
				encodeInst(WasmOpcode::ELSE, code);
				if (bits == 64)
					encodeInst(WasmS64Opcode::I64_CONST, 0, code);
				else
					encodeInst(WasmS32Opcode::I32_CONST, 0, code);
				encodeInst(WasmOpcode::END, code);
			}
			break;
		}
		case Instruction::SIToFP:
		{
			assert(I.getOperand(0)->getType()->isIntegerTy() || I.getOperand(0)->getType()->isVectorTy());
			compileOperand(code, I.getOperand(0));
			if (I.getOperand(0)->getType()->isVectorTy())
			{
				encodeVectorIntToFP(code, cast<CastInst>(I), true);
				break;
			}
			uint32_t bitWidth = I.getOperand(0)->getType()->getIntegerBitWidth();
			if(bitWidth < 32)
			{
				// Sign extend
				encodeInst(WasmS32Opcode::I32_CONST, 32-bitWidth, code);
				encodeInst(WasmOpcode::I32_SHL, code);
				encodeInst(WasmS32Opcode::I32_CONST, 32-bitWidth, code);
				encodeInst(WasmOpcode::I32_SHR_S, code);
			}
			if (I.getType()->isDoubleTy()) {
				if (bitWidth == 64)
					encodeInst(WasmOpcode::F64_CONVERT_S_I64, code);
				else
					encodeInst(WasmOpcode::F64_CONVERT_S_I32, code);
			} else {
				assert(I.getType()->isFloatTy());
				if (bitWidth == 64)
					encodeInst(WasmOpcode::F32_CONVERT_S_I64, code);
				else
					encodeInst(WasmOpcode::F32_CONVERT_S_I32, code);
			}
			break;
		}
		case Instruction::UIToFP:
		{
			assert(I.getOperand(0)->getType()->isIntegerTy() || I.getOperand(0)->getType()->isVectorTy());
			compileOperand(code, I.getOperand(0));
			if (I.getOperand(0)->getType()->isVectorTy())
			{
				encodeVectorIntToFP(code, cast<CastInst>(I), false);
				break;
			}
			uint32_t bitWidth = I.getOperand(0)->getType()->getIntegerBitWidth();
			if(bitWidth < 32)
			{
				encodeInst(WasmS32Opcode::I32_CONST, getMaskForBitWidth(bitWidth), code);
				encodeInst(WasmOpcode::I32_AND, code);
			}
			if (I.getType()->isDoubleTy()) {
				if (bitWidth == 64)
					encodeInst(WasmOpcode::F64_CONVERT_U_I64, code);
				else
					encodeInst(WasmOpcode::F64_CONVERT_U_I32, code);
			} else {
				assert(I.getType()->isFloatTy());
				if (bitWidth == 64)
					encodeInst(WasmOpcode::F32_CONVERT_U_I64, code);
				else
					encodeInst(WasmOpcode::F32_CONVERT_U_I32, code);
			}
			break;
		}
		case Instruction::FPTrunc:
		{
			if (I.getType()->isVectorTy())
			{
				const FixedVectorType* srcVecType = cast<FixedVectorType>(I.getOperand(0)->getType());
				const FixedVectorType* destVecType = cast<FixedVectorType>(I.getType());
				assert(destVecType->getElementType()->isFloatTy());
				assert(srcVecType->getElementType()->isDoubleTy());
				compileOperand(code, I.getOperand(0));
				encodeInst(WasmSIMDOpcode::F32x4_DEMOTE_F64x2_ZERO, code);
				encodeLoadingShuffle(code, destVecType);
				break;
			}
			assert(I.getType()->isFloatTy());
			assert(I.getOperand(0)->getType()->isDoubleTy());
			compileOperand(code, I.getOperand(0));
			encodeInst(WasmOpcode::F32_DEMOTE_F64, code);
			break;
		}
		case Instruction::FPExt:
		{
			if (I.getType()->isVectorTy())
			{
				const FixedVectorType* srcVecType = cast<FixedVectorType>(I.getOperand(0)->getType());
				const FixedVectorType* destVecType = cast<FixedVectorType>(I.getType());
				assert(srcVecType->getElementType()->isFloatTy());
				assert(destVecType->getElementType()->isDoubleTy());
				compileOperand(code, I.getOperand(0));
				encodeStoringShuffle(code, srcVecType);
				encodeInst(WasmSIMDOpcode::F64x2_PROMOTE_LOW_F32x4, code);
				break;
			}
			assert(I.getType()->isDoubleTy());
			assert(I.getOperand(0)->getType()->isFloatTy());
			compileOperand(code, I.getOperand(0));
			encodeInst(WasmOpcode::F64_PROMOTE_F32, code);
			break;
		}
		case Instruction::ZExt:
		{
			if (const FixedVectorType* srcVecType = dyn_cast<FixedVectorType>(I.getOperand(0)->getType()))
			{
				compileOperand(code, I.getOperand(0));
				// The source and the destination use the same lanes, but the part of the
				// lane above the source element is not defined. A boolean has all the bits
				// of its element set for true, and keeps the low one.
				encodeVectorElementMask(code, srcVecType->getNumElements(), srcVecType->getScalarSizeInBits());
				break;
			}
			compileUnsignedInteger(code, I.getOperand(0));
			if (I.getType()->isIntegerTy(64))
				encodeInst(WasmOpcode::I64_EXTEND_I32_U, code);
			break;
		}
		case Instruction::IntToPtr:
		{
			compileOperand(code, I.getOperand(0));
			if (I.getType()->isIntegerTy(64))
				encodeInst(WasmOpcode::I64_EXTEND_I32_U, code);
			break;
		}
		case Instruction::Unreachable:
		{
			encodeInst(WasmOpcode::UNREACHABLE, code);
			break;
		}
		case Instruction::ExtractElement:
		{
			encodeExtractLane(code, cast<ExtractElementInst>(I));
			break;
		}
		case Instruction::InsertElement:
		{
			encodeReplaceLane(code, cast<InsertElementInst>(I));
			break;
		}
		case Instruction::ShuffleVector:
		{
			const ShuffleVectorInst& svi = cast<ShuffleVectorInst>(I);
			compileOperand(code, svi.getOperand(0));
			compileOperand(code, svi.getOperand(1));
			encodeInst(WasmSIMDOpcode::I8x16_SHUFFLE, code);
			// A vector with fewer than 128 bits keeps each element in the low bits of a
			// lane of 128 / N bits. The result can have a different number of elements
			// than the operands, and then lanes of a different size: each element moves
			// from its lane in the operands to its lane in the result.
			const FixedVectorType* opType = cast<FixedVectorType>(svi.getOperand(0)->getType());
			const FixedVectorType* resType = cast<FixedVectorType>(svi.getType());
			const unsigned opLaneBytes = 16 / opType->getNumElements();
			const unsigned resLaneBytes = 16 / resType->getNumElements();
			const bool isBoolean = resType->getScalarSizeInBits() == 1;
			for (unsigned i = 0; i < 16; i++)
			{
				const unsigned byte = i % resLaneBytes;
				const int maskValue = svi.getMaskValue(i / resLaneBytes);
				// The lanes of the second operand follow the ones of the first.
				// An undefined element and the part of a lane above the element can be anything.
				unsigned result = 0;
				if (maskValue != llvm::UndefMaskElem)
				{
					// A comparison always sets the low byte, the rest depends on the compared type
					if (isBoolean)
						result = maskValue * opLaneBytes;
					else if (byte < opLaneBytes)
						result = maskValue * opLaneBytes + byte;
				}
				assert(result < 32);
				code << static_cast<char>(result);
			}
			break;
		}
		case Instruction::AtomicRMW:
		{
			const AtomicRMWInst& ai = cast<AtomicRMWInst>(I);
			const Type* opType = ai.getOperand(1)->getType();
			assert(opType->isIntegerTy());
			const Value* ptrOp = ai.getPointerOperand();
			const Value* valOp = ai.getValOperand();
			uint32_t offset = compileLoadStorePointer(code, ptrOp);
			compileOperand(code, valOp);
			switch (ai.getOperation())
			{
#define ATOMICBINOP(Ty, name) \
				case AtomicRMWInst::Ty: \
				{ \
					if (opType->isIntegerTy(64)) \
						encodeInst(WasmThreadsU32U32Opcode::I64_ATOMIC_RMW_##name, 0x3, offset, code); \
					else if (opType->isIntegerTy(32)) \
						encodeInst(WasmThreadsU32U32Opcode::I32_ATOMIC_RMW_##name, 0x2, offset, code); \
					else if (opType->isIntegerTy(16)) \
						encodeInst(WasmThreadsU32U32Opcode::I32_ATOMIC_RMW16_##name##_U, 0x1, offset, code); \
					else if (opType->getPrimitiveSizeInBits() <= 8) \
						encodeInst(WasmThreadsU32U32Opcode::I32_ATOMIC_RMW8_##name##_U, 0x0, offset, code); \
					else \
						llvm::report_fatal_error("Unknown bitwidth for AtomicRMW inst"); \
					break; \
				}
				ATOMICBINOP( Add,  ADD)
				ATOMICBINOP( Sub,  SUB)
				ATOMICBINOP( And,  AND)
				ATOMICBINOP(  Or,   OR)
				ATOMICBINOP( Xor,  XOR)
				ATOMICBINOP(Xchg, XCHG)
#undef ATOMICBINOP
				default:
				{
					llvm::report_fatal_error("Atomic opcode not supported");
				}
			}
			break;
		}
		case Instruction::AtomicCmpXchg:
		{
			const AtomicCmpXchgInst& ai = cast<AtomicCmpXchgInst>(I);
			const Value* ptrOp = ai.getPointerOperand();
			const Value* compareOp = ai.getCompareOperand();
			const Value* newValOp = ai.getNewValOperand();
			const Type* t = compareOp->getType();
			uint32_t offset = compileLoadStorePointer(code, ptrOp);
			// We use compileOperand on the compareOp twice, but this is safe because
			// the compareOp of a cmpxchg instruction will never be inlined.
			compileOperand(code, compareOp);
			compileOperand(code, newValOp);
			if (t->isIntegerTy(8))
				encodeInst(WasmThreadsU32U32Opcode::I32_ATOMIC_RMW8_CMPXCHG_U, 0x0, offset, code);
			else if (t->isIntegerTy(16))
				encodeInst(WasmThreadsU32U32Opcode::I32_ATOMIC_RMW16_CMPXCHG_U, 0x1, offset, code);
			else if (t->isIntegerTy(32))
				encodeInst(WasmThreadsU32U32Opcode::I32_ATOMIC_RMW_CMPXCHG, 0x2, offset, code);
			else if (t->isIntegerTy(64))
				encodeInst(WasmThreadsU32U32Opcode::I64_ATOMIC_RMW_CMPXCHG, 0x3, offset, code);
			else
				llvm::report_fatal_error("Atomic cmpxchg only allowed on integers");
			// Do not duplicate the result and render the comparison if this instruction has no uses.
			// We do however have to push a garbage constant onto the stack, because
			// compileInstructionAndSet will drop 2 times (since there are 2 registers for this).
			if (I.use_empty())
			{
				encodeInst(WasmS32Opcode::I32_CONST, 0, code);
				break;
			}
			// Now compile the second part of this two-register operation, the comparison between
			// the original (loaded) value and the comparison value.
			uint32_t idx = registerize.getRegisterId(&ai, 0, edgeContext);
			uint32_t localId = localMap.at(idx);
			encodeInst(WasmU32Opcode::TEE_LOCAL, localId, code);
			encodeInst(WasmU32Opcode::GET_LOCAL, localId, code);
			compileOperand(code, compareOp);
			if (t->isIntegerTy(64))
				encodeInst(WasmOpcode::I64_EQ, code);
			else
				encodeInst(WasmOpcode::I32_EQ, code);
			break;
		}
		case Instruction::Fence:
		{
			// The FENCE opcode currently requires an immediate set to 0.
			encodeInst(WasmThreadsU32Opcode::ATOMIC_FENCE, 0, code);
			break;
		}
		default:
		{
#ifndef NDEBUG
			I.dump();
#endif
			llvm::errs() << "\tImplement inst " << I.getOpcodeName() << '\n';
		}
	}
	return false;
}

// CheerpOS needs to observe the frame of functions that are stopped at a call (fork, longjmp),
// and the same is true for code that scans the stack. For this purpose local N of a function is
// stored in slot N of its locals stack, each slot being 8 bytes. We only store values that are
// live across a call that can observe the frame (see Registerize::isLiveAcrossCalls), right
// after they are assigned. The slots of the other values are never read and contain stale data.
// The address of the locals stack is needed for every store, but there are no explicit uses in
// the IR. We keep it in a reserved local, so that it stays valid for the whole function.
void CheerpWasmWriter::compileLocalStore(WasmBuffer& code, const llvm::Value* v, bool stackIsEmpty)
{
	auto encodeStore = [&](llvm::Type* ty, uint32_t localId) {
		assert(localId < (currentFun->arg_size() + localMap.size()));
		uint32_t offset = localId * 8;
		if(ty->isIntegerTy(64))
			encodeInst(WasmU32U32Opcode::I64_STORE, 3, offset, code);
		else if(ty->isIntegerTy() || ty->isPointerTy())
			encodeInst(WasmU32U32Opcode::I32_STORE, 2, offset, code);
		else if (ty->isDoubleTy())
			encodeInst(WasmU32U32Opcode::F64_STORE, 3, offset, code);
		else if (ty->isFloatTy())
			encodeInst(WasmU32U32Opcode::F32_STORE, 2, offset, code);
		else
			report_fatal_error("Unsupported value type in the locals stack");
	};
	llvm::Type* valueType = v->getType();
	// A slot is 8 bytes and cannot hold a vector, and the CheerpOS interpreter cannot deal with
	// v128 anyway, so vectors are not stored. This only matters if the function is stopped at
	// a fork while a vector is live. The proper fix needs wider slots, or to keep such vectors
	// in the linear stack.
	if(valueType->isVectorTy())
		return;
	// We might be in the middle of rendering another instruction, with its operands on the stack.
	// Make sure the values are loaded from their locals
	teeLocals.addIndentation(code);
	if(const Argument* arg = dyn_cast<Argument>(v))
	{
		encodeInst(WasmU32Opcode::GET_LOCAL, localsStackReservedLocal, code);
		compileOperand(code, v);
		encodeStore(valueType, arg->getArgNo());
	}
	else if(StructType* STy = dyn_cast<StructType>(valueType))
	{
		// Aggregates are expanded to multiple local registers; store each element.
		const Instruction* inst = cast<Instruction>(v);
		for(const auto& ie : getInstElems(inst, PA))
		{
			encodeInst(WasmU32Opcode::GET_LOCAL, localsStackReservedLocal, code);
			compileAggregateElem(code, v, ie.structIdx);
			uint32_t regId = registerize.getRegisterId(inst, ie.totalIdx, EdgeContext::emptyContext());
			encodeStore(STy->getElementType(ie.structIdx), localMap.at(regId));
		}
	}
	else
	{
		const Instruction* inst = cast<Instruction>(v);
		encodeInst(WasmU32Opcode::GET_LOCAL, localsStackReservedLocal, code);
		compileOperand(code, v);
		encodeStore(valueType, localMap.at(registerize.getRegisterId(inst, 0, EdgeContext::emptyContext())));
	}
	teeLocals.decreaseIndentation(code, /*performCheck*/false);
	// Same as after assigning a local, the next instruction might take the value from the stack
	if(stackIsEmpty)
		teeLocals.instructionStart(code);
}

// This must be called after the local of an instruction has been set
void CheerpWasmWriter::compileLocalStoresAfter(WasmBuffer& code, const llvm::Instruction& I)
{
	if(!registerize.isLiveAcrossCalls(&I))
		return;
	// The address is available as soon as the intrinsic has been rendered, the values
	// assigned before are stored there
	if(compiled.count(currentLocalsStack))
		compileLocalStore(code, &I);
	else
		delayedLocalStores.push_back(&I);
}

void CheerpWasmWriter::compileInstructionAndSet(WasmBuffer& code, const llvm::Instruction& I)
{
	if (compiled.count(&I) || I.getParent() != currentBB)
		return;
	if (isa<PHINode>(&I) || isInlineable(I))
		return;
	if(const IntrinsicInst* II=dyn_cast<IntrinsicInst>(&I))
	{
		//Skip some kind of intrinsics
		if(II->getIntrinsicID()==Intrinsic::lifetime_start ||
			II->getIntrinsicID()==Intrinsic::lifetime_end ||
			II->getIntrinsicID()==Intrinsic::invariant_start ||
			II->getIntrinsicID()==Intrinsic::invariant_end ||
			II->getIntrinsicID()==Intrinsic::dbg_declare ||
			II->getIntrinsicID()==Intrinsic::dbg_value ||
			II->getIntrinsicID()==Intrinsic::dbg_label ||
			II->getIntrinsicID()==Intrinsic::assume ||
			II->getIntrinsicID()==Intrinsic::experimental_noalias_scope_decl)
		{
			return;
		}
	}

	const bool needsSubStack = teeLocals.needsSubStack(code);

	if (needsSubStack)
		teeLocals.addIndentation(code);

	auto lastUsedCandidate = teeLocals.lastUsed();

	flushMemoryDependencies(code, I);

	assert(compiled.count(&I) == 0);
	compiled.insert(&I);
	const bool ret = compileInstruction(code, I);

	flushSetLocalDependencies(code, I);

	teeLocals.removeConsumed(lastUsedCandidate);

	if (needsSubStack)
		teeLocals.decreaseIndentation(code, /*performCheck*/false);

	if(!ret && !I.getType()->isVoidTy())
	{
		SmallVector<InstElem, 2> elems(getInstElems(&I, PA));
		for(auto it = elems.rbegin(); it != elems.rend(); ++it)
		{
			if(I.use_empty()) {
				encodeInst(WasmOpcode::DROP, code);
			} else {
				uint32_t reg = registerize.getRegisterId(&I, it->totalIdx, edgeContext);
				uint32_t local = localMap.at(reg);
				// TODO: figure out how to deal with tee locals and aggregates
				if(!I.getType()->isStructTy())
					teeLocals.addCandidate(&I, /*isInstructionAssigment*/true, local, code.tell());
				encodeInst(WasmU32Opcode::SET_LOCAL, local, code);
			}
		}
	}
	teeLocals.instructionStart(code);
	if(currentLocalsStack && !ret && !I.getType()->isVoidTy() && !I.use_empty())
		compileLocalStoresAfter(code, I);
}

bool CheerpWasmWriter::shouldDefer(const llvm::Instruction* I) const
{
	// Figure out if we can defer this instruction for a gain
	// Must have a user in the same BB (this also automatically deals with instruction without users
	bool hasUserInSameBlock = false;
	for(const User* u: I->users())
	{
		if(cast<Instruction>(u)->getParent() == currentBB)
		{
			hasUserInSameBlock = true;
			break;
		}
	}
	return !hasUserInSameBlock;
}

void CheerpWasmWriter::compileBB(WasmBuffer& code, const BasicBlock& BB, const PHINode* phiHandledAsResult)
{
	assert(localsDependencies.empty());
	assert(memoryDependencies.empty());
	assert(!currentBB);
	currentBB = &BB;
	assert(deferred.empty());
	BasicBlock::const_iterator I=BB.begin();
	BasicBlock::const_iterator IE=BB.end();
	const llvm::Instruction* lastStoreLike = nullptr;
	std::vector<const llvm::Instruction*> instructionsLoadLike;
	llvm::DenseMap<uint32_t, std::vector<const Instruction*>> getLocalFromRegister;
	llvm::DenseMap<uint32_t, const Instruction*> lastAssignedToRegister;

	if (phiHandledAsResult)
	{
		//Here we need to assign the PHI handled via Wasm's generalized block results

		const uint32_t reg = registerize.getRegisterId(phiHandledAsResult, 0, EdgeContext::emptyContext());
		const uint32_t local = localMap.at(reg);
		teeLocals.addCandidate(phiHandledAsResult, /*isInstructionAssigment*/true, local, code.tell());
		encodeInst(WasmU32Opcode::SET_LOCAL, local, code);

		teeLocals.instructionStart(code);
	}

	// CheerpOS: Store the phis at the beginning of the block, after they have been assigned
	// on the incoming edges. The block is never removed by the token optimizer in this case.
	if(currentLocalsStack)
	{
		for(const PHINode& phi: BB.phis())
		{
			if(registerize.isLiveAcrossCalls(&phi))
				compileLocalStore(code, &phi);
		}
	}
	// CheerpOS: Keep track of the instructions rendered since the last call that can observe the
	// frame, and of the instruction that renders such call. We must not move instructions across
	// these calls, since Registerize computes liveness across them assuming the order of the block.
	const llvm::Instruction* lastFrameObserver = nullptr;
	std::vector<const llvm::Instruction*> sinceFrameObserver;

	for(;I!=IE;++I)
	{
		//Calculate dependencies for each get local in a tree of inlineable instructions
		if(I->getOpcode()!=Instruction::PHI)
		{
			std::vector<const llvm::Instruction*> queue;
			queue.push_back(&*I);
			while (!queue.empty())
			{
				const llvm::Instruction* curr = queue.back();
				queue.pop_back();
				for (const auto& op : curr->operands())
				{
					if (!isa<Instruction>(op))
						continue;
					const llvm::Instruction* next = cast<Instruction>(op);
					if (registerize.hasRegisters(next))
					{
						// An aggregate has a register for each element. We do not track which
						// elements are actually read, so we consider all of them
						for (const uint32_t ID : registerize.getAllRegisterIds(next, edgeContext))
						{
							if (lastAssignedToRegister.count(ID))
								localsDependencies[&*I].insert(lastAssignedToRegister[ID]);
							getLocalFromRegister[ID].push_back(&*I);
						}
					}
					else
						queue.push_back(next);
				}
			}
		}

		//Calculate dependencies for a setLocal, that is all getLocal done on the previously set setLocal for the same ID
		//Note that this HAS to be performed also for PHI
		if (registerize.hasRegisters(&*I))
		{
			assert(!isInlineable(*I));

			// An aggregate assigns a register for each element
			for (const uint32_t ID : registerize.getAllRegisterIds(&*I, edgeContext))
			{
				std::vector<const llvm::Instruction*> queue(getLocalFromRegister[ID].begin(), getLocalFromRegister[ID].end());
				while (!queue.empty())
				{
					const llvm::Instruction* curr = queue.back();
					queue.pop_back();
					if (!isInlineable(*curr))
						localsDependencies[&*I].insert(curr);
					else
					{
						for (const User* User : curr->users())
						{
							const llvm::Instruction* next = cast<Instruction>(User);
							if (!isa<PHINode>(next) && next->getParent() == currentBB)
								queue.push_back(next);
						}
					}
				}
				getLocalFromRegister[ID].clear();

				lastAssignedToRegister[ID] = &*I;
			}
		}

		if(I->getOpcode()==Instruction::PHI)
		{
			//Phis are manually handled
			continue;
		}
		if(const IntrinsicInst* II=dyn_cast<IntrinsicInst>(&(*I)))
		{
			//Skip some kind of intrinsics
			if(II->getIntrinsicID()==Intrinsic::lifetime_start ||
				II->getIntrinsicID()==Intrinsic::lifetime_end ||
				II->getIntrinsicID()==Intrinsic::dbg_declare ||
				II->getIntrinsicID()==Intrinsic::dbg_value ||
				II->getIntrinsicID()==Intrinsic::assume)
			{
				continue;
			}
		}

		if (!isInlineable(*I))
		{
			deferred.push_back(&*I);

			bool mayHaveSideEffects = I->mayHaveSideEffects();
			bool mayReadFromMemory = I->mayReadFromMemory();
			bool observesFrame = currentLocalsStack && isa<CallBase>(*I) && callCanObserveFrame(cast<CallBase>(*I));
			std::vector<const Instruction*> queue;
			for (auto & op : I->operands())
				if (isa<Instruction>(op))
					queue.push_back(cast<Instruction>(op));
			while (!queue.empty())
			{
				const Instruction* curr = queue.back();
				queue.pop_back();
				if (!isInlineable(*curr))
					continue;
				if (curr->mayReadFromMemory())
					mayReadFromMemory = true;
				if (curr->mayHaveSideEffects())
					mayHaveSideEffects = true;
				if (currentLocalsStack && isa<CallBase>(curr) && callCanObserveFrame(*cast<CallBase>(curr)))
					observesFrame = true;
				for (auto & op : curr->operands())
					if (isa<Instruction>(op))
						queue.push_back(cast<Instruction>(op));
			}

			if (currentLocalsStack)
			{
				if (lastFrameObserver)
					memoryDependencies[&*I].insert(lastFrameObserver);
				if (observesFrame)
				{
					for (auto& x: sinceFrameObserver)
						memoryDependencies[&*I].insert(x);
					sinceFrameObserver.clear();
					lastFrameObserver = &*I;
				}
				else
					sinceFrameObserver.push_back(&*I);
			}

			if (mayHaveSideEffects)
			{
				assert(isInlineable(*I) == false);
				if (lastStoreLike)
					memoryDependencies[&*I].insert(lastStoreLike);
				lastStoreLike = &*I;
				for (auto& x: instructionsLoadLike)
					memoryDependencies[&*I].insert(x);
				instructionsLoadLike.clear();
			}
			else if (mayReadFromMemory)
			{
				instructionsLoadLike.push_back(&*I);
				if (lastStoreLike)
					memoryDependencies[&*I].insert(lastStoreLike);
			}
		}
	}

	checkAndSanitizeDependencies(memoryDependencies);
	checkAndSanitizeDependencies(localsDependencies);

#ifdef STRESS_DEFERRED
	reverse(deferred.begin(), deferred.end()-1);
#endif
	renderDeferred(code, deferred);

	deferred.clear();
	currentBB = nullptr;
	localsDependencies.clear();
	memoryDependencies.clear();
}

void CheerpWasmWriter::renderDeferred(WasmBuffer& code, const vector<const llvm::Instruction*>& deferred)
{
	for (const llvm::Instruction* I : deferred)
	{
		if (shouldDefer(I))
			compileInstructionAndSet(code, *I);
	}
	for (const llvm::Instruction* I : deferred)
		compileInstructionAndSet(code, *I);
}

void CheerpWasmWriter::compileMethodLocals(WasmBuffer& code, const vector<int>& locals)
{
	uint32_t groups = (uint32_t) locals.at(Registerize::INTEGER) > 0;
	groups += (uint32_t) locals.at(Registerize::INTEGER64) > 0;
	groups += (uint32_t) locals.at(Registerize::DOUBLE) > 0;
	groups += (uint32_t) locals.at(Registerize::FLOAT) > 0;
	groups += (uint32_t) locals.at(Registerize::OBJECT) > 0;
	groups += (uint32_t) locals.at(Registerize::VECTOR) > 0;

	// Local declarations are compressed into a vector whose entries
	// consist of:
	//
	//   - a u32 `count',
	//   - a `ValType',
	//
	// denoting `count' locals of the same `ValType'.
	encodeULEB128(groups, code);

	if (locals.at(Registerize::INTEGER)) {
		encodeULEB128(locals.at(Registerize::INTEGER), code);
		encodeRegisterKind(Registerize::INTEGER, code);
	}

	if (locals.at(Registerize::INTEGER64)) {
		encodeULEB128(locals.at(Registerize::INTEGER64), code);
		encodeRegisterKind(Registerize::INTEGER64, code);
	}

	if (locals.at(Registerize::DOUBLE)) {
		encodeULEB128(locals.at(Registerize::DOUBLE), code);
		encodeRegisterKind(Registerize::DOUBLE, code);
	}

	if (locals.at(Registerize::FLOAT)) {
		encodeULEB128(locals.at(Registerize::FLOAT), code);
		encodeRegisterKind(Registerize::FLOAT, code);
	}

	if (locals.at(Registerize::OBJECT)) {
		encodeULEB128(locals.at(Registerize::OBJECT), code);
		encodeRegisterKind(Registerize::OBJECT, code);
	}

	if (locals.at(Registerize::VECTOR)) {
		encodeULEB128(locals.at(Registerize::VECTOR), code);
		encodeRegisterKind(Registerize::VECTOR, code);
	}
}

void CheerpWasmWriter::compileMethodParams(WasmBuffer& code, const FunctionType* fTy)
{
	uint32_t numArgs = fTy->getNumParams();
		encodeULEB128(numArgs, code);

	for(uint32_t i = 0; i < numArgs; i++)
		encodeValType(fTy->getParamType(i), code);
}

void CheerpWasmWriter::compileMethodResult(WasmBuffer& code, const Type* ty)
{
	if (ty->isVoidTy())
	{
		encodeULEB128(0, code);
	}
	else
	{
		encodeULEB128(1, code);
		encodeValType(ty, code);
	}
}

void CheerpWasmWriter::compileCondition(WasmBuffer& code, const llvm::Value* cond, bool booleanInvert)
{
	bool canInvertCond = isa<Instruction>(cond) && isInlineable(*cast<Instruction>(cond));

	if (cond->getType()->isVectorTy() && isa<ICmpInst>(cond))
	{
		const ICmpInst* ci = cast<ICmpInst>(cond);
		compileICmp(*ci, ci->getPredicate(), code);
	}
	else if(canInvertCond && isa<ICmpInst>(cond))
	{
		const ICmpInst* ci = cast<ICmpInst>(cond);
		CmpInst::Predicate p = ci->getPredicate();
		if(booleanInvert)
			p = CmpInst::getInversePredicate(p);
		Value* op0 = ci->getOperand(0);
		Value* op1 = ci->getOperand(1);
		if(ci->isCommutative() && isa<Constant>(op0))
		{
			// Move the constant on op1 to simplify the logic below
			std::swap(op0, op1);
		}
		// Optimize "if (a != 0)" to "if (a)" and "if (a == 0)" to "if (!a)".
		if ((p == CmpInst::ICMP_NE || p == CmpInst::ICMP_EQ) &&
				isa<Constant>(op1) &&
				cast<Constant>(op1)->isNullValue() &&
				!op0->getType()->isIntegerTy(64))
		{
			if(op0->getType()->isPointerTy())
				compileOperand(code, op0);
			else if(op0->getType()->isIntegerTy(32))
				compileSignedInteger(code, op0, /*forComparison*/true);
			else
				compileUnsignedInteger(code, op0);
			if(p == CmpInst::ICMP_EQ)
				encodeInst(WasmOpcode::I32_EQZ, code);
			teeLocals.removeConsumed();
			return;
		}
		compileICmp(op0, op1, p, code);
	}
	else if(canInvertCond && isa<FCmpInst>(cond))
	{
		const CmpInst* ci = cast<CmpInst>(cond);
		CmpInst::Predicate p = ci->getPredicate();
		if(booleanInvert)
			p = CmpInst::getInversePredicate(p);
		compileFCmp(ci->getOperand(0), ci->getOperand(1), p, code);
	}
	else
	{
		compileOperand(code, cond);
		if (booleanInvert) {
			// Invert result
			encodeInst(WasmOpcode::I32_EQZ, code);
		}
	}
	teeLocals.removeConsumed();
}

void CheerpWasmWriter::compileBranchTable(WasmBuffer& code, const llvm::SwitchInst* si,
	const std::vector<std::pair<int, int>>& cases)
{
	assert(si->getNumCases());

	uint32_t bitWidth = si->getCondition()->getType()->getIntegerBitWidth();

	// The values are signed for every bit width, as they are in CheerpLowerSwitch.
	// That pass decides which switches are dense enough to become a table, and the
	// table we build here must have the size it computed
	auto getCaseValue = [](const ConstantInt* c) -> int64_t
	{
		return c->getSExtValue();
	};

	llvm::BasicBlock* defaultDest = si->getDefaultDest();
	int64_t max = std::numeric_limits<int64_t>::min();
	int64_t min = std::numeric_limits<int64_t>::max();
	for (auto& c: si->cases())
	{
		if (c.getCaseSuccessor() == defaultDest)
			continue;
		int64_t curr = getCaseValue(c.getCaseValue());
		max = std::max(max, curr);
		min = std::min(min, curr);
	}

	// There should be at least one default case and zero or more cases.
	uint32_t depth = max - min + 1;
	assert(depth >= 1);

	// Fill the jump table.
	std::vector<uint32_t> table;
	table.assign(depth, numeric_limits<uint32_t>::max());
	uint32_t defaultIdx = numeric_limits<uint32_t>::max();

	for (auto c: cases)
	{
		if (c.first == 0)
			defaultIdx = c.second;
		else
		{
			// The value to match for case `i` has index `2*i`
			auto cv = cast<ConstantInt>(si->getOperand(2*c.first));
			table.at(getCaseValue(cv) - min) = c.second;
		}
	}

	// Elements that are not set, will jump to the default block.
	std::replace(table.begin(), table.end(), numeric_limits<uint32_t>::max(),
		defaultIdx);

	// Print the condition
	compileOperand(code, si->getCondition());
	if (min != 0)
	{
		encodeInst(WasmS32Opcode::I32_CONST, min, code);
		encodeInst(WasmOpcode::I32_SUB, code);
	}
	// The subtraction is an operation on a small integer, so its result needs the
	// mask like the condition does. We skip it for a positive minimum: the result
	// is only wrong below the minimum, and there it is beyond the table anyway
	if (bitWidth != 32 && (min < 0 || needsUnsignedTruncation(si->getCondition(), /*asmjs*/true)))
	{
		assert(bitWidth < 32);
		encodeInst(WasmS32Opcode::I32_CONST, getMaskForBitWidth(bitWidth), code);
		encodeInst(WasmOpcode::I32_AND, code);
	}

	// Print the case labels and the default label.
	encodeBranchTable(code, table, defaultIdx);
}

static int getResultKind(const Token& T)
{
	const int kind = T.getResultType();

	//getResultType will map to the proper kind only for
	//	NONE -> 0x40 and {I32, I64, F32, F64, V128} -> {0x7F, 0x7E, 0x7D, 0x7C, 0x7B}
	if (kind != 0x40 && (kind > 0x7F || kind < 0x7B))
		llvm_unreachable("Unexpected result type");

	//currently anyref or multi-values are not handled

	return kind;
}

const BasicBlock* CheerpWasmWriter::compileTokens(WasmBuffer& code,
	const TokenList& Tokens)
{
	std::vector<const Token*> ScopeStack;
	const BasicBlock* lastDepth0Block = nullptr;
	auto getDepth = [&](const Token* Scope)
	{
		Scope = Scope->getKind() == Token::TK_Loop ? Scope : Scope->getMatch();
		auto it = std::find(ScopeStack.rbegin(), ScopeStack.rend(), Scope);
		assert(it != ScopeStack.rend());
		return std::distance(ScopeStack.rbegin(), it);
	};

	for (TokenList::const_iterator it = Tokens.begin(), ie = Tokens.end(); it != ie; ++it)
	{
		const Token& T = *it;
		teeLocals.instructionStart(code);
		switch (T.getKind())
		{
			case Token::TK_BasicBlock:
			{
				if (ScopeStack.empty())
					lastDepth0Block = T.getBB();
				else
					lastDepth0Block = nullptr;
				compileBB(code, *T.getBB(), T.getPhiHandledAsResult());
				if(!lastDepth0Block)
				{
					const BasicBlock* BB = T.getBB();
					const Instruction* Term = BB->getTerminator();
					if (isa<ReturnInst>(Term) && !isReturnPartOfTailCall(*Term))
						encodeInst(WasmOpcode::RETURN, code);
				}
				break;
			}
			case Token::TK_Loop:
			{
				teeLocals.addIndentation(code);
				encodeInst(WasmU32Opcode::LOOP, getResultKind(T), code);
				ScopeStack.push_back(&T);
				break;
			}
			case Token::TK_Block:
			{
				teeLocals.addIndentation(code);
				encodeInst(WasmU32Opcode::BLOCK, getResultKind(T), code);
				ScopeStack.emplace_back(&T);
				break;
			}
			case Token::TK_Condition:
			{
				const BranchInst* bi=cast<BranchInst>(T.getBB()->getTerminator());
				assert(bi->isConditional());
				compileCondition(code, bi->getCondition(), /*booleanInvert*/false);
				encodeInst(WasmOpcode::DROP, code);
				break;
			}
			case Token::TK_BrIf:
			case Token::TK_BrIfNot:
			{
				bool IfNot = T.getKind() == Token::TK_BrIfNot;
				// The condition goes first
				const BranchInst* bi=cast<BranchInst>(T.getBB()->getTerminator());
				assert(bi->isConditional());
				compileCondition(code, bi->getCondition(), IfNot);
				const int Depth = getDepth(T.getMatch());
				teeLocals.clearTopmostCandidates(code, Depth+1);
				encodeBranchHint(bi, IfNot, code);
				encodeInst(WasmU32Opcode::BR_IF, Depth, code);
				break;
			}
			case Token::TK_If:
			case Token::TK_IfNot:
			{
				bool IfNot = T.getKind() == Token::TK_IfNot;
				// The condition goes first
				const BranchInst* bi=cast<BranchInst>(T.getBB()->getTerminator());
				assert(bi->isConditional());
				compileCondition(code, bi->getCondition(), IfNot);
				teeLocals.addIndentation(code);
				encodeBranchHint(bi, IfNot, code);
				encodeInst(WasmU32Opcode::IF, getResultKind(T), code);
				ScopeStack.push_back(&T);
				break;
			}
			case Token::TK_Else:
			{
				teeLocals.decreaseIndentation(code);
				teeLocals.addIndentation(code);
				encodeInst(WasmOpcode::ELSE, code);
				break;
			}
			case Token::TK_Branch:
			{
				const int Depth = getDepth(T.getMatch());
				teeLocals.clearTopmostCandidates(code, Depth+1);
				assert(Depth || T.getMatch()->getKind() == Token::TK_Loop);
				encodeInst(WasmU32Opcode::BR, Depth, code);
				break;
			}
			case Token::TK_End:
			{
				teeLocals.decreaseIndentation(code);
				ScopeStack.pop_back();
				encodeInst(WasmOpcode::END, code);
				break;
			}
			case Token::TK_Prologue:
			{
				const BasicBlock* To = T.getBB()->getTerminator()->getSuccessor(T.getId());
				compilePHIOfBlockFromOtherBlock(code, To, T.getBB(), T.getPhiHandledAsResult());
				break;
			}
			case Token::TK_Switch:
			{
				std::vector<std::pair<int, int>> Cases;
				const SwitchInst* si = cast<SwitchInst>(T.getBB()->getTerminator());
				it++;
				while(it->getKind() != Token::TK_End)
				{
					assert(it->getKind()==Token::TK_Case);
					std::vector<int> ids;
					while(it->getKind() == Token::TK_Case)
					{
						ids.push_back(it->getId());
						it++;
					}
					assert(it->getKind() == Token::TK_Branch);
					int Depth = getDepth(it->getMatch());
					for (int id: ids)
						Cases.push_back(std::make_pair(id, Depth));
					it++;
				}
				compileBranchTable(code, si, Cases);
				break;
			}
			case Token::TK_Try:
			case Token::TK_Catch:
				report_fatal_error("Try and Catch not handled");
				break;
			case Token::TK_Case:
				report_fatal_error("Case token found outside of switch block");
				break;
			case Token::TK_Invalid:
				report_fatal_error("Invalid token found");
				break;
		}
	}
	return lastDepth0Block;
}

std::map<const llvm::BasicBlock*, const llvm::PHINode*> CheerpWasmWriter::selectPHINodesHandledAsResult(const std::vector<const llvm::BasicBlock*>& possibleBB) const
{
	std::map<const llvm::BasicBlock*, const llvm::PHINode*> phiNodesHandledAsResult;

	for (auto BB : possibleBB)
	{
		std::pair<int, const llvm::PHINode*> best{0, nullptr};
		for (const PHINode& phi : BB->phis())
		{
			if (phi.use_empty())
				continue;
			std::pair<int, const llvm::PHINode*> curr{gainOfHandlingPhiOnTheEdge(&phi), &phi};
			if (curr > best)
				best = curr;
		}

		//Either best as be assigned something, so it's first member is > 0,
		//or there weren't phi at all (and it remained 0),
		//or there were not phi to be rentered for a gain (and it remained 0)
		if (best.first > 0)
		{
			assert(best.second);
			const PHINode* selectedPHI = best.second;
			phiNodesHandledAsResult.insert({selectedPHI->getParent(), selectedPHI});
		}
	}

	return phiNodesHandledAsResult;
}

void CheerpWasmWriter::compileMethod(WasmBuffer& code, const Function& F)
{
	assert(code.tell() == 0);

	assert(!F.empty());
	currentFun = &F;

	uint32_t numArgs = F.arg_size();
	const llvm::BasicBlock* lastDepth0Block = nullptr;

	const std::vector<Registerize::RegisterInfo>& regsInfo = registerize.getRegistersForFunction(&F);
	const uint32_t localCount = regsInfo.size();

	vector<int> locals(6, 0);
	localMap.assign(localCount, 0);
	uint32_t reg = 0;

	// Make lookup table for registers to locals.
	for(const Registerize::RegisterInfo& regInfo: regsInfo)
	{
		// Save the current local index
		localMap.at(reg) = numArgs + locals.at((int)regInfo.regKind);
		locals.at((int)regInfo.regKind)++;
		reg++;
	}

	// Reserve an integer local in CheerpOS mode to encode the re-enter position
	if(isCheerpOS)
	{
		auto& integerLocals = locals.at((int)Registerize::INTEGER);
		// The address of the locals stack also needs a reserved local, see compileLocalStore
		currentLocalsStack = getLocalsStack(F);
		assert(delayedLocalStores.empty());
		if(currentLocalsStack)
		{
			localsStackReservedLocal = numArgs + integerLocals;
			localMap.push_back(localsStackReservedLocal);
			integerLocals++;
		}
		// Append one additional local at the end of the map, it is
		// used to keep track of the re-enter address when the
		// exception landing pad is used
		localMap.push_back(numArgs + integerLocals);
		integerLocals++;
	}

	// Add offset of other local groups to local lookup table.  Since INTEGER
	// is the first group, the local for label does not require an offset.
	reg = 0;
	for(const Registerize::RegisterInfo& regInfo: regsInfo)
	{
		uint32_t offset = 0;
		switch (regInfo.regKind) {
			case Registerize::INTEGER:
				break;
			case Registerize::INTEGER64:
				offset += locals.at((int)Registerize::INTEGER);
				break;
			case Registerize::DOUBLE:
				offset += locals.at((int)Registerize::INTEGER);
				offset += locals.at((int)Registerize::INTEGER64);
				break;
			case Registerize::FLOAT:
				offset += locals.at((int)Registerize::INTEGER);
				offset += locals.at((int)Registerize::INTEGER64);
				offset += locals.at((int)Registerize::DOUBLE);
				break;
			case Registerize::OBJECT:
				offset += locals.at((int)Registerize::INTEGER);
				offset += locals.at((int)Registerize::INTEGER64);
				offset += locals.at((int)Registerize::DOUBLE);
				offset += locals.at((int)Registerize::FLOAT);
				break;
			case Registerize::VECTOR:
				offset += locals.at((int)Registerize::INTEGER);
				offset += locals.at((int)Registerize::INTEGER64);
				offset += locals.at((int)Registerize::DOUBLE);
				offset += locals.at((int)Registerize::FLOAT);
				offset += locals.at((int)Registerize::OBJECT);
		}
		localMap[reg++] += offset;
	}

	compileMethodLocals(code, locals);

	// In CheerpOS we wrap all functions around a try-cath to support re-entering
	// in the interpreter to support setjmp/longjump, clone, and similar otherwise unsupported constructs
	// TODO: Optimize away for leaf functions
	if(isCheerpOS)
	{
		// The value of the stack at entry will be used to resolve longjmp targets
		// TODO: Sink this into the catch handler for functions that don't touch the stack
		encodeInst(WasmU32Opcode::GET_GLOBAL, STACK_TOP_GLOBAL, code);
		// Add an extra block to be able to jump to the exception pad after the main body
		encodeInst(WasmU32Opcode::BLOCK, 0x40, code);
		encodeInst(WasmU32U32Opcode::TRY_TABLE, F.getReturnType()->isVoidTy() ? 0x40 : getValType(F.getReturnType()), 1, code);
		encodeInst(WasmU32U32Opcode::CATCH, 0, 0, code);
	}

	teeLocals.performInitialization(code);

	if (F.size() == 1)
	{
		compileBB(code, *F.begin());
		lastDepth0Block = &(*F.begin());
	}
	else
	{
		{
			DominatorTree &DT = FAM.getResult<DominatorTreeAnalysis>(const_cast<Function&>(F));
			LoopInfo &LI = FAM.getResult<LoopAnalysis>(const_cast<Function&>(F));
			CFGStackifier CN(F, LI, DT, registerize, PA, CFGStackifier::Wasm);

			const auto possibleBBs = CN.selectBasicBlocksWithPossibleIncomingResult();

			//Select a subset of possibleBBs, and for each a PHINode that will be handled as result
			const auto phiHandledAsResult = selectPHINodesHandledAsResult(possibleBBs);

			//Use the selected PHINodes to assign a result type to the relevant tokens (blocks/loops/ifs)
			//And tag the relevat tokens with the PHI to be handled there
			CN.addResultToTokens(phiHandledAsResult, registerize);

			lastDepth0Block = compileTokens(code, CN.Tokens);
		}
	}

	{
		checkImplicitedAssignedPhi(F);
		generateNOP(code);
	}

	getLocalDone.clear();
	teeLocals.clear(code);
	compiled.clear();

	// A function has to terminate with a return value when the return type is
	// not void.
	if (!lastDepth0Block || (!isa<ReturnInst>(lastDepth0Block->getTerminator()) && !isa<UnreachableInst>(lastDepth0Block->getTerminator())))
	{
		if(!F.getReturnType()->isVoidTy())
		{
			compileTypedZero(code, F.getReturnType());
		}
	}

	if(isCheerpOS)
	{
		// Close the main body, and return the value immediately
		encodeULEB128(0x0b, code);
		encodeInst(WasmOpcode::RETURN, code);
		// Catch block begins here
		encodeULEB128(0x0b, code);
		// The first argument is the stack pointer and is already on the value stack,
		// add the function index the reserved locals that contains the re-enter offset
		encodeFuncId(code, &F);
		encodeInst(WasmU32Opcode::GET_LOCAL, localMap.back(), code);
		// Call the exception pad
		Type* retType = F.getFunctionType()->getReturnType();
		uint32_t landingPadId = 0;
		if(retType->isIntegerTy(64))
			landingPadId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::EXCEPTION_PAD_64);
		else if(retType->isIntegerTy() || retType->isPointerTy())
			landingPadId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::EXCEPTION_PAD_32);
		else if(retType->isFloatTy())
			landingPadId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::EXCEPTION_PAD_F);
		else if(retType->isDoubleTy())
			landingPadId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::EXCEPTION_PAD_D);
		else if(retType->isVoidTy())
			landingPadId = linearHelper.getBuiltinId(BuiltinInstr::BUILTIN::EXCEPTION_PAD_V);
		else
			report_fatal_error("Unsupported return type for exception pad");

		// Leave the returned value on the stack
		encodeInst(WasmU32Opcode::CALL, landingPadId, code);
	}

	// Encode the end of the method.
	encodeULEB128(0x0b, code);
}

//The call to requiresExplicitAssigment has the side effect of perfomring bookkeeping on the implicited assigned instructions
void CheerpWasmWriter::checkImplicitedAssignedPhi(const llvm::Function& F)
{
	for (const BasicBlock& BB : F)
	{
		for (const Instruction& I : BB)
		{
			if (!isa<PHINode>(I))
				break;
			const PHINode& phi = cast<PHINode>(I);
			for (uint32_t index = 0; index < phi.getNumIncomingValues(); index++)
				requiresExplicitAssigment(&phi, phi.getIncomingValue(index));
		}
	}
}

void CheerpWasmWriter::generateNOP(WasmBuffer& code)
{
	for (const TeeLocals::LocalInserted& localInserted : teeLocals.getLocalInserted())
	{
		const Instruction* I = localInserted.I;
		if (getLocalDone.count(I))
			continue;
		putNOP(code, localInserted.localId, localInserted.bufferOffset, teeLocals.isValueUsed(I));
	}
}

void CheerpWasmWriter::compileTypeSection()
{
	if (linearHelper.getFunctionTypes().empty())
		return;

	Section section(0x01, "Type", this);

	// Encode number of entries in the type section.
	encodeULEB128(linearHelper.getFunctionTypes().size(), section);

	// Define function type variables
	for (const auto& fTy : linearHelper.getFunctionTypes())
	{
		encodeULEB128(0x60, section);
		compileMethodParams(section, fTy);
		compileMethodResult(section, fTy->getReturnType());
	}

	section.encode();
}

void CheerpWasmWriter::compileImport(WasmBuffer& code, StringRef funcName, FunctionType* fTy)
{
	std::string fieldName;
	std::string moduleName;
	if (TypeSupport::isWasiFuncName(funcName))
	{
		 fieldName = TypeSupport::getWasiFuncName(funcName);
		 moduleName = "wasi_snapshot_preview1";
	}
	else
	{
		fieldName = funcName;
		moduleName = "i";
	}

	// Encode the module name.
	encodeULEB128(moduleName.size(), code);
	code.write(moduleName.data(), moduleName.size());

	// Encode the field name.
	encodeULEB128(fieldName.size(), code);
	code.write(fieldName.data(), fieldName.size());

	// Encode kind as 'Function' (= 0).
	encodeULEB128(0x00, code);

	// Encode type index of function signature.
	const auto& found = linearHelper.getFunctionTypeIndices().find(fTy);
	assert(found != linearHelper.getFunctionTypeIndices().end());
	encodeULEB128(found->second, code);
}

void CheerpWasmWriter::compileImportGlobal(WasmBuffer& code, StringRef globalName, bool mutableGlobal)
{
	StringRef fieldName = globalName;
	StringRef moduleName = "i";

	// Encode the module name.
	encodeULEB128(moduleName.size(), code);
	code.write(moduleName.data(), moduleName.size());

	// Encode the field name.
	encodeULEB128(fieldName.size(), code);
	code.write(fieldName.data(), fieldName.size());

	// Encode kind as 'Global' (= 3).
	encodeULEB128(0x03, code);

	// The type is always an i32, it's a pointer
	encodeULEB128(0x7f, code);
	// Thread-locals, namely the stack pointer and the TLS pointer are mutable, everything ele is immutable
	encodeULEB128(mutableGlobal ? 0x01 : 0x00, code);
}

void CheerpWasmWriter::compileImportTag(WasmBuffer& code, StringRef tagName, uint32_t typeIndex)
{
	// Encode the module name.
	StringRef moduleName = "i";
	encodeULEB128(moduleName.size(), code);
	code.write(moduleName.data(), moduleName.size());

	// Encode the field name.
	encodeULEB128(tagName.size(), code);
	code.write(tagName.data(), tagName.size());

	// Encode kind as 'Tag' (= 4).
	encodeULEB128(0x04, code);

	// Encode attribute (exception) and type index.
	encodeULEB128(0x00, code);
	encodeULEB128(typeIndex, code);
}

void CheerpWasmWriter::compileImportMemory(WasmBuffer& code)
{
	// Define the memory for the module in WasmPage units
	uint32_t maxMemory = linearHelper.getMaxMemoryPages();
	uint32_t minMemory = linearHelper.getInitialMemoryPages();

	// Encode the module name.
	std::string moduleName = "i";
	encodeULEB128(moduleName.size(), code);
	code.write(moduleName.data(), moduleName.size());

	// Encode the field name.
	StringRef fieldName = "memory";
	encodeULEB128(fieldName.size(), code);
	code.write(fieldName.data(), fieldName.size());

	// Encode kind as 'Memory'.
	encodeULEB128(0x02, code);

	// Encode limits of the memory.
	// from the spec:
	//limits ::= 0x00 n:u32          => {min n, max e, unshared}
	//           0x01 n:u32 m:u32    => {min n, max m, unshared}
	//           0x03 n:u32 m:u32    => {min n, max m, shared}
	// We use 0x01 and 0x03 only for now
	int memType = sharedMemory ? 0x03 : 0x01;
	encodeULEB128(memType, code);
	// Encode minimum and maximum memory parameters.
	encodeULEB128(minMemory, code);
	encodeULEB128(maxMemory, code);
}

void CheerpWasmWriter::compileImportSection()
{
	// Count imported builtins
	uint32_t importedBuiltins = 0;
	for(uint32_t i=0;i<BuiltinInstr::numGenericBuiltins();i++)
	{
		if(globalDeps.needsBuiltin(BuiltinInstr::BUILTIN(i)))
			importedBuiltins++;
	}

	// In CheerpOS we also import an exception tag and landing pads for the possible wasm return types
	uint32_t importedTags = 0;
	uint32_t importedInterpreterHelpers = 0;
	uint32_t exceptionTagTypeIndex = 0;
	if (isCheerpOS)
	{
		llvm::FunctionType* fTy = llvm::FunctionType::get(Type::getVoidTy(module.getContext()), { }, false);
		auto it = linearHelper.getFunctionTypeIndices().find(fTy);
		assert(it != linearHelper.getFunctionTypeIndices().end());
		exceptionTagTypeIndex = it->second;
		importedTags = 1;
		importedInterpreterHelpers = /*landing pads*/5;
		if (WasmMappedMemory)
			importedInterpreterHelpers += /*memory ops*/12;
	}

	// Total number of function imports (builtins + imports + exception pads)
	uint32_t importedFunctions = importedBuiltins + globalDeps.asmJSImports().size();

	uint32_t importedTotal = importedFunctions + importedInterpreterHelpers;

	numberOfImportedFunctions = importedTotal;

	// Add imported thread locals if needed
	if(WasmSharedModule)
		importedTotal += FIRST_USER_GLOBAL_SHARED_BUILD;

	if (!useWasmLoader && importedTotal == 0)
		return;

	Section section(0x02, "Import", this);

	bool importMemory = useWasmLoader || WasmImportedMemory;

	// Encode number of entries in the import section.
	// We import the memory in all cases, except when the target is WASI.
	encodeULEB128(importedTotal + importMemory + importedTags, section);

	// Import the memory if target is not standalone Wasm or it was explicitly requested.
	if (importMemory)
		compileImportMemory(section);

	for (const Function* F : globalDeps.asmJSImports())
	{
		StringRef name = F->getName();
		if(useWasmLoader && (!isCheerpOS || !TypeSupport::isCheerpOSFuncName(name)))
			name = namegen.getName(F, 0);
		compileImport(section, name, F->getFunctionType());
	}

	Type* f64 = Type::getDoubleTy(module.getContext());
	Type* i32 = Type::getInt32Ty(module.getContext());
	Type* f64_1[] = { f64 };
	Type* f64_2[] = { f64, f64 };
	Type* i32_1[] = { i32 };
	FunctionType* f64_f64_1 = FunctionType::get(f64, f64_1, false);
	FunctionType* f64_f64_2 = FunctionType::get(f64, f64_2, false);
	FunctionType* i32_i32_1 = FunctionType::get(i32, i32_1, false);
	if(globalDeps.needsBuiltin(BuiltinInstr::BUILTIN::ACOS_F))
		compileImport(section, namegen.getBuiltinName(NameGenerator::ACOS), f64_f64_1);
	if(globalDeps.needsBuiltin(BuiltinInstr::BUILTIN::ASIN_F))
		compileImport(section, namegen.getBuiltinName(NameGenerator::ASIN), f64_f64_1);
	if(globalDeps.needsBuiltin(BuiltinInstr::BUILTIN::ATAN_F))
		compileImport(section, namegen.getBuiltinName(NameGenerator::ATAN), f64_f64_1);
	if(globalDeps.needsBuiltin(BuiltinInstr::BUILTIN::ATAN2_F))
		compileImport(section, namegen.getBuiltinName(NameGenerator::ATAN2), f64_f64_2);
	if(globalDeps.needsBuiltin(BuiltinInstr::BUILTIN::COS_F))
		compileImport(section, namegen.getBuiltinName(NameGenerator::COS), f64_f64_1);
	if(globalDeps.needsBuiltin(BuiltinInstr::BUILTIN::EXP_F))
		compileImport(section, namegen.getBuiltinName(NameGenerator::EXP), f64_f64_1);
	if(globalDeps.needsBuiltin(BuiltinInstr::BUILTIN::LOG_F))
		compileImport(section, namegen.getBuiltinName(NameGenerator::LOG), f64_f64_1);
	if(globalDeps.needsBuiltin(BuiltinInstr::BUILTIN::POW_F))
		compileImport(section, namegen.getBuiltinName(NameGenerator::POW), f64_f64_2);
	if(globalDeps.needsBuiltin(BuiltinInstr::BUILTIN::SIN_F))
		compileImport(section, namegen.getBuiltinName(NameGenerator::SIN), f64_f64_1);
	if(globalDeps.needsBuiltin(BuiltinInstr::BUILTIN::TAN_F))
		compileImport(section, namegen.getBuiltinName(NameGenerator::TAN), f64_f64_1);
	if(globalDeps.needsBuiltin(BuiltinInstr::BUILTIN::GROW_MEM))
		compileImport(section, namegen.getBuiltinName(NameGenerator::GROW_MEM), i32_i32_1);

	if (importedInterpreterHelpers)
	{
		// Import the five fixed exception pads, one for each possible wasm return type
		Type* i64 = Type::getInt64Ty(module.getContext());
		Type* f32 = Type::getFloatTy(module.getContext());
		Type* v = Type::getVoidTy(module.getContext());
		Type* i32_3[] = { i32, i32, i32 };
		FunctionType* i32_i32_3 = FunctionType::get(i32, i32_3, false);
		FunctionType* i64_i32_3 = FunctionType::get(i64, i32_3, false);
		FunctionType* f32_i32_3 = FunctionType::get(f32, i32_3, false);
		FunctionType* f64_i32_3 = FunctionType::get(f64, i32_3, false);
		FunctionType* v_i32_3 = FunctionType::get(v, i32_3, false);
		compileImport(section, "__exc_pad_32", i32_i32_3);
		compileImport(section, "__exc_pad_64", i64_i32_3);
		compileImport(section, "__exc_pad_f", f32_i32_3);
		compileImport(section, "__exc_pad_d", f64_i32_3);
		compileImport(section, "__exc_pad_v", v_i32_3);
		if (WasmMappedMemory)
		{
			FunctionType* i64_i32_1 = FunctionType::get(i64, i32_1, false);
			FunctionType* f32_i32_1 = FunctionType::get(f32, i32_1, false);
			FunctionType* f64_i32_1 = FunctionType::get(f64, i32_1, false);
			compileImport(section, "__mem_load_8", i32_i32_1);
			compileImport(section, "__mem_load_16", i32_i32_1);
			compileImport(section, "__mem_load_32", i32_i32_1);
			compileImport(section, "__mem_load_64", i64_i32_1);
			compileImport(section, "__mem_load_f", f32_i32_1);
			compileImport(section, "__mem_load_d", f64_i32_1);
			Type* i32_i32[] = { i32, i32 };
			Type* i32_i64[] = { i32, i64 };
			Type* i32_f32[] = { i32, f32 };
			Type* i32_f64[] = { i32, f64 };
			FunctionType* v_i32_i32 = FunctionType::get(v, i32_i32, false);
			FunctionType* v_i32_i64 = FunctionType::get(v, i32_i64, false);
			FunctionType* v_i32_f32 = FunctionType::get(v, i32_f32, false);
			FunctionType* v_i32_f64 = FunctionType::get(v, i32_f64, false);
			compileImport(section, "__mem_store_8", v_i32_i32);
			compileImport(section, "__mem_store_16", v_i32_i32);
			compileImport(section, "__mem_store_32", v_i32_i32);
			compileImport(section, "__mem_store_64", v_i32_i64);
			compileImport(section, "__mem_store_f", v_i32_f32);
			compileImport(section, "__mem_store_d", v_i32_f64);
		}
		assert(importedTags == 1);
		compileImportTag(section, "__cos_exception", exceptionTagTypeIndex);
	}

	if(WasmSharedModule)
	{
		compileImportGlobal(section, "stackTop", /*mutableGlobal*/true);
		compileImportGlobal(section, "tls", /*mutableGlobal*/true);
		compileImportGlobal(section, "tableBase", /*mutableGlobal*/false);
		compileImportGlobal(section, "globalBase", /*mutableGlobal*/false);
	}

	section.encode();
}

void CheerpWasmWriter::compileFunctionSection()
{
	if (linearHelper.getFunctionTypes().empty())
		return;

	Section section(0x03, "Function", this);

	uint32_t count = linearHelper.functions().size();
	count = std::min(count, COMPILE_METHOD_LIMIT); // TODO

	// Encode number of entries in the function section.
	encodeULEB128(count, section);

	// Define function type ids
	size_t i = 0;
	for (const Function* F : linearHelper.functions()) {
		const FunctionType* fTy = F->getFunctionType();
		const auto& found = linearHelper.getFunctionTypeIndices().find(fTy);
		assert(found != linearHelper.getFunctionTypeIndices().end());
		assert(found->second < linearHelper.getFunctionTypes().size());
		encodeULEB128(found->second, section);

		if (++i >= COMPILE_METHOD_LIMIT)
			break; // TODO
	}

	section.encode();
}


void CheerpWasmWriter::compileTableSection()
{
	if (linearHelper.getFunctionTables().empty())
		return;

	uint32_t count = 0;
	for (const auto& table : linearHelper.getFunctionTables())
		count += table.second.functions.size();
	count = std::min(count, COMPILE_METHOD_LIMIT); // TODO

	Section section(0x04, "Table", this);

	// Encode number of function tables in the table section.
	encodeULEB128(1, section);

	// Encode element type 'anyfunc'.
	encodeULEB128(0x70, section);

	// Encode function tables in the table section.
	if (exportedTable)
	{
		// Use a 'open ended limit' (= 0x00) with only a minimum value.
		encodeULEB128(0x00, section);
		encodeULEB128(count, section);
	}
	else
	{
		// Use 'range limit' (= 0x01) with equal minimum and maximum value (the table is static).
		encodeULEB128(0x01, section);
		encodeULEB128(count, section);
		encodeULEB128(count, section);
	}

	section.encode();
}

CheerpWasmWriter::GLOBAL_CONSTANT_ENCODING CheerpWasmWriter::shouldEncodeConstantAsGlobal(const Constant* C, uint32_t useCount, uint32_t getGlobalCost)
{
	assert(useCount > 1);

	auto computeCostAsLiteral = [](const Constant* C) -> uint32_t {
		const Type* type = C->getType();
		if (type->isDoubleTy())
			return 9;
		if (type->isFloatTy())
			return 5;
		if (type->isIntegerTy(64))
		{
			//The case left out is Undefined (+possibly other corner cases), that it not worth encoding
			if (const ConstantInt* CI = dyn_cast<ConstantInt>(C))
			{
				const uint32_t encodingLength = getSLEBEncodingLength(CI->getSExtValue());
				return 1+encodingLength;
			}
		}
		// We don't try to globalize 32bit integer constants as that has a negative performance impact
		return 0;
	};

	const uint32_t computeCost = computeCostAsLiteral(C);

	if (computeCost)	//0 => globalization do not make sense
	{
		const uint32_t costAsLiteral = computeCost;
		// 1 (type) + costAsLiteral + 1 (end byte)
		const uint32_t globalInitCost = 2 + costAsLiteral;
		const uint32_t globalUsesCost = globalInitCost + getGlobalCost * useCount;

		uint32_t directUsesCost = costAsLiteral * useCount;
		if(globalUsesCost < directUsesCost)
			return FULL;
		else
			return NONE;
	}
	else
	{
		return NONE;
	}
}

void CheerpWasmWriter::compileMemorySection()
{
	// Define the memory for the module in WasmPage units
	uint32_t maxMemory = linearHelper.getMaxMemoryPages();
	uint32_t minMemory = linearHelper.getInitialMemoryPages();

	assert(WasmPage == 64 * 1024);

	{
		Section section(0x05, "Memory", this);
		encodeULEB128(1, section);
		// from the spec:
		//limits ::= 0x00 n:u32          => {min n, max e, unshared}
		//           0x01 n:u32 m:u32    => {min n, max m, unshared}
		//           0x03 n:u32 m:u32    => {min n, max m, shared}
		// We use 0x01 and 0x03 only for now
		int memType = sharedMemory ? 0x03 : 0x01;
		encodeULEB128(memType, section);
		// Encode minimum and maximum memory parameters.
		encodeULEB128(minMemory, section);
		encodeULEB128(maxMemory, section);
		section.encode();
	}
}

void CheerpWasmWriter::compileGlobalSection()
{
	// Temporary map for the globalized constants. We update the global one at the end, to avoid
	// global constants referencing each other
	std::unordered_map<const llvm::Constant*, std::pair<uint32_t, GLOBAL_CONSTANT_ENCODING>> globalizedConstantsTmp;
	std::unordered_map<const llvm::Constant*, uint32_t> orderOfInsertion;
	const LinearMemoryHelper::GlobalUsageMap& globalizedGlobalsUsage(linearHelper.getGlobalizedGlobalUsage());

	for (auto G : linearHelper.globals())
	{
		if (globalizedGlobalsUsage.count(G))
			orderOfInsertion[G] = orderOfInsertion.size();
	}
	// Gather all constants used multiple times, we want to encode those in the global section
	for (const Function* F: linearHelper.functions())
	{
		for(const BasicBlock& BB: *F)
		{
			for(const Instruction& I: BB)
			{
				// Heuristic: Avoid globalizing values which will be anyway encoded as a load/store offset
				// Fully constant GEPs will be a ConstantExpr, so when we see a GEP there are 2 possibilities
				// 1) A constant base pointer and at least a variable index: On a load/store the indexes will
				//    be computed on the stack, while the base pointer will be the offset
				// 2) A variable base pointer: Indexes will be accumulated in a total value, no reason for globalization
				// NOTE: We skip all GEP instructionsa here, assuming a load/store follows. This may not be necessarily the case.
				if(I.getOpcode() == Instruction::GetElementPtr)
					continue;
				for(Value* V: I.operands())
				{
					Constant* C = dyn_cast<Constant>(V);
					if(!C)
						continue;
					if(isa<Function>(C) || isa<ConstantPointerNull>(C))
						continue;
					if (orderOfInsertion.count(C) == 0)
						orderOfInsertion[C] = orderOfInsertion.size();
					if(isa<GlobalVariable>(C) && globalizedGlobalsUsage.count(cast<GlobalVariable>(C)))
					{
						// The whole global is globalized, there is no point in globalizing the address
						continue;
					}
					globalizedConstantsTmp[C].first++;
				}
			}
		}
	}
	// We need to order the constants by use count
	struct GlobalConstant
	{
		const Constant* C;
		uint32_t useCount;
		GLOBAL_CONSTANT_ENCODING encoding;
		uint32_t insertionIndex;
		// NOTE: We want to have the high use counts first
		bool operator<(const GlobalConstant& rhs) const
		{
			// We need to fully order these to keep the output consistent
			// So we use insertionIndex as tie-breaker
			if (useCount != rhs.useCount)
				return useCount > rhs.useCount;
			return insertionIndex < rhs.insertionIndex;
		}
	};
	std::vector<GlobalConstant> orderedConstants;
	// Remove single use constants right away
	auto it = globalizedConstantsTmp.begin();
	auto itEnd = globalizedConstantsTmp.end();
	while (it != itEnd)
	{
		if(it->second.first == 1)
			it = globalizedConstantsTmp.erase(it);
		else
		{
			orderedConstants.push_back(GlobalConstant{it->first, it->second.first, it->second.second, orderOfInsertion.at(it->first)});
			++it;
		}
	}
	for(auto& it: globalizedGlobalsUsage)
	{
		orderedConstants.push_back(GlobalConstant{it.first, it.second, GLOBAL, orderOfInsertion.at(it.first)});
	}

	std::sort(orderedConstants.begin(), orderedConstants.end());

	// Assign global ids
	uint32_t globalId = FIRST_USER_GLOBAL_STATIC_BUILD;
	uint32_t linearMemoryGlobals = 0;
	uint32_t constantMemorySize = 0;
	if(WasmSharedModule)
	{
		uint32_t firstConstantAddr = 0;
		uint32_t firstNonConstantAddr = 0;
		// Reserve space to assign a global slot to each non-constant linear memory global
		for(const GlobalVariable* GV: linearHelper.globals())
		{
			if(GV->isConstant())
			{
				if(firstConstantAddr == 0)
				{
					firstConstantAddr = linearHelper.getGlobalVariableAddress(GV);
					assert(firstConstantAddr == linearHelper.getGlobalsStart());
				}
			}
			else
			{
				if(firstNonConstantAddr == 0)
					firstNonConstantAddr = linearHelper.getGlobalVariableAddress(GV);
				linearMemoryGlobals++;
			}
		}
		// Add one entry for the constant memory block
		linearMemoryGlobals++;
		// Compute the total size of the constant memory block
		constantMemorySize = firstNonConstantAddr - linearHelper.getGlobalsStart();
		globalId = FIRST_USER_GLOBAL_SHARED_BUILD + linearMemoryGlobals;
	}

	for(uint32_t i=0;i<orderedConstants.size();i++)
	{
		GlobalConstant& GC = orderedConstants[i];
		if(GC.encoding == GLOBAL)
		{
			auto it = globalizedGlobalsUsage.find(cast<GlobalVariable>(GC.C));
			assert(it != globalizedGlobalsUsage.end());
			globalizedGlobalsIDs[it->first] = globalId++;
			continue;
		}

		// NOTE: It is not the same as getSLEBEcodingLength since the global id is unsigned
		const uint32_t getGlobalCost = getULEBEncodingLength(globalId) + 1;

		GLOBAL_CONSTANT_ENCODING encoding = shouldEncodeConstantAsGlobal(GC.C, GC.useCount, getGlobalCost);
		GC.encoding = encoding;
		auto it = globalizedConstantsTmp.find(GC.C);
		if(encoding == NONE)
		{
			// Remove this constant from the map
			// Leave it in the vector, but skip it later
			globalizedConstantsTmp.erase(it);
		}
		else
		{
			it->second.first = globalId++;
			it->second.second = encoding;
		}
	}

	{
		Section section(0x06, "Global", this);

		// Globalized constants and global variables are always added
		uint32_t globalsCount = globalizedConstantsTmp.size() + globalizedGlobalsIDs.size();
		if(WasmSharedModule)
		{
			// We need a Wasm global to store the address of each linear memory global variable
			globalsCount += linearMemoryGlobals;
		}
		else
		{
			// Define globals for thread local state, unless they are imported
			globalsCount += FIRST_USER_GLOBAL_STATIC_BUILD;
		}
		encodeULEB128(globalsCount, section);
		if(WasmSharedModule)
		{
			uint32_t exportedGlobalId = FIRST_USER_GLOBAL_SHARED_BUILD;
			// Reserve the first global for the constant memory block
			assert(exportedGlobalId == CONSTANT_MEMORY_BASE_GLOBAL);
			auto EncodeExportedGlobalAddress = [](Section& section, uint32_t size)
			{
				encodeULEB128(0x7f, section);
				// Mark them as mutable, they need to be set from outside
				// TODO: They are only mutable once, but we cannot express this
				encodeULEB128(0x01, section);
				// The global value is a 'i32.const' literal.
				// Encode the size, the host will allocate the memory and replace it with a location in the global area
				encodeInst(WasmS32Opcode::I32_CONST, size, section);
				// Encode the end of the instruction sequence.
				encodeULEB128(0x0b, section);
			};
			EncodeExportedGlobalAddress(section, constantMemorySize);
			exportedGlobalId++;
			for(const GlobalVariable* GV: linearHelper.globals())
			{
				if(GV->isConstant())
					continue;
				Type* ty = GV->getValueType();
				uint32_t size = targetData.getTypeAllocSize(ty);
				EncodeExportedGlobalAddress(section, size);
				exportedGlobalsIds.insert(std::make_pair(GV, exportedGlobalId++));
			}
		}
		else
		{
			// The stack pointer has type i32 (0x7f) and is mutable (0x01).
			encodeULEB128(0x7f, section);
			encodeULEB128(0x01, section);
			// The global value is a 'i32.const' literal.
			encodeLiteralType(Type::getInt32Ty(Ctx), section);
			encodeSLEB128(linearHelper.getStackStart(), section);
			// Encode the end of the instruction sequence.
			encodeULEB128(0x0b, section);
			// Next is the thread pointer, also a mutable i32.
			encodeULEB128(0x7f, section);
			encodeULEB128(0x01, section);
			encodeLiteralType(Type::getInt32Ty(Ctx), section);
			encodeSLEB128(0, section);
			encodeULEB128(0x0b, section);
		}


		// Render globals in reverse order
		for(auto it = orderedConstants.begin(); it != orderedConstants.end(); ++it)
		{
			const Constant* C = it->C;
			if(it->encoding == NONE)
				continue;
			else if(it->encoding == GLOBAL)
			{
				const GlobalVariable* GV = cast<GlobalVariable>(C);
				encodeValType(GV->getValueType(), section);
				// Mutable -> 1
				encodeULEB128(0x01, section);
				assert(GV->hasInitializer());
				compileConstant(section, GV->getInitializer(), /*forGlobalInit*/true);
				encodeULEB128(0x0b, section);
				continue;
			}
			// Constant type
			assert(it->encoding == FULL);
			encodeValType(C->getType(), section);
			// Immutable -> 0
			encodeULEB128(0x00, section);
			compileConstant(section, C, /*forGlobalInit*/true);
			encodeULEB128(0x0b, section);
		}

		section.encode();
	}
	globalizedConstants = std::move(globalizedConstantsTmp);
}

void CheerpWasmWriter::compileExportSection()
{
	Section section(0x07, "Export", this);
	const auto& exportedFunctions = globalDeps.asmJSExports();
	const auto& exportedAliases = globalDeps.asmJSAliases();

	// We may need to export the table and/or the memory.
	bool exportMemory = (WasmExportedMemory || !useWasmLoader) && !WasmImportedMemory;
	uint32_t extraExports = uint32_t(exportedTable) + uint32_t(exportMemory);
	if(WasmSharedModule)
	{
		// Add an extra entry for the constant data
		extraExports += exportedGlobalsIds.size() + 1;
	}
	else if(isCheerpOS)
	{
		extraExports++;
	}
	encodeULEB128(exportedFunctions.size() + exportedAliases.size() + extraExports, section);

	if (exportMemory)
	{
		// Encode the memory.
		StringRef name = useWasmLoader? namegen.getBuiltinName(NameGenerator::MEMORY) : "memory";
		encodeULEB128(name.size(), section);
		section.write(name.data(), name.size());
		encodeULEB128(0x02, section);
		encodeULEB128(0, section);
	}

	if(exportedTable)
	{
		// Encode the table
		StringRef name = "__indirect_function_table";
		encodeULEB128(name.size(), section);
		section.write(name.data(), name.size());
		encodeULEB128(0x01, section);
		encodeULEB128(0, section);
	}

	for (const llvm::Function* F : exportedFunctions) {
		// Encode the method name.
		StringRef name = useWasmLoader? namegen.getName(F, 0) : F->getName();

		encodeULEB128(name.size(), section);
		section.write(name.data(), name.size());

		// Encode the function index (where '0x00' means that this export is a
		// function).
		encodeULEB128(0x00, section);
		encodeULEB128(linearHelper.getFunctionIds().find(F)->second, section);
	}

	for (const llvm::GlobalAlias* A : exportedAliases) {
		// Encode the method name.
		StringRef name = useWasmLoader? namegen.getName(A, 0) : A->getName();

		encodeULEB128(name.size(), section);
		section.write(name.data(), name.size());

		// Encode the function index (where '0x00' means that this export is a
		// function).
		encodeULEB128(0x00, section);
		const llvm::Function* F = cast<llvm::Function>(A->getAliasee()->stripPointerCastsSafe());
		encodeULEB128(linearHelper.getFunctionIds().find(F)->second, section);
	}

	auto ExportGlobal = [](Section& section, StringRef name, uint32_t globalIndex)
	{
		// Encode the global name.
		encodeULEB128(name.size(), section);
		section.write(name.data(), name.size());
		// Encode the global index
		encodeULEB128(0x03, section);
		encodeULEB128(globalIndex, section);
	};
	if(WasmSharedModule)
	{
		// Constant block, use "const" as the name since it's a keyword and
		// can't be otherwise used
		ExportGlobal(section, "const", CONSTANT_MEMORY_BASE_GLOBAL);
		for(const GlobalVariable* GV: linearHelper.globals())
		{
			if(GV->isConstant())
				continue;
			auto it = exportedGlobalsIds.find(GV);
			assert(it != exportedGlobalsIds.end());
			ExportGlobal(section, GV->getName(), it->second);
		}
	}
	else if(isCheerpOS)
	{
		// Make sure the stack is accessible to the CheerpOS kernel
		ExportGlobal(section, "__stack_pointer", 0);
	}

	section.encode();
}

void CheerpWasmWriter::compileElementSection()
{
	if (linearHelper.getFunctionTables().empty())
		return;

	Section section(0x09, "Element", this);

	// There is only one element segment.
	encodeULEB128(1, section);

	// The table index is 0 in the MVP.
	encodeULEB128(0, section);

	// The offset into memory, which is the address.
	int32_t offset = 0;
	encodeLiteralType(Type::getInt32Ty(Ctx), section);
	encodeSLEB128(offset, section);
	// Encode the end of the instruction sequence.
	encodeULEB128(0x0b, section);

	// Encode the sequence of function indices.
	Chunk<128> elem;
	size_t count = 0;
	for (const FunctionType* fTy: linearHelper.getFunctionTableOrder()) {
		const auto table = linearHelper.getFunctionTables().find(fTy);
		for (const auto& F : table->second.functions) {
			uint32_t idx = linearHelper.getFunctionIds().at(F);
			encodeULEB128(idx, elem);
			count++;
		}
	}
	encodeULEB128(count, section);
	section << elem.str();

	section.encode();
}

void CheerpWasmWriter::compileDataCountSection()
{
	Section dataCountSection(0x0c, "Data Count", this);
	encodeULEB128(linearHelper.getAmountChunks(), dataCountSection);
	dataCountSection.encode();
}

void CheerpWasmWriter::compileCodeSection()
{
	Section codeSection(0x0a, "Code", this);
	Section branchHintsSection(0x0, "metadata.code.branch_hint", this);

	uint32_t count = linearHelper.functions().size();
	count = std::min(count, COMPILE_METHOD_LIMIT);
	encodeULEB128(count, codeSection);		//Encode the number of Wasm functions
	uint32_t countHinted = 0;
	Chunk<128> branchHintsChunk;
#if WASM_DUMP_METHODS
	llvm::errs() << "method count: " << count << '\n';
#endif

	size_t i = 0;

	for (const Function* F: linearHelper.functions())
	{
		Chunk<128> method;
#if WASM_DUMP_METHODS
		llvm::errs() << i << " method name: " << F->getName() << '\n';
#endif
		compileMethod(method, *F);

		std::vector<std::pair<uint32_t, bool>> branchHintsVec;

		if(!isCheerpOS)
		{
			filterNop(method.buf(), [&branchHintsVec](uint32_t location, char byte)->void{
				const bool dir = (byte == (char)WasmInvalidOpcode::BRANCH_LIKELY);
				branchHintsVec.push_back({location, dir});
			});
		}
		nopLocations.clear();

		if (!branchHintsVec.empty())
		{
			countHinted++;
			encodeULEB128(i+numberOfImportedFunctions, branchHintsChunk);		//Encode the ID of the current function

			encodeULEB128(branchHintsVec.size(), branchHintsChunk);		//Encode number of hints (possibly 0)
			for (auto x : branchHintsVec)
			{
				encodeULEB128(x.first, branchHintsChunk);			//Encode Instruction offset (in bytes, from the start of the function)
				encodeULEB128(0x01, branchHintsChunk);			//Encode length code annotation (that has to be the ULEB 1, possibly padded)
				encodeULEB128(x.second ? 0x01 : 0x00, branchHintsChunk);	//Encode direction of hint (that has to be the byte 1, with NO padding)
			}
		}

#if WASM_DUMP_METHOD_DATA
		llvm::errs() << "method length: " << method.tell() << '\n';
		llvm::errs() << "method: " << string_to_hex(method.str()) << '\n';
#endif
		encodeULEB128(method.tell(), codeSection);
		codeSection << method.str();

		if (++i == COMPILE_METHOD_LIMIT)
			break; // TODO
	}
	encodeULEB128(countHinted, branchHintsSection);	//Encode the number of Wasm functions
	branchHintsSection << branchHintsChunk.str();

	if (WasmBranchHints && countHinted > 0)
		branchHintsSection.encode();
	else
		branchHintsSection.discard();

	codeSection.encode();
}

void CheerpWasmWriter::encodeDataSectionChunk(WasmBuffer& data, uint32_t address, StringRef buf)
{
	// In the current version of WebAssembly, 0x00 encodes an active data segment on memory 0
	// (0x01 encodes passive data segment, and 0x02 an active data segment followed by actual memory index)
	// We encode the memory as passive, and initialize them in a custom function called by _start.
	encodeULEB128(1, data);
	// Prefix the number of bytes to the bytes vector.
	encodeULEB128(buf.size(), data);
	data.write(buf.data(), buf.size());
}

void CheerpWasmWriter::compileDataSection()
{
	Section section(0x0b, "Data", this);

	uint32_t amountChunks = linearHelper.getAmountChunks();
	encodeULEB128(amountChunks, section);

	for (uint32_t i = 0; i < amountChunks; i++)
	{
		const LinearMemoryHelper::GlobalDataChunk &chunk = linearHelper.getGlobalDataChunk(i);
		std::string buf(reinterpret_cast<const char *>(&chunk.view[0]), chunk.view.size());
		encodeDataSectionChunk(section, chunk.address, buf);
	}

	section.encode();
}

void CheerpWasmWriter::compileNameSection()
{
	assert(prettyCode);
	Section section(0x00, "name", this);

	// Assign names to functions
	{
		Chunk<128> data;
		uint32_t count = linearHelper.functions().size();
		encodeULEB128(count, data);

		for (const Function* F : linearHelper.functions())
		{
			uint32_t functionId = linearHelper.getFunctionIds().at(F);
			encodeULEB128(functionId, data);
			encodeULEB128(F->getName().size(), data);
			data << F->getName().str();
		}

		encodeULEB128(0x01, section);
		encodeULEB128(data.tell(), section);
		section << data.str();
	}

	section.encode();
}

void CheerpWasmWriter::compileModule()
{
	// Magic number for wasm.
	encodeULEB128(0x00, stream);
	encodeULEB128(0x61, stream);
	encodeULEB128(0x73, stream);
	encodeULEB128(0x6D, stream);
	// Version number.
	encodeULEB128(0x01, stream);
	encodeULEB128(0x00, stream);
	encodeULEB128(0x00, stream);
	encodeULEB128(0x00, stream);

	compileTypeSection();

	compileImportSection();

	compileFunctionSection();

	compileTableSection();

	if (!useWasmLoader && !WasmImportedMemory)
		compileMemorySection();

	compileGlobalSection();

	compileExportSection();

	compileElementSection();

	compileDataCountSection();

	compileCodeSection();

	compileDataSection();

	if (prettyCode) {
		compileNameSection();
	}
}

void CheerpWasmWriter::makeWasm()
{
	compileModule();
}

void CheerpWasmWriter::WasmGepWriter::addValue(const llvm::Value* v, uint32_t size)
{
	addedValues.emplace_back(v, size);
}

void CheerpWasmWriter::WasmGepWriter::subValue(const llvm::Value* v, uint32_t size)
{
	subbedValues.emplace_back(v, size);
}

void CheerpWasmWriter::WasmGepWriter::compileValue(const llvm::Value* v, uint32_t size) const
{
	writer.compileOperand(code, v);
	if (size > 1)
	{
		if (isPowerOf2_32(size))
		{
			writer.encodeInst(WasmS32Opcode::I32_CONST, Log2_32(size), code);
			writer.encodeInst(WasmOpcode::I32_SHL, code);
		}
		else
		{
			writer.encodeInst(WasmS32Opcode::I32_CONST, size, code);
			writer.encodeInst(WasmOpcode::I32_MUL, code);
		}
	}
}

uint32_t CheerpWasmWriter::WasmGepWriter::compileValues(bool positiveOffsetAllowed) const
{
	struct ValuesToAdd
	{
		ValuesToAdd(const llvm::Value* v, bool toInvert, uint32_t multiplier)
			: v(v), toInvert(toInvert), multiplier(multiplier)
		{
		}
		const llvm::Value* v;
		bool toInvert;
		uint32_t multiplier;
	};

	std::vector<ValuesToAdd> V;

	for (auto& it: addedValues)
	{
		V.push_back(ValuesToAdd(it.first, /*toInvert*/false, it.second));
	}

	for (auto& it: subbedValues)
	{
		V.push_back(ValuesToAdd(it.first, /*toInvert*/true, it.second));
	}
	//Since we first insert addedValues and only then subbedValues
	//And the sorting method is stable, for a given multiplier class,
	//IFF there are values with toInvert == false they have to be clustered at the beginning

	std::sort(V.begin(), V.end(), [](const ValuesToAdd& A, const ValuesToAdd& B) -> bool {
				if (A.multiplier != B.multiplier)
					return (A.multiplier > B.multiplier);
				return false;
			}
	    );

	struct GroupedValuesToAdd
	{
		GroupedValuesToAdd(uint32_t multiplier)
			: constantPart(0), multiplier(multiplier)
		{
		}
		void add(const ValuesToAdd& v)
		{
			assert(v.multiplier == multiplier);
			if (v.toInvert)
				valuesToInvert.push_back(v.v);
			else
				valuesToAdd.push_back(v.v);
		}
		void addConstant(uint32_t c)
		{
			assert(c % multiplier == 0);
			assert(c > 0);
			constantPart += c/multiplier;
		}
		bool hasPositive() const
		{
			return constantPart != 0 || !valuesToAdd.empty();
		}
		void sort(const CheerpWasmWriter& writer)
		{
			sortImpl(writer, valuesToAdd);
			sortImpl(writer, valuesToInvert);
		}
	private:
		void sortImpl(const CheerpWasmWriter& writer, std::vector<const llvm::Value*>& toSort)
		{
			std::vector<std::pair<uint32_t, const llvm::Value*>> V;
			for (const llvm::Value* v : toSort)
			{
				V.push_back({writer.findDepth(v), v});
			}
			std::sort(V.begin(), V.end(), [](const std::pair<uint32_t, const llvm::Value*>& A, const std::pair<uint32_t, const llvm::Value*>&B) -> bool
					{
						if (A.first != B.first)
							return A.first < B.first;
						return false;
					});
			for (uint32_t i=0; i<V.size(); i++)
			{
				toSort[i] = V[i].second;
			}

		}
	public:
		uint32_t constantPart;
		uint32_t multiplier;
		std::vector<const llvm::Value*> valuesToAdd;
		std::vector<const llvm::Value*> valuesToInvert;
	};

	std::vector<GroupedValuesToAdd> V2;

	for (auto& v: V)
	{
		if (v.multiplier == 0)
			continue;
		if (V2.empty() || V2.back().multiplier != v.multiplier)
		{
			V2.push_back(GroupedValuesToAdd(v.multiplier));
		}
		V2.back().add(v);
	}

	auto initializeYetToBeEncodedOffset = [this, &positiveOffsetAllowed](std::vector<GroupedValuesToAdd>& V2, bool& first) -> uint32_t
	{
		if (!positiveOffsetAllowed)
		{
			uint32_t toBeHandled = constPart;
			//In these cases constantPart should not be used, so it has to be merged in the GroupedValuesToAdd's vector
			if (toBeHandled != 0)
			{
				for (auto& grouped : V2)
				{
					if (toBeHandled % grouped.multiplier == 0)
					{
						grouped.addConstant(toBeHandled);
						toBeHandled = 0;
						break;
					}
				}
			}
			if (toBeHandled != 0)
			{
				V2.push_back(GroupedValuesToAdd(1));
					V2.back().addConstant(toBeHandled);
				toBeHandled = 0;
			}
			assert(toBeHandled == 0);
			return 0;
		}
		else if (std::none_of(V2.begin(), V2.end(), [](const GroupedValuesToAdd& g)->bool{return g.hasPositive();}))
		{
			//If we have to put a 0, it's always beneficial to put the maximum value that comes in the single byte encoding
			writer.encodeInst(WasmS32Opcode::I32_CONST, 0, code);
			first = false;
			return constPart;
		}
		else
		{
			return constPart;
		}
	};

	bool first = true;
	//The call to the lambda will properly initialize yetToBeEncodedOffset AND set first to true if something has been written in the stack
	const uint32_t yetToBeEncodedOffset = initializeYetToBeEncodedOffset(V2, first);

	std::stable_partition(V2.begin(), V2.end(), [](const GroupedValuesToAdd& g) -> bool { return g.hasPositive(); });

	if (first)
		assert(!V2.empty() && V2.front().hasPositive());

	for (GroupedValuesToAdd& p : V2)
	{
		p.sort(writer);
	}

	bool singlePositiveValue = true;
	for (const GroupedValuesToAdd& p : V2)
	{
		const bool invertSign = (p.hasPositive() == false) && (first == false);
		bool is_first = true;

		for (const llvm::Value* v : p.valuesToAdd)
		{
			writer.compileOperand(code, v);
			if (writer.needsUnsignedTruncation(v, /*asmjs*/true))
				singlePositiveValue = false;
			if (!is_first)
			{
				writer.encodeInst(WasmOpcode::I32_ADD, code);
				singlePositiveValue = false;
			}
			is_first = false;
		}

		if (p.constantPart)
		{
			writer.encodeInst(WasmS32Opcode::I32_CONST, p.constantPart, code);
			if (!is_first)
				writer.encodeInst(WasmOpcode::I32_ADD, code);
			singlePositiveValue = false;
			is_first = false;
		}

		for (const llvm::Value* v : p.valuesToInvert)
		{
			writer.compileOperand(code, v);
			if (!is_first)
			{
				if (invertSign)
					writer.encodeInst(WasmOpcode::I32_ADD, code);
				else
					writer.encodeInst(WasmOpcode::I32_SUB, code);
			}
			singlePositiveValue = false;
			is_first = false;
		}

		const uint32_t sizeCurr = p.multiplier * (invertSign ? -1 : 1);
		if (sizeCurr > 1)
		{
			if (isPowerOf2_32(sizeCurr))
			{
				writer.encodeInst(WasmS32Opcode::I32_CONST, Log2_32(sizeCurr), code);
				writer.encodeInst(WasmOpcode::I32_SHL, code);
			}
			else
			{
				writer.encodeInst(WasmS32Opcode::I32_CONST, sizeCurr, code);
				writer.encodeInst(WasmOpcode::I32_MUL, code);
			}
			singlePositiveValue = false;
		}

		if(!first)
		{
			if (invertSign || p.hasPositive())
				writer.encodeInst(WasmOpcode::I32_ADD, code);
			else
				writer.encodeInst(WasmOpcode::I32_SUB, code);
		}
		first = false;
	}

	//In any case we have put something on the stack
	assert(!first);

	// We assume no access to the first 4k is legal, so a small offset can be safely encoded in the load/store
	if(!singlePositiveValue && yetToBeEncodedOffset > 4096)
	{
		writer.encodeInst(WasmS32Opcode::I32_CONST, yetToBeEncodedOffset, code);
		writer.encodeInst(WasmOpcode::I32_ADD, code);
		return 0;
	}

	return yetToBeEncodedOffset;
}

void CheerpWasmWriter::WasmGepWriter::addConst(int64_t v)
{
	assert(v);
	// Just make sure that the constant part of the offset is not too big
	// TODO: maybe use i64.const here instead of crashing
	assert(v>=std::numeric_limits<int32_t>::min());
	assert(v<=std::numeric_limits<uint32_t>::max());

	constPart += v;
}
