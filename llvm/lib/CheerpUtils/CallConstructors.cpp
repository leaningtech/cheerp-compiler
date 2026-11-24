//===-- CallConstructors.cpp - Cheerp backend pass ------------------------===//
//
//                     Cheerp: The C++ compiler for the Web
//
// This file is distributed under the Apache License v2.0 with LLVM Exceptions.
// See LICENSE.TXT for details.
//
// Copyright 2022-2023 Leaning Technologies
//
//===----------------------------------------------------------------------===//

#include "llvm/Cheerp/CallConstructors.h"
#include "llvm/Cheerp/Utility.h"
#include "llvm/ADT/Statistic.h"
#include "llvm/IR/Instructions.h"
#include "llvm/IR/LLVMContext.h"
#include "llvm/IR/Module.h"
#include "llvm/IR/IRBuilder.h"
#include "llvm/ADT/Triple.h"
#include "llvm/InitializePasses.h"
#include "llvm/Pass.h"

#define DEBUG_TYPE "callconstructors"

using namespace llvm;

namespace cheerp
{

PreservedAnalyses CallConstructorsPass::run(llvm::Module &M, llvm::ModuleAnalysisManager &MPA)
{
	Triple triple = Triple(M.getTargetTriple());
	bool isWasmStandalone = triple.isCheerpWasmStandalone();
	bool isCheerpOS = triple.isCheerpOS();
	bool useUtilityThread = !LowerAtomics && !isWasmStandalone && !isCheerpOS;
	FunctionType* Ty = FunctionType::get(Type::getVoidTy(M.getContext()), false);
	// NOTE: the entry point is in the default section of the target, whichever section main is in
	CheerpAS StartAS = CheerpAS(getCheerpDefaultFunctionAS(triple));
	Function* StartFunction = getOrCreateFunction(M, Ty, "_start", StartAS);
	if (!StartFunction->empty())
		return PreservedAnalyses::all();

	BasicBlock* StartEntry = BasicBlock::Create(M.getContext(),"entry", StartFunction);
	IRBuilder<> Builder(StartEntry);

	Function* StartPreThread = nullptr;
	if (useUtilityThread)
	{
		StartPreThread = getOrCreateFunction(M, Ty, "_startPreThread", StartAS);
		BasicBlock* StartPreThreadEntry = BasicBlock::Create(M.getContext(),"entry", StartPreThread);
		Builder.SetInsertPoint(StartPreThreadEntry);
	}

	if (LinearOutput == LinearOutputTy::Wasm)
	{
		// Here we declare the memory_init function, which will be called by _start.
		Function* memoryInit = getOrCreateFunction(M, Ty, "__memory_init", CheerpAS::Wasm);
		Builder.CreateCall(Ty, memoryInit);
	}
	// Add a call to initialise the tls to _start.
	Function* cheerpInitTls = getOrCreateFunction(M, Ty, "__cheerp_init_tls", StartAS);
	Builder.CreateCall(Ty, cheerpInitTls);

	Function* GetEnviron = M.getFunction("__syscall_main_environ");
	if (GetEnviron)
		Builder.CreateCall(GetEnviron->getFunctionType(), GetEnviron);

	for (Constant* C: cheerp::getGlobalConstructors(M))
		Builder.CreateCall(Ty, cast<Function>(C->getAggregateElement(1)->stripPointerCastsSafe()));
	removeGlobalConstructorsGlobal(M);

	if (useUtilityThread)
	{
		// If -pthread is passed, add a call to spawnUtility to setup the utility thread.
		Function* spawnUtility = getOrCreateFunction(M, Ty, "spawnUtility", CheerpAS::Client);
		Builder.CreateCall(Ty, spawnUtility);
		Builder.CreateRetVoid();
		Builder.SetInsertPoint(StartEntry);
	}

	Function* Main = getMainFunction(M);
	if (Main)
	{
		Value* ExitCode = nullptr;
		// NOTE: the arguments of a main in the other section are built by a
		// function of that section. Such a main gets no arguments and an empty environment
		Function* MainNoArgs = nullptr;
		if (Main->arg_size() && Main->getAddressSpace() != StartFunction->getAddressSpace())
		{
			FunctionType* NoArgsTy = FunctionType::get(Main->getReturnType(), false);
			MainNoArgs = Function::Create(NoArgsTy, GlobalValue::InternalLinkage, Main->getAddressSpace(), "__cheerp_main_noargs", &M);
			MainNoArgs->setSection(Main->getSection());
			Builder.SetInsertPoint(BasicBlock::Create(M.getContext(), "entry", MainNoArgs));
		}
		if (Main->arg_size())
		{
			if (Main->arg_size() != 2 && Main->arg_size() != 3)
				llvm::report_fatal_error("main function has a strange signature");
			Type* ArgcTy = Main->getArg(0)->getType();
			Type* ArgvTy = Main->getArg(1)->getType();
			Value* Argc = nullptr;
			Value* Argv = nullptr;
			Function* GetArgs = M.getFunction("__syscall_main_args");
			if (GetArgs && GetArgs->getSection() == Main->getSection())
			{
				unsigned AS = GetArgs->getFunctionType()->getParamType(0)->getPointerAddressSpace();
				Value* ArgcA = Builder.CreateAlloca(ArgcTy, AS);
				Value* ArgvA = Builder.CreateAlloca(ArgvTy, AS);
				ArrayRef<Value*> ArgsA = { ArgcA, ArgvA };
				Builder.CreateCall(GetArgs->getFunctionType(), GetArgs, { ArgcA, ArgvA});
				Argc = Builder.CreateLoad(ArgcTy, ArgcA);
				Argv = Builder.CreateLoad(ArgvTy, ArgvA);
			}
			else
			{
				Argc = ConstantInt::get(ArgcTy, 0);
				Argv = ConstantPointerNull::get(cast<PointerType>(ArgvTy));
			}

			if (Main->arg_size() == 3)
			{
				Type* EnvTy = Main->getArg(2)->getType();
				Value* Env = nullptr;

				if (GetEnviron->getSection() == Main->getSection())
				{
					Value* Environ = M.getNamedValue("environ");
					assert(Environ && "environ not present");
					Env = Builder.CreateLoad(EnvTy, Environ);
				}
				else
				{
					unsigned AS = EnvTy->getPointerAddressSpace();
					Type* EnvElemTy = Builder.getInt8Ty()->getPointerTo(AS);
					Env = Builder.CreateAlloca(EnvElemTy, AS);
					Builder.CreateStore(ConstantPointerNull::get(cast<PointerType>(EnvElemTy)), Env);
				}


				ExitCode = Builder.CreateCall(Main->getFunctionType(), Main, { Argc, Argv, Env });
			}
			else
			{
				ExitCode = Builder.CreateCall(Main->getFunctionType(), Main, { Argc, Argv });
			}
		}
		else
		{
			ExitCode = Builder.CreateCall(Main->getFunctionType(), Main);
		}
		if (MainNoArgs)
		{
			if (ExitCode->getType()->isVoidTy())
				Builder.CreateRetVoid();
			else
				Builder.CreateRet(ExitCode);
			Builder.SetInsertPoint(StartEntry);
			ExitCode = Builder.CreateCall(MainNoArgs->getFunctionType(), MainNoArgs);
		}
		if (!LowerAtomics || isWasmStandalone)
		{
			// In standalone mode, or if -pthread has been passed, we call exit after main, which will run global destructors
			Function* Exit = M.getFunction("exit");
			assert(Exit != nullptr);
			if (ExitCode->getType() != Builder.getInt32Ty())
				ExitCode = ConstantInt::get(Builder.getInt32Ty(), 0);
			Builder.CreateCall(Exit->getFunctionType(), Exit, ExitCode);
		}
	}
	Builder.CreateRetVoid();

	PreservedAnalyses PA = PreservedAnalyses::none();
	PA.preserveSet(CFGAnalyses::ID());
	return PA;
}

}
