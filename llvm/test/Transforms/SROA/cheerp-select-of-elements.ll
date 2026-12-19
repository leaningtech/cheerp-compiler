; RUN: opt < %s -passes='function(sroa,simplifycfg,sroa)' -S | FileCheck %s

; Without byte addressable memory SROA cannot cast pointers. Once the first
; run has rewritten gep(select(a, b)) as select(gep(a), gep(b)), the operands
; of the select already point to the element that replaces each alloca: the
; second run asked for a pointer to the type of the old alloca and built a GEP
; of the wrong type. The source is:
;
;   struct Obj { int a, b; };
;   struct ObjPtr { Obj* o; };
;   Obj* pick(Obj* x, Obj* y, bool first) {
;     ObjPtr a{x}; ObjPtr b{y}; ObjPtr r = first ? a : b; return r.o;
;   }

; CHECK-LABEL: @_Z4pickP3ObjS0_b(
; CHECK-NOT: alloca
; CHECK: select i1 %{{.*}}, %struct._Z3Obj* %x, %struct._Z3Obj* %y
; CHECK: ret

target datalayout = "b-e-p:32:32:32-i1:8:8-i8:8:8-i16:16:16-i24:8:8-i32:32:32-i64:64:64-f32:32:32-f64:64:64-a:0:32-f16:16:16-f32:32:32-f64:64:64-n8:16:32:64-S64"
target triple = "cheerp-leaningtech-webbrowser-genericjs"

%struct._Z3Obj = type <{ i32, i32 }>
%struct._Z6ObjPtr = type <{ %struct._Z3Obj* }>

; Function Attrs: mustprogress nounwind
define noundef %struct._Z3Obj* @_Z4pickP3ObjS0_b(%struct._Z3Obj* noundef %x, %struct._Z3Obj* noundef %y, i1 noundef zeroext %first) {
entry:
  %x.addr = alloca %struct._Z3Obj*, align 1
  %y.addr = alloca %struct._Z3Obj*, align 1
  %first.addr = alloca i8, align 1
  %a = alloca %struct._Z6ObjPtr, align 1
  %b = alloca %struct._Z6ObjPtr, align 1
  %r = alloca %struct._Z6ObjPtr, align 1
  store %struct._Z3Obj* %x, %struct._Z3Obj** %x.addr, align 1
  store %struct._Z3Obj* %y, %struct._Z3Obj** %y.addr, align 1
  %frombool = zext i1 %first to i8
  store i8 %frombool, i8* %first.addr, align 1
  call void @llvm.lifetime.start.p0s_struct._Z6ObjPtrs(i64 4, %struct._Z6ObjPtr* %a)
  %o = getelementptr inbounds %struct._Z6ObjPtr, %struct._Z6ObjPtr* %a, i32 0, i32 0
  %0 = load %struct._Z3Obj*, %struct._Z3Obj** %x.addr, align 1
  store %struct._Z3Obj* %0, %struct._Z3Obj** %o, align 1
  call void @llvm.lifetime.start.p0s_struct._Z6ObjPtrs(i64 4, %struct._Z6ObjPtr* %b)
  %o1 = getelementptr inbounds %struct._Z6ObjPtr, %struct._Z6ObjPtr* %b, i32 0, i32 0
  %1 = load %struct._Z3Obj*, %struct._Z3Obj** %y.addr, align 1
  store %struct._Z3Obj* %1, %struct._Z3Obj** %o1, align 1
  call void @llvm.lifetime.start.p0s_struct._Z6ObjPtrs(i64 4, %struct._Z6ObjPtr* %r)
  %2 = load i8, i8* %first.addr, align 1
  %tobool = trunc i8 %2 to i1
  br i1 %tobool, label %cond.true, label %cond.false

cond.true:                                        ; preds = %entry
  br label %cond.end

cond.false:                                       ; preds = %entry
  br label %cond.end

cond.end:                                         ; preds = %cond.false, %cond.true
  %cond-lvalue = phi %struct._Z6ObjPtr* [ %a, %cond.true ], [ %b, %cond.false ]
  call void @llvm.memcpy.p0s_struct._Z6ObjPtrs.p0s_struct._Z6ObjPtrs.i32(%struct._Z6ObjPtr* elementtype(%struct._Z6ObjPtr) align 1 %r, %struct._Z6ObjPtr* align 1 %cond-lvalue, i32 4, i1 false)
  %o2 = getelementptr inbounds %struct._Z6ObjPtr, %struct._Z6ObjPtr* %r, i32 0, i32 0
  %3 = load %struct._Z3Obj*, %struct._Z3Obj** %o2, align 1
  call void @llvm.lifetime.end.p0s_struct._Z6ObjPtrs(i64 4, %struct._Z6ObjPtr* %r)
  call void @llvm.lifetime.end.p0s_struct._Z6ObjPtrs(i64 4, %struct._Z6ObjPtr* %b)
  call void @llvm.lifetime.end.p0s_struct._Z6ObjPtrs(i64 4, %struct._Z6ObjPtr* %a)
  ret %struct._Z3Obj* %3
}

; Function Attrs: nocallback nofree nosync nounwind willreturn memory(argmem: readwrite)
declare void @llvm.lifetime.start.p0s_struct._Z6ObjPtrs(i64 immarg, %struct._Z6ObjPtr* nocapture)

; Function Attrs: nocallback nofree nounwind willreturn memory(argmem: readwrite)
declare void @llvm.memcpy.p0s_struct._Z6ObjPtrs.p0s_struct._Z6ObjPtrs.i32(%struct._Z6ObjPtr* noalias nocapture writeonly, %struct._Z6ObjPtr* noalias nocapture readonly, i32, i1 immarg)

; Function Attrs: nocallback nofree nosync nounwind willreturn memory(argmem: readwrite)
declare void @llvm.lifetime.end.p0s_struct._Z6ObjPtrs(i64 immarg, %struct._Z6ObjPtr* nocapture)



