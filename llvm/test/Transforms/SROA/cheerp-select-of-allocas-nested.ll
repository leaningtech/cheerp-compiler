; RUN: opt < %s -passes=sroa,verify -S | FileCheck %s

; Without byte addressable memory SROA cannot cast pointers. Here a select
; has the allocas themselves as operands, and each alloca is replaced by its
; innermost element, two levels down. No pointer to the struct can be had
; from the new alloca, so the select becomes one of pointers to the element:
; the new alloca is its operand as it is, the other operand is walked down.
; The GEP that used the select then starts at the element and has nothing
; left to walk. The second select is only reached through a GEP, which SROA
; folds into its operands first; the select that the fold leaves without
; users must go, or it would keep an operand of the old type next to the
; rewritten one. The source is:
;
;   struct Obj { int a, b; };
;   struct ObjPtr { Obj* o; };
;   struct Wrap { ObjPtr in; };
;   Obj* nested(Obj* x, Obj* y, int n) {
;     Wrap a{{x}}; Wrap b{{y}};
;     Wrap* p = &a; if (n > 2) p = &b;
;     ObjPtr* q = &p->in; if (n > 5) q = &a.in;
;     return q->o;
;   }

; CHECK-LABEL: @nested(
; CHECK: [[A:%.*]] = alloca %struct.Obj*
; CHECK: [[B:%.*]] = alloca %struct.Obj*
; CHECK-NOT: getelementptr
; CHECK: [[P:%.*]] = select i1 %cmp, %struct.Obj** [[B]], %struct.Obj** [[A]]
; CHECK-NOT: getelementptr
; CHECK: [[Q:%.*]] = select i1 %cmp2, %struct.Obj** [[A]], %struct.Obj** [[P]]
; CHECK: [[R:%.*]] = load %struct.Obj*, %struct.Obj** [[Q]]
; CHECK: ret %struct.Obj* [[R]]

target datalayout = "b-e-p:32:32:32-i1:8:8-i8:8:8-i16:16:16-i24:8:8-i32:32:32-i64:64:64-f32:32:32-f64:64:64-a:0:32-f16:16:16-f32:32:32-f64:64:64-n8:16:32:64-S64"
target triple = "cheerp-leaningtech-webbrowser-genericjs"

%struct.Obj = type { i32, i32 }
%struct.ObjPtr = type { %struct.Obj* }
%struct.Wrap = type { %struct.ObjPtr }

define %struct.Obj* @nested(%struct.Obj* %x, %struct.Obj* %y, i32 %n) {
entry:
  %a = alloca %struct.Wrap, align 4
  %b = alloca %struct.Wrap, align 4
  %o = getelementptr inbounds %struct.Wrap, %struct.Wrap* %a, i32 0, i32 0, i32 0
  store %struct.Obj* %x, %struct.Obj** %o, align 4
  %o1 = getelementptr inbounds %struct.Wrap, %struct.Wrap* %b, i32 0, i32 0, i32 0
  store %struct.Obj* %y, %struct.Obj** %o1, align 4
  %cmp = icmp sgt i32 %n, 2
  %p = select i1 %cmp, %struct.Wrap* %b, %struct.Wrap* %a
  %in = getelementptr inbounds %struct.Wrap, %struct.Wrap* %p, i32 0, i32 0
  %cmp2 = icmp sgt i32 %n, 5
  %in3 = getelementptr inbounds %struct.Wrap, %struct.Wrap* %a, i32 0, i32 0
  %q = select i1 %cmp2, %struct.ObjPtr* %in3, %struct.ObjPtr* %in
  %o5 = getelementptr inbounds %struct.ObjPtr, %struct.ObjPtr* %q, i32 0, i32 0
  %r = load %struct.Obj*, %struct.Obj** %o5, align 4
  ret %struct.Obj* %r
}

; The same with the layout that a class gets whose first member is a class:
; the inner class is a direct base of the outer type, which holds its
; elements itself, and the way down is a cast to the base instead of a GEP.

%struct.WrapB = type directbase %struct.ObjPtr <{ %struct.Obj* }>

; CHECK-LABEL: @nested_base(
; CHECK: [[A:%.*]] = alloca %struct.Obj*
; CHECK: [[B:%.*]] = alloca %struct.Obj*
; CHECK-NOT: getelementptr
; CHECK: [[P:%.*]] = select i1 %cmp, %struct.Obj** [[B]], %struct.Obj** [[A]]
; The cast stays, as a no-op
; CHECK: [[IN:%.*]] = bitcast %struct.Obj** [[P]] to %struct.Obj**
; CHECK-NOT: getelementptr
; CHECK: [[Q:%.*]] = select i1 %cmp2, %struct.Obj** [[A]], %struct.Obj** [[IN]]
; CHECK: [[R:%.*]] = load %struct.Obj*, %struct.Obj** [[Q]]
; CHECK: ret %struct.Obj* [[R]]

define %struct.Obj* @nested_base(%struct.Obj* %x, %struct.Obj* %y, i32 %n) {
entry:
  %a = alloca %struct.WrapB, align 4
  %b = alloca %struct.WrapB, align 4
  %o = getelementptr inbounds %struct.WrapB, %struct.WrapB* %a, i32 0, i32 0
  store %struct.Obj* %x, %struct.Obj** %o, align 4
  %o1 = getelementptr inbounds %struct.WrapB, %struct.WrapB* %b, i32 0, i32 0
  store %struct.Obj* %y, %struct.Obj** %o1, align 4
  %cmp = icmp sgt i32 %n, 2
  %p = select i1 %cmp, %struct.WrapB* %b, %struct.WrapB* %a
  %in = bitcast %struct.WrapB* %p to %struct.ObjPtr*
  %cmp2 = icmp sgt i32 %n, 5
  %in3 = bitcast %struct.WrapB* %a to %struct.ObjPtr*
  %q = select i1 %cmp2, %struct.ObjPtr* %in3, %struct.ObjPtr* %in
  %o5 = getelementptr inbounds %struct.ObjPtr, %struct.ObjPtr* %q, i32 0, i32 0
  %r = load %struct.Obj*, %struct.Obj** %o5, align 4
  ret %struct.Obj* %r
}
