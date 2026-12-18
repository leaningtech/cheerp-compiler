// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-genericjs -no-opaque-pointers -emit-llvm -o - %s | FileCheck %s

// A function type that takes an incomplete class by value cannot be
// converted yet, and a pointer to it points to a function type that takes the
// class by pointer. The elementtype of the intrinsic of a comparison must be
// that same type, or the module fails the verifier.

struct Incomplete;
typedef int (*Fn)(Incomplete);

// CHECK-LABEL: define{{.*}} @_Z6isNullPFi10IncompleteE(
// CHECK: call void @llvm.cheerp.pointer.element.type{{.*}}(i32 (%struct._Z10Incomplete*)* elementtype(i32 (%struct._Z10Incomplete*)) %f)
// CHECK: icmp eq i32 (%struct._Z10Incomplete*)* %f, null
bool isNull(Fn f) { return f == nullptr; }

// CHECK-LABEL: define{{.*}} @_Z4samePFi10IncompleteES1_(
// CHECK: call void @llvm.cheerp.pointer.element.type{{.*}}(i32 (%struct._Z10Incomplete*)* elementtype(i32 (%struct._Z10Incomplete*)) %a)
// CHECK: icmp eq i32 (%struct._Z10Incomplete*)* %a, %b
bool same(Fn a, Fn b) { return a == b; }
