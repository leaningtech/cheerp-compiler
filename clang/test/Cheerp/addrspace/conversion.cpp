// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -no-opaque-pointers -emit-llvm -o - %s | FileCheck %s

[[cheerp::wasm]] int wg[4];
[[cheerp::wasm]] int* wptr();
[[cheerp::wasm]] int** wptrptr();
[[cheerp::genericjs]] int gread(int* p);

struct [[cheerp::wasm]] W { int* p; int** pp; int* arr[2]; int (*f)(int); };
[[cheerp::wasm]] W w;

// A pointer to a scalar in linear memory becomes a JS pointer where it is
// passed, stored or returned. The JS pointer carries the pointee type.

// CHECK-LABEL: define{{.*}} @_Z8argumentv()
// CHECK: %[[P:.*]] = call elementtype(i32) i32 addrspace(2)* @llvm.cheerp.typed.ptrcast.p2i32.p2i32(i32 addrspace(2)* addrspacecast (i32 addrspace(4)* getelementptr inbounds ([4 x i32], [4 x i32] addrspace(4)* @wg, i32 0, i32 1) to i32 addrspace(2)*))
// CHECK: call{{.*}} i32 @_Z5greadPi(i32 addrspace(2)* noundef %[[P]])
[[cheerp::genericjs]] int argument() { return gread(&wg[1]); }

// CHECK-LABEL: define{{.*}} @_Z6storedv()
// CHECK: %[[CALL:.*]] = call{{.*}} i32 addrspace(4)* @_Z4wptrv()
// CHECK: %[[CAST:.*]] = addrspacecast i32 addrspace(4)* %[[CALL]] to i32 addrspace(2)*
// CHECK: %[[P:.*]] = call elementtype(i32) i32 addrspace(2)* @llvm.cheerp.typed.ptrcast.p2i32.p2i32(i32 addrspace(2)* %[[CAST]])
// CHECK: load i32, i32 addrspace(2)* %[[P]]
[[cheerp::genericjs]] int stored() { int* p = wptr(); return *p; }

// CHECK-LABEL: define{{.*}} i32 addrspace(2)* @_Z8returnedv()
// CHECK: %[[PP:.*]] = load i32 addrspace(4)* addrspace(4)*, i32 addrspace(4)* addrspace(4)* addrspace(4)*
// CHECK: %[[INNER:.*]] = load i32 addrspace(4)*, i32 addrspace(4)* addrspace(4)* %[[PP]]
// CHECK: %[[CAST:.*]] = addrspacecast i32 addrspace(4)* %[[INNER]] to i32 addrspace(2)*
// CHECK: %[[P:.*]] = call elementtype(i32) i32 addrspace(2)* @llvm.cheerp.typed.ptrcast.p2i32.p2i32(i32 addrspace(2)* %[[CAST]])
// CHECK: ret i32 addrspace(2)* %[[P]]
[[cheerp::genericjs]] int* returned() { return *w.pp; }

// Linear memory holds linear memory pointers, whichever function reads it.

// CHECK-LABEL: define{{.*}} @_Z6nestedv()
// CHECK-NOT: addrspace(2)
// CHECK: %arrayidx = getelementptr inbounds i32 addrspace(4)*, i32 addrspace(4)* addrspace(4)* %{{.*}}, i32 1
// CHECK-NOT: addrspace(2)
// CHECK: %[[CALL:.*]] = call{{.*}} i32 addrspace(4)* addrspace(4)* @_Z7wptrptrv()
// CHECK: load i32 addrspace(4)*, i32 addrspace(4)* addrspace(4)* %[[CALL]]
// CHECK-NOT: addrspace(2)
// CHECK: ret i32
[[cheerp::genericjs]] int nested() { return **w.pp + w.pp[1][0] + *w.arr[1] + **wptrptr(); }

// A function pointer found in linear memory is called as a wasm function.

// CHECK-LABEL: define{{.*}} @_Z8indirecti(
// CHECK: %[[F:.*]] = load i32 (i32) addrspace(4)*, i32 (i32) addrspace(4)* addrspace(4)*
// CHECK: call{{.*}} addrspace(4) i32 %[[F]](i32
[[cheerp::genericjs]] int indirect(int x) { return w.f(x); }

// Two pointers that meet are converted to the type of the expression.

// CHECK-LABEL: define{{.*}} @_Z11conditionalb(
// CHECK: cond.true:
// CHECK: %[[P:.*]] = call elementtype(i32) i32 addrspace(2)* @llvm.cheerp.typed.ptrcast.p2i32.p2i32(i32 addrspace(2)* addrspacecast (i32 addrspace(4)* getelementptr inbounds ([4 x i32], [4 x i32] addrspace(4)* @wg, i32 0, i32 2) to i32 addrspace(2)*))
// CHECK: %cond = phi i32 addrspace(2)* [ %[[P]], %cond.true ], [ %l, %cond.false ]
[[cheerp::genericjs]] int conditional(bool c) { int l = 0; int* p = c ? &wg[2] : &l; return *p; }

// CHECK-LABEL: define{{.*}} @_Z10comparisonPi(
// CHECK: %[[P:.*]] = call elementtype(i32) i32 addrspace(2)* @llvm.cheerp.typed.ptrcast.p2i32.p2i32(
// CHECK: icmp eq i32 addrspace(2)* %a, %[[P]]
[[cheerp::genericjs]] bool comparison(int* a) { return a == &wg[1]; }

// A cast written by the user gives back the address of wasm data that was
// carried as a void pointer.

// CHECK-LABEL: define{{.*}} @_Z5bytesv()
// CHECK: %[[V:.*]] = call elementtype(i8) i8 addrspace(2)* @llvm.cheerp.typed.ptrcast.p2i8.p2i8(
// CHECK: %[[Q:.*]] = addrspacecast i8 addrspace(2)* %[[V]] to i32 addrspace(4)*
// CHECK: load i32, i32 addrspace(4)* %[[Q]]
[[cheerp::genericjs]] int bytes() { void* v = &wg[0]; int __wasm* q = (int __wasm*)v; return *q; }

// CHECK-LABEL: define{{.*}} @_Z8fromWasmv()
// CHECK: %[[P:.*]] = call elementtype(i32) i32 addrspace(2)* @llvm.cheerp.typed.ptrcast.p2i32.p2i32(
// CHECK: call{{.*}} i32 @_Z5greadPi(i32 addrspace(2)* noundef %[[P]])
[[cheerp::wasm]] int fromWasm() { return gread(&wg[2]); }
