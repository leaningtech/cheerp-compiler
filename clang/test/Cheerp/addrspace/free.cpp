// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -no-opaque-pointers -emit-llvm -o - %s | FileCheck %s

extern "C" void free(void*);

struct [[cheerp::genericjs]] G { int a; };
struct [[cheerp::wasm]] W { int a; };

// The pointer may come from linear memory, so the call keeps the function.
// CHECK-LABEL: define{{.*}} @_Z8freeIntsPi(
// CHECK: call void @llvm.cheerp.deallocate.{{.*}}({{.*}}@free{{.*}}, i32
[[cheerp::genericjs]] void freeInts(int* p) { free(p); }

// CHECK-LABEL: define{{.*}} @_Z8freeWasmP1W(
// CHECK: call void @llvm.cheerp.deallocate.{{.*}}({{.*}}@free{{.*}}, %struct._Z1W
[[cheerp::genericjs]] void freeWasm(W* p) { free(p); }

// CHECK-LABEL: define{{.*}} @_Z13freeGenericjsP1G(
// CHECK: call void @llvm.cheerp.deallocate.{{.*}}(i8{{[^,@]*}} null, %struct._Z1G
[[cheerp::genericjs]] void freeGenericjs(G* p) { free(p); }
