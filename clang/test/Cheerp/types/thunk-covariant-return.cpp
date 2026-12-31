// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -no-opaque-pointers -emit-llvm -o - %s | FileCheck %s
// RUN: %clang_cc1 -triple wasm32-browserpod-linux-wasm -no-opaque-pointers -emit-llvm -o - %s | FileCheck %s
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-genericjs -no-opaque-pointers -emit-llvm -o - %s | FileCheck %s

// The thunk in the vtable of the second base adjusts `this`, and it returns
// the type of the overridden method. The base of the covariant return type is
// at offset zero, so the returned pointer only changes type.

struct Cache {
  virtual ~Cache();
  int c;
};
struct Inspector {
  virtual Cache* get() = 0;
};
struct Impl : Cache, Inspector {
  Impl* get() override;
};
Impl* Impl::get() {
  return this;
}

// CHECK: define{{.*}} %struct._Z5Cache* @_ZTh{{n?[0-9]+}}_N4Impl3getEv.9Inspector(%struct._Z9Inspector*
// CHECK: %call = tail call{{.*}} %struct._Z4Impl* @_ZN4Impl3getEv(
// CHECK-NEXT: [[RET:%.*]] = bitcast %struct._Z4Impl* %call to %struct._Z5Cache*
// CHECK-NEXT: ret %struct._Z5Cache* [[RET]]
