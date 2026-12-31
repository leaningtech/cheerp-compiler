// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -no-opaque-pointers -emit-llvm -o - %s | FileCheck %s
// RUN: %clang_cc1 -triple wasm32-browserpod-linux-wasm -no-opaque-pointers -emit-llvm -o - %s | FileCheck %s
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-genericjs -no-opaque-pointers -emit-llvm -o - %s | FileCheck %s

// The name of a thunk includes the class of `this` and the virtual base, since
// the offsets are not enough to tell two thunks apart on our targets.

// The destructor of W overrides the one of two unrelated virtual bases, with
// the same vcall offset offset
struct V1 { virtual ~V1(); int a; };
struct V2 { virtual ~V2(); int b; };
struct W : virtual V1, virtual V2 { ~W() override; };
W::~W() {}

// CHECK-DAG: define{{.*}} void @_ZTv0_{{[0-9]+}}_N1WD1Ev.2V1.2V1(%struct._Z2V1*
// CHECK-DAG: define{{.*}} void @_ZTv0_{{[0-9]+}}_N1WD1Ev.2V2.2V2(%struct._Z2V2*

// Res has tail padding in linear memory (data size 20, size 24), so its type
// is not a direct base of the type of Surf
struct Res { virtual ~Res(); long long t; int s; };
struct Surf : Res { ~Surf() override; };
struct RT : virtual Surf { ~RT() override; };
RT::~RT() {}

// CHECK-DAG: define{{.*}} void @_ZTv0_{{[0-9]+}}_N2RTD1Ev.4Surf.4Surf(%struct._Z4Surf*
// CHECK-DAG: define{{.*}} void @_ZTv0_{{[0-9]+}}_N2RTD1Ev.3Res.4Surf(%struct._Z3Res*

// A member pointer thunk takes the class of the method and keeps its name
struct M { virtual int f(); };
int (M::*pm)() = &M::f;

// CHECK-DAG: @_ZTh0_N1M1fEv
