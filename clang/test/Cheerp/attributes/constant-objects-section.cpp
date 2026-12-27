// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -std=c++20 -emit-llvm -o - %s | FileCheck %s --check-prefixes=CHECK,WASM
// RUN: %clang_cc1 -triple wasm32-browserpod-linux-wasm -std=c++20 -emit-llvm -o - %s | FileCheck %s --check-prefixes=CHECK,WASM
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-genericjs -std=c++20 -emit-llvm -o - %s | FileCheck %s --check-prefixes=CHECK,JS

// Template parameter objects and the constants of __builtin_source_location
// have no declaration in the source that could carry an attribute. They are
// placed in linear memory when their class is there, whichever function uses
// them first.

namespace std {
struct source_location {
  struct __impl {
    const char *_M_file_name;
    const char *_M_function_name;
    unsigned _M_line;
    unsigned _M_column;
  };
};
}

struct Default {
  int v[2];
};

struct [[cheerp::genericjs]] Js {
  int v[2];
};

template <Default D> [[cheerp::genericjs]] int defaultFromJs() { return D.v[0]; }
template <Default D> int defaultFromDefault() { return D.v[1]; }
template <Js J> [[cheerp::genericjs]] int js() { return J.v[0]; }

// The same object is used first by a genericjs function, then by a default one
[[cheerp::genericjs]] int useJs() {
  return defaultFromJs<Default{{1, 2}}>() + js<Js{{3, 4}}>();
}
int useDefault() { return defaultFromDefault<Default{{1, 2}}>(); }

const void *location() { return __builtin_source_location(); }

// WASM-DAG: @_ZTAXtl7DefaulttlA2_iLi1ELi2EEEE = linkonce_odr constant %struct._Z7Default { [2 x i32] [i32 1, i32 2] }, section "asmjs", comdat
// JS-DAG: @_ZTAXtl7DefaulttlA2_iLi1ELi2EEEE = linkonce_odr constant %struct._Z7Default <{ [2 x i32] [i32 1, i32 2] }>, comdat
// CHECK-DAG: @_ZTAXtl2JstlA2_iLi3ELi4EEEE = linkonce_odr constant %struct._Z2Js <{ [2 x i32] [i32 3, i32 4] }>, comdat
// WASM-DAG: @.constant = private unnamed_addr constant %struct._ZNSt15source_location6__implE { ptr @.str, ptr @.str.1, i32 {{[0-9]+}}, i32 {{[0-9]+}} }, section "asmjs", align 4
// JS-DAG: @.constant = private unnamed_addr constant %struct._ZNSt15source_location6__implE <{ ptr @.str, ptr @.str.1, i32 {{[0-9]+}}, i32 {{[0-9]+}} }>, align 1
