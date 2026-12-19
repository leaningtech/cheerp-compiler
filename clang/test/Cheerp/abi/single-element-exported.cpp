// RUN: not %clang_cc1 -triple cheerp-leaningtech-webbrowser-genericjs %s 2>&1 | FileCheck %s
// RUN: not %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm %s 2>&1 | FileCheck %s

// A class that holds a single scalar is passed as that scalar between C++
// functions. The signatures that JavaScript sees are not affected, because
// they cannot have a class by value at all: the calling convention relies on
// these errors.

namespace [[cheerp::genericjs]] client {
class [[cheerp::client_layout]] Object {};
class Thing : public Object {};
struct One;
// CHECK: error: Cheerp: Functions or methods forward declared in namespace client can not have naked Client types as parameter type
void takesThing(Thing t);
// CHECK: error: Cheerp: Functions or methods forward declared in namespace client can not have naked Client types as return type
Thing givesThing();
}

struct One { int v; };

namespace [[cheerp::genericjs]] client {
// CHECK: error: Cheerp: Functions or methods forward declared in namespace client can not have unknown types as parameter type
void takesOne(::One o);
}

// CHECK: error: Cheerp: Functions or methods that needs to be {{\[\[}}cheerp::jsexport{{\]\]}}-ed can not have unknown types as parameter type
[[cheerp::jsexport]] [[cheerp::genericjs]] int exportedTakes(One o) { return o.v; }
// CHECK: error: Cheerp: Functions or methods that needs to be {{\[\[}}cheerp::jsexport{{\]\]}}-ed can not have unknown types as return type
[[cheerp::jsexport]] [[cheerp::genericjs]] One exportedGives() { return One{1}; }

// A wasm function cannot hold a genericjs class, so no such class crosses
// to it by value. A class in linear memory can be held by both sides.
struct [[cheerp::genericjs]] JsOne { int v; };
// CHECK: error: Cheerp: Type 'JsOne' of parameter 'o' is incompatible with attribute 'wasm' of function 'wasmTakes'
[[cheerp::wasm]] int wasmTakes(JsOne o) { return o.v; }
