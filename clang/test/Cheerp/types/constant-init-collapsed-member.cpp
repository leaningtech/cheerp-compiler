// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -std=c++20 -emit-llvm -o - %s | FileCheck %s
// RUN: %clang_cc1 -triple wasm32-browserpod-linux-wasm -std=c++20 -emit-llvm -o - %s | FileCheck %s
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-genericjs -std=c++20 -emit-llvm -o - %s | FileCheck %s

// The constant of a record must have the type of the record. Only the base or
// the field at offset zero is collapsed into it, so the first field is a
// constant of its own type when a vtable pointer or a base comes before it,
// and so is a base that follows the vtable pointer and the fields.
// Structs are packed on genericjs, hence the optional angle brackets.

struct Meta { constexpr Meta(long v = 7) : ptr(v) {} long ptr; };
struct A { int a = 3; };
struct A2 { Meta m{11}; int a = 4; };
struct B { int b = 22; };
struct E {};

struct VptrField { constexpr VptrField() {} virtual void f(); Meta m; int x = 1; };
constinit VptrField vptrField;
// CHECK: @vptrField = global %struct._Z9VptrField {{<?}}{ ptr @_ZTV9VptrField, %struct._Z4Meta {{<?}}{ i32 7 }{{>?}}, i32 1 }{{>?}}

struct BaseField : A { constexpr BaseField() {} Meta m; int x = 2; };
constinit BaseField baseField;
// CHECK: @baseField = global %struct._Z9BaseField {{<?}}{ i32 3, %struct._Z4Meta {{<?}}{ i32 7 }{{>?}}, i32 2 }{{>?}}

struct FirstField { constexpr FirstField() {} Meta m; int x = 3; };
constinit FirstField firstField;
// CHECK: @firstField = global %struct._Z10FirstField {{<?}}{ i32 7, i32 3 }{{>?}}

struct VptrBase : A { constexpr VptrBase() {} virtual void f(); int x = 4; };
constinit VptrBase vptrBase;
// CHECK: @vptrBase = global %struct._Z8VptrBase {{<?}}{ ptr @_ZTV8VptrBase, i32 4, %struct._Z1A {{<?}}{ i32 3 }{{>?}} }{{>?}}

struct VptrBaseField : A2 { constexpr VptrBaseField() {} virtual void f(); int x = 5; };
constinit VptrBaseField vptrBaseField;
// CHECK: @vptrBaseField = global %struct._Z13VptrBaseField {{<?}}{ ptr @_ZTV13VptrBaseField, i32 5, %struct._Z2A2 {{<?}}{ i32 11, i32 4 }{{>?}} }{{>?}}

struct Base { constexpr Base() {} virtual void f(); Meta meta; };
struct Derived : Base { explicit constexpr Derived(int v) : data(nullptr), n(v) {} void f() override; int* data; int n; };
constinit Derived derived(42);
// CHECK: @derived = global %struct._Z7Derived {{<?}}{ ptr @_ZTV7Derived, %struct._Z4Meta {{<?}}{ i32 7 }{{>?}}, ptr null, i32 42 }{{>?}}

struct VptrTwoBases : A, B { constexpr VptrTwoBases() {} virtual void f(); int x = 7; };
constinit VptrTwoBases vptrTwoBases;
// CHECK: @vptrTwoBases = global %struct._Z12VptrTwoBases {{<?}}{ ptr @_ZTV12VptrTwoBases, i32 7, %struct._Z1A {{<?}}{ i32 3 }{{>?}}, %struct._Z1B {{<?}}{ i32 22 }{{>?}} }{{>?}}

struct EmptyBaseField : E { constexpr EmptyBaseField() {} Meta m{99}; int x = 9; };
constinit EmptyBaseField emptyBaseField;
// CHECK: @emptyBaseField = global %struct._Z14EmptyBaseField {{<?}}{ i32 99, i32 9 }{{>?}}

struct EmptyAndBase : E, A2 { constexpr EmptyAndBase() {} Meta m{10}; int x = 10; };
constinit EmptyAndBase emptyAndBase;
// CHECK: @emptyAndBase = global %struct._Z12EmptyAndBase {{<?}}{ i32 10, i32 10, %struct._Z2A2 {{<?}}{ i32 11, i32 4 }{{>?}} }{{>?}}

struct AggregateBase : A { Meta m; int x; };
constinit AggregateBase aggregateBase = {{5}, {6}, 7};
// CHECK: @aggregateBase = global %struct._Z13AggregateBase {{<?}}{ i32 5, %struct._Z4Meta {{<?}}{ i32 6 }{{>?}}, i32 7 }{{>?}}
