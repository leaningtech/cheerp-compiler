// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-genericjs -emit-llvm -o - %s | FileCheck %s --check-prefix=JS
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -emit-llvm -o - %s | FileCheck %s --check-prefix=WASM

// Without byte addressing structs are packed, so the storage unit of a
// bit-field can start at any byte: the bits of a constant are placed from the
// start of the unit, not from a multiple of its size

struct D { char t; unsigned n:5; unsigned q:3; };
struct B { char c; unsigned x:3; };
struct E : B { char e; unsigned :2; unsigned y:9; };

// JS: %struct._Z1D = type <{ i8, i32 }>
// JS: @d = global %struct._Z1D <{ i8 120, i32 161 }>
// WASM: @d = global %struct._Z1D { i8 120, i32 161 }
D d = {'x', 1, 5};

// JS: @e = global %struct._Z1E <{ i8 99, i32 6, i8 101, i32 1200 }>
// WASM: @e = global {{.*}} { i8 99, i32 6, i8 101, i32 1200 }
constexpr E ec = {{'c', 6}, 'e', 300};
E e = ec;
