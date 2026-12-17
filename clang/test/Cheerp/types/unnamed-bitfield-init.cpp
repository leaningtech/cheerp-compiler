// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-genericjs -emit-llvm -o - %s | FileCheck %s --check-prefix=CHECK --check-prefix=JS
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -emit-llvm -o - %s | FileCheck %s --check-prefix=CHECK --check-prefix=WASM

// The storage of an unnamed bit-field is an integer in the type of the struct,
// and a constant must have that type: zero bits, not padding bytes

struct S { unsigned long a; unsigned :8; unsigned long b; };
struct M { unsigned a:4; unsigned :4; unsigned b:8; unsigned :0; unsigned c:3; };

// JS: %struct._Z1S = type <{ i32, i32, i32 }>
// WASM: %struct._Z1S = type asmjs { i32, i32, i32 }

// JS: @s = global %struct._Z1S <{ i32 1, i32 0, i32 2 }>
// WASM: @s = global %struct._Z1S { i32 1, i32 0, i32 2 }
S s = {1, 2};

// CHECK: @z = global %struct._Z1S zeroinitializer
S z = {};

// JS: @m = global %struct._Z1M <{ i32 32517, i32 3 }>
// WASM: @m = global %struct._Z1M { i32 32517, i32 3 }
M m = {5, 0x7f, 3};

// CHECK: @c = global %struct._Z1S
constexpr S k = {3, 4};
S c = k;
