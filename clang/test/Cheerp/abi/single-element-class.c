// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -no-opaque-pointers -Wno-deprecated-non-prototype -emit-llvm -o - %s | FileCheck %s
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-genericjs -no-opaque-pointers -Wno-deprecated-non-prototype -emit-llvm -o - %s | FileCheck %s

// The single element rule in C, with and without a prototype.

struct Int { int v; };
struct Empty {};
struct Two { int a, b; };

// CHECK: define{{.*}} i32 @fInt(i32 %a.coerce)
struct Int fInt(struct Int a) { return a; }
// CHECK: define{{.*}} void @fEmpty(i32 noundef %b)
struct Empty fEmpty(struct Empty a, int b) { return a; }
// CHECK: define{{.*}} void @fTwo(%struct._Z3Two* noalias sret(%struct._Z3Two) align {{[0-9]+}} %agg.result, %struct._Z3Two* noalias noundef align {{[0-9]+}} %a)
struct Two fTwo(struct Two a) { return a; }

// CHECK: define{{.*}} i32 @fOld(i32 %a.coerce)
struct Int fOld(a) struct Int a; { return a; }

struct Int fNoProto();
// CHECK: define{{.*}} i32 @callNoProto(i32 %a.coerce)
// CHECK: call i32 bitcast (i32 (...)* @fNoProto to i32 (i32)*)(i32 %{{.*}})
struct Int callNoProto(struct Int a) { return fNoProto(a); }
