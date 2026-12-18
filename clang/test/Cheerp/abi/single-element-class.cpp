// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -no-opaque-pointers -emit-llvm -o - %s | FileCheck %s --check-prefixes=CHECK,WASM,MIXED
// RUN: %clang_cc1 -triple wasm32-browserpod-linux-wasm -no-opaque-pointers -emit-llvm -o - %s | FileCheck %s --check-prefixes=CHECK,WASM,PTR
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-genericjs -DGENERICJS -Wno-cheerp-maybe-slow -no-opaque-pointers -emit-llvm -o - %s | FileCheck %s --check-prefixes=CHECK,JS,PTR

// A class that can be passed in registers and holds a single scalar is passed
// and returned as that scalar, and an empty one is ignored, on every Cheerp
// target. Everything else is passed and returned indirectly, as before.

struct Int { int v; };
struct Flt { float v; };
struct Dbl { double v; };
struct I64 { long long v; };
struct Bool { bool v; };
struct SChar { signed char v; };
struct UShort { unsigned short v; };
enum Color : unsigned char { Red };
struct Enum { Color v; };
struct Ptr { int *p; };
namespace std { inline namespace __1 {
struct wrapper { int *p; };
namespace chrono { struct handle { void *p; }; }
} }
struct Empty {};
struct Base { int *p; };
struct Derived : Empty, Base {};
struct Inner { Int a[1]; };
struct Nested { Inner in; };
struct Obj { int a, b; };
struct MemPtr { int Obj::*m; };
struct FnPtr { int (*f)(int); };
struct Two { int a, b; };
struct Arr2 { int a[2]; };
union Uni { int a; };
union EmptyUni {};
struct HasUni { Uni u; };
struct BitF { int x : 5; };
struct Ref { int &r; };
struct MemFn { int (Obj::*m)(); };
struct Padded { alignas(8) int v; };
struct NonTrivial { int v; NonTrivial(const NonTrivial &); ~NonTrivial(); };
struct Virt { virtual void f(); };
#ifdef GENERICJS
struct [[cheerp::bytelayout]] Bytes { int v; };
#endif

// CHECK: define{{.*}} i32 @_Z4fInt3Int(i32 %a.coerce)
Int fInt(Int a) { return a; }
// CHECK: define{{.*}} float @_Z4fFlt3Flt(float %a.coerce)
Flt fFlt(Flt a) { return a; }
// CHECK: define{{.*}} double @_Z4fDbl3Dbl(double %a.coerce)
Dbl fDbl(Dbl a) { return a; }
// CHECK: define{{.*}} i64 @_Z4fI643I64(i64 %a.coerce)
I64 fI64(I64 a) { return a; }
// Narrow integers are passed with their own width, without an extension
// attribute, as upstream does. A bool is an i1 as a value and an i8 in the
// class.
// CHECK: define{{.*}} i1 @_Z5fBool4Bool(i1 %a.coerce)
// CHECK: [[B:%.*]] = zext i1 %a.coerce to i8
// CHECK: store i8 [[B]], i8* %coerce.dive
Bool fBool(Bool a) { return a; }
// CHECK: define{{.*}} i8 @_Z6fSChar5SChar(i8 %a.coerce)
SChar fSChar(SChar a) { return a; }
// CHECK: define{{.*}} i16 @_Z7fUShort6UShort(i16 %a.coerce)
UShort fUShort(UShort a) { return a; }
// CHECK: define{{.*}} i8 @_Z5fEnum4Enum(i8 %a.coerce)
Enum fEnum(Enum a) { return a; }
// The element is stored and loaded through the field, never through a cast
// of the pointer to the class.
// PTR: define{{.*}} i32* @_Z4fPtr3Ptr(i32* %a.coerce)
// PTR: %a = alloca %struct._Z3Ptr
// PTR: [[P:%.*]] = getelementptr inbounds %struct._Z3Ptr, %struct._Z3Ptr* %a, i32 0, i32 0
// PTR: store i32* %a.coerce, i32** [[P]]
// PTR: [[R:%.*]] = load i32*, i32**
// PTR: ret i32* [[R]]
// A pointer in a class that lives in linear memory is an address. As an
// argument of a genericjs function it would become a genericjs pointer, which
// cannot be stored back: where the target has both sides, such a class stays
// indirect.
// MIXED: define{{.*}} void @_Z4fPtr3Ptr(%struct._Z3Ptr* noalias sret(%struct._Z3Ptr) align {{[0-9]+}} %agg.result, %struct._Z3Ptr* noalias noundef align {{[0-9]+}} %a)
Ptr fPtr(Ptr a) { return a; }
// The standalone targets link the libraries of the target with both sides,
// so a class of the std namespace stays indirect there too (a workaround
// until pointers are told apart by address space).
// WASM: define{{.*}} void @_Z7fStdPtrNSt3__17wrapperE(%struct._ZNSt3__17wrapperE* noalias sret(%struct._ZNSt3__17wrapperE) align {{[0-9]+}} %agg.result, %struct._ZNSt3__17wrapperE* noalias noundef align {{[0-9]+}} %a)
// JS: define{{.*}} i32* @_Z7fStdPtrNSt3__17wrapperE(i32* %a.coerce)
std::wrapper fStdPtr(std::wrapper a) { return a; }
// WASM: define{{.*}} void @_Z10fStdNestedNSt3__16chrono6handleE(%struct._ZNSt3__16chrono6handleE* noalias sret(%struct._ZNSt3__16chrono6handleE) align {{[0-9]+}} %agg.result, %struct._ZNSt3__16chrono6handleE* noalias noundef align {{[0-9]+}} %a)
std::chrono::handle fStdNested(std::chrono::handle a) { return a; }
// CHECK: define{{.*}} void @_Z6fEmpty5EmptyiS_(i32 noundef %b)
Empty fEmpty(Empty a, int b, Empty c) { return a; }
// The element in a base class is the first field of the derived class too.
// PTR: define{{.*}} i32* @_Z8fDerived7Derived(i32* %a.coerce)
// PTR: [[P:%.*]] = getelementptr inbounds %struct._Z7Derived, %struct._Z7Derived* %a, i32 0, i32 0
// PTR: store i32* %a.coerce, i32** [[P]]
// MIXED: define{{.*}} void @_Z8fDerived7Derived(%struct._Z7Derived* noalias sret(%struct._Z7Derived) align {{[0-9]+}} %agg.result, %struct._Z7Derived* noalias noundef align {{[0-9]+}} %a)
Derived fDerived(Derived a) { return a; }
// Nested classes and arrays of one element.
// CHECK: define{{.*}} i32 @_Z7fNested6Nested(i32 %a.coerce)
// CHECK: getelementptr inbounds [1 x %struct._Z3Int], [1 x %struct._Z3Int]* %{{.*}}, i32 0, i32 0
// CHECK: [[V:%.*]] = getelementptr inbounds %struct._Z3Int, %struct._Z3Int* %{{.*}}, i32 0, i32 0
// CHECK: store i32 %a.coerce, i32* [[V]]
Nested fNested(Nested a) { return a; }
#ifndef GENERICJS
// A pointer to a data member is a scalar. genericjs has no such pointers to
// the fields of its classes.
// WASM: define{{.*}} i32 @_Z7fMemPtr6MemPtr(i32 %a.coerce)
MemPtr fMemPtr(MemPtr a) { return a; }
#endif
// PTR: define{{.*}} i32 (i32)* @_Z6fFnPtr5FnPtr(i32 (i32)* %a.coerce)
// MIXED: define{{.*}} void @_Z6fFnPtr5FnPtr(%struct._Z5FnPtr* noalias sret(%struct._Z5FnPtr) align {{[0-9]+}} %agg.result, %struct._Z5FnPtr* noalias noundef align {{[0-9]+}} %a)
FnPtr fFnPtr(FnPtr a) { return a; }
// More than one element.
// CHECK: define{{.*}} void @_Z4fTwo3Two(%struct._Z3Two* noalias sret(%struct._Z3Two) align {{[0-9]+}} %agg.result, %struct._Z3Two* noalias noundef align {{[0-9]+}} %a)
Two fTwo(Two a) { return a; }
// CHECK: define{{.*}} void @_Z5fArr24Arr2(%struct._Z4Arr2* noalias sret(%struct._Z4Arr2) align {{[0-9]+}} %agg.result, %struct._Z4Arr2* noalias noundef align {{[0-9]+}} %a)
Arr2 fArr2(Arr2 a) { return a; }
// genericjs represents unions differently from classes: they stay indirect
// everywhere, also inside a class.
// CHECK: define{{.*}} void @_Z4fUni3Uni(%union._Z3Uni* noalias sret(%union._Z3Uni) align {{[0-9]+}} %agg.result, %union._Z3Uni* noalias noundef align {{[0-9]+}} %a)
Uni fUni(Uni a) { return a; }
// An empty union is ignored like an empty class.
// CHECK: define{{.*}} void @_Z9fEmptyUni8EmptyUnii(i32 noundef %b)
void fEmptyUni(EmptyUni a, int b) {}
// CHECK: define{{.*}} void @_Z7fHasUni6HasUni(%struct._Z6HasUni* noalias sret(%struct._Z6HasUni) align {{[0-9]+}} %agg.result, %struct._Z6HasUni* noalias noundef align {{[0-9]+}} %a)
HasUni fHasUni(HasUni a) { return a; }
// A bit-field, a reference and a pointer to a member function are not
// elements.
// CHECK: define{{.*}} void @_Z5fBitF4BitF(%struct._Z4BitF* noalias sret(%struct._Z4BitF) align {{[0-9]+}} %agg.result, %struct._Z4BitF* noalias noundef align {{[0-9]+}} %a)
BitF fBitF(BitF a) { return a; }
// CHECK: define{{.*}} void @_Z4fRef3Ref(%struct._Z3Ref* noalias sret(%struct._Z3Ref) align {{[0-9]+}} %agg.result, %struct._Z3Ref* noalias noundef align {{[0-9]+}} %a)
Ref fRef(Ref a) { return a; }
// CHECK: define{{.*}} void @_Z6fMemFn5MemFn(%struct._Z5MemFn* noalias sret(%struct._Z5MemFn) align {{[0-9]+}} %agg.result, %struct._Z5MemFn* noalias noundef align {{[0-9]+}} %a)
MemFn fMemFn(MemFn a) { return a; }
// Not with padding after the element. genericjs has no padding.
// WASM: define{{.*}} void @_Z7fPadded6Padded(%struct._Z6Padded* noalias sret(%struct._Z6Padded) align 8 %agg.result, %struct._Z6Padded* noalias noundef align 8 %a)
// JS: define{{.*}} i32 @_Z7fPadded6Padded(i32 %a.coerce)
Padded fPadded(Padded a) { return a; }
// The C++ ABI decides for a class that cannot be passed in registers.
// CHECK: define{{.*}} void @_Z11fNonTrivial10NonTrivial(%struct._Z10NonTrivial* noalias sret(%struct._Z10NonTrivial) align {{[0-9]+}} %agg.result, %struct._Z10NonTrivial* noundef %a)
NonTrivial fNonTrivial(NonTrivial a) { return a; }
#ifdef GENERICJS
// A byte layout class has no typed fields.
// JS: define{{.*}} void @_Z6fBytes5Bytes(%struct._Z5Bytes* noalias sret(%struct._Z5Bytes) align {{[0-9]+}} %agg.result, %struct._Z5Bytes* noalias noundef align {{[0-9]+}} %a)
Bytes fBytes(Bytes a) { return a; }
#endif
int fVar(int n, ...);
// Through "..." a class is passed indirectly, also an empty one: va_arg
// expects a pointer to the copy.
// CHECK: define{{.*}} i32 @_Z7callVar3Int5Empty(i32 %a.coerce)
// CHECK: call noundef i32 (i32, ...) @_Z4fVariz(i32 noundef 1, %struct._Z3Int* noalias noundef align {{[0-9]+}} %agg.tmp.byval_copy, %struct._Z5Empty* noalias noundef align {{[0-9]+}} %agg.tmp1.byval_copy)
int callVar(Int a, Empty e) { return fVar(1, a, e); }
// CHECK: define{{.*}} i32 @_Z6useVariz(i32 noundef %n, ...)
// CHECK: va_arg i8** %ap, %struct._Z3Int*
int useVar(int n, ...) {
  __builtin_va_list ap;
  __builtin_va_start(ap, n);
  Int a = __builtin_va_arg(ap, Int);
  __builtin_va_end(ap);
  return a.v;
}
struct Shape { virtual Int area(Ptr p, Empty e); };
// PTR: define{{.*}} i32 @_Z11callVirtualP5Shape3Ptr(%struct._Z5Shape* noundef %s, i32* %p.coerce)
// PTR: [[FN:%.*]] = bitcast i32 (...)* %{{.*}} to i32 (%struct._Z5Shape*, i32*)*
// PTR: [[CALL:%.*]] = call i32 [[FN]](%struct._Z5Shape* {{.*}}%s, i32* %{{.*}})
// MIXED: define{{.*}} i32 @_Z11callVirtualP5Shape3Ptr(%struct._Z5Shape* noundef %s, %struct._Z3Ptr* noalias noundef align {{[0-9]+}} %p)
// MIXED: [[CALL:%.*]] = call i32 %{{.*}}(%struct._Z5Shape* {{.*}}%s, %struct._Z3Ptr* {{.*}})
// CHECK: [[V:%.*]] = getelementptr inbounds %struct._Z3Int, %struct._Z3Int* %retval, i32 0, i32 0
// CHECK: store i32 [[CALL]], i32* [[V]]
Int callVirtual(Shape *s, Ptr p) { return s->area(p, Empty()); }
// CHECK: define{{.*}} i32 @_Z7callAllPi(i32* noundef %p)
// CHECK: call i32 @_Z7fNested6Nested(i32 %{{.*}})
// PTR: call i32* @_Z8fDerived7Derived(i32* %{{.*}})
// MIXED: call void @_Z8fDerived7Derived(
// CHECK: call i8 @_Z6fSChar5SChar(i8 %{{.*}})
// CHECK: call i1 @_Z5fBool4Bool(i1 %{{.*}})
int callAll(int *p) {
  Derived d;
  d.p = p;
  Nested n = fNested(Nested());
  return *fDerived(d).p + n.in.a[0].v + fSChar(SChar{1}).v + fBool(Bool{true}).v;
}
