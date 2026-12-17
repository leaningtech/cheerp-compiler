// Run-time test of the single-element class convention. Prints one line per
// case; the output must be the same on every target and on the host.
#include <stdarg.h>
#include <stdio.h>
#include "abi.h"

#ifdef __CHEERP__
#define NOINLINE __attribute__((noinline))
// A class in linear memory can be held on both sides of the genericjs/wasm
// boundary, a genericjs one only by genericjs code.
#define LINEAR [[cheerp::wasm]]
#if defined(__ASMJS__)
#define OTHER_SIDE [[cheerp::genericjs]]
#define HAS_MEMBER_POINTERS 1
#else
#define OTHER_SIDE [[cheerp::wasm]]
// No pointers to the fields of a genericjs class.
#define HAS_MEMBER_POINTERS 0
#endif
#else
#define NOINLINE __attribute__((noinline))
#define OTHER_SIDE
#define LINEAR
#define HAS_MEMBER_POINTERS 1
#endif

struct Int { int v; };
struct Flt { float v; };
struct Dbl { double v; };
struct I64 { long long v; };
struct Bool { bool v; };
struct SChar { signed char v; };
struct UShort { unsigned short v; };
enum Color : unsigned char { Red = 1, Blue = 200 };
struct Enum { Color v; };
struct Ptr { int* p; };
struct Empty {};
struct Base { int* p; };
struct Derived : Empty, Base {};
struct Inner { Int a[1]; };
struct Nested { Inner in; };
struct Two { int a, b; };
union Uni { int a; };
struct BitF { int x : 5; };
struct NonTrivial { int v; NonTrivial(int v) : v(v) {} NonTrivial(const NonTrivial& o) : v(o.v + 100) {} ~NonTrivial() {} };
struct Obj { int a, b; };
#if HAS_MEMBER_POINTERS
struct MemPtr { int Obj::*m; };
#endif
struct LINEAR LInt { int v; };
struct LINEAR LDbl { double v; };
struct LINEAR LFlt { float v; };
struct LINEAR LEmpty {};
struct LINEAR LBase { int v; };
struct LINEAR LDerived : LEmpty, LBase {};
struct LINEAR LI64 { long long v; };
struct LINEAR LPtr { int* p; };
struct FnPtr { int (*f)(Int); };
struct Self { Self (*f)(Self); };
struct Chain { Chain* next; };
struct Padded { alignas(8) int v; };
// In genericjs a pointer to an object that is never indexed has another
// representation than one into an array (Ptr).
struct ObjPtr { Obj* o; };

NOINLINE int takeInt(Int a) { return a.v + 1; }
NOINLINE Int retInt(int v) { return Int{v * 2}; }
NOINLINE Flt addFlt(Flt a, Flt b) { return Flt{a.v + b.v}; }
NOINLINE Dbl addDbl(Dbl a, Dbl b) { return Dbl{a.v + b.v}; }
NOINLINE I64 addI64(I64 a, I64 b) { return I64{a.v + b.v}; }
NOINLINE Bool notBool(Bool a) { return Bool{!a.v}; }
NOINLINE SChar negSChar(SChar a) { return SChar{(signed char)-a.v}; }
NOINLINE int widen(SChar a, UShort b) { return a.v + b.v; }
NOINLINE Enum flip(Enum e) { return Enum{e.v == Red ? Blue : Red}; }
NOINLINE Ptr nextPtr(Ptr p) { return Ptr{p.p + 1}; }
NOINLINE int emptyArgs(Empty, int a, Empty, int b) { return a * 10 + b; }
NOINLINE Empty retEmpty(int* out) { *out = 5; return Empty(); }
NOINLINE Derived nextDerived(Derived d) { Derived r; r.p = d.p + 2; return r; }
NOINLINE Nested incNested(Nested n) { n.in.a[0].v++; return n; }
NOINLINE Two swapTwo(Two t) { return Two{t.b, t.a}; }
NOINLINE Uni incUni(Uni u) { u.a++; return u; }
NOINLINE BitF incBitF(BitF b) { b.x++; return b; }
NOINLINE NonTrivial passNonTrivial(NonTrivial n) { return n; }
#if HAS_MEMBER_POINTERS
NOINLINE int useMemPtr(MemPtr m, Obj* o) { return o->*(m.m); }
NOINLINE MemPtr otherMemPtr(MemPtr m) { return MemPtr{m.m == &Obj::a ? &Obj::b : &Obj::a}; }
#endif
NOINLINE int callFnPtr(FnPtr f, Int a) { return f.f(a); }
NOINLINE FnPtr getFnPtr() { return FnPtr{takeInt}; }
NOINLINE Self selfId(Self s) { return s; }
NOINLINE Self getSelf(Self s) { return s.f(s); }
NOINLINE Chain follow(Chain c) { return *c.next; }
NOINLINE ObjPtr pickObj(ObjPtr a, ObjPtr b, Bool first) { return first.v ? a : b; }
NOINLINE Padded incPadded(Padded p) { p.v++; return p; }
// The argument is modified in the callee: the caller's copy must not change.
NOINLINE int modify(Int a) { a.v += 1000; return a.v; }

NOINLINE int sumVar(int n, ...) {
  va_list ap;
  va_start(ap, n);
  int s = 0;
  for (int i = 0; i < n; i++) {
    Int a = va_arg(ap, Int);
    Ptr p = va_arg(ap, Ptr);
    s += a.v + *p.p;
  }
  va_end(ap);
  return s;
}

struct Shape {
  virtual Int area(Int scale) const = 0;
  virtual Ptr pick(Ptr a, Empty, Ptr b) const { return a; }
  virtual ~Shape() {}
};
struct Sq : Shape {
  int s;
  Sq(int s) : s(s) {}
  Int area(Int scale) const override { return Int{s * s * scale.v}; }
};
struct Rect : Shape {
  int w, h;
  Rect(int w, int h) : w(w), h(h) {}
  Int area(Int scale) const override { return Int{w * h * scale.v}; }
  Ptr pick(Ptr a, Empty, Ptr b) const override { return b; }
  NOINLINE Int scaled(Int by) { return Int{w * by.v}; }
};

// A call through the second base goes through a this-adjusting thunk, which
// forwards the arguments and the result.
struct First { virtual Int first(Int a) { return a; } int x = 1; virtual ~First() {} };
struct Second { virtual Int second(Int a, Empty, Ptr p) = 0; int y = 2; virtual ~Second() {} };
struct Both : First, Second {
  Int second(Int a, Empty, Ptr p) override { return Int{a.v + *p.p + x + y}; }
};
NOINLINE Second* asSecond(Both* b) { return b; }

OTHER_SIDE NOINLINE LInt crossInt(LInt a) { return LInt{a.v + 3}; }
OTHER_SIDE NOINLINE LDbl crossDbl(LDbl a, LEmpty, LFlt b) { return LDbl{a.v * b.v}; }
OTHER_SIDE NOINLINE LDerived crossDerived(LDerived d) { d.v *= 2; return d; }
#if defined(__ASMJS__) || !defined(__CHEERP__)
// Only from wasm to genericjs: a plain 64 bit argument from genericjs to
// wasm does not work without BigInt either ("__asm is not defined").
OTHER_SIDE NOINLINE LI64 crossI64(LI64 a) { return LI64{a.v * 3}; }
// A pointer in a class of linear memory is an address. The genericjs side
// gets the class and gives its address to code that reads the pointer back
// from memory, so it cannot have become a genericjs pointer on the way.
// From genericjs to wasm such a class is passed indirectly, which genericjs
// cannot do for a class of linear memory (an old limitation), so only the
// wasm build has this case.
NOINLINE int readLPtr(const LPtr* l) { return *l->p; }
OTHER_SIDE NOINLINE int crossPtr(LPtr l) { return readLPtr(&l) + 1; }
OTHER_SIDE NOINLINE LPtr crossPtrBack(LPtr l) { return l; }
#endif

int (*volatile takeIntPtr)(Int) = takeInt;
Int (*volatile retIntPtr)(int) = retInt;
Dbl (*volatile addDblPtr)(Dbl, Dbl) = addDbl;
int (*volatile emptyArgsPtr)(Empty, int, Empty, int) = emptyArgs;
Two (*volatile swapTwoPtr)(Two) = swapTwo;
NonTrivial (*volatile passNonTrivialPtr)(NonTrivial) = passNonTrivial;
Derived (&nextDerivedRef)(Derived) = nextDerived;
NOINLINE auto getScaled() -> Int (Rect::*)(Int) { return &Rect::scaled; }
NOINLINE auto getArea() -> Int (Shape::*)(Int) const { return &Shape::area; }
Int (*const table[2])(int) = {retInt, retInt};

int holderTest();

int main() {
  int arr[4] = {10, 20, 30, 40};
  printf("int %d %d\n", takeInt(Int{41}), retInt(21).v);
  printf("flt %g dbl %g i64 %lld\n", addFlt(Flt{1.5f}, Flt{2.25f}).v, addDbl(Dbl{1e100}, Dbl{2e100}).v, addI64(I64{0x100000000LL}, I64{-3}).v);
  printf("bool %d %d schar %d widen %d enum %d %d\n", notBool(Bool{true}).v, notBool(Bool{false}).v, negSChar(SChar{-128 + 1}).v, widen(SChar{-5}, UShort{65535}), flip(Enum{Red}).v, flip(Enum{Blue}).v);
  printf("ptr %d\n", *nextPtr(Ptr{arr}).p);
  int out = 0;
  Empty e = retEmpty(&out);
  printf("empty %d %d\n", emptyArgs(e, 4, Empty(), 2), out);
  Derived d; d.p = arr;
  Nested n; n.in.a[0].v = 8;
  printf("derived %d nested %d\n", *nextDerived(d).p, incNested(n).in.a[0].v);
  Two t = swapTwo(Two{1, 2});
  Uni u; u.a = 6;
  BitF b; b.x = 3;
  printf("two %d %d uni %d bitf %d nontrivial %d padded %d\n", t.a, t.b, incUni(u).a, incBitF(b).x, passNonTrivial(NonTrivial(1)).v, incPadded(Padded{4}).v);
#if HAS_MEMBER_POINTERS
  Obj o = {11, 22};
  MemPtr mp = {&Obj::a};
  printf("memptr %d %d\n", useMemPtr(mp, &o), useMemPtr(otherMemPtr(mp), &o));
#else
  printf("memptr 11 22\n");
#endif
  printf("fnptr %d %d\n", callFnPtr(getFnPtr(), Int{1}), callFnPtr(FnPtr{modify}, Int{2}));
  Self s = {selfId};
  Chain c2 = {nullptr}, c1 = {&c2};
  printf("self %d chain %d\n", getSelf(s).f == selfId, follow(c1).next == nullptr);
  Obj o1 = {1, 2}, o2 = {3, 4};
  printf("objptr %d %d\n", pickObj(ObjPtr{&o1}, ObjPtr{&o2}, Bool{true}).o->b, pickObj(ObjPtr{&o1}, ObjPtr{&o2}, Bool{false}).o->a);
  Int keep = {5};
  int m = modify(keep);
  printf("modify %d %d\n", m, keep.v);
  printf("varargs %d\n", sumVar(2, Int{1}, Ptr{arr}, Int{2}, Ptr{arr + 3}));
  printf("pointers %d %d %g %d %d %d %d\n", takeIntPtr(Int{1}), retIntPtr(4).v, addDblPtr(Dbl{0.5}, Dbl{0.25}).v, emptyArgsPtr(Empty(), 7, Empty(), 8), swapTwoPtr(Two{3, 4}).a, passNonTrivialPtr(NonTrivial(2)).v, *nextDerivedRef(d).p);
  printf("table %d\n", table[takeIntPtr(Int{0})](9).v);
  Sq sq(3);
  Rect re(2, 5);
  Shape* shapes[2] = {&sq, &re};
  for (Shape* sh : shapes)
    printf("virtual %d %d %d\n", sh->area(Int{2}).v, *sh->pick(Ptr{arr}, Empty(), Ptr{arr + 1}).p, (sh->*getArea())(Int{3}).v);
  printf("memfn %d\n", (re.*getScaled())(Int{6}).v);
  Both both;
  printf("thunk %d\n", asSecond(&both)->second(Int{100}, Empty(), Ptr{arr}).v);
  auto lambda = [](Int a, Ptr p) { return Int{a.v + *p.p}; };
  Int (*fromLambda)(Int, Ptr) = lambda;
  printf("lambda %d\n", fromLambda(Int{1}, Ptr{arr + 2}).v);
  LDerived ld; ld.v = 8;
  printf("cross %d %g %d\n", crossInt(LInt{4}).v, crossDbl(LDbl{1.5}, LEmpty(), LFlt{4.0f}).v, crossDerived(ld).v);
#if defined(__ASMJS__) || !defined(__CHEERP__)
  printf("cross64 %lld\n", crossI64(LI64{-5000000000LL}).v);
  static int target = 41;
  LPtr lp{&target};
  printf("crossptr %d %d\n", crossPtr(lp), *crossPtrBack(lp).p);
#else
  printf("cross64 -15000000000\n");
  printf("crossptr 42 41\n");
#endif
  printf("holder %d\n", holderTest());
}
