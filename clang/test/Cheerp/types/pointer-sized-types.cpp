// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -fsyntax-only -verify %s
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-genericjs -fsyntax-only -verify %s
// expected-no-diagnostics

// size_t, ptrdiff_t and the intptr types are all based on int: code written
// for 32-bit targets expects size_t and uintptr_t to be the same type

template<class A, class B> struct same { static const bool value = false; };
template<class A> struct same<A, A> { static const bool value = true; };

static_assert(same<__SIZE_TYPE__, unsigned int>::value, "size_t");
static_assert(same<__UINTPTR_TYPE__, unsigned int>::value, "uintptr_t");
static_assert(same<__INTPTR_TYPE__, int>::value, "intptr_t");
static_assert(same<__PTRDIFF_TYPE__, int>::value, "ptrdiff_t");
static_assert(same<decltype(sizeof(int)), __UINTPTR_TYPE__>::value, "sizeof");
static_assert(same<decltype((char*)0 - (char*)0), __INTPTR_TYPE__>::value, "pointer difference");
