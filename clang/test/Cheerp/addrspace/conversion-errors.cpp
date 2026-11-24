// NOTE: CodeGen stops at the first error, so each case is its own run
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -no-opaque-pointers -emit-llvm -o /dev/null -verify=nested -DNESTED %s
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -no-opaque-pointers -emit-llvm -o /dev/null -verify=builtin -DBUILTIN %s
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -no-opaque-pointers -emit-llvm -o /dev/null -verify=wasmfn -DWASM_FUNCTION %s
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -no-opaque-pointers -emit-llvm -o /dev/null -verify=jsfn -DGENERICJS_FUNCTION %s
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -no-opaque-pointers -emit-llvm -o /dev/null -verify=retfn -DRETURNED_FUNCTION %s

struct [[cheerp::wasm]] W { int* p; int** pp; };
[[cheerp::wasm]] W w;
[[cheerp::wasm]] int wg;
[[cheerp::wasm]] int wf(int);
[[cheerp::genericjs]] int gf(int);

#ifdef NESTED
[[cheerp::genericjs]] int pointerToPointer() {
  int** q = w.pp; // nested-error {{Cheerp: Cannot convert a pointer from linear memory to JavaScript memory: only a pointer to a scalar that is not itself a pointer can be used from genericjs as a JavaScript pointer}}
  return **q;
}
#endif

#ifdef BUILTIN
[[cheerp::genericjs]] int jsPointerToBuiltin(int* p) {
  return __builtin_cheerp_atomic_notify(&wg, 1) +
         __builtin_cheerp_atomic_notify(p, 1); // builtin-error {{Cheerp: Cannot convert a pointer from JavaScript memory to linear memory}}
}
#endif

#ifdef WASM_FUNCTION
[[cheerp::genericjs]] int wasmFunctionInGenericjs(int x) {
  int (*fp)(int) = wf; // wasmfn-error {{Cheerp: Cannot convert a pointer to a 'wasm' function to a pointer to a 'genericjs' function}}
  return fp(x);
}
#endif

#ifdef GENERICJS_FUNCTION
[[cheerp::wasm]] int genericjsFunctionInWasm(int x) {
  int (*fp)(int) = gf; // jsfn-error {{Cheerp: Cannot convert a pointer to a 'genericjs' function to a pointer to a 'wasm' function}}
  return fp(x);
}
#endif

#ifdef RETURNED_FUNCTION
[[cheerp::genericjs]] int (*returnedFunction())(int) {
  return wf; // retfn-error {{Cheerp: Cannot convert a pointer to a 'wasm' function to a pointer to a 'genericjs' function}}
}
#endif
