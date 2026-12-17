// Local<Context> is complete before Holder is laid out here.
template <class T> struct Local;
struct Context { int v; };
#include "abi.h"
static_assert(sizeof(Local<Context>) == sizeof(void*), "");
struct Fwd { int f; };
static int cb(Local<Context> c) { return c.ptr->v + 1; }
static Local<Context> mk(Context* c) { return Local<Context>{c}; }
static Fwd fw(Fwd f) { return Fwd{f.f * 2}; }
static Holder h = {cb, mk, fw, 7};
Holder* holder() { return &h; }
int callThroughHolder(Context* c) {
  Holder* h = holder();
  return h->callback(h->make(c)) + h->fwd(Fwd{10}).f + h->value;
}
int holderTest() { Context c = {30}; return callThroughHolder(&c); }
