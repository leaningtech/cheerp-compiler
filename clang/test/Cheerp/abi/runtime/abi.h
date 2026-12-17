// Shared by abi-main.cc and abi-other.cc. Local<Context> is not instantiated
// here, and Fwd is only declared: Holder's layout must not depend on them.
template <class T> struct Local { T* ptr; };
struct Context;
struct Fwd;
struct Holder {
  int (*callback)(Local<Context>);
  Local<Context> (*make)(Context*);
  Fwd (*fwd)(Fwd);
  int value;
};
Holder* holder();
int callThroughHolder(Context* c);
