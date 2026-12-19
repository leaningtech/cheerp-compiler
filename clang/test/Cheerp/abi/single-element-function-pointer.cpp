// RUN: %clang_cc1 -triple wasm32-browserpod-linux-wasm -no-opaque-pointers -emit-llvm -o - %s | FileCheck %s
// RUN: %clang_cc1 -triple wasm32-browserpod-linux-wasm -DEARLY -no-opaque-pointers -emit-llvm -o - %s | FileCheck %s
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-genericjs -no-opaque-pointers -emit-llvm -o - %s | FileCheck %s
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-genericjs -DEARLY -no-opaque-pointers -emit-llvm -o - %s | FileCheck %s

// A class that holds a single scalar is passed as that scalar, so the LLVM
// type of a function depends on the layout of the classes it takes by value.
// The type of a pointer to such a function must not: the class can be
// incomplete where the pointer is converted, and a struct that holds the
// pointer must have one LLVM type in every translation unit. So the pointee
// passes every class indirectly, and the pointer is cast where it is made
// from a function and where it is called. A function type without classes
// is the pointee as it is.

// CHECK-DAG: %struct._Z6Holder = type {{.*}}{ i32 (%struct._Z5LocalI7ContextE*)*, void (%struct._Z5LocalI7ContextE*, i32)*, void (%struct._Z3Fwd*, %struct._Z3Fwd*)*, i32 (%struct._Z7Context*, i32)* }
// CHECK-DAG: %struct._Z4Self = type {{.*}}{ void (%struct._Z4Self*, %struct._Z4Self*)* }
// CHECK-DAG: @global = global i32 (%struct._Z5LocalI7ContextE*)* bitcast (i32 (%struct._Z7Context*)* @_Z4take5LocalI7ContextE to i32 (%struct._Z5LocalI7ContextE*)*)
// CHECK-DAG: @reference = constant void (%struct._Z5LocalI7ContextE*, i32)* bitcast (%struct._Z7Context* (i32)* @_Z4givei to void (%struct._Z5LocalI7ContextE*, i32)*)

template <class T> struct Local { T *ptr; };
struct Context;
struct Fwd;
#ifdef EARLY
// Local<Context> is complete before Holder is laid out.
Local<Context> early;
#endif

struct Holder {
  int (*take)(Local<Context>);
  Local<Context> (*give)(int);
  Fwd (*fwd)(Fwd);
  int (*plain)(Context *, int);
};

// The class is being laid out when its member is converted.
struct Self {
  Self (*f)(Self);
};

// A pointer to a function with incomplete classes can be tested.
// CHECK: define{{.*}} @_Z5isSetP6Holder(
bool isSet(Holder *h) { return h->take && h->fwd; }

// CHECK: define{{.*}} i32 @_Z4take5LocalI7ContextE(%struct._Z7Context* %c.coerce)
int take(Local<Context> c) { return c.ptr != nullptr; }
// CHECK: define{{.*}} %struct._Z7Context* @_Z4givei(i32 noundef %0)
Local<Context> give(int) { return Local<Context>(); }
int plain(Context *, int) { return 0; }

// CHECK: define{{.*}} void @_Z3setP6Holder(
// CHECK: store i32 (%struct._Z5LocalI7ContextE*)* bitcast (i32 (%struct._Z7Context*)* @_Z4take5LocalI7ContextE to i32 (%struct._Z5LocalI7ContextE*)*), i32 (%struct._Z5LocalI7ContextE*)** %take
// CHECK: store void (%struct._Z5LocalI7ContextE*, i32)* bitcast (%struct._Z7Context* (i32)* @_Z4givei to void (%struct._Z5LocalI7ContextE*, i32)*), void (%struct._Z5LocalI7ContextE*, i32)** %give
// CHECK: store i32 (%struct._Z7Context*, i32)* @_Z5plainP7Contexti, i32 (%struct._Z7Context*, i32)** %plain
void set(Holder *h) {
  h->take = take;
  h->give = &give;
  h->plain = plain;
}

// CHECK: define{{.*}} i32 @_Z4callP6Holder5LocalI7ContextE(%struct._Z6Holder* noundef %h, %struct._Z7Context* %c.coerce)
// CHECK: [[GIVE:%.*]] = bitcast void (%struct._Z5LocalI7ContextE*, i32)* %{{.*}} to %struct._Z7Context* (i32)*
// CHECK: call %struct._Z7Context* [[GIVE]](i32 noundef 1)
// CHECK: [[TAKE:%.*]] = bitcast i32 (%struct._Z5LocalI7ContextE*)* %{{.*}} to i32 (%struct._Z7Context*)*
// CHECK: call noundef i32 [[TAKE]](%struct._Z7Context* %{{.*}})
// CHECK-NOT: bitcast
// CHECK: call noundef i32 %{{.*}}(%struct._Z7Context* noundef %{{.*}}, i32 noundef 2)
int call(Holder *h, Local<Context> c) { return h->take(h->give(1)) + h->plain(c.ptr, 2); }

int (*global)(Local<Context>) = take;
Local<Context> (&reference)(int) = give;
int callReference() { return take(reference(3)); }

// The element is itself such a pointer.
// CHECK: define{{.*}} void (%struct._Z4Self*, %struct._Z4Self*)* @_Z4self4Self(void (%struct._Z4Self*, %struct._Z4Self*)* %s.coerce)
// CHECK: [[F:%.*]] = bitcast void (%struct._Z4Self*, %struct._Z4Self*)* %{{.*}} to void (%struct._Z4Self*, %struct._Z4Self*)* (void (%struct._Z4Self*, %struct._Z4Self*)*)*
// CHECK: call void (%struct._Z4Self*, %struct._Z4Self*)* [[F]](void (%struct._Z4Self*, %struct._Z4Self*)* %{{.*}})
Self self(Self s) { return s.f(s); }
