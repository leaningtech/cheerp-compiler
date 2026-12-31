// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-genericjs -fsyntax-only -verify %s
// RUN: %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm -fsyntax-only -verify %s

// Only the top level namespace `client` is the one of JavaScript types. A
// nested namespace with the same name holds ordinary C++ types.

namespace [[cheerp::genericjs]] client {
class [[cheerp::client_layout]] Object {};
class Element : public Object {
public:
  void focus();
};
namespace inner {
class Node : public Object {
public:
  void remove();
};
}
}

namespace lib {
namespace client {
struct Focus {
  virtual ~Focus();
  int x;
};
}
}

[[cheerp::genericjs]] void deleteClient(client::Element* e) {
  delete e; // expected-error {{Cheerp: Types declared in the 'client' namespace are managed by the JavaScript GC. Cannot delete.}}
}

[[cheerp::genericjs]] void deleteNestedInClient(client::inner::Node* n) {
  delete n; // expected-error {{Cheerp: Types declared in the 'client' namespace are managed by the JavaScript GC. Cannot delete.}}
}

void deleteNestedClient(lib::client::Focus* f) {
  delete f;
}
