// RUN: not %clang_cc1 -triple cheerp-leaningtech-webbrowser-wasm %s 2>&1 | FileCheck %s
// CHECK: error: Cheerp: Cannot use inline asm in a 'wasm' function

// RUN: not %clang_cc1 -triple cheerp-leaningtech-webbrowser-genericjs %s 2>&1 | FileCheck -check-prefix=GENERICJS %s
// GENERICJS: error: Cheerp: 'asmjs' is not supported on the genericjs target, which has no linear memory

[[cheerp::asmjs]][[cheerp::jsexport]] int someFunc(int x)
{
	return x*x - x;
}

int main()
{
	int x = 23;
	__asm__("var assert = require('assert'); assert(someFunc(0) === 0);");
	return 0;
}
