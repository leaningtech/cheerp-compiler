#!/bin/sh
# run.sh [clang++ [optimization levels]]: the run-time test of the calling
# convention of single element and empty classes. Not a lit test, because it
# needs node and the installed libraries: it builds the two files for
# genericjs and for wasm, runs them and compares the output with expected.txt,
# which is what a host compiler prints (g++ -std=c++17 abi-main.cc abi-other.cc).
cd "$(dirname "$0")"
CXX=${1:-/opt/cheerp/bin/clang++}; [ $# -gt 0 ] && shift
T=$(mktemp -d); status=0
for O in ${@:--O0 -O1 -O2}; do for t in cheerp cheerp-wasm; do
  n=$T/out-$t$O
  if $CXX -target $t $O -std=c++17 -w abi-main.cc abi-other.cc -o $n.js > $n.log 2>&1 && node $n.js > $n.txt 2>>$n.log; then
    if cmp -s $n.txt expected.txt; then echo "PASS $t $O"; else echo "DIFF $t $O"; diff $n.txt expected.txt | head -10; status=1; fi
  else echo "FAIL $t $O"; grep -E "rror:|Assert|assert|Broken" -A3 $n.log | grep -v "^ *#" | cut -c1-300 | head -12; status=1; fi
done; done
rm -rf $T; exit $status
