#!/bin/bash
# run-r7rs.sh : runs the R7RS benchmarks in Scheme (NAME.scm) and in Scheme+ with the type annotation (NAME+.scm) , each program
# alone in its own process , one after the other ; a table of the times in ms (the median of the rounds , each one the median of 3
# elapsed times) , the ratio Scheme / Scheme+ (greater than 1 : Scheme+ is faster) , its geometric mean , and the check that the two
# versions give the same result.
# Usage : ./run-r7rs.sh [-r rounds] [-n] [name ...]   (default : 1 round , all the benchmarks ; -n : no build , the programs built
# before in .bench are run again)
# To run on a machine at rest ; on a processor with performance and efficiency cores , on the performance cores
# (taskset -c 0-11 ./run-r7rs.sh , see lscpu -e).
# Author: Damien Mattei
B=$(cd "$(dirname "$0")" && pwd)
R=$(cd "$B/../../.." && pwd)              # the directory of Scheme+ for Guile
T=$B/.bench                               # the converted and compiled programs
rounds=1; build=yes
while getopts r:n o; do case $o in r) rounds=$OPTARG ;; n) build=no ;; *) exit 1 ;; esac; done
shift $((OPTIND - 1))
names=${*:-fib tak nqueens primes quicksort puzzle mbrot pnpoly ray deriv fft gauss}
GUILE=${GUILE:-guile}
export GUILE XDG_CACHE_HOME=$T/cache # the modules of Scheme+ are compiled there by Guile
prepare() { cp "$B/bench-common.scm" "$T/" && "$GUILE" -L "$R" -L "$T" -c '(use-modules (Scheme+) (bench-common))' > "$T/bench-common.log" 2>&1; }
build_program() {
  case $1 in *+) "$GUILE" -L "$R" -e main -s "$R/curly-infix2prefix4guile.scm" "$B/$1.scm" > "$T/$1.scm" || return 1 ;; *) cp "$B/$1.scm" "$T/" ;; esac
  "$GUILE" -L "$R" -L "$T" -c "((@ (system base compile) compile-file) \"$T/$1.scm\" #:output-file \"$T/$1.go\")"
}
run_program() { "$GUILE" -L "$R" -L "$T" -c "(load-compiled \"$T/$1.go\")"; }
mkdir -p "$T"
if [ $build = yes ]; then
  prepare || { echo "the preparation failed"; exit 1; }
  export -f build_program; export B R T
  for n in $names; do echo $n; echo $n+; done | xargs -P ${JOBS:-4} -I{} bash -c 'build_program "$1" > "$T/$1.log" 2>&1 || { cat "$T/$1.log"; echo "$1 : the build failed"; exit 255; }' _ {} || exit 1
  if declare -F finish > /dev/null; then finish || { echo "the build failed"; exit 1; }; fi
fi
: > "$T/times.txt"
for ((r = 0; r < rounds; r++)); do
  for n in $names; do
    if [ $((r % 2)) = 0 ]; then both="$n $n+"; else both="$n+ $n"; fi # the first one changes at each round
    for p in $both; do
      line=$(run_program $p < /dev/null 2> "$T/$p.err" | grep -a ' ; ' | tail -1)
      [ -n "$line" ] || { cat "$T/$p.err"; echo "$p failed"; line="$p ; $n ; 0 ; FAILED"; }
      echo "$p ; $line" >> "$T/times.txt"
    done
  done
done
awk -F' ; ' '
  function median(p,   i, j, x, a) { # of the times of the program p
    for (i = 1; i <= k[p]; i++) { x = t[p, i]; for (j = i - 1; j >= 1 && a[j] > x; j--) a[j + 1] = a[j]; a[j + 1] = x }
    return a[int(k[p] / 2) + 1] }
  { n = $1; sub(/\+$/, "", n); if (!(n in seen)) { seen[n] = 1; names[++nb] = n }
    t[$1, ++k[$1]] = $4 + 0; if (!(n in result)) result[n] = $5; else if (result[n] != $5) different[n] = $5 }
  END {
    printf "%-12s %8s %8s %6s  same result\n", "times in ms", "Scheme", "Scheme+", "ratio"
    for (i = 1; i <= nb; i++) {
      n = names[i]; s = median(n); p = median(n "+"); ratio = p > 0 ? s / p : 0; if (ratio > 0) { sum += log(ratio); count++ }
      printf "%-12s %8d %8d %6.2f  %s", n, s, p, ratio, n in different ? "DIFFERENT : " result[n] " , " different[n] : result[n]
      if (k[n] > 1) { printf "  Scheme"; for (j = 1; j <= k[n]; j++) printf " %d", t[n, j]; printf "  Scheme+"; for (j = 1; j <= k[n]; j++) printf " %d", t[n "+", j] }
      printf "\n" }
    if (count) printf "geometric mean of the ratios : %.2f\n", exp(sum / count) }' "$T/times.txt"
