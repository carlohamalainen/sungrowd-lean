#!/bin/sh
# Relink `lake build`'s sungrowd as a fully static binary. Runs inside deploy/Dockerfile.
#
#   static-relink.sh <lake's .rsp> <output>
#
# Lean's toolchain links every library statically except glibc: it ships only shared glibc
# stubs (lib/glibc), passes --sysroot to itself, and adds -l:ld.so. So we take lake's link
# arguments, drop those, and link with the system gcc against Ubuntu's static libc.a. Lean's
# own archives (libleanrt.a, libc++.a, libuv.a, ...) are used as they are.
set -eu

rsp=$1
out=$2

# One argument per line (xargs undoes the rsp's quoting), then filter.
xargs -n1 printf '%s\n' < "$rsp" | awk '
  skip         { skip = 0; next }
  $0 == "--sysroot"          { skip = 1; next }   # and its argument
  $0 == "-L" { getline dir; if (dir !~ /\/lib\/glibc$/) print "-L" dir; next }
  $0 == "-o"                 { skip = 1; next }   # we give our own
  $0 == "-static"            { next }
  $0 == "-fuse-ld=lld"       { next }
  $0 == "-Wl,-Bdynamic"      { next }             # would let -lm etc. pick a .so
  $0 == "-lc"                { next }             # gcc -static adds libc.a itself
  $0 == "-lc_nonshared"      { next }
  $0 == "-lpthread_nonshared"{ next }
  $0 == "-l:ld.so"           { next }
  { print }
' > "$rsp.static"

# -s: strip symbols (121 MB unstripped).
gcc -static -s -o "$out" @"$rsp.static"
