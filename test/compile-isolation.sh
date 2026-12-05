#!/bin/sh
# Run Desktop's compile recipe in an isolated tree with a fake compiler.
# Both success and failure must preserve every existing build artifact.
set -eu

source_root=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd)
test_root=$(mktemp -d "${TMPDIR:-/tmp}/lispm-compile-isolation.XXXXXX")
trap 'rm -rf "$test_root"' 0
trap 'exit 130' INT TERM

mkdir -p "$test_root/desktop/lisp" "$test_root/desktop/bench" \
  "$test_root/ui" "$test_root/browser" "$test_root/agent" "$test_root/auth"
cp "$source_root/Makefile" "$test_root/desktop/Makefile"
: >"$test_root/desktop/lisp/example.el"
: >"$test_root/desktop/bench/example.el"
for directory in desktop/lisp desktop/bench ui browser agent auth; do
  printf '%s\n' "$directory bytecode to preserve" >"$test_root/$directory/example.elc"
done

cat >"$test_root/compiler" <<'EOF'
#!/bin/sh
set -eu
: "${LISPM_DESKTOP_COMPILE_DIRECTORY:?compile output must be isolated}"
test -d "$LISPM_DESKTOP_COMPILE_DIRECTORY"
printf '%s\n' "$LISPM_DESKTOP_COMPILE_DIRECTORY" >"$COMPILE_DIRECTORY_RECORD"
printf '%s\n' 'temporary compiler output' >"$LISPM_DESKTOP_COMPILE_DIRECTORY/generated.elc"
exit "$COMPILE_EXIT"
EOF
chmod +x "$test_root/compiler"

for status in 0 42; do
  export COMPILE_EXIT=$status
  export COMPILE_DIRECTORY_RECORD="$test_root/compile-directory"
  result=0
  make -s -C "$test_root/desktop" compile \
    EMACS="$test_root/compiler" LISPM_UI=../ui LISPM_BROWSER=../browser \
    LISPM_AGENT=../agent LISPM_AUTH=../auth >"$test_root/make.out" 2>&1 || result=$?
  if { [ "$status" -eq 0 ] && [ "$result" -ne 0 ]; } || \
     { [ "$status" -ne 0 ] && [ "$result" -eq 0 ]; }; then
    cat "$test_root/make.out" >&2
    printf '%s\n' "FAIL: compiler status $status was not propagated" >&2
    exit 1
  fi
  for directory in desktop/lisp desktop/bench ui browser agent auth; do
    expected="$directory bytecode to preserve"
    if [ ! -f "$test_root/$directory/example.elc" ] || \
       [ "$(cat "$test_root/$directory/example.elc")" != "$expected" ]; then
      printf '%s\n' "FAIL: compile modified $directory bytecode" >&2
      exit 1
    fi
  done
  if [ ! -s "$COMPILE_DIRECTORY_RECORD" ] || \
     [ -e "$(cat "$COMPILE_DIRECTORY_RECORD")" ]; then
    printf '%s\n' 'FAIL: compiler output directory was not cleaned' >&2
    exit 1
  fi
  rm "$COMPILE_DIRECTORY_RECORD"
  printf '%s\n' "PASS: compiler exit $status preserves existing bytecode and cleans temporary output"
done
