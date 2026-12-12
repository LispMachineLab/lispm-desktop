#!/bin/sh
# Exercise the v0.28.7 bridge install.sh trampoline safely offline.
set -eu

source_root=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd)
test_root=$(mktemp -d "${TMPDIR:-/tmp}/lispm-bridge-test.XXXXXX")
trap 'rm -rf "$test_root"' 0
trap 'exit 130' INT TERM

sh -n "$source_root/install.sh"

# 1. Verify trampoline forwards env vars (including spaces) and CLI args.
mock_installer=$test_root/mock-installer.sh
cat >"$mock_installer" <<'EOF'
#!/bin/sh
printf 'OK HOME=%s APP_DIR=%s OPEN=%s EMACS=%s ARGS=%s\n' \
  "${LISPM_HOME:-}" "${LISPM_APP_DIR:-}" "${LISPM_OPEN:-}" "${LISPM_EMACS:-}" "$*"
EOF
out=$(LISPM_INSTALLER_URL="file://$mock_installer" \
      LISPM_HOME="$test_root/home with spaces" \
      LISPM_APP_DIR="$test_root/Apps" \
      LISPM_OPEN=0 \
      LISPM_EMACS=31 \
      /bin/sh "$source_root/install.sh" --flag1 value2)
expected="OK HOME=$test_root/home with spaces APP_DIR=$test_root/Apps OPEN=0 EMACS=31 ARGS=--flag1 value2"
[ "$out" = "$expected" ] || {
  printf 'FAIL: expected [%s], got [%s]\n' "$expected" "$out" >&2
  exit 1
}
printf 'PASS: bridge trampoline forwards env vars and args cleanly\n'

# 2. Verify trampoline fails cleanly on unreachable URL without executing partial data.
if LISPM_INSTALLER_URL="file://$test_root/does-not-exist.sh" \
   /bin/sh "$source_root/install.sh" >"$test_root/fail.out" 2>&1; then
  printf 'FAIL: trampoline unexpectedly succeeded on missing URL\n' >&2
  exit 1
fi
grep -q 'could not download the unified installer' "$test_root/fail.out"
printf 'PASS: bridge trampoline rejects missing installer cleanly\n'
