#!/bin/sh
# Exercise install.sh's real dependency gate with isolated local Git fixtures.
# No user profile, installed application or network service is used.  EMACS
# selects the batch Emacs; fixture commits intentionally have local test authors.
set -eu

source_root=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd)
test_root=$(mktemp -d "${TMPDIR:-/tmp}/lispm-install-safety.XXXXXX")
trap 'rm -rf "$test_root"' 0
trap 'exit 130' INT TERM
test_emacs=${EMACS:-emacs}
test_emacs=$(command -v "$test_emacs")
host_path=$PATH

# Use only install.sh's definitions, preserving the production entry point.
sed '/^main "\$@"$/d' "$source_root/install.sh" >"$test_root/functions.sh"

# Updating both pins also makes install.sh change, the file watched by the
# desktop's Software Update detector in both split and monorepo layouts.
# shellcheck disable=SC1091
(
  . "$test_root/functions.sh"
  file=$source_root/scripts/install/runtime.sh
  [ "$(git hash-object --stdin <"$file")" = "$RUNTIME_BLOB" ]
  [ "$(file_sha256 "$file")" = "$RUNTIME_SHA256" ]
)
printf 'PASS installer pins match scripts/install/runtime.sh\n'

# A stock Mac has shasum, FreeBSD has sha256, and NetBSD has cksum.
# None needs GNU sha256sum.  Check the exact flags and output format
# while loading the helper with only that system's digest command on PATH.
for tool in shasum sha256 cksum; do
  tools=$test_root/$tool-only
  mkdir "$tools"
  for util in cat cut; do
    ln -s "$(command -v "$util")" "$tools/$util"
  done
  cat >"$tools/$tool" <<'EOF'
#!/bin/sh
set -eu
case ${0##*/} in
  shasum)
    [ "$#" = 3 ] && [ "$1" = -a ] && [ "$2" = 256 ] || exit 1
    [ "$3" = "$WORK/install-runtime.sh" ]
    printf '%s  %s\n' "$RUNTIME_SHA256" "$3" ;;
  sha256)
    [ "$#" = 2 ] && [ "$1" = -q ] || exit 1
    [ "$2" = "$WORK/install-runtime.sh" ]
    printf '%s\n' "$RUNTIME_SHA256" ;;
  cksum)
    [ "$#" = 4 ] && [ "$1" = -q ] && [ "$2" = -a ] && [ "$3" = sha256 ] || exit 1
    [ "$4" = "$WORK/install-runtime.sh" ]
    printf '%s\n' "$RUNTIME_SHA256" ;;
esac
EOF
  chmod +x "$tools/$tool"
  # shellcheck disable=SC1091,SC2034
  (
    . "$test_root/functions.sh"
    WORK=$test_root
    export WORK RUNTIME_SHA256
    DESKTOP=$source_root
    LISPM_REPO=$source_root
    PATH=$tools load_runtime
    command -v fetch_emacs >/dev/null
  )
  printf 'PASS installer verifies helper using %s alone\n' "$tool"
done

# Platform checks run before any installation, including under Rosetta.
# The generated definitions call these platform stubs indirectly.
# shellcheck disable=SC1091,SC2329
(
  . "$test_root/functions.sh"
  uname() { printf '%s\n' arm64; }
  sw_vers() { printf '%s\n' 14.0; }
  check_mac
  [ "$ARCH" = arm64 ]
)
# shellcheck disable=SC1091,SC2329
(
  . "$test_root/functions.sh"
  uname() { printf '%s\n' x86_64; }
  sysctl() { printf '%s\n' 1; }
  sw_vers() { printf '%s\n' 14.0; }
  check_mac
  [ "$ARCH" = arm64 ]
)
# shellcheck disable=SC1091,SC2329
if (
  . "$test_root/functions.sh"
  uname() { printf '%s\n' x86_64; }
  sysctl() { printf '%s\n' 0; }
  check_mac
) >"$test_root/intel.out" 2>&1; then
  printf '%s\n' 'FAIL: Intel Mac was accepted' >&2
  exit 1
fi
grep -q 'Intel Macs are no longer officially supported' "$test_root/intel.out"
printf '%s\n' 'PASS: Apple silicon and Rosetta accepted; Intel Mac rejected'

# FreeBSD platform checks: amd64 and arm64 accepted, unsupported arch rejected,
# and launcher uses EMACS_PROGRAM rather than the Linux hardcoded path.
# shellcheck disable=SC1091,SC2329
(
  . "$test_root/functions.sh"
  uname() {
    case ${1:-} in
      -s) printf '%s\n' FreeBSD ;;
      -m) printf '%s\n' amd64 ;;
    esac
  }
  LISPM_EMACS_BIN=$test_emacs
  check_system
  [ "$OS" = freebsd ]
  [ "$ARCH" = amd64 ]
  LISPM_HOME=$test_root/freebsd-home
  settle_places
  [ "$EMACS_PROGRAM" = "$test_emacs" ]
  HOME=$test_root/freebsd-user
  DESKTOP=$source_root
  WORK=$test_root
  load_runtime
  make_launcher
  grep -Fq "exec \"$test_emacs\" --init-directory=\"$USER_DIR\"" "$HOME/.local/bin/lispm"
)
# shellcheck disable=SC1091,SC2329
(
  . "$test_root/functions.sh"
  uname() { printf '%s\n' arm64; }
  LISPM_EMACS_BIN=$test_emacs
  check_freebsd
  [ "$ARCH" = arm64 ]
)
# shellcheck disable=SC1091,SC2329
if (
  . "$test_root/functions.sh"
  uname() { printf '%s\n' riscv64; }
  check_freebsd
) >"$test_root/freebsd-arch.out" 2>&1; then
  printf '%s\n' 'FAIL: Unsupported FreeBSD arch was accepted' >&2
  exit 1
fi
grep -q 'amd64 and arm64 processors on FreeBSD' "$test_root/freebsd-arch.out"
# shellcheck disable=SC1091,SC2034,SC2329
if (
  . "$test_root/functions.sh"
  uname() { printf '%s\n' amd64; }
  LISPM_EMACS_BIN=$test_root/nonexistent-emacs
  id() { printf '%s\n' 1000; }
  command() {
    case ${2:-} in
      pkg) return 0 ;;
      sudo | doas | git) return 1 ;;
      *) builtin command "$@" ;;
    esac
  }
  check_freebsd
) >"$test_root/freebsd-priv.out" 2>&1; then
  printf '%s\n' 'FAIL: Missing privilege helper on FreeBSD was accepted' >&2
  exit 1
fi
grep -q 'takes root, sudo, or doas' "$test_root/freebsd-priv.out"
# FreeBSD Emacs without xwidgets still installs cleanly and prints a browser note.
# shellcheck disable=SC1091,SC2030,SC2034,SC2329
(
  . "$test_root/functions.sh"
  EMACS_PROGRAM=$test_emacs
  LISPM_EMACS_BIN=$test_emacs
  freebsd_emacs_has_xwidgets() { return 1; }
  install_freebsd_emacs
) >"$test_root/freebsd-xwidgets.out" 2>&1
grep -q 'built without xwidgets' "$test_root/freebsd-xwidgets.out"
grep -q 'XWIDGETS=on' "$test_root/freebsd-xwidgets.out"
printf '%s\n' 'PASS: FreeBSD platform checks and launcher verified'

# NetBSD platform checks: amd64 and evbarm/aarch64 accepted, unsupported arch
# rejected, privilege helper checked, and launcher uses EMACS_PROGRAM.
# shellcheck disable=SC1091,SC2031,SC2329
(
  . "$test_root/functions.sh"
  uname() {
    case ${1:-} in
      -s) printf '%s\n' NetBSD ;;
      -m) printf '%s\n' amd64 ;;
    esac
  }
  LISPM_EMACS_BIN=$test_emacs
  check_system
  [ "$OS" = netbsd ]
  [ "$ARCH" = amd64 ]
  LISPM_HOME=$test_root/netbsd-home
  settle_places
  [ "$EMACS_PROGRAM" = "$test_emacs" ]
  HOME=$test_root/netbsd-user
  DESKTOP=$source_root
  WORK=$test_root
  load_runtime
  make_launcher
  grep -Fq "exec \"$test_emacs\" --init-directory=\"$USER_DIR\"" "$HOME/.local/bin/lispm"
)
# shellcheck disable=SC1091,SC2329
(
  . "$test_root/functions.sh"
  uname() {
    case ${1:-} in
      -m) printf '%s\n' evbarm ;;
      -p) printf '%s\n' aarch64 ;;
    esac
  }
  LISPM_EMACS_BIN=$test_emacs
  check_netbsd
  [ "$ARCH" = arm64 ]
)
# shellcheck disable=SC1091,SC2329
if (
  . "$test_root/functions.sh"
  uname() { printf '%s\n' sparc64; }
  check_netbsd
) >"$test_root/netbsd-arch.out" 2>&1; then
  printf '%s\n' 'FAIL: Unsupported NetBSD arch was accepted' >&2
  exit 1
fi
grep -q 'amd64 and arm64 processors on NetBSD' "$test_root/netbsd-arch.out"
# shellcheck disable=SC1091,SC2034,SC2329
if (
  . "$test_root/functions.sh"
  uname() { printf '%s\n' amd64; }
  LISPM_EMACS_BIN=$test_root/nonexistent-emacs
  id() { printf '%s\n' 1000; }
  command() {
    case ${2:-} in
      pkgin) return 0 ;;
      sudo | doas | git) return 1 ;;
      *) builtin command "$@" ;;
    esac
  }
  check_netbsd
) >"$test_root/netbsd-priv.out" 2>&1; then
  printf '%s\n' 'FAIL: Missing privilege helper on NetBSD was accepted' >&2
  exit 1
fi
grep -q 'takes root, sudo, or doas' "$test_root/netbsd-priv.out"
# NetBSD Emacs without xwidgets still installs cleanly and prints a browser note.
# shellcheck disable=SC1091,SC2034,SC2329
(
  . "$test_root/functions.sh"
  EMACS_PROGRAM=$test_emacs
  LISPM_EMACS_BIN=$test_emacs
  freebsd_emacs_has_xwidgets() { return 1; }
  install_netbsd_emacs
) >"$test_root/netbsd-xwidgets.out" 2>&1
grep -q 'built without xwidgets' "$test_root/netbsd-xwidgets.out"
grep -q 'editors/emacs30' "$test_root/netbsd-xwidgets.out"
printf '%s\n' 'PASS: NetBSD platform checks and launcher verified'

# Isolate Git configuration and the batch Emacs cache/config directories.
# The production check sets user-emacs-directory and package-user-dir itself.
mkdir -p "$test_root/user" "$test_root/remotes"
export XDG_CONFIG_HOME="$test_root/user/config"
export XDG_CACHE_HOME="$test_root/user/cache"
export GIT_CONFIG_NOSYSTEM=1
export GIT_CONFIG_GLOBAL=/dev/null
unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE EMACSLOADPATH

# Commit all fixture sources with deterministic local identity and no signing.
fixture_commit() {
  git -C "$1" add .
  git -C "$1" -c user.name='LispM test' -c user.email='test@invalid' \
    -c commit.gpgsign=false commit -q -m "$2"
}

# Make a main-branch origin in a local directory, with no remote mutations.
fixture_repository() {
  mkdir -p "$1"
  git -C "$1" init -q -b main
}

# Write a constrained dependency in this fixture, its version in source.
fixture_ui() {
  mkdir -p "$1"
  cat >"$1/lispm-ui.el" <<EOF
;;; lispm-ui.el --- Test UI -*- lexical-binding: t; -*-
;; Version: $2
;; Package-Requires: ((emacs "30.1"))
;;; Code:
(provide 'lispm-ui)
;;; lispm-ui.el ends here
EOF
}

fixture_agent() {
  mkdir -p "$1"
  cat >"$1/lispm.el" <<EOF
;;; lispm.el --- Test Agent -*- lexical-binding: t; -*-
;; Version: $2
;; Package-Requires: ((emacs "30.1"))
;;; Code:
(provide 'lispm)
;;; lispm.el ends here
EOF
  cat >"$1/lispm-agents-work.el" <<'EOF'
;;; lispm-agents-work.el --- Test Agent Work -*- lexical-binding: t; -*-
(provide 'lispm-agents-work)
;;; lispm-agents-work.el ends here
EOF
}

# The candidate deliberately has a top-level error before its literal manifest.
# A correct preflight reads data; it never evaluates the incoming dependency file.
fixture_manifest() {
  cat >"$1/desktop/lisp/lispm-desktop-deps.el" <<EOF
;;; lispm-desktop-deps.el --- Test manifest -*- lexical-binding: t; -*-
(error "The candidate manifest must never be evaluated")
(defconst lispm-desktop-deps
  '((lispm-ui :checkout "lispm-ui" :monorepo-dir "sdk" :lisp-dir "sdk" :version "$2")
    (lispm :checkout "lispm-agent" :monorepo-dir "agent/lisp" :lisp-dir "agent/lisp"
           :needs "lispm-agents-work" :version "$2")))
EOF
}

ui_origin=$test_root/remotes/lispm-ui.git
fixture_repository "$ui_origin"
fixture_ui "$ui_origin" 0.6.0
fixture_commit "$ui_origin" old
git -C "$ui_origin" tag v0.6.0
fixture_ui "$ui_origin" 0.7.0
fixture_commit "$ui_origin" new
git -C "$ui_origin" tag v0.7.0

lispm_origin=$test_root/remotes/lispm.git
fixture_repository "$lispm_origin"
mkdir -p "$lispm_origin/desktop/lisp"
printf 'desktop/elpa/\n' >"$lispm_origin/.gitignore"
printf 'original\n' >"$lispm_origin/desktop/desktop.txt"
fixture_ui "$lispm_origin/sdk" 0.6.0
fixture_agent "$lispm_origin/agent/lisp" 0.6.0
fixture_manifest "$lispm_origin" 0.6.0
fixture_commit "$lispm_origin" old
git -C "$lispm_origin" tag v0.1.0
desktop_old=$(git -C "$lispm_origin" rev-parse HEAD)
fixture_ui "$lispm_origin/sdk" 0.7.0
fixture_agent "$lispm_origin/agent/lisp" 0.7.0
fixture_manifest "$lispm_origin" 0.7.0
cp "$source_root/lisp/lispm-desktop-update-safety.el" \
   "$source_root/lisp/lispm-desktop-store-installer.el" "$lispm_origin/desktop/lisp/"
printf 'new release\n' >"$lispm_origin/desktop/new-file.txt"
fixture_commit "$lispm_origin" new
git -C "$lispm_origin" tag v0.2.0
desktop_new=$(git -C "$lispm_origin" rev-parse HEAD)

# The external sibling participates in the real production fetch loop.
fixture_repository "$test_root/remotes/lispm-browser.git"
printf 'fixture\n' >"$test_root/remotes/lispm-browser.git/source.txt"
fixture_commit "$test_root/remotes/lispm-browser.git" initial
git -C "$test_root/remotes/lispm-browser.git" tag v0.1.0

# Prepare an installed old monorepo following main under sys/lispm.
fixture_profile() {
  fixture_home=$test_root/$1
  mkdir -p "$fixture_home/sys" "$fixture_home/user"
  git clone -q "$lispm_origin" "$fixture_home/sys/lispm"
  git -C "$fixture_home/sys/lispm" checkout -q -B main v0.1.0
}

# Install a package descriptor/autoload file so real package-initialize selects
# this profile package before the monorepo layer, as the reported failure did.
fixture_active_ui() {
  active_ui=$fixture_home/user/elpa/lispm-ui
  mkdir -p "$(dirname "$active_ui")"
  git clone -q "$ui_origin" "$active_ui"
  git -C "$active_ui" checkout -q --detach "v$1"
  cat >"$active_ui/lispm-ui-pkg.el" <<EOF
(define-package "lispm-ui" "$1" "Test UI" '((emacs "30.1")))
EOF
  cat >"$active_ui/lispm-ui-autoloads.el" <<'EOF'
;;; -*- lexical-binding: t; -*-
(add-to-list 'load-path
             (directory-file-name
              (file-name-directory (or load-file-name buffer-file-name))))
EOF
}

# Run the unchanged production fetch orchestration against local fixture URLs.
# The sourced production functions consume these shell variables.
# shellcheck disable=SC1091,SC2034
fixture_update() (
  . "$test_root/functions.sh"
  LISPM_HOME=$fixture_home
  SYS_DIR=$LISPM_HOME/sys
  USER_DIR=$LISPM_HOME/user
  LISPM_REPO=$SYS_DIR/lispm
  DESKTOP=$LISPM_REPO/desktop
  REPOSITORIES=$test_root/remotes
  EMACS_PROGRAM=$test_emacs
  prepare_user_dir
  fetch_projects
)

# Fail with a case-specific assertion while preserving the captured explanation.
assert_head() {
  [ "$(git -C "$fixture_home/sys/lispm" rev-parse HEAD)" = "$1" ] || {
    cat "$fixture_home/run.log" >&2
    printf 'Unexpected LispM HEAD in %s\n' "$fixture_home" >&2
    exit 1
  }
}

fixture_profile dirty-active-ui
fixture_active_ui 0.6.0
printf '\n;; Local preview must survive.\n' >>"$active_ui/lispm-ui.el"
printf 'untracked preview\n' >"$active_ui/lispm-ui-field.el"
cp "$active_ui/lispm-ui.el" "$fixture_home/source-before.el"
active_before=$(git -C "$active_ui" rev-parse HEAD)
if fixture_update >"$fixture_home/run.log" 2>&1; then
  printf 'Dirty old active UI unexpectedly permitted Desktop update\n' >&2
  exit 1
fi
assert_head "$desktop_old"
[ "$(git -C "$active_ui" rev-parse HEAD)" = "$active_before" ]
cmp "$active_ui/lispm-ui.el" "$fixture_home/source-before.el"
[ "$(cat "$active_ui/lispm-ui-field.el")" = 'untracked preview' ]
grep -q 'needs version 0.7.0' "$fixture_home/run.log"
printf 'PASS dirty old active package blocks Desktop despite updated monorepo candidate\n'

fixture_profile clean-old-active-ui
fixture_active_ui 0.6.0
if fixture_update >"$fixture_home/run.log" 2>&1; then
  printf 'Old active UI unexpectedly permitted Desktop update\n' >&2
  exit 1
fi
assert_head "$desktop_old"
grep -q 'needs version 0.7.0' "$fixture_home/run.log"
printf 'PASS old clean active package is not misrepresented as compatible\n'

fixture_profile new-active-ui
fixture_active_ui 0.7.0
fixture_update >"$fixture_home/run.log" 2>&1 || { cat "$fixture_home/run.log" >&2; exit 1; }
assert_head "$desktop_new"
printf 'PASS compatible active package permits Desktop update\n'

fixture_profile monorepo-only
fixture_update >"$fixture_home/run.log" 2>&1 || { cat "$fixture_home/run.log" >&2; exit 1; }
assert_head "$desktop_new"
[ ! -e "$fixture_home/lispm-agent" ]
[ ! -e "$fixture_home/lispm-desktop" ]
[ -d "$fixture_home/sys/lispm/agent/lisp" ]
[ -d "$fixture_home/sys/lispm-browser/.git" ]
[ -f "$fixture_home/user/init.el" ]
[ -f "$fixture_home/user/early-init.el" ]
printf 'PASS monorepo update completes under sys/ and user/ without separate lispm-agent checkout\n'

fixture_profile dirty-desktop
printf 'local Desktop edit\n' >"$fixture_home/sys/lispm/desktop/desktop.txt"
if fixture_update >"$fixture_home/run.log" 2>&1; then
  printf 'Dirty Desktop unexpectedly updated\n' >&2
  exit 1
fi
assert_head "$desktop_old"
[ "$(cat "$fixture_home/sys/lispm/desktop/desktop.txt")" = 'local Desktop edit' ]
printf 'PASS tracked Desktop changes remain untouched\n'

fixture_profile untracked-desktop
printf 'local new file\n' >"$fixture_home/sys/lispm/desktop/new-file.txt"
if fixture_update >"$fixture_home/run.log" 2>&1; then
  printf 'Desktop update unexpectedly overwrote an untracked file\n' >&2
  exit 1
fi
assert_head "$desktop_old"
[ "$(cat "$fixture_home/sys/lispm/desktop/new-file.txt")" = 'local new file' ]
printf 'PASS untracked Desktop collision is rejected before advancement\n'

# A genuinely new installation may fetch before an Emacs executable exists.
fixture_home=$test_root/fresh
mkdir -p "$fixture_home"
saved_emacs=$test_emacs
test_emacs=$test_root/no-emacs-yet
fixture_update >"$fixture_home/run.log" 2>&1 || { cat "$fixture_home/run.log" >&2; exit 1; }
test_emacs=$saved_emacs
assert_head "$desktop_new"
[ ! -e "$fixture_home/lispm-agent" ]
[ ! -e "$fixture_home/lispm-desktop" ]
printf 'PASS fresh install still fetches before its Emacs is installed\n'

# Verify check_tools times out instead of looping forever when CLT is missing,
# and fetch_project surfaces git clone stderr instead of swallowing it.
mock_bin=$test_root/mock-bin
mkdir -p "$mock_bin"
cat >"$mock_bin/xcode-select" <<'EOF'
#!/bin/sh
exit 1
EOF
chmod +x "$mock_bin/xcode-select"
# shellcheck disable=SC1091
if (
  PATH="$mock_bin:$PATH"
  LISPM_XCODE_TIMEOUT=0
  export PATH LISPM_XCODE_TIMEOUT
  . "$test_root/functions.sh"
  check_tools
) >"$test_root/xcode-timeout.log" 2>&1; then
  printf 'check_tools unexpectedly succeeded without CLT\n' >&2
  exit 1
fi
grep -q 'timed out waiting' "$test_root/xcode-timeout.log"
printf 'PASS check_tools enforces timeout when Command Line Tools never arrive\n'

# shellcheck disable=SC1091
if (
  LISPM_HOME=$test_root/bad-clone
  SYS_DIR=$LISPM_HOME/sys
  mkdir -p "$LISPM_HOME"
  LISPM_GITHUB_URL="file://$test_root/does-not-exist"
  export LISPM_HOME SYS_DIR LISPM_GITHUB_URL
  . "$test_root/functions.sh"
  fetch_project missing-repo
) >"$test_root/clone-err.log" 2>&1; then
  printf 'fetch_project unexpectedly succeeded on missing repo\n' >&2
  exit 1
fi
grep -q 'could not clone missing-repo:' "$test_root/clone-err.log"
printf 'PASS fetch_project surfaces git clone stderr and honors LISPM_GITHUB_URL\n'

# Legacy ~/.lispm/lispm-desktop -> ~/.lispm/user migration safety & idempotency.
legacy_home=$test_root/legacy-upgrade
legacy_dir=$legacy_home/lispm-desktop
fixture_repository "$legacy_dir"
mkdir -p "$legacy_dir/lisp"
printf ';;; tracked init\n' >"$legacy_dir/init.el"
printf ';;; tracked early\n' >"$legacy_dir/early-init.el"
printf ';;; tracked lisp\n' >"$legacy_dir/lisp/lispm-desktop.el"
fixture_commit "$legacy_dir" "legacy desktop"
# Add realistic untracked user state, spaces, symlinks, and mixed ELPA packages.
printf '(setq custom-test t)\n' >"$legacy_dir/custom.el"
printf '(setq personal-test t)\n' >"$legacy_dir/personal.el"
mkdir -p "$legacy_dir/lispm/sessions" "$legacy_dir/lispm-auth" "$legacy_dir/lispm-store"
printf 'session history\n' >"$legacy_dir/lispm/sessions/my chat.org"
printf 'encrypted vault\n' >"$legacy_dir/lispm-auth/vault.enc"
printf 'places data\n' >"$legacy_dir/places"
ln -s personal.el "$legacy_dir/personal-link.el"
mkdir -p \
  "$legacy_dir/elpa/lispm" \
  "$legacy_dir/elpa/lispm-0.21.2" \
  "$legacy_dir/elpa/lispm-ui" \
  "$legacy_dir/elpa/lispm-auth" \
  "$legacy_dir/elpa/lispm-kernel" \
  "$legacy_dir/elpa/lispm-finder" \
  "$legacy_dir/elpa/lispm-mail" \
  "$legacy_dir/elpa/lispm-remote" \
  "$legacy_dir/elpa/lispm-browser" \
  "$legacy_dir/elpa/magit-20260101"
printf 'old lispm\n' >"$legacy_dir/elpa/lispm/lispm.el"
printf 'mail pkg\n' >"$legacy_dir/elpa/lispm-mail/lispm-mail.el"
printf 'remote pkg\n' >"$legacy_dir/elpa/lispm-remote/lispm-remote.el"
printf 'browser pkg\n' >"$legacy_dir/elpa/lispm-browser/lispm-browser.el"
printf 'magit pkg\n' >"$legacy_dir/elpa/magit-20260101/magit.el"

# shellcheck disable=SC1091,SC2034
(
  . "$test_root/functions.sh"
  LISPM_HOME=$legacy_home
  SYS_DIR=$LISPM_HOME/sys
  USER_DIR=$LISPM_HOME/user
  prepare_user_dir
) >"$legacy_home/migrate.log" 2>&1

# User files migrated; tracked repo files not copied; absorbed elpa skipped;
# external elpa preserved; legacy directory untouched as backup.
[ "$(cat "$legacy_home/user/custom.el")" = '(setq custom-test t)' ]
[ "$(cat "$legacy_home/user/personal.el")" = '(setq personal-test t)' ]
[ "$(cat "$legacy_home/user/lispm/sessions/my chat.org")" = 'session history' ]
[ "$(cat "$legacy_home/user/lispm-auth/vault.enc")" = 'encrypted vault' ]
[ "$(cat "$legacy_home/user/places")" = 'places data' ]
[ -L "$legacy_home/user/personal-link.el" ]
[ ! -e "$legacy_home/user/lisp" ]
[ ! -e "$legacy_home/user/elpa/lispm" ]
[ ! -e "$legacy_home/user/elpa/lispm-0.21.2" ]
[ ! -e "$legacy_home/user/elpa/lispm-ui" ]
[ ! -e "$legacy_home/user/elpa/lispm-auth" ]
[ ! -e "$legacy_home/user/elpa/lispm-kernel" ]
[ ! -e "$legacy_home/user/elpa/lispm-finder" ]
[ -f "$legacy_home/user/elpa/lispm-mail/lispm-mail.el" ]
[ -f "$legacy_home/user/elpa/lispm-remote/lispm-remote.el" ]
[ -f "$legacy_home/user/elpa/lispm-browser/lispm-browser.el" ]
[ -f "$legacy_home/user/elpa/magit-20260101/magit.el" ]
[ -f "$legacy_home/user/.migrated-from-lispm-desktop" ]
grep -Fq '../sys/lispm/desktop/init.el' "$legacy_home/user/init.el"
grep -Fq '../sys/lispm/desktop/early-init.el' "$legacy_home/user/early-init.el"
# Legacy directory must remain completely intact as backup.
[ -f "$legacy_dir/custom.el" ]
[ -f "$legacy_dir/elpa/lispm/lispm.el" ]
printf 'PASS legacy lispm-desktop migrates cleanly to user/ with backup intact\n'

# Idempotency & user-customized init.el protection on second run.
printf '(setq custom-test '\''updated)\n' >"$legacy_home/user/custom.el"
printf ';;; user hand-edited init\n' >"$legacy_home/user/init.el"
# shellcheck disable=SC1091,SC2034
(
  . "$test_root/functions.sh"
  LISPM_HOME=$legacy_home
  SYS_DIR=$LISPM_HOME/sys
  USER_DIR=$LISPM_HOME/user
  prepare_user_dir
) >"$legacy_home/migrate-2.log" 2>&1
[ "$(cat "$legacy_home/user/custom.el")" = "(setq custom-test 'updated)" ]
[ "$(cat "$legacy_home/user/init.el")" = ';;; user hand-edited init' ]
printf 'PASS re-running prepare_user_dir is idempotent and preserves custom init.el\n'

# Safety guard: refuse non-absolute paths in migrate_legacy_user_dir.
# shellcheck disable=SC1091,SC2034
if (
  . "$test_root/functions.sh"
  LISPM_HOME=relative/path
  USER_DIR=relative/user
  migrate_legacy_user_dir
) >"$test_root/non-abs.log" 2>&1; then
  printf 'migrate_legacy_user_dir unexpectedly accepted relative paths\n' >&2
  exit 1
fi
grep -q 'refusing migration with non-absolute paths' "$test_root/non-abs.log"
printf 'PASS migrate_legacy_user_dir refuses non-absolute paths\n'

# Fresh split install defaults to 4-repo layout and writes user shims after fetch.
split_repos="$test_root/split-repos"
mkdir -p "$split_repos"
for name in lispm-desktop lispm-ui lispm-kernel lispm-agent lispm-browser; do
  work="$test_root/split-work-$name"
  mkdir -p "$work"
  git init -q -b main "$work"
  git -C "$work" config user.name test
  git -C "$work" config user.email test@example.com
  if [ "$name" = lispm-desktop ]; then
    printf ';;; init.el\n' >"$work/init.el"
    printf ';;; early-init.el\n' >"$work/early-init.el"
    mkdir "$work/linux"
    printf 'icon\n' >"$work/linux/lispm.png"
  else
    printf ';;; %s\n' "$name" >"$work/$name.el"
  fi
  git -C "$work" add .
  git -C "$work" commit -q -m "Initial $name"
  git -C "$work" tag v0.1.0
  if [ "$name" = lispm-desktop ]; then
    # main has the helper, but a fresh checkout still follows the last tag.
    mkdir -p "$work/scripts/install"
    cp "$source_root/scripts/install/runtime.sh" "$work/scripts/install/"
    fixture_commit "$work" 'Split installer'
  fi
  git clone -q --bare "$work" "$split_repos/$name.git"
done

split_home="$test_root/fresh-split-home"
# shellcheck disable=SC1091,SC2034
(
  . "$test_root/functions.sh"
  OS=darwin
  REPOSITORIES=$split_repos
  LISPM_HOME=$split_home
  settle_places
  [ "$LISPM_LAYOUT" = split ]
  prepare_user_dir
  [ "$PENDING_SPLIT_SHIM" = 1 ]
  fetch_projects
) >"$test_root/fresh-split.log" 2>&1
[ ! -e "$split_home/sys/lispm" ]
[ -r "$split_home/sys/lispm-desktop/init.el" ]
[ -d "$split_home/sys/lispm-ui/.git" ]
[ -d "$split_home/sys/lispm-kernel/.git" ]
[ -d "$split_home/sys/lispm-agent/.git" ]
[ -d "$split_home/sys/lispm-browser/.git" ]
grep -Fq '../sys/lispm-desktop/init.el' "$split_home/user/init.el"
grep -Fq '../sys/lispm-desktop/early-init.el' "$split_home/user/early-init.el"
printf 'PASS fresh split install defaults to 4-repo layout and writes user shims\n'

# Recovery: if sys/lispm already lost desktop/init.el (e.g. fast-forwarded to lispm-agent),
# settle_places picks split and rewrites managed user shims to ../sys/lispm-desktop.
broken_home="$test_root/broken-monorepo-home"
mkdir -p "$broken_home/sys/lispm" "$broken_home/user"
git init -q -b main "$broken_home/sys/lispm"
printf ';;; init.el\n;; Managed by LispM install.sh\n(load "../sys/lispm/desktop/init.el")\n' >"$broken_home/user/init.el"
# shellcheck disable=SC1091,SC2034
(
  . "$test_root/functions.sh"
  OS=darwin
  REPOSITORIES=$split_repos
  LISPM_HOME=$broken_home
  LISPM_APP_DIR=$broken_home/apps
  settle_places
  [ "$LISPM_LAYOUT" = split ]
  prepare_user_dir
  fetch_projects
) >"$test_root/broken-recovery.log" 2>&1
grep -Fq '../sys/lispm-desktop/init.el' "$broken_home/user/init.el"
grep -Fq '../sys/lispm-desktop/early-init.el' "$broken_home/user/early-init.el"
printf 'PASS install.sh recovers monorepo missing desktop/init.el into 4-repo split layout\n'

# Exercise the production stdin entry point on a local-only FreeBSD fixture.
# The tagged checkout must stay pinned while its fetched Git objects supply
# the helper.  Downloading it or executing an unrelated cwd copy is an error.
boot="$test_root/bootstrap"
mkdir -p "$boot/bin" "$boot/scripts/install" "$boot/home"
ln -s "$split_repos" "$boot/LispMachineLab"
printf 'exit 93\n' >"$boot/scripts/install/runtime.sh"
cat >"$boot/bin/uname" <<'EOF'
#!/bin/sh
case $1 in -s) echo FreeBSD ;; -m) echo amd64 ;; esac
EOF
cat >"$boot/bin/emacs" <<'EOF'
#!/bin/sh
case $* in
  *version*) echo ok ;;
  *xwidget*) echo yes ;;
  *pinned-sha256*) echo no ;;
  *) echo 'LISPM-PACKAGE fixture (1/1)' ;;
esac
EOF
printf '#!/bin/sh\nexit 1\n' >"$boot/bin/pgrep"
printf '#!/bin/sh\nexit 94\n' >"$boot/bin/curl"
chmod +x "$boot"/bin/*
(
  cd "$boot"
  env -i PATH="$boot/bin:$host_path" HOME="$boot/home" LISPM_OPEN=0 \
    LISPM_HOME="$boot/home/.lispm" LISPM_EMACS_BIN="$boot/bin/emacs" \
    LISPM_GITHUB_URL="file://$boot" XDG_DATA_HOME="$boot/home/share" \
    GIT_CONFIG_NOSYSTEM=1 GIT_ALLOW_PROTOCOL=file sh <"$source_root/install.sh"
) >"$boot/pipe.log" 2>&1 || { cat "$boot/pipe.log" >&2; exit 1; }
test -x "$boot/home/.local/bin/lispm"
test -s "$boot/home/share/applications/lispm.desktop"
test ! -e "$boot/home/.lispm/sys/lispm-desktop/scripts/install/runtime.sh"
git -C "$boot/home/.lispm/sys/lispm-desktop" describe --exact-match --tags | grep -Fx v0.1.0
grep -Fq 'fixture (1/1)' "$boot/pipe.log"
printf 'PASS stdin installer uses the matching fetched helper without moving the release\n'

# A truncated download, even if syntactically valid, must never execute.
# shellcheck disable=SC1091,SC2034,SC2329
if (
  . "$test_root/functions.sh"
  WORK=$boot
  LISPM_REPO=$boot
  DESKTOP=$boot
  curl() { printf 'touch "%s/executed"\n' "$boot"; }
  load_runtime
) >"$boot/refusal.log" 2>&1; then
  printf 'FAIL: unverified installer helper accepted\n' >&2
  exit 1
fi
test ! -e "$boot/executed"
grep -q 'checksum' "$boot/refusal.log"
printf 'PASS unverified installer helper rejected\n'
