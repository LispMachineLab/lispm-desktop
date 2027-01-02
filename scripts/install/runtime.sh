#!/bin/sh
# Runtime packaging and launchers, sourced by install.sh after checkout.
# Copyright (C) 2026  Ryan.K
# SPDX-License-Identifier: AGPL-3.0-or-later
#
# Update RUNTIME_BLOB and RUNTIME_SHA256 in install.sh together with this
# file.  A running installer can replace its own checkout during an update.

# Put Emacs.app, checked, at $WORK/LispM.app: the one in LispM.app, or in
# its backup, when it is the build wanted, else downloaded.
fetch_emacs() {
  wanted=$EMACS_BUILD.$ARCH
  for kept in "$APP" "$BACKUP"; do
    if [ "$(installed_build "$kept")" = "$wanted" ]; then
      ditto "$kept" "$WORK/LispM.app"
      return
    fi
  done
  say "Downloading $EMACS_NAME (about 190 MB)"
  # The download is kept in LISPM_HOME until it is whole and checked, so
  # that a run cut short loses none of it: the next one goes on with it.
  cache=$LISPM_HOME/.cache
  part=$cache/$wanted.dmg.part
  mkdir -p "$cache"
  for old in "$cache"/*.dmg.part; do
    [ "$old" = "$part" ] || rm -f "$old"
  done
  if [ -s "$part" ]; then
    note "Going on with the download begun before, at $(($(file_size "$part") / 1000000)) MB."
  fi
  download "$LISPM_GITHUB_URL/jimeh/emacs-builds/releases/download/$EMACS_RELEASE/$wanted.dmg" "$part" ||
    fail "Emacs could not be downloaded; run this again to go on from where it stopped"
  if [ "$(file_sha256 "$part")" != "$EMACS_SHA256" ]; then
    rm -f "$part"
    fail "the Emacs downloaded is not the one expected; nothing was installed"
  fi
  dmg=$WORK/emacs.dmg
  mv "$part" "$dmg"
  MOUNT=$WORK/emacs
  mkdir "$MOUNT"
  hdiutil attach -quiet -nobrowse -readonly -mountpoint "$MOUNT" "$dmg" 2>"$WORK/hdiutil.log" ||
    fail "the Emacs disk image does not open: $(cat "$WORK/hdiutil.log")"
  codesign --verify --strict "$MOUNT/Emacs.app" 2>/dev/null ||
    fail "Emacs's signature does not hold; nothing was installed"
  team=$(codesign -dv "$MOUNT/Emacs.app" 2>&1 | sed -n 's/^TeamIdentifier=//p')
  [ "$team" = "$EMACS_TEAM" ] || fail "Emacs is signed by $team, not by its builder; nothing was installed"
  ditto "$MOUNT/Emacs.app" "$WORK/LispM.app"
  hdiutil detach -quiet "$MOUNT" || true
  MOUNT=
}

# Set KEY of the property list PLIST to the string VALUE.
plist_set() {
  /usr/libexec/PlistBuddy -c "Delete :$2" "$1" >/dev/null 2>&1 || true
  /usr/libexec/PlistBuddy -c "Add :$2 string $3" "$1"
}

# Make Emacs.app at $WORK/LispM.app into LispM.app: LispM's name, icon and
# identity, the launcher as its executable, signed for this Mac.
make_app() {
  say "Making LispM.app"
  contents=$WORK/LispM.app/Contents
  plist=$contents/Info.plist
  plist_set "$plist" CFBundleName LispM
  plist_set "$plist" CFBundleDisplayName LispM
  plist_set "$plist" CFBundleIdentifier "$APP_ID"
  plist_set "$plist" CFBundleExecutable LispM
  plist_set "$plist" CFBundleIconFile LispM.icns
  plist_set "$plist" CFBundleGetInfoString "LispM, on GNU Emacs $EMACS_VERSION"
  plist_set "$plist" LispMEmacsBuild "$EMACS_BUILD.$ARCH"
  # Emacs's icon from the asset catalog would win over LispM's.
  /usr/libexec/PlistBuddy -c 'Delete :CFBundleIconName' "$plist" >/dev/null 2>&1 || true
  for key in NSAppleEventsUsageDescription NSDesktopFolderUsageDescription \
    NSDocumentsFolderUsageDescription NSDownloadsFolderUsageDescription \
    NSRemovableVolumesUsageDescription NSSpeechRecognitionUsageDescription; do
    text=$(/usr/libexec/PlistBuddy -c "Print :$key" "$plist" 2>/dev/null) || continue
    plist_set "$plist" "$key" "$(printf '%s' "$text" | sed 's/^Emacs requires/LispM requires/')"
  done
  # The Music library's songs lie in ~/Music, which macOS lets read only
  # an application it asked, and it asks only one saying why: EMMS plays
  # them through LispM.
  plist_set "$plist" NSAppleMusicUsageDescription \
    "LispM plays the songs of your Music library in EMMS, and only reads them."
  # macOS keeps an application off the local network until it is allowed
  # there, and asks without a word on why unless told one; refused, LispM
  # reaches no other machine of the network, as the server an app works
  # with ("No route to host").
  plist_set "$plist" NSLocalNetworkUsageDescription \
    "LispM connects to the computers of your local network that you or its apps ask it to reach, as the server an app works with."
  i=0
  while title=$(/usr/libexec/PlistBuddy -c "Print :NSServices:$i:NSMenuItem:default" "$plist" 2>/dev/null); do
    plist_set "$plist" "NSServices:$i:NSMenuItem:default" "$(printf '%s' "$title" | sed 's|^Emacs\.app/|LispM/|')"
    i=$((i + 1))
  done
  cp "$DESKTOP/macos/LispM.icns" "$contents/Resources/LispM.icns"
  cc -O2 -Wall -Wextra -DLISPM_INIT_DIRECTORY="\"$INIT_DIRECTORY\"" \
    -mmacosx-version-min=11.0 -o "$contents/MacOS/LispM" "$DESKTOP/macos/launcher.c"
  # Emacs's own signature covered the property list changed above, so the
  # application is signed again, for this Mac only.
  { codesign --force --sign - --identifier "$APP_ID.emacs" "$contents/MacOS/Emacs" &&
    codesign --force --sign - "$WORK/LispM.app" &&
    codesign --verify --strict "$WORK/LispM.app"; } 2>"$WORK/codesign.log" ||
    fail "LispM.app could not be signed: $(cat "$WORK/codesign.log")"
}

install_app() {
  mkdir -p "$APP_DIR"
  rm -rf "$APP"
  mv "$WORK/LispM.app" "$APP"
  "$LSREGISTER" -f "$APP" >/dev/null 2>&1 || true
}

# Show the packages a batch Emacs says it installs, on lines beginning with
# LISPM-PACKAGE, and keep the rest of what it says in the log $1; succeed
# as the Emacs did, which the line LISPM-STATUS ends with.
show_packages() {
  status=1
  while IFS= read -r line; do
    case $line in
      "LISPM-PACKAGE "*) note "${line#LISPM-PACKAGE }" ;;
      "LISPM-STATUS "*) status=${line#LISPM-STATUS } ;;
      *) printf '%s\n' "$line" >>"$1" ;;
    esac
  done
  return "$status"
}

# Install the packages LispM Desktop uses, by starting it once without a
# display, as Emacs starts (a batch Emacs leaves the packages installed
# before inactive); the first start then asks only how you like to work.
# Each package is shown as it installs, as "magit (12/33)".
install_packages() {
  say "Installing LispM's Emacs packages (a few minutes the first time)"
  log=$LISPM_HOME/install.log
  recompile_packages || {
    tail -n 20 "$LISPM_HOME/compile.log" >&2
    fail "the packages could not be compiled again; the whole log is in $LISPM_HOME/compile.log"
  }
  : >"$log"
  if ! {
    status=0
    "$EMACS_PROGRAM" --batch --init-directory="$USER_DIR" \
      -l "$DESKTOP/early-init.el" --eval '(when package-enable-at-startup (package-activate-all))' \
      -L "$DESKTOP/lisp" -l lispm-desktop-deps -f lispm-desktop-deps-batch-progress \
      --eval '(setq user-init-file (expand-file-name "init.el" user-emacs-directory))' \
      -l "$DESKTOP/init.el" -f lispm-desktop-store-install-defaults-batch 2>>"$log" || status=$?
    printf '\nLISPM-STATUS %s\n' "$status"
  } | show_packages "$log"; then
    tail -n 20 "$log" >&2
    fail "the packages could not all be installed; the whole log is in $log"
  fi
}

# Compile the packages again when EMACS_BEFORE, the Emacs they were
# compiled by, is not EMACS, whose LispM.app is at APP: this one might not
# load that one's compiled code.  It runs before LispM loads them; the
# output is in compile.log.
recompile_packages() {
  if [ -n "$EMACS_BEFORE" ] && [ "$EMACS_BEFORE" != "$EMACS" ]; then
    note "Compiling LispM's packages again for Emacs $EMACS"
    "$EMACS_PROGRAM" --batch --init-directory="$USER_DIR" \
      -l "$DESKTOP/early-init.el" --eval '(when package-enable-at-startup (package-activate-all))' \
      -L "$DESKTOP/lisp" -l lispm-desktop-deps \
      --eval '(lispm-desktop-deps-recompile-all-parallel)' >"$LISPM_HOME/compile.log" 2>&1
  fi
}

# The native modules: the browser's, for Chrome extensions, built where
# the command line tools' Swift is; the terminals', downloaded as built for
# this Mac by lispm-desktop's workflow and kept only when its SHA-256 is
# the one the release pins, as LispM does itself.  Nobody has to build it.
build_modules() {
  webext=$SYS_DIR/lispm-browser/native/lispm-browser-webext
  version=$(sw_vers -productVersion)
  if [ -d "$webext" ] && command -v swift >/dev/null 2>&1 &&
    [ "$(printf '15.4\n%s\n' "$version" | sort -t. -k1,1n -k2,2n | head -n 1)" = 15.4 ]; then
    say "Building the browser's support for Chrome extensions"
    (cd "$webext" && swift build -c release --product lispm_browser_webext >"$LISPM_HOME/webext.log" 2>&1) ||
      note "It did not build (see $LISPM_HOME/webext.log); LispM tries again when you add an extension."
  fi
  fetch_terminals
}

fetch_terminals() {
  if [ "$OS" = freebsd ] || [ "$OS" = netbsd ]; then
    if pinned=$("$EMACS_PROGRAM" -Q --batch -L "$DESKTOP/lisp" -l lispm-desktop-term \
      --eval '(princ (if (lispm-desktop-term--pinned-sha256) "yes" "no"))' 2>"$LISPM_HOME/terminal.log"); then
      if [ "$pinned" = no ]; then
        if [ "$OS" = netbsd ]; then
          os_label=NetBSD
        else
          os_label=FreeBSD
        fi
        note "No prebuilt native terminal module is published for $os_label yet; terminals will use Eat (or build locally with Rust's Cargo)."
        return 0
      fi
    else
      note "Could not check for a prebuilt terminal module (see $LISPM_HOME/terminal.log); LispM tries again at its next start."
      return 0
    fi
  fi
  say "Fetching LispM's terminals"
  "$EMACS_PROGRAM" -Q --batch -L "$DESKTOP/lisp" -l lispm-desktop-term \
    -f lispm-desktop-term-batch-download >"$LISPM_HOME/terminal.log" 2>&1 ||
    note "They could not be fetched (see $LISPM_HOME/terminal.log); LispM tries again at its next start."
}

# The command lispm, in ~/.local/bin, and LispM in the applications menu,
# with its icon: both start LispM's Emacs on the checkout.
make_launcher() {
  data=${XDG_DATA_HOME:-$HOME/.local/share}
  mkdir -p "$HOME/.local/bin" "$data/applications" "$data/icons/hicolor/512x512/apps"
  LAUNCHER=$HOME/.local/bin/lispm
  cat >"$LAUNCHER" <<EOF
#!/bin/sh
# LispM: GNU Emacs, as install.sh installed it, on LispM Desktop.
exec "$EMACS_PROGRAM" --init-directory="$USER_DIR" "\$@"
EOF
  chmod 755 "$LAUNCHER"
  cp "$DESKTOP/linux/lispm.png" "$data/icons/hicolor/512x512/apps/lispm.png"
  cat >"$data/applications/lispm.desktop" <<EOF
[Desktop Entry]
Type=Application
Name=LispM
GenericName=Lisp Machine
Comment=The LispM desktop and its agents, on GNU Emacs
Exec="$LAUNCHER" %F
Icon=lispm
Terminal=false
Categories=Development;TextEditor;
StartupWMClass=Emacs
EOF
  update-desktop-database "$data/applications" >/dev/null 2>&1 || true
}

# Make LispM.app of LISPM_EMACS's Emacs at STAGED, LispM running on.
stage() {
  fetch_emacs
  make_app
  rm -rf "$STAGED"
  mkdir -p "$(dirname "$STAGED")"
  mv "$WORK/LispM.app" "$STAGED"
  say "LispM.app on $EMACS_NAME is ready"
}

# Once LispM has quit, keep LispM.app at BACKUP, put the one at STAGED in
# its place, compile the packages again for its Emacs if need be, and
# open it.  A switch that fails puts LispM.app back.
switch() {
  EMACS_BEFORE=$(installed_emacs)
  EMACS=$(installed_emacs "$STAGED")
  say "Switching LispM.app to Emacs $EMACS"
  if [ -d "$APP" ]; then
    rm -rf "$BACKUP"
    mkdir -p "$(dirname "$BACKUP")"
    mv "$APP" "$BACKUP"
  fi
  if ! mv "$STAGED" "$APP"; then
    [ -d "$BACKUP" ] && mv "$BACKUP" "$APP"
    fail "the staged LispM.app could not be put in place; LispM.app is as it was"
  fi
  "$LSREGISTER" -f "$APP" >/dev/null 2>&1 || true
  recompile_packages || note "The packages could not all be compiled again (see $LISPM_HOME/compile.log)"
  note "The one before is kept in $BACKUP"
  if [ "${LISPM_OPEN:-1}" != 0 ]; then
    open "$APP"
  fi
}

finish_xdg_install() {
  EMACS_BEFORE=
  install_packages
  fetch_terminals
  make_launcher
  say "LispM is installed"
  case :$PATH: in
    *":$HOME/.local/bin:"*) ;;
    *) note "$HOME/.local/bin is not on your PATH yet: the command lispm runs once you log in again." ;;
  esac
  if [ "${LISPM_OPEN:-1}" != 0 ] && [ -n "${DISPLAY:-}${WAYLAND_DISPLAY:-}" ]; then
    note "Opening it now; next time, open it from the applications menu, or run lispm."
    nohup "$LAUNCHER" >/dev/null 2>&1 &
  else
    note "Open it from the applications menu, or run lispm (lispm -nw in a terminal)."
  fi
}

finish_mac_install() {
  fetch_emacs
  make_app
  install_app
  install_packages
  build_modules
  say "LispM is in $APP_DIR"
  if [ "${LISPM_OPEN:-1}" != 0 ]; then
    note "Opening it now; next time, open it from Launchpad, Spotlight or the Dock."
    open "$APP"
  fi
}
