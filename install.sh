#!/bin/sh
# install.sh --- migration trampoline to the unified LispM monorepo installer
#
# Copyright (C) 2026  Ryan.K
# SPDX-License-Identifier: AGPL-3.0-or-later
#
# LispM Desktop has merged into the unified LispM repository:
#   https://github.com/LispMachineLab/lispm
#
# This bridge installer is invoked by Software Update on legacy LispM.app
# installations (<= v0.28.6) and delegates to the official unified installer
# at https://lispm.ai/install.sh, which migrates user state to ~/.lispm/user
# and installs the unified system under ~/.lispm/sys.

set -eu

# Retained so `lispm-desktop-emacs-builds' still reads the pinned Emacs builds
# on legacy checkouts before they relaunch into the unified monorepo.
# shellcheck disable=SC2034
EMACS_31_RELEASE=Emacs-31.1
# shellcheck disable=SC2034
EMACS_31_BUILD=Emacs.2026-08-24.a360712.emacs-31-1.macOS-11
# shellcheck disable=SC2034
EMACS_31_SHA256_ARM64=41d118033eb766f14f853c2cdbce7a27cfed99fe244c7d9c9552a8dc22508480
# shellcheck disable=SC2034
EMACS_31_VERSION=31.1
# shellcheck disable=SC2034
EMACS_32_RELEASE=Emacs.2026-11-22.6522098.master
# shellcheck disable=SC2034
EMACS_32_BUILD=Emacs.2026-11-22.6522098.master.macOS-11
# shellcheck disable=SC2034
EMACS_32_SHA256_ARM64=18bdc1dc164e80af47d291ea437f4ad912ef3fc2bb26666cfbd72c4f04c7d25b
# shellcheck disable=SC2034
EMACS_32_VERSION=32.0.50

INSTALLER_URL=${LISPM_INSTALLER_URL:-https://lispm.ai/install.sh}
TMP_SCRIPT=$(mktemp "${TMPDIR:-/tmp}/lispm-bridge-install.XXXXXX")

cleanup() {
  rm -f "$TMP_SCRIPT"
}
trap cleanup EXIT
trap 'exit 130' INT TERM

if ! curl -fsSL "$INSTALLER_URL" -o "$TMP_SCRIPT" || [ ! -s "$TMP_SCRIPT" ]; then
  printf 'LispM: could not download the unified installer from %s\n' "$INSTALLER_URL" >&2
  printf 'Run manually: curl -fsSL https://lispm.ai/install.sh | sh\n' >&2
  exit 1
fi

/bin/sh "$TMP_SCRIPT" "$@"
