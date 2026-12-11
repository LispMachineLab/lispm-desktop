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
