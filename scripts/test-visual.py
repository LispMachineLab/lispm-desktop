#!/usr/bin/env python3
"""Give a graphical LispM test process a fresh home and a hard deadline."""

# SPDX-License-Identifier: AGPL-3.0-or-later

import argparse
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile


def launch(emacs, options, run, profile):
    """Use a background application instance for a macOS Emacs bundle."""
    env = os.environ.copy()
    for name in ("EMACSLOADPATH", "EMACSDATA", "LISPM_VISUAL_REFERENCE"):
        env.pop(name, None)
    if "DISPLAY" in env and "XAUTHORITY" not in env:
        env["XAUTHORITY"] = str(Path.home() / ".Xauthority")
    env.update(profile)
    executable = Path(shutil.which(emacs) or emacs).resolve()
    bundle = next((p for p in (executable, *executable.parents)
                   if p.suffix == ".app"), None)
    if sys.platform == "darwin" and bundle:
        command = ["/usr/bin/open", "-gnW", "-a", str(bundle),
                   "--stderr", str(run / "emacs.log")]
        for name, value in profile.items():
            command.extend(["--env", f"{name}={value}"])
        command.append("--args")
    else:
        command = [emacs]
    return subprocess.run(command + options, env=env, timeout=90).returncode


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--emacs", default="emacs")
    parser.add_argument("--ui", type=Path, default=Path("../lispm-ui"))
    parser.add_argument("--kernel", type=Path, default=Path("../lispm-kernel/lisp"))
    parser.add_argument("--output", type=Path, default=Path(".cache/visual"))
    parser.add_argument("--baseline", type=Path)
    args = parser.parse_args()
    if args.baseline and not args.baseline.is_dir():
        parser.error(f"missing baseline directory: {args.baseline}")
    if not shutil.which("magick"):
        parser.error("ImageMagick 7 (magick) is required for visual checks")

    root = Path(__file__).resolve().parents[1]
    visual = root / "test/visual"
    sources = [visual, root / "lisp", args.kernel, args.ui]
    sources.extend(sorted(p for p in (args.ui / "src").glob("*") if p.is_dir()))
    if args.baseline and args.baseline.resolve() in (
        args.output.resolve(), *args.output.resolve().parents
    ):
        parser.error("choose a visual output directory outside the reference tree")
    args.output.mkdir(parents=True, exist_ok=True)
    run = Path(tempfile.mkdtemp(dir=args.output.resolve(), prefix="run-"))
    print(f"Visual artifacts: {run}", flush=True)
    with tempfile.TemporaryDirectory(prefix="lispm-visual-") as home:
        env = dict(HOME=home, PATH=os.environ["PATH"], LISPM_VISUAL_RUN=str(run))
        for name in ("CONFIG", "CACHE", "DATA", "STATE"):
            env[f"XDG_{name}_HOME"] = str(Path(home) / name.lower())
        if args.baseline:
            env["LISPM_VISUAL_REFERENCE"] = str(args.baseline.resolve())
        profile = Path(home) / ".emacs.d"
        profile.mkdir()
        shutil.copyfile(visual / "lispm-desktop-visual-profile.el", profile / "early-init.el")
        options = ["--init-directory", str(profile), "--no-site-file", "--no-site-lisp",
                   "--no-desktop", "--no-splash", "--no-blinking-cursor"]
        for source in sources:
            options.extend(["-L", str(source.resolve())])
        options.extend(["-l", "lispm-desktop-visual-main", "-f", "lispm-desktop-visual-main"])
        try:
            status = launch(args.emacs, options, run, env)
        except (OSError, subprocess.TimeoutExpired) as error:
            print(error, file=sys.stderr)
            return 2
    path = run / "report.json"
    if not path.is_file():
        print(f"Missing visual report (launcher exit {status}). See {run}", file=sys.stderr)
        log = run / "emacs.log"
        if log.is_file():
            print(log.read_text(errors="replace")[-1500:], file=sys.stderr)
        return 2
    report = json.loads(path.read_text(encoding="utf-8"))
    if not report["cases"]:
        print("No visual scenarios found", file=sys.stderr)
        return 1
    for case in report["cases"]:
        print("PASS" if case["passed"] else "FAIL", case["name"], case["error"] or "")
    return 0 if status == 0 and report["passed"] else 1


if __name__ == "__main__":
    sys.exit(main())
