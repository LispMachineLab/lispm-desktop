#!/usr/bin/env python3
"""Give a graphical LispM test process a fresh home and a hard deadline."""

# SPDX-License-Identifier: AGPL-3.0-or-later

import argparse
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile


# Cover every shipped locale without multiplying every axis.
# Resize the actual frame independently of the PNG budget.
PROFILES = {
    "default": ("platinum", "en-US", 100, 34),
    "compact": ("win3", "zh-Hans", 86, 34),
    "wide": ("os2", "de", 116, 38),
    "dark": ("neon", "fr", 100, 36),
    "terminal": ("phosphor", "ja", 96, 34),
    "genera": ("genera", "en-GB", 104, 36),
    "traditional": ("platinum", "zh-Hant", 92, 36),
}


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
    return subprocess.run(command + options, env=env, timeout=155).returncode


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--emacs", default="emacs")
    parser.add_argument("--ui", type=Path, default=Path("../lispm-ui"))
    parser.add_argument("--kernel", type=Path, default=Path("../lispm-kernel/lisp"))
    parser.add_argument("--auth", type=Path, default=Path("../lispm-auth"))
    parser.add_argument("--output", type=Path, default=Path(".cache/visual"))
    parser.add_argument("--baseline", type=Path)
    parser.add_argument("--resolution", default=os.getenv("VISUAL_RESOLUTION", "640x480"))
    parser.add_argument("--profile", default=os.getenv("VISUAL_PROFILE", "default"))
    args = parser.parse_args()
    if args.profile not in (*PROFILES, "all"):
        parser.error(f"choose one of {', '.join(PROFILES)}, all")
    if args.profile == "all":
        catalogs = (Path(__file__).resolve().parents[1] / "i18n").glob("*.eld")
        missing = {p.stem for p in catalogs} - {p[1] for p in PROFILES.values()}
        if missing:
            parser.error(f"missing release profiles for {', '.join(sorted(missing))}")
    if not re.fullmatch(r"native|[1-9][0-9]*x[1-9][0-9]*", args.resolution):
        parser.error("expected native or WIDTHxHEIGHT for resolution")
    if args.baseline and not args.baseline.is_dir():
        parser.error(f"missing baseline directory: {args.baseline}")
    if not shutil.which("magick"):
        parser.error("ImageMagick 7 (magick) is required for visual checks")

    if args.baseline and args.baseline.resolve() in (
        args.output.resolve(), *args.output.resolve().parents
    ):
        parser.error("choose a visual output directory outside the reference tree")
    args.output.mkdir(parents=True, exist_ok=True)
    run = Path(tempfile.mkdtemp(dir=args.output.resolve(), prefix="run-"))
    print(f"Visual artifacts: {run}", flush=True)
    if args.profile != "all":
        return run_profile(args, args.profile, run, args.baseline)
    results = {}
    for name in PROFILES:
        (run / name).mkdir()
        baseline = args.baseline / name if args.baseline else None
        results[name] = run_profile(args, name, run / name, baseline)
    status = max(results.values())
    (run / "report.json").write_text(
        json.dumps({"passed": status == 0, "exitCodes": results}, indent=2) + "\n",
        encoding="utf-8",
    )
    return status


def run_profile(args, name, run, baseline):
    """Run one configuration in a private Emacs, even in a matrix run."""
    root = Path(__file__).resolve().parents[1]
    visual = root / "test/visual"
    sources = [visual, root / "lisp", root / "builtin/finder", args.kernel, args.ui, args.auth]
    sources.extend(sorted(p for p in (args.ui / "src").glob("*") if p.is_dir()))
    look, language, cols, rows = PROFILES[name]
    print(f"{name}: {look}, {language}, {cols}x{rows} cells, PNG {args.resolution}", flush=True)
    with tempfile.TemporaryDirectory(prefix="lispm-visual-") as home:
        env = dict(HOME=home, PATH=os.environ["PATH"], LISPM_VISUAL_RUN=str(run),
                   LISPM_VISUAL_LOOK=look, LISPM_VISUAL_LANGUAGE=language,
                   LISPM_VISUAL_COLS=str(cols), LISPM_VISUAL_ROWS=str(rows),
                   LISPM_VISUAL_RESOLUTION=args.resolution)
        for kind in ("CONFIG", "CACHE", "DATA", "STATE"):
            env[f"XDG_{kind}_HOME"] = str(Path(home) / kind.lower())
        if baseline:
            env["LISPM_VISUAL_REFERENCE"] = str(baseline.resolve())
        profile = Path(home) / ".emacs.d"
        profile.mkdir()
        shutil.copyfile(visual / "lispm-desktop-visual-profile.el", profile / "early-init.el")
        options = ["--init-directory", str(profile), "--no-site-file", "--no-site-lisp",
                   "--no-splash", "--no-blinking-cursor"]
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
    for missing in report["unvisitedReferences"]:
        print(f"FAIL reference no longer exercised: {missing}", file=sys.stderr)
    for case in report["cases"]:
        coverage = []
        for group in case["coverage"]:
            count = len(group["covered"])
            coverage.append(f"{group['group']} {count}/{count + len(group['missing'])}")
        print("PASS" if case["passed"] else "FAIL", case["name"], *coverage, case["error"] or "")
    return 0 if status == 0 and report["passed"] else 1


if __name__ == "__main__":
    sys.exit(main())
