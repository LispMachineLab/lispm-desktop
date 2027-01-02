#!/usr/bin/env python3
"""Start LispM Desktop from this checkout in a disposable graphical session."""

# SPDX-License-Identifier: AGPL-3.0-or-later

import argparse
import json
import os
from pathlib import Path
import plistlib
import shutil
import signal
import subprocess
import sys
import tempfile


ROOT = Path(__file__).resolve().parents[1]
TESTS = ROOT / "test/interaction"


def profile(args, home, run):
    """Build a new profile with only the requested checkouts and packages."""
    user = home / ".lispm/user"
    user.mkdir(parents=True)
    if args.elpa:
        for package in args.elpa.iterdir():
            if (not package.name.startswith("lispm-") and package.is_dir()
                    and any(package.glob("*-pkg.el"))):
                shutil.copytree(package, user / "elpa" / package.name)
    shutil.copyfile(TESTS / "lispm-desktop-interaction-profile.el", user / "early-init.el")
    (user / "init.el").write_text(
        ';; -*- lexical-binding: t; -*-\n'
        '(load (expand-file-name "init.el" (getenv "LISPM_CHECK_DESKTOP")) nil t)\n',
        encoding="utf-8")
    paths = [TESTS, ROOT / "builtin/finder", args.kernel, args.agent,
             args.browser, args.auth, args.ui]
    paths.extend(sorted(p for p in (args.ui / "src").glob("*") if p.is_dir()))
    env = dict(HOME=str(home), PATH=os.environ["PATH"], SHELL="/bin/sh",
               LISPM_HOME=str(user.parent), LISPM_STATE_DIR=str(user),
               LISPM_CHECK_DESKTOP=str(ROOT), LISPM_CHECK_RUN=str(run),
               LISPM_CHECK_JIT="1" if args.jit else "0",
               LISPM_CHECK_CONTROL_STRIP="1" if args.control_strip else "0",
               LISPM_CHECK_PATH=os.pathsep.join(str(p.resolve()) for p in paths),
               LISPM_KERNEL_PROGRAM=str(args.program.resolve()),
               CODEX_HOME=str(home / ".codex"))
    for name in ("CONFIG", "CACHE", "DATA", "STATE"):
        env[f"XDG_{name}_HOME"] = str(home / name.lower())
    return user, env


def stop_instance(app, user):
    """On a stalled command loop, stop only this disposable instance."""
    marker = user / "check.pid"
    if not marker.is_file():
        return
    pid = int(marker.read_text())
    if pid <= 1:
        return
    process = subprocess.run(["/bin/ps", "-ww", "-p", str(pid), "-o", "command="],
                             capture_output=True, text=True, timeout=5)
    expected = f"{app}/Contents/MacOS/Emacs --init-directory={user} "
    if process.stdout.startswith(expected):
        try:
            os.kill(pid, signal.SIGKILL)
        except ProcessLookupError:
            pass


def launch(app, home, run, user, settings):
    """Let the real LispM launcher choose the profile. Never open a user's desktop."""
    app = app.resolve()
    with (app / "Contents/Info.plist").open("rb") as plist:
        info = plistlib.load(plist)
    if (info.get("CFBundleIdentifier") != "org.lispmachinelab.lispm"
            or info.get("CFBundleExecutable") != "LispM"):
        raise ValueError(f"Expected a LispM.app bundle at {app}")
    binary = app / "Contents/MacOS/LispM"
    # Some installations bake an absolute init directory into the launcher.
    # Batch mode reads no init files. Require HOME-relative startup before GUI.
    probe = subprocess.run([binary, "--batch", "--eval", "(princ user-emacs-directory)"],
                           cwd=home, env=settings, capture_output=True, text=True,
                           timeout=20, check=True)
    if not probe.stdout or Path(probe.stdout).resolve() != user.resolve():
        raise ValueError("LispM.app must use the default ~/.lispm/user profile")
    settings["LISPM_CHECK_APP"] = str(app)
    command = ["/usr/bin/open", "-gnW", "-a", str(app),
               "--stderr", str(run / "app.log")]
    for key, value in settings.items():
        command.extend(["--env", f"{key}={value}"])
    command.extend(["--args", "--no-site-file", "--no-site-lisp"])
    try:
        return subprocess.run(command, env=settings, cwd=home, timeout=480).returncode
    except (subprocess.TimeoutExpired, KeyboardInterrupt):
        stop_instance(app, user)
        raise


def summarize(report):
    """Print each gate and fail closed on an incomplete or failed run."""
    cases = report["cases"]
    print(f"{report['app']}  Emacs {report['emacs']}  JIT={report['nativeJit']}  "
          f"Control Strip={report['controlStrip']}")
    passed = report["passed"] is True and bool(cases) and report["display"] == "ns"
    if report["error"]:
        print(report["error"], file=sys.stderr)
        passed = False
    for case in cases:
        count = len(case["samplesMs"])
        ok = case["passed"] is True and count == case["count"]
        passed = passed and ok
        print("PASS" if ok else "FAIL", case["name"], f"({count}/{case['count']})",
              end=" ")
        if "failedIndex" in case:
            print(f"interrupted at input {case['failedIndex']}")
        else:
            print(f"p50 {case['p50Ms']:.1f} ms, "
                  f"p95 {case['p95Ms']:.1f}/{case['limitP95Ms']} ms, "
                  f"max {case['maxMs']:.1f}/{case['limitMaxMs']} ms "
                  f"at sample {case['worstIndex']}")
    if report["details"]:
        print(json.dumps(report["details"]))
    return passed


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--app", type=Path, required=True)
    for name in ("ui", "agent", "browser", "auth", "kernel", "program", "output"):
        parser.add_argument("--" + name, type=Path, required=True)
    parser.add_argument("--elpa", type=Path)
    parser.add_argument("--jit", action="store_true",
                        help="Keep the Desktop default for background native compilation")
    parser.add_argument("--control-strip", action="store_true",
                        help="Show the desktop Control Strip")
    args = parser.parse_args()
    for folder, library in [(args.ui, "lispm-ui"), (args.agent, "lispm-agent"),
                            (args.browser, "lispm-browser"), (args.auth, "lispm-auth"),
                            (args.kernel, "lispm-kernel")]:
        if not (folder / (library + ".el")).is_file():
            parser.error(f"missing {library}.el under {folder}")
    if not (args.program.is_file() and os.access(args.program, os.X_OK)):
        parser.error(f"missing executable kernel: {args.program}")
    args.output.mkdir(parents=True, exist_ok=True)
    run = Path(tempfile.mkdtemp(dir=args.output.resolve(), prefix="run-"))
    print(f"Interaction artifacts: {run}", flush=True)
    with tempfile.TemporaryDirectory(prefix="lispm-", dir="/tmp") as tmp:
        home = Path(tmp)
        user, env = profile(args, home, run)
        try:
            status = launch(args.app, home, run, user, env)
        except subprocess.TimeoutExpired as error:
            print(f"LispM.app timed out after {error.timeout} seconds", file=sys.stderr)
            return 2
    path = run / "report.json"
    if not path.is_file():
        print(f"Missing interaction report (launcher exit {status})", file=sys.stderr)
        for log in run.glob("*.log"):
            print(log.read_text(errors="replace")[-1800:], file=sys.stderr)
        return 2
    report = json.loads(path.read_text(encoding="utf-8"))
    return 0 if summarize(report) and status == 0 else 1


if __name__ == "__main__":
    sys.exit(main())
