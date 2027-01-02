"""Require the real verifier to reject a stale frame in an otherwise passing run."""

# SPDX-License-Identifier: AGPL-3.0-or-later

import argparse
import json
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--baseline", required=True, type=Path)
    parser.add_argument("--candidate", type=Path)
    parser.add_argument("--actual", required=True, type=Path)
    parser.add_argument("--swap", nargs=3, required=True, metavar=("CASE", "OLD", "TARGET"))
    args = parser.parse_args()
    if not all(re.fullmatch(r"[A-Za-z0-9_-]+", name) for name in args.swap):
        parser.error("Expected a case and two checkpoint names")
    case, old, target = args.swap
    key = f"{case}/{target}.png"

    # The ordinary comparison has validated the artifact. Keep its report,
    # screenshots and published diff intact, including on unexpected success.
    with tempfile.TemporaryDirectory() as tmp:
        actual = shutil.copytree(args.actual, Path(tmp).resolve() / "actual", symlinks=True)
        run, = actual.glob("run-*")
        source, destination = run / case / f"{old}.png", run / key
        for path in (source, destination):
            if path.resolve(strict=True) != path.absolute():
                raise AssertionError(f"Expected a regular checkpoint at {path}")
        destination.write_bytes(source.read_bytes())
        out = Path(tmp) / "negative"
        command = [sys.executable, "-I", Path(__file__).with_name("verify.py"),
                   "--baseline", args.baseline, "--actual", actual, "--output", out]
        if args.candidate:
            command.extend(["--candidate", args.candidate])
        result = subprocess.run(command, capture_output=True, text=True, timeout=90)
        if result.returncode != 1:
            raise AssertionError(f"Expected pixel mismatch (exit 1), got {result.returncode}\n"
                                 f"{result.stdout}{result.stderr}")
        summary = json.loads((out / "summary.json").read_text(encoding="utf-8"))
        changes = summary["candidate" if args.candidate else "baseline"]
        if (summary["passed"] is not False or len(changes) != 1
                or changes[0]["checkpoint"] != key
                or not re.fullmatch(r"[1-9][0-9]* changed pixels", changes[0]["reason"])):
            raise AssertionError(f"Expected only a pixel mismatch at {key}, got {changes}")
        print(f"PASS assert fail: {key} rejected with {changes[0]['reason']} ({old}.png)")


if __name__ == "__main__":
    main()
