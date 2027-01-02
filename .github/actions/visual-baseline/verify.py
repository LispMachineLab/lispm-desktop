#!/usr/bin/env python3
"""Compare one visual CI artifact against independent, read-only PNGs."""

# SPDX-License-Identifier: AGPL-3.0-or-later

import argparse
import json
import re
import sys
from functools import reduce
from pathlib import Path

from PIL import Image, ImageChops


def require(valid, why):
    if not valid:
        raise ValueError(why)


def unique_fields(pairs):
    """Reject contradictory JSON keys instead of accepting the final value."""
    result = dict(pairs)
    require(len(result) == len(pairs), "Duplicate JSON field in visual report")
    return result


def children(root):
    """List only real files and directories, without following artifact links."""
    require(not root.is_symlink() and root.is_dir(), f"Invalid directory {root}")
    seen = set()
    for entry in sorted(root.iterdir()):
        key = entry.name.casefold()
        require(key not in seen and not entry.is_symlink(), f"Ambiguous path {ascii(entry)}")
        seen.add(key)
        yield entry


def inventory(root, run=False):
    """Derive checkpoint IDs from the filesystem independently of the report."""
    files = {}
    for case in children(root):
        if run and case.name in ("report.json", "emacs.log"):
            require(case.is_file(), f"Invalid run file {case}")
            continue
        require(re.fullmatch(r"[A-Za-z0-9_-]+", case.name), f"Invalid case {ascii(case)}")
        images = list(children(case))
        require(images, f"No checkpoints in {case}")
        for png in images:
            require(png.is_file() and re.fullmatch(r"[A-Za-z0-9_-]+\.png", png.name),
                    f"Invalid checkpoint {ascii(png)}")
            files[f"{case.name}/{png.name}"] = png
    require(files, f"No PNGs in {root}")
    return files


def read_run(root):
    """Require a single successful run. Never use reported paths to read files."""
    runs = list(children(root))
    require(len(runs) == 1 and re.fullmatch(r"run-[A-Za-z0-9_-]+", runs[0].name),
            "Expected exactly one run-* directory")
    run = runs[0]
    files = inventory(run, run=True)
    report = json.loads((run / "report.json").read_text(encoding="utf-8"),
                        object_pairs_hook=unique_fields)
    require(report["passed"] is True and not report.get("unvisitedReferences"),
            "Visual suite did not pass")
    sizes = {}
    cases = set()
    for case in report["cases"]:
        name = case["name"]
        require(case["passed"] is True and name not in cases and not case.get("error")
                and not any(group["missing"] for group in case.get("coverage", [])),
                f"Failed or duplicate case {ascii(name)}")
        cases.add(name)
        count = 0
        for event in case["events"]:
            if "checkpoint" not in event:
                continue
            key = f"{name}/{event['checkpoint']}.png"
            require(key in files and key not in sizes, f"Missing or duplicate PNG {ascii(key)}")
            size = event["width"], event["height"]
            require(all(type(n) is int and n > 0 for n in size), f"Invalid dimensions for {key}")
            sizes[key] = size
            count += 1
        require(count, f"No checkpoints reported for {ascii(name)}")
    require(files.keys() == sizes.keys(), f"Unreported PNGs: {sorted(files.keys() - sizes.keys())}")
    return files, sizes


def decode(path):
    # Pillow's RGBA conversion is lossless for 8-bit samples, not 16-bit ones.
    with path.open("rb") as stream:
        header = stream.read(25)
        require(len(header) == 25 and header[24] <= 8, f"Invalid or unsupported PNG in {path}")
        stream.seek(-12, 2)
        require(stream.read() == b"\0\0\0\0IEND\xaeB\x60\x82", f"Incomplete PNG {path}")
    with Image.open(path, formats=["PNG"]) as image:
        require(image.width * image.height <= 16_777_216 and not image.is_animated,
                f"Expected a single screenshot up to 16 megapixels in {path}")
        image.verify()
    with Image.open(path, formats=["PNG"]) as image:
        return image.convert("RGBA")


def compare(reference, actual, sizes, output):
    """Compare full decoded frames. White in the mask marks changed pixels."""
    changes = []
    for key in sorted(reference.keys() | actual.keys()):
        before = decode(reference[key]) if key in reference else None
        after = decode(actual[key]) if key in actual else None
        if after:
            require(after.size == sizes[key], f"Reported dimensions do not match {key}")
        if not before:
            reason = "added"
        elif not after:
            reason = "removed"
        elif before.size != after.size:
            reason = f"resized from {before.size} to {after.size}"
        else:
            # RGBA getbbox() can ignore RGB changes when alpha is unchanged.
            channels = ImageChops.difference(before, after).split()
            mask = reduce(ImageChops.lighter, channels).point([0] + [255] * 255)
            count = mask.histogram()[255]
            if not count:
                continue
            reason = f"{count} changed pixels"
            diff = output / "diff" / key
            diff.parent.mkdir(parents=True, exist_ok=True)
            mask.save(diff)

        for label, frame in (("before", before), ("after", after)):
            if frame:
                target = output / label / key
                target.parent.mkdir(parents=True, exist_ok=True)
                frame.save(target)
        print(f"{output.name}: {key}: {reason}")
        changes.append({"checkpoint": key, "reason": reason})
    return changes


def verify(args, summary):
    actual, sizes = read_run(args.actual)
    summary["checkpoints"] = len(actual)
    expected = {"baseline": args.baseline}
    if args.candidate is not None:
        expected["candidate"] = args.candidate
    for label, directory in expected.items():
        reference = inventory(directory)
        changes = compare(reference, actual, sizes, args.output / label)
        summary[label] = changes
        print(f"{label}: {len(reference)} expected, {len(actual)} captured, {len(changes)} differences")
    # Only the trusted caller can opt into comparing with a reviewed replacement.
    active = "candidate" if args.candidate else "baseline"
    return 1 if summary[active] else 0


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for arg in ("baseline", "actual", "candidate", "output"):
        parser.add_argument(f"--{arg}", type=Path, required=arg != "candidate")
    args = parser.parse_args()
    out = args.output.resolve()
    for directory in (args.baseline, args.actual, args.candidate):
        if directory and out.is_relative_to(directory.resolve()):
            parser.error("Output must be outside all input trees")
    args.output.mkdir(parents=True, exist_ok=True)
    if args.output.is_symlink() or any(args.output.iterdir()):
        parser.error("Choose a fresh output directory")
    summary = {}
    try:
        status = verify(args, summary)
    except (KeyError, TypeError, ValueError, OSError, SyntaxError, Image.DecompressionBombError) as err:
        summary["error"] = str(err)
        print(f"Invalid visual evidence: {ascii(str(err))}", file=sys.stderr)
        status = 2
    summary["passed"] = status == 0
    (out / "summary.json").write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")
    return status


if __name__ == "__main__":
    sys.exit(main())
