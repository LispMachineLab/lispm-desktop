"""Exercise the independent PNG gate with synthetic and recorded screenshots."""

# SPDX-License-Identifier: AGPL-3.0-or-later

import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

from PIL import Image
from PIL.PngImagePlugin import PngInfo

SCRIPT = Path(__file__).resolve().parents[1] / ".github" / "actions" / "visual-baseline" / "verify.py"
KEY = "chat/welcome.png"


class VisualRejectionTest(unittest.TestCase):
    """Exercise the gate's negative assertion even while the PR base uses an older action."""

    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        self.case = "lispm-desktop-visual-general"
        self.base = self.root / "base"
        source = Path(__file__).parent / "visual/baselines" / self.case
        run = self.root / "actual/run-1"
        (self.base / self.case).mkdir(parents=True)
        events = []
        for name in ("focus", "vim"):
            with Image.open(source / f"{name}.png") as image:
                events.append(dict(checkpoint=name, width=image.width, height=image.height))
            shutil.copyfile(source / f"{name}.png", self.base / self.case / f"{name}.png")
        shutil.copytree(self.base, run)
        report = {"passed": True, "cases": [dict(name=self.case, passed=True, events=events)]}
        (run / "report.json").write_text(json.dumps(report), encoding="utf-8")
        self.target = run / self.case / "vim.png"

    def probe(self, old="focus", *extra):
        return subprocess.run(
            [sys.executable, "-I", SCRIPT.with_name("assert_failure.py"),
             "--baseline", self.base, "--actual", self.root / "actual",
             "--swap", self.case, old, "vim", *extra],
            capture_output=True, text=True, timeout=10,
        )

    def test_reject_stale_focus_and_preserve_capture(self):
        original = self.target.read_bytes()
        result = self.probe()
        self.assertEqual(0, result.returncode, result.stdout + result.stderr)
        self.assertEqual(original, self.target.read_bytes())
        self.assertIn("vim.png rejected", result.stdout)

    def test_candidate_is_the_active_reference(self):
        candidate = shutil.copytree(self.base, self.root / "candidate")
        (self.base / self.case / "vim.png").unlink()
        result = self.probe("focus", "--candidate", candidate)
        self.assertEqual(0, result.returncode, result.stdout + result.stderr)

    def test_unexpected_success_fails_the_probe(self):
        result = self.probe("vim")
        self.assertNotEqual(0, result.returncode)
        self.assertIn("got 0", result.stderr)

    def test_invalid_evidence_cannot_pass_as_a_pixel_mismatch(self):
        self.target.with_name("focus.png").write_bytes(b"invalid")
        result = self.probe()
        self.assertNotEqual(0, result.returncode)
        self.assertIn("got 2", result.stderr)

    def test_unrelated_difference_cannot_pass_the_probe(self):
        self.target.with_name("focus.png").write_bytes(self.target.read_bytes())
        result = self.probe()
        self.assertNotEqual(0, result.returncode)
        self.assertIn("Expected only a pixel mismatch", result.stderr)


class VisualBaselineTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        self.actual = self.root / "actual" / "run-1"
        self.base = self.root / "base"
        self.candidate = self.root / "candidate"
        self.out = self.root / "out"
        self.events = [{"checkpoint": "welcome", "width": 2, "height": 2}]
        self.case = {"name": "chat", "passed": True, "events": self.events}
        self.report = {"passed": True, "cases": [self.case]}
        for directory in (self.actual, self.base, self.candidate):
            (directory / "chat").mkdir(parents=True)
            Image.new("RGBA", (2, 2), "white").save(directory / KEY)

    def check(self, status, *args):
        (self.actual / "report.json").write_text(json.dumps(self.report), encoding="utf-8")
        result = subprocess.run(
            [sys.executable, "-I", SCRIPT, "--baseline", self.base,
             "--actual", self.actual.parent, "--output", self.out, *args],
            capture_output=True, text=True, timeout=10,
        )
        self.assertEqual(status, result.returncode, result.stdout + result.stderr)
        summary = json.loads((self.out / "summary.json").read_text(encoding="utf-8"))
        self.assertIs(summary["passed"], status == 0)
        return summary

    def test_equivalent_rgb_ignores_metadata(self):
        meta = PngInfo()
        meta.add_text("Comment", "different encoding")
        Image.new("RGB", (2, 2), "white").save(self.actual / KEY, pnginfo=meta)
        self.assertEqual([], self.check(0)["baseline"])

    def test_pixel_drift_including_alpha(self):
        before = (self.base / KEY).read_bytes()
        frame = Image.new("RGBA", (2, 2), "white")
        frame.putpixel((0, 0), (254, 255, 255, 255))
        frame.putpixel((1, 0), (255, 255, 255, 254))
        frame.save(self.actual / KEY)
        self.check(1)
        self.assertEqual(before, (self.base / KEY).read_bytes())
        self.assertTrue((self.out / "baseline/before" / KEY).exists())
        self.assertTrue((self.out / "baseline/after" / KEY).exists())
        with Image.open(self.out / "baseline/diff" / KEY) as mask:
            self.assertEqual([255, 255, 0, 0], list(mask.tobytes()))

    def test_candidate_cannot_hide_original_drift(self):
        Image.new("RGB", (2, 2), "black").save(self.base / KEY)
        result = self.check(0, "--candidate", self.candidate)
        self.assertEqual([], result["candidate"])
        self.assertEqual(KEY, result["baseline"][0]["checkpoint"])
        self.assertTrue((self.out / "baseline/diff" / KEY).exists())

    def test_candidate_must_match_actual(self):
        Image.new("RGB", (2, 2), "red").save(self.candidate / KEY)
        self.assertTrue(self.check(1, "--candidate", self.candidate)["candidate"])

    def test_renaming_checkpoint_reports_both_deltas(self):
        (self.base / KEY).rename(self.base / "chat/previous.png")
        changes = self.check(1)["baseline"]
        self.assertEqual({"removed", "added"}, {entry["reason"] for entry in changes})

    def test_resized(self):
        Image.new("RGB", (1, 2)).save(self.base / KEY)
        self.assertIn("resized", self.check(1)["baseline"][0]["reason"])

    def test_refuse_unreported_png(self):
        Image.new("RGB", (2, 2)).save(self.actual / "chat/extra.png")
        self.check(2)

    def test_refuse_duplicate_checkpoint(self):
        self.events.append(self.events[0])
        self.check(2)

    def test_refuse_duplicate_case(self):
        self.report["cases"].append(self.case)
        self.check(2)

    def test_refuse_empty_coverage(self):
        self.case["coverage"] = [{"missing": ["never-exercised"]}]
        self.check(2)

    def test_refuse_reported_but_absent_png(self):
        self.events.append({"checkpoint": "new", "width": 2, "height": 2})
        self.check(2)

    def test_refuse_wrong_dimensions(self):
        self.events[0]["width"] = 3
        self.check(2)

    def test_refuse_truncated_png(self):
        path = self.actual / KEY
        path.write_bytes(path.read_bytes()[:-1])
        self.check(2)

    def test_refuse_symlink(self):
        (self.actual / KEY).unlink()
        (self.actual / KEY).symlink_to(self.base / KEY)
        self.check(2)

    def test_refuse_linked_candidate_directory(self):
        (self.candidate / "linked").symlink_to(self.base / "chat", target_is_directory=True)
        self.check(2, "--candidate", self.candidate)

    def test_refuse_second_run(self):
        (self.actual.parent / "run-2").mkdir()
        self.check(2)

    def test_refuse_failed_case(self):
        self.case["passed"] = False
        self.check(2)


if __name__ == "__main__":
    unittest.main()
