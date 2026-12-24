"""Two jobs publishing to gh-pages at once (.github/scripts/publish_site.sh).

Runs the real script against a throwaway local repository. Needs bash, git and
jq, all of which the GitHub runner has; skipped where one is missing.
"""

import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

SCRIPT = Path(__file__).resolve().parents[2] / ".github/scripts/publish_site.sh"
MANIFEST = "cases/.manifest.json"


@unittest.skipUnless(all(map(shutil.which, ("bash", "git", "jq"))),
                     "needs bash, git and jq")
class OverlappingPublishes(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(ignore_cleanup_errors=True)
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.git(self.root, "init", "-q", "--bare", "-b", "gh-pages", "origin.git")
        self.seed = self.checkout("seed")

    def git(self, cwd, *args):
        return subprocess.run(
            ["git", "-c", "user.name=t", "-c", "user.email=t@example.com",
             "-c", "core.autocrlf=false", *args],
            cwd=cwd, check=True, capture_output=True, text=True).stdout

    def checkout(self, name):
        """A shallow checkout, as actions/checkout makes."""
        self.git(self.root, "clone", "-q", "--depth", "1",
                 (self.root / "origin.git").as_uri(), name)
        path = self.root / name
        self.git(path, "config", "core.autocrlf", "false")
        self.git(path, "checkout", "-q", "-B", "gh-pages")
        return path

    def write(self, site, files):
        for name, value in files.items():
            path = site / name
            path.parent.mkdir(parents=True, exist_ok=True)
            text = value if isinstance(value, str) else json.dumps(value)
            path.write_text(text, encoding="utf-8", newline="\n")

    def publish(self, site, message):
        # `bash` by its full path: on Windows a bare name can find WSL's.
        done = subprocess.run([shutil.which("bash"), SCRIPT.as_posix(), message],
                              cwd=site, capture_output=True, text=True)
        self.assertEqual(done.returncode, 0, done.stdout + done.stderr)
        return done.stdout

    def race(self, start, first, second):
        """Both jobs check out `start`; `first` publishes, then `second`."""
        self.write(self.seed, start)
        self.publish(self.seed, "start")
        a, b = self.checkout("a"), self.checkout("b")
        self.write(a, first)
        self.publish(a, "first")
        self.write(b, second)
        self.assertIn("rebasing", self.publish(b, "second"))
        return self.checkout("result")

    def read(self, site, name):
        return json.loads((site / name).read_text(encoding="utf-8"))

    def test_untouched_keys_do_not_revert_the_other_job(self):
        site = self.race(
            {MANIFEST: {"17-1": "old", "25-1": "old", "26-1": "same"},
             "cases/17-1.html": "old", "cases/25-1.html": "old"},
            {MANIFEST: {"17-1": "new", "25-1": "old", "26-1": "same"},
             "cases/17-1.html": "new"},
            {MANIFEST: {"17-1": "old", "25-1": "new", "26-1": "same"},
             "cases/25-1.html": "new"})
        self.assertEqual(self.read(site, MANIFEST),
                         {"17-1": "new", "25-1": "new", "26-1": "same"})
        self.assertEqual((site / "cases/17-1.html").read_text(), "new")
        self.assertEqual((site / "cases/25-1.html").read_text(), "new")

    def test_both_changed_or_added(self):
        site = self.race(
            {MANIFEST: {"a": "0"}},
            {MANIFEST: {"a": "1", "b": "1"}},
            {MANIFEST: {"a": "2", "c": "2"}})
        self.assertEqual(self.read(site, MANIFEST), {"a": "2", "b": "1", "c": "2"})

    def test_a_key_only_the_other_job_dropped_is_kept(self):
        site = self.race(
            {MANIFEST: {"a": "0", "b": "0"}},
            {MANIFEST: {"a": "1"}},
            {MANIFEST: {"a": "0", "b": "0", "c": "2"}})
        self.assertEqual(self.read(site, MANIFEST), {"a": "1", "b": "0", "c": "2"})

    def test_file_both_jobs_add(self):
        name = "cases/watch_status.json"
        site = self.race(
            {MANIFEST: {"a": "0"}},
            {name: {"x": {"n": 1}, "y": {"n": 1}}},
            {name: {"x": {"n": 2}, "z": {"n": 2}}})
        self.assertEqual(self.read(site, name),
                         {"x": {"n": 2}, "y": {"n": 1}, "z": {"n": 2}})

    def test_conflicting_page_loses_its_key(self):
        site = self.race(
            {MANIFEST: {"p": "0", "q": "0"}, "cases/p.html": "zero"},
            {MANIFEST: {"p": "1", "q": "1"}, "cases/p.html": "one"},
            {MANIFEST: {"p": "2", "q": "0"}, "cases/p.html": "two"})
        self.assertEqual((site / "cases/p.html").read_text(), "one")
        self.assertEqual(self.read(site, MANIFEST), {"q": "1"})


if __name__ == "__main__":
    unittest.main()
