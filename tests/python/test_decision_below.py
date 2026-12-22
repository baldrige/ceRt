import contextlib
import datetime as dt
import importlib.util
import io
import json
import os
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
spec = importlib.util.spec_from_file_location("decision_below", ROOT / ".github" / "scripts" / "decision_below.py")
db = importlib.util.module_from_spec(spec)
spec.loader.exec_module(db)


def page(line):
    return f"<html><p class='posture'>{line}</p><hr class='brule'></html>"


CA4 = ("Paid petition &middot; United States Court of Appeals for the Fourth Circuit, "
       "No. 23-2235 &middot; judgment June 3, 2025")


def cluster(i, date, status="Published", slug="a-v-b"):
    return {"id": i, "date_filed": date, "precedential_status": status, "absolute_url": f"/opinion/{i}/{slug}/"}


class TestParse(unittest.TestCase):
    def test_circuit_petition(self):
        self.assertEqual(db.parse_posture(page(CA4)), {"court": "ca4", "nums": ["23-2235"], "date": "2025-06-03"})

    def test_consolidated_and_federal_circuit(self):
        p = db.parse_posture(page(CA4.replace("23-2235", "22-55988, 22-56036").replace("Fourth", "Ninth")))
        self.assertEqual((p["court"], p["nums"]), ("ca9", ["22-55988", "22-56036"]))
        p = db.parse_posture(page(CA4.replace("23-2235", "2024-1407").replace("Fourth", "Federal")))
        self.assertEqual((p["court"], p["nums"]), ("cafc", ["2024-1407"]))
        self.assertEqual(db.number_forms("2024-1407"), ["24-1407", "2024-1407"])

    def test_not_looked_up(self):
        for line in (CA4.replace("Paid", "IFP"),
                     CA4.split(" &middot; judgment")[0],   # before judgment
                     "Paid petition &middot; Supreme Court of Ohio, No. 2024-0001 &middot; judgment June 3, 2025",
                     CA4.replace("the Fourth Circuit", "the Armed Forces")):
            self.assertIsNone(db.parse_posture(page(line)), line)
        self.assertIsNone(db.parse_posture("<html></html>"))


class TestChoose(unittest.TestCase):
    def test_takes_the_judgment_date_not_another_decision(self):
        got = db.choose([cluster(1, "2024-10-23"), cluster(2, "2025-06-03")], "2025-06-03")
        self.assertEqual(got, {"id": 2, "slug": "a-v-b", "filed": "2025-06-03"})
        self.assertIsNone(db.choose([cluster(1, "2024-10-23")], "2025-06-03"))

    def test_same_day_prefers_the_published(self):
        got = db.choose([cluster(1, "2025-06-03", "Unpublished"), cluster(2, "2025-06-03")], "2025-06-03")
        self.assertEqual(got["id"], 2)

    def test_malformed_rows_are_skipped(self):
        self.assertIsNone(db.choose([{"date_filed": None}, {**cluster(1, "2025-06-03"), "absolute_url": ""}], "2025-06-03"))


class TestDue(unittest.TestCase):
    def test_schedule(self):
        d = dt.date(2026, 12, 22)
        miss = {"key": "k", "tried": "2026-12-15", "tries": 1}
        self.assertTrue(db.due(None, "k", d))
        self.assertFalse(db.due({"key": "k", "id": 1}, "k", d))
        self.assertTrue(db.due({"key": "k", "id": 1}, "k2", d))
        self.assertTrue(db.due(miss, "k", d))
        self.assertFalse(db.due({**miss, "tries": 2}, "k", d))
        self.assertFalse(db.due({**miss, "tried": "2020-01-01", "tries": 5}, "k", d))


class TestRun(unittest.TestCase):
    def run_site(self, answers):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        cases = Path(tmp.name) / "cases"
        cases.mkdir()
        for d in ("25-767", "26-12", "26-13", "24-9", "25-5001"):
            (cases / f"{d}.html").write_text(page(CA4.replace("23-2235", "23-" + d.split("-")[1])), encoding="utf-8")

        def clusters(client, court, num):
            got = answers[num]
            if isinstance(got, Exception):
                raise got
            return got

        with mock.patch.object(db.Client, "clusters", clusters), \
             mock.patch.dict(os.environ, {"COURTLISTENER_TOKEN": "t"}), \
             contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()):
            rc = db.main(["--site", tmp.name])
        read = lambda p: json.loads((cases / p).read_text(encoding="utf-8"))
        return rc, read("below.json"), {f.name: read(f"below/{f.name}") for f in (cases / "below").iterdir()}

    def test_hit_miss_and_error(self):
        rc, cache, files = self.run_site({"23-767": [cluster(5, "2025-06-03")], "23-12": [], "23-13": RuntimeError("down")})
        self.assertEqual(rc, 0)
        self.assertEqual(files, {"25-7.json": {"25-767": [5, "a-v-b"]}})
        self.assertEqual(cache["26-12"]["tries"], 1)
        self.assertNotIn("26-13", cache)   # an error is not a miss

    def test_bad_token_keeps_what_was_found(self):
        rc, cache, _ = self.run_site({"23-13": [cluster(5, "2025-06-03")], "23-12": db.Fatal("401"), "23-767": []})
        self.assertEqual(rc, 1)
        self.assertEqual(list(cache), ["26-13"])


if __name__ == "__main__":
    unittest.main()
