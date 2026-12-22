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
                     "Paid petition &middot; Superior Court of Washington, King County, No. 23-1-04062-3 &middot; judgment June 3, 2025",
                     CA4.replace("Court of Appeals for the Fourth Circuit", "District Court for the Middle District of Florida")):
            self.assertIsNone(db.parse_posture(page(line)), line)
        self.assertIsNone(db.parse_posture("<html></html>"))


class TestState(unittest.TestCase):
    def parse(self, court, no):
        return db.parse_posture(page(f"Paid petition &middot; {court}, No. {no} &middot; judgment June 3, 2025"))

    def test_courts(self):
        for court, ids in {
                "Supreme Court of Ohio": ["ohio"],
                "Supreme Court of Pennsylvania, Middle District": ["pa"],
                "Court of Appeals of New York": ["ny"],
                "Appellate Division, Supreme Court of New York, First Judicial Department": ["nyappdiv"],
                "Supreme Court of New York, First Judicial Department": ["nyappdiv"],
                "Court of Appeal of California, Fourth Appellate District, Division One": ["calctapp"],
                "District Court of Appeal of Florida, Third District": ["fladistctapp"],
                "Intermediate Court of Appeals of Hawaii": ["hawapp"],
                "Court of Appeals of Texas, Third District": ["txctapp3", "texapp"],
                "Court of Criminal Appeals of Texas": ["texcrimapp"],
                "Superior Court of New Jersey, Appellate Division": ["njsuperctappdiv"],
                "United States Court of Appeals for the Armed Forces": ["armfor"]}.items():
            p = self.parse(court, "24-0001")
            self.assertEqual((p["ids"], p["court"]), (ids, ids[0]), court)
        for court in ("Supreme Court of New York, Kings County", "Superior Court of New Jersey, Law Division",
                      "Circuit Court of Maryland, Montgomery County", "Court of Common Pleas of Pennsylvania"):
            self.assertIsNone(self.parse(court, "24-0001"), court)

    def test_numbers(self):
        n = lambda court, no: self.parse(court, no)["nums"]
        self.assertEqual(n("Court of Appeals of Kansas", "127,283"), ["127,283"])
        self.assertEqual(n("Supreme Court of Oklahoma", "122,332, 122,373"), ["122,332", "122,373"])
        self.assertEqual(n("Supreme Court of Delaware", "331, 2025"), ["331, 2025"])
        self.assertEqual(n("Supreme Court of Maryland", "2, September Term, 2023"), ["2, September Term, 2023"])

    def test_forms(self):
        f = db.state_courts.number_forms
        self.assertEqual(f("md", "2, September Term, 2023")[0], "2/23")
        self.assertIn("1656/23", f("mdctspecapp", "1656-2023-Term"))
        self.assertIn("127283", f("kanctapp", "127,283"))
        self.assertIn("24SA272", f("colo", "2024SA272"))
        self.assertIn("2023-P-1075", f("massappct", "23-P-1075"))
        self.assertIn("3D23-0880", f("fladistctapp", "3D2023-880"))
        self.assertIn("86535-8", f("washctapp", "86535-8-I"))
        self.assertIn("876 CD 2022", f("pacommwct", "876 C.D. 2022"))
        self.assertEqual(f("cal", "S275272"), ["S275272"])

    def test_tries_each_court_and_form(self):
        seen = []

        class C:
            def clusters(self, court, num):
                seen.append((court, num))
                return [cluster(9, "2025-06-03")] if court == "texapp" else []
        p = self.parse("Court of Appeals of Texas, Third District", "03-23-00077-CV")
        self.assertEqual(db.look_up(C(), p)["id"], 9)
        self.assertEqual(seen, [("txctapp3", "03-23-00077-CV"), ("texapp", "03-23-00077-CV")])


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
