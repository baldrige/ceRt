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
                "Court of Appeal of California, Fourth Appellate District, Division One": ["calctapp4d1"],
                "Court of Appeal of California, Second Appellate District": ["calctapp2d"],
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
        self.assertIn("23-P-0905", f("massappct", "2023-P-0905"))
        self.assertEqual(f("fladistctapp", "3D23-0802")[1], "3D2023-0802")
        self.assertIn("3D2023-0880", f("fladistctapp", "3D2023-880"))
        self.assertIn("86535-8", f("washctapp", "86535-8-I"))
        self.assertIn("876 CD 2022", f("pacommwct", "876 C.D. 2022"))
        self.assertEqual(f("cal", "S275272"), ["S275272"])

    def test_tries_each_court_and_form(self):
        seen = []

        class C:
            def clusters(self, court, num):
                seen.append((court, num))
                return [cluster(9, "2025-06-03")] if court == "texapp" else []

            def on_date(self, court, date):
                raise AssertionError("not needed")
        p = self.parse("Court of Appeals of Texas, Third District", "03-23-00077-CV")
        self.assertEqual(db.look_up(C(), p)["id"], 9)
        self.assertEqual(seen, [("txctapp3", "03-23-00077-CV"), ("texapp", "03-23-00077-CV")])


class TestByDate(unittest.TestCase):
    def test_same_number(self):
        same = db.state_courts.same_number
        for cid, ours, theirs in [
                ("wash", "102940-3", "102,940-3"), ("moctapp", "WD86638", "WD 86638"),
                ("indctapp", "24A-CT-497", "24A-CT-00497"), ("minnctapp", "A25-0195", "a250195"),
                ("armfor", "25-0217", "25-0217/AR"), ("wis", "2023AP715-CR", "2023AP000715-CR"),
                ("colo", "2024SA272", "Supreme Court Case No. 24SA272"),
                ("njsuperctappdiv", "A-2156-21", "A-2156-21/A-2787-21"),
                ("nyappdiv", "2023-04872", "Index No. 654819/18, 653520/20 Appeal No. 2101-02 Case No. 2023-04872, 2023-04874")]:
            self.assertTrue(same(cid, ours, theirs, False), (ours, theirs))
        for cid, ours, theirs in [
                ("wash", "102940-3", "102,941-3"), ("indctapp", "24A-CT-497", "24A-CT-4970"),
                ("cal", "S275272", None), ("ny", "112", "2025-112")]:
            self.assertFalse(same(cid, ours, theirs, False), (ours, theirs))
        self.assertTrue(same("md", "23, September Term, 2023", "23agpc/23", True))
        self.assertFalse(same("md", "23, September Term, 2023", "23agpc/23", False))

    def test_accepts_only_our_number(self):
        class C:
            numbers = {1: "WD 11111", 2: "WD 86638"}

            def clusters(self, court, num):
                return []

            def on_date(self, court, date):
                return [{**cluster(i, date), "docket_id": i, "case_name": n} for i, n in
                        ((1, "Boles v. Smith"), (2, "Prentis E. Boles v. Union Pacific"), (3, "Other v. Other"))]

            def docket_number(self, i):
                return self.numbers[i]
        line = page("Paid petition &middot; Court of Appeals of Missouri, Western District, No. WD86638 &middot; judgment June 3, 2025")
        p = db.parse_posture("<title>Union Pacific Railroad Company v. Boles</title>" + line)
        self.assertEqual(db.look_up(C(), p)["id"], 2)
        C.numbers = {1: "WD 11111", 2: "WD 22222"}
        self.assertIsNone(db.look_up(C(), p))


class TestDenial(unittest.TestCase):
    def test_only_a_high_courts_denial(self):
        d = db.state_courts.denies_review
        nj = "ORDERED that the motion for an extension is granted; and that the motion for leave to appeal (M-849) is denied."
        self.assertTrue(d("la", "Writ application denied. Weimer, C.J., would grant and docket."))
        self.assertTrue(d("nj", nj))
        for cid, text in (("nev", "REVERSED. REMAND."), ("dc", "Per Curiam DECISION WITHOUT PUBLISHED OPINION Affirmed"),
                          ("gactapp", "The application is denied."), ("la", ""), ("la", "Writ denied. " + "x " * 1000)):
            self.assertFalse(d(cid, text), text[:40])

    def test_a_denial_gets_no_link(self):
        class C:
            def __init__(self, text): self.t = text
            def clusters(self, court, num): return [cluster(7, "2025-06-03")]
            def text(self, i): return self.t
        p = db.parse_posture(page("Paid petition &middot; Supreme Court of Louisiana, No. 2024-KP-00142 &middot; judgment June 3, 2025"))
        self.assertIsNone(db.look_up(C("Writ application denied."), p))
        self.assertEqual(db.look_up(C("We granted the writ. Affirmed."), p)["id"], 7)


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


class TestDetails(unittest.TestCase):
    def read(self, ops, court="ca3", federal=True, status="Published"):
        class C:
            def status(self, i): return status
            def opinions(self, i): return [{"id": n, **o} for n, o in enumerate(ops)]
            def opinion_text(self, i): return ops[i]["text"]
        return db.below_details.details(C(), court, federal, 1)

    def op(self, kind, by, text="", pc=False):
        return {"type": kind, "author_str": by, "per_curiam": pc, "text": text}

    def test_author_and_dissent(self):
        self.assertEqual(self.read([self.op("040dissent", "Roth", "ROTH, Circuit Judge, dissenting."),
                                    self.op("020lead", "Porter"), self.op("010combined", "")]),
                         {"s": "published", "by": "Porter", "dis": [["Roth", 0]]})
        self.assertEqual(self.read([self.op("010combined", "Hamiltondissents")], status="Unpublished"), {"s": "unpublished"})
        self.assertEqual(self.read([self.op("020lead", "Per Curiam", pc=True)], "md", False), {"by": "per curiam"})

    def test_in_part(self):
        part = lambda text: self.read([self.op("035concurrenceinpart", "Lynch", text)]).get("dis")
        self.assertEqual(part("LYNCH, Circuit Judge (Concurring In Part and Dissenting In Part)."), [["Lynch", 1]])
        self.assertIsNone(part("LYNCH, Circuit Judge, concurring in part and concurring in the judgment."))
        self.assertIsNone(self.read([self.op("040dissent", "Bumatay", "BUMATAY, dissenting from the denial of rehearing en banc:")]).get("dis"))

    def test_a_dissent_the_split_left_out(self):
        lead = self.op("020lead", "Niemeyer")
        whole = lambda text: self.read([lead, self.op("010combined", "", text)], "ca4").get("dis")
        self.assertEqual(whole("Affirmed. KING, Circuit Judge, dissenting: Slowly but surely"), [["", 0]])
        self.assertEqual(whole("affirm. 5 COLLOTON, Chief Judge, dissenting. Gillian"), [["", 0]])
        self.assertEqual(whole("EID, J., dissenting. The Association"), [["", 0]])
        self.assertEqual(whole("Rogers, Senior Circuit Judge, concurring in part and dissenting in part: On"), [["", 1]])
        self.assertEqual(whole("BUMATAY, Circuit Judge, joined by IKUTA and TUNG, Circuit Judges, dissenting: X"), [["", 0]])
        for t in ("599 F.3d 298, 324 (3d Cir. 2010) (Ambro, J., dissenting) (collecting",
                  "See id. at 73 (Tatel, J., concurring in part and dissenting in part). So",
                  "BUMATAY, Circuit Judge, joined by TUNG, Circuit Judge, dissenting from the denial of rehearing en banc: Once",
                  "as Ambro, J., dissenting. put it"):
            self.assertIsNone(whole(t), t)

    def test_names(self):
        j = db.below_details.judge
        for court, s, want in [("ca7", "Eve", "St. Eve"), ("ca1", "Gelpí", "Gelpí"), ("ca7", "Jackson-Akiwumi", "Jackson-Akiwumi"),
                               ("pa", "Dougherty, Kevin M.", "Dougherty"), ("okla", "Kane, Jett", ""), ("wash", "McCloud", "Gordon McCloud"),
                               ("va", "Mann, Whom, Powell, Millette", ""), ("ca7", "Rippledissents", ""), ("ca2", "", ""), ("ca2", None, "")]:
            self.assertEqual(j(court, s), want, s)

    def test_reread_until_split(self):
        due = lambda e: db.below_details.due(e, dt.date(2026, 12, 23), db.RETRY_DAYS)
        self.assertFalse(due({"tries": 1}))
        self.assertTrue(due({"id": 1}))
        e = {"id": 1, "about": {"s": "published"}, "looked": "2026-12-16", "looks": 1}
        self.assertTrue(due(e))
        self.assertFalse(due({**e, "looked": "2026-12-20"}))
        self.assertFalse(due({**e, "looks": 5}))
        self.assertFalse(due({**e, "about": {"s": "published", "by": "Porter"}}))
        self.assertFalse(due({**e, "about": {"s": "unpublished"}}))


class TestRun(unittest.TestCase):
    def run_site(self, answers, about=lambda *a: {}):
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
             mock.patch.object(db.below_details, "details", about), \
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

    def test_details_are_served_and_errors_are_not_recorded(self):
        def about(client, court, federal, i):
            self.assertEqual((court, federal), ("ca4", True))
            if i == 6:
                raise RuntimeError("down")
            return {"s": "published"}
        hits = {"23-767": [cluster(5, "2025-06-03")], "23-12": [cluster(6, "2025-06-03")], "23-13": []}
        rc, cache, files = self.run_site(hits, about)
        self.assertEqual(rc, 0)
        self.assertEqual(files["25-7.json"], {"25-767": [5, "a-v-b", {"s": "published"}]})
        self.assertEqual(files["26-0.json"], {"26-12": [6, "a-v-b"]})
        self.assertNotIn("about", cache["26-12"])

    def test_bad_token_keeps_what_was_found(self):
        rc, cache, _ = self.run_site({"23-13": [cluster(5, "2025-06-03")], "23-12": db.Fatal("401"), "23-767": []})
        self.assertEqual(rc, 1)
        self.assertEqual(list(cache), ["26-13"])


if __name__ == "__main__":
    unittest.main()
