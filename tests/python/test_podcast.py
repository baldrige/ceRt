import importlib.util
import json
import os
import tempfile
import unittest
import xml.etree.ElementTree as ET
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MOD_PATH = ROOT / ".github" / "scripts" / "build_podcast.py"
spec = importlib.util.spec_from_file_location("build_podcast", MOD_PATH)
bp = importlib.util.module_from_spec(spec)
spec.loader.exec_module(bp)


def sample_doc(dkt="25-170", term=2026, posted="2026-10-05", nbytes=51240885, ok=True):
    return {
        "dkt": dkt,
        "dkts": [dkt],
        "term": term,
        "posted": posted,
        "segments": [
            {"segment": 1, "advocate": "Thomas H. Dupree, Jr.", "side": "pet", "rebuttal": False, "amicus": False},
            {"segment": 2, "advocate": "Elizabeth B. Prelogar", "side": "pet", "rebuttal": False, "amicus": True},
            {"segment": 3, "advocate": "Paul D. Clement", "side": "resp", "rebuttal": False, "amicus": False},
            {"segment": 4, "advocate": "Thomas H. Dupree, Jr.", "side": "pet", "rebuttal": True, "amicus": False},
        ],
        "turns": [
            {"s": 0, "r": "j", "sp": "Roberts", "w": 12, "x": "We will hear argument first this morning in Case 25-170.", "t": 0.5},
            {"s": 1, "r": "a", "sp": "MR. DUPREE", "w": 18, "x": "Mr. Chief Justice, and may it please the Court: this case turns on text.", "t": 14.2},
            {"s": 1, "r": "j", "sp": "Kagan", "w": 11, "x": "Counsel, how does your reading square with section 2(b) -->?", "t": 420.0},
            {"s": 2, "r": "a", "sp": "GENERAL PRELOGAR", "w": 14, "x": "Thank you, Mr. Chief Justice. The United States supports petitioners.", "t": 1694.4},
            {"s": 3, "r": "a", "sp": "MR. CLEMENT", "w": 15, "x": "Mr. Chief Justice, the court of appeals got this right.", "t": 2642.0},
            {"s": 4, "r": "a", "sp": "MR. DUPREE", "w": 10, "x": "Two quick points in rebuttal, Your Honors.", "t": 4365.5},
        ],
        "align": {
            "v": "a1",
            "ok": ok,
            "model": "tiny.en",
            "matched": 0.91,
            "duration": 4620.4,
            "url": f"https://www.supremecourt.gov/media/audio/mp3files/{dkt}.mp3",
            "bytes": nbytes,
        },
    }


class TestPodcastBuilder(unittest.TestCase):
    def test_rfc2822_noon_eastern_dst_and_standard(self):
        # October 5, 2026 is EDT (-0400); December 4, 2026 is EST (-0500).
        oct_dt = bp.rfc2822_noon_et("2026-10-05")
        dec_dt = bp.rfc2822_noon_et("2026-12-04")
        self.assertIn("12:00:00 -0400", oct_dt)
        self.assertIn("12:00:00 -0500", dec_dt)

    def test_build_chapters_for_sides_amicus_and_rebuttal(self):
        doc = sample_doc()
        chs = bp.build_chapters(doc, reader_url="https://supremecourt.report/arguments/2026/25-170.html")
        self.assertEqual([c["startTime"] for c in chs], [0, 14, 1694, 2642, 4366])
        self.assertEqual(
            [c["title"] for c in chs],
            [
                "Opening",
                "Petitioner — Thomas H. Dupree, Jr.",
                "Amicus — Elizabeth B. Prelogar (for Petitioner)",
                "Respondent — Paul D. Clement",
                "Rebuttal — Thomas H. Dupree, Jr. (Petitioner)",
            ],
        )

    def test_build_vtt_has_speaker_tags_and_escapes_arrows(self):
        vtt = bp.build_vtt(sample_doc())
        self.assertTrue(vtt.startswith("WEBVTT\n\n"))
        self.assertIn("00:00:00.500 --> 00:00:14.200\n<v Chief Justice Roberts>", vtt)
        self.assertIn("<v Mr. Dupree>", vtt)
        self.assertIn("<v General Prelogar>", vtt)
        self.assertIn("<v Justice Kagan>", vtt)
        # Raw "-->" inside speech text must be neutralized so cue parser stays intact.
        self.assertNotIn("section 2(b) -->", vtt)
        self.assertIn("01:12:45.500 --> 01:17:00.400", vtt)

    def test_end_to_end_feed_chapters_vtt_and_byte_stability(self):
        with tempfile.TemporaryDirectory() as tmp:
            arg_dir = Path(tmp) / "arguments" / "2026"
            cases_dir = Path(tmp) / "cases"
            arg_dir.mkdir(parents=True)
            cases_dir.mkdir(parents=True)

            # One aligned episode with align.bytes, one aligned using cached enclosure bytes,
            # and one unaligned episode that must be skipped.
            (arg_dir / "25-170.json").write_text(json.dumps(sample_doc("25-170", 2026, "2026-10-05", 51240885)), encoding="utf-8")
            doc2 = sample_doc("25-498", 2026, "2026-10-07", None)
            doc2["align"].pop("bytes", None)
            (arg_dir / "25-498.json").write_text(json.dumps(doc2), encoding="utf-8")
            (arg_dir / "25-999.json").write_text(json.dumps(sample_doc("25-999", 2026, "2026-10-08", 12345, ok=False)), encoding="utf-8")

            (Path(tmp) / "arguments" / "podcast_enclosures.json").write_text(
                json.dumps({"https://www.supremecourt.gov/media/audio/mp3files/25-498.mp3": 42000000}),
                encoding="utf-8",
            )
            (cases_dir / "search.json").write_text(
                json.dumps({
                    "25-170": "Suncor Energy, Petitioner v. City of Boulder, Respondent",
                    "25-498": "United States v. Morales",
                }),
                encoding="utf-8",
            )
            (Path(tmp) / "arguments" / "qp_cache.json").write_text(
                json.dumps({
                    "25-170": {
                        "qp": (
                            "Background paragraph setting the scene for several hundred words "
                            "before stating the actual question. The question presented is: "
                            "Whether federal law precludes state-law claims in this setting."
                        )
                    }
                }),
                encoding="utf-8",
            )
            (Path(tmp) / "arguments" / "leans.json").write_text(
                json.dumps({
                    "2026/25-170": {
                        "p": 0.75,
                        "base": 0.70,
                        "w_pet": 2100,
                        "w_resp": 5400,
                        "q_pet": 60,
                        "q_resp": 140,
                        "justices": [
                            {"name": "Roberts", "p": 0.82, "p0": 0.69, "silent": False},
                            {"name": "Kagan", "p": 0.35, "p0": 0.60, "silent": False},
                            {"name": "Alito", "p": 0.91, "p0": 0.61, "silent": False},
                        ],
                    }
                }),
                encoding="utf-8",
            )
            # HTML fallback test for 25-498 (no entry in leans.json)
            (arg_dir / "25-498.html").write_text(
                "<div class='big'>13<small>%</small></div>"
                "<span class='lb base'>usual 70%</span>"
                "<div class='leg'><span><span class='p'>To the petitioner</span> · 6,005 words, 155 turns</span>"
                "<span>46 turns, 1,877 words · <span class='r'>to the respondent</span></span></div>"
                "<tr data-j='Roberts'><td class='nm'>Roberts, C.J.</td><td></td><td class='n'>7%<span class='dl'>-62</span></td></tr>"
                "<tr data-j='Jackson'><td class='nm'>Jackson</td><td></td><td class='n'>55%<span class='dl'>-6</span></td></tr>",
                encoding="utf-8",
            )

            res1 = bp.build_podcast(tmp, cover_src=str(ROOT / "podcast-cover.png"), fetch_sizes=False)
            self.assertEqual(res1["episodes"], 2)
            self.assertEqual(res1["written_chapters"], 2)
            self.assertEqual(res1["written_vtt"], 2)
            self.assertTrue(res1["feed_written"])

            feed_path = Path(tmp) / "arguments" / "podcast.xml"
            self.assertTrue(feed_path.exists())
            self.assertTrue((Path(tmp) / "arguments" / "podcast-cover.png").exists())

            xml_bytes_1 = feed_path.read_bytes()
            root = ET.fromstring(xml_bytes_1)
            ns = {
                "itunes": "http://www.itunes.com/dtds/podcast-1.0.dtd",
                "podcast": "https://podcastindex.org/namespace/1.0",
                "psc": "http://podlove.org/simple-chapters",
                "atom": "http://www.w3.org/2005/Atom",
            }
            items = root.findall("./channel/item")
            self.assertEqual(len(items), 2)
            self.assertEqual(
                root.findtext("./channel/itunes:owner/itunes:email", namespaces=ns),
                "tbbennett@smu.edu",
            )
            # Newest argument date first (2026-10-07 before 2026-10-05)
            self.assertEqual(items[0].findtext("title"), "United States v. Morales (No. 25-498)")
            self.assertEqual(items[1].findtext("title"), "Suncor Energy v. City of Boulder (No. 25-170)")

            enc0 = items[0].find("enclosure")
            self.assertEqual(enc0.attrib["length"], "42000000")
            self.assertEqual(enc0.attrib["type"], "audio/mpeg")

            # Chapters (all 3 mechanisms: Podcasting 2.0 JSON, Podlove XML, and show-note timestamps)
            ch_tag = items[1].find("podcast:chapters", ns)
            self.assertEqual(ch_tag.attrib["url"], "https://supremecourt.report/arguments/2026/25-170.chapters.json")
            tx_tag = items[1].find("podcast:transcript", ns)
            self.assertEqual(tx_tag.attrib["url"], "https://supremecourt.report/arguments/2026/25-170.vtt")
            psc_chs = items[1].findall("psc:chapters/psc:chapter", ns)
            self.assertEqual(len(psc_chs), 5)
            desc = items[1].findtext("description")
            self.assertIn("28:14 — Amicus — Elizabeth B. Prelogar (for Petitioner)", desc)
            self.assertIn(
                "Question presented: Whether federal law precludes state-law claims in this setting.",
                desc,
            )
            self.assertNotIn("Background paragraph", desc)
            self.assertIn("Bench lean: 75% chance petitioner prevails (usual rate: 70%; 2\u20131 bench split).", desc)
            self.assertIn("Questioning split: 2,100 words (60 turns) to petitioner vs. 5,400 words (140 turns) to respondent.", desc)
            self.assertIn("Leaning petitioner: Alito (91%), Roberts (82%).", desc)
            self.assertIn("Leaning respondent: Kagan (35%).", desc)

            # HTML fallback lean stats on 25-498
            desc0 = items[0].findtext("description")
            self.assertIn("Bench lean: 13% chance petitioner prevails (usual rate: 70%; 1\u20131 bench split).", desc0)
            self.assertIn("6,005 words (155 turns) to petitioner vs. 1,877 words (46 turns) to respondent.", desc0)
            self.assertIn("Leaning petitioner: Jackson (55%).", desc0)
            self.assertIn("Leaning respondent: Roberts (7%).", desc0)

            # Podcasting 2.0 JSON chapters file validates
            ch_json = json.loads((arg_dir / "25-170.chapters.json").read_text(encoding="utf-8"))
            self.assertEqual(ch_json["version"], "1.2.0")
            self.assertEqual(len(ch_json["chapters"]), 5)

            # Byte-stability: re-running with unchanged inputs rewrites nothing
            res2 = bp.build_podcast(tmp, cover_src=str(ROOT / "podcast-cover.png"), fetch_sizes=False)
            self.assertEqual(res2["written_chapters"], 0)
            self.assertEqual(res2["written_vtt"], 0)
            self.assertFalse(res2["feed_written"])
            self.assertEqual(feed_path.read_bytes(), xml_bytes_1)

    def test_extract_qp_line_handles_preamble_and_never_truncates(self):
        # Long operative question over 500 chars must remain intact (no ellipsis cutoff).
        long_q = (
            "Whether a plaintiff who alleges that a federal agency exceeded its statutory "
            "authority under 42 U.S.C. \u00a7 7401 et seq. by promulgating a nationwide rule "
            "affecting New Orleans Pub. Serv., Inc. v. Council of City of New Orleans, 491 U.S. "
            "350 (1989), may bring a pre-enforcement facial challenge in district court under the "
            "Administrative Procedure Act, 5 U.S.C. \u00a7 706, rather than waiting for an "
            "enforcement action in the court of appeals where the agency asserts exclusive "
            "jurisdiction over all petitions for review of nationally applicable regulations."
        )
        self.assertGreater(len(long_q), 500)
        raw = "For decades, agencies have regulated emissions across the country. The question presented is:\n" + long_q
        out = bp.extract_qp_line({"qp": raw})
        self.assertEqual(out, long_q)
        self.assertFalse(out.endswith("\u2026"))

        # Colon-introduced "In ..." question
        q_in = bp.extract_qp_line({
            "qp": (
                "The Natural Gas Act says nothing about compensation. "
                "The question presented is:\n"
                "In private condemnations under the Natural Gas Act, should just compensation "
                "be determined by reference to state law?"
            )
        })
        self.assertEqual(
            q_in,
            "In private condemnations under the Natural Gas Act, should just compensation be determined by reference to state law?",
        )

        # Colon-introduced "whether" after an earlier background "whether"
        q_colon_w = bp.extract_qp_line({
            "qp": (
                "The question presented here will determine whether the Act advances policy:\n"
                "whether a plaintiff must prove trafficking in confiscated property."
            )
        })
        self.assertEqual(q_colon_w, "Whether a plaintiff must prove trafficking in confiscated property.")

        # Standalone interrogative ("Did the Fourth Circuit err...?")
        q_did = bp.extract_qp_line({
            "qp": (
                "1. This Court has addressed secondary liability in Grokster. "
                "Did the Fourth Circuit err in holding that mere knowledge suffices for liability?"
            )
        })
        self.assertEqual(q_did, "Did the Fourth Circuit err in holding that mere knowledge suffices for liability?")

        # "presents the following questions:" marker with leading italic grant banner
        q_foll = bp.extract_qp_line({
            "qp": (
                "*Granted limited to the following question: clipped.*\n"
                "Long background about whether a strike was pretextual. "
                "This petition presents the following questions:\n"
                "1. Does clearly established federal law require reversal of a state court decision?"
            )
        })
        self.assertEqual(q_foll, "Does clearly established federal law require reversal of a state court decision?")


if __name__ == "__main__":
    unittest.main()
