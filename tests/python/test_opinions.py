"""Unit tests for .github/scripts/opinions/{extract_opinion,render_opinion}.py.

Runs with the Python standard library alone: if PyMuPDF is not installed, a
minimal module stub stands in for `import pymupdf` so every pure extraction and
rendering helper is still tested on PRs without a wheel install.
"""
import os
import pathlib
import sys
import tempfile
import types
import unittest
import xml.etree.ElementTree as ET
import zipfile

ROOT = pathlib.Path(__file__).resolve().parents[2]
OPINIONS_DIR = ROOT / ".github" / "scripts" / "opinions"
if str(OPINIONS_DIR) not in sys.path:
    sys.path.insert(0, str(OPINIONS_DIR))

if "pymupdf" not in sys.modules:
    try:
        import pymupdf  # noqa: F401
    except ImportError:
        stub = types.ModuleType("pymupdf")
        stub.TEXT_PRESERVE_LIGATURES = 1
        stub.TEXT_PRESERVE_WHITESPACE = 2
        sys.modules["pymupdf"] = stub

import extract_opinion as eo  # noqa: E402
import render_opinion as ro   # noqa: E402


class LigaturesTests(unittest.TestCase):
    def setUp(self):
        self.words = eo.load_words(str(OPINIONS_DIR / "fi_fl_words.json"))
        self.lig = eo.Ligatures(self.words)

    def test_known_fi_and_fl_words(self):
        self.assertEqual(self.lig.resolve("frearm", [0]), "firearm")
        self.assertEqual(self.lig.resolve("fled", [0]), "filed")
        self.assertEqual(self.lig.resolve("refect", [2]), "reflect")

    def test_unknown_word_vowel_heuristic(self):
        lig = eo.Ligatures({})
        self.assertEqual(lig.resolve("fxyz", [0]), "fixyz")
        self.assertEqual(lig.resolve("fozz", [0]), "flozz")


class CurlAndBylineTests(unittest.TestCase):
    def test_curl_quotes_and_measurements(self):
        self.assertEqual(eo.curl("``hello''"), "“hello”")
        self.assertEqual(eo.curl("`single' and Court's"), "‘single’ and Court’s")
        self.assertEqual(eo.curl("5'2'' tall"), "5'2'' tall")

    def test_classify_byline_court_and_plurality(self):
        kind, who, byline, rest = eo.classify_byline(
            "Chief Justice Roberts delivered the opinion of the Court. The statute says..."
        )
        self.assertEqual((kind, who), ("court", "roberts"))
        self.assertTrue(byline.startswith("Chief Justice Roberts"))
        self.assertEqual(rest, "The statute says...")

        kind, who, _, _ = eo.classify_byline(
            "Justice Alito announced the judgment of the Court and delivered an opinion. Body."
        )
        self.assertEqual((kind, who), ("plurality", "alito"))

    def test_classify_byline_joint_dissent_and_footnote_star(self):
        kind, who, _, rest = eo.classify_byline(
            "Justice Breyer, Justice Sotomayor, and Justice Kagan, dissenting. Today the Court..."
        )
        self.assertEqual((kind, who), ("dissenting", "breyer"))
        self.assertEqual(rest, "Today the Court...")

        kind, who, _, _ = eo.classify_byline(
            "Justice Sotomayor, with whom Justice Kagan and Justice Jackson join,* dissenting. First..."
        )
        self.assertEqual((kind, who), ("dissenting", "sotomayor"))

    def test_classify_byline_judgment_mixed_per_curiam_and_statement(self):
        self.assertEqual(
            eo.classify_byline("Justice Thomas, concurring in the judgment. Text.")[:2],
            ("judgment", "thomas"),
        )
        self.assertEqual(
            eo.classify_byline("Justice Barrett, concurring in part and dissenting in part. Text.")[:2],
            ("mixed", "barrett"),
        )
        self.assertEqual(eo.classify_byline("Per Curiam.")[:2], ("percuriam", ""))
        self.assertEqual(
            eo.classify_byline("Statement of Justice Gorsuch respecting the denial of certiorari. Text.")[:2],
            ("opinion", "gorsuch"),
        )

    def test_section_title_and_drop_prefix(self):
        self.assertEqual(
            eo.section_title("concurring", "roberts", "Chief Justice Roberts, concurring."),
            "Chief Justice Roberts, concurring",
        )
        self.assertEqual(
            eo.section_title("dissenting", "mcreynolds", "Justice McReynolds, dissenting."),
            "Justice McReynolds, dissenting",
        )
        runs = [{"t": "Chief "}, {"pb": "2"}, {"t": "Justice Roberts."}]
        dropped = eo.drop_prefix(runs, 6)
        self.assertEqual(dropped, [{"pb": "2"}, {"t": "Justice Roberts."}])


class RenderOpinionTests(unittest.TestCase):
    def _sample(self):
        doc = {
            "sections": [
                {
                    "id": "court",
                    "kind": "court",
                    "title": "Opinion of the Court",
                    "byline": "Chief Justice Roberts delivered the opinion of the Court.",
                    "blocks": [
                        {"type": "h", "runs": [{"t": "I"}]},
                        {
                            "type": "p",
                            "runs": [
                                {"t": "In "},
                                {"t": "Marbury", "i": True},
                                {"t": " <v.> Madison"},
                                {"t": "1", "fn": "1"},
                                {"t": ", the Court held."},
                            ],
                        },
                        {"type": "quote", "runs": [{"t": "It is emphatically the province."}]},
                    ],
                    "notes": [
                        {"n": "1", "paras": [[{"t": "5 U.S. (1 Cranch) 137 (1803)."}]]}
                    ],
                }
            ]
        }
        meta = {
            "docket": "25-1",
            "caption": "Alpha v. Beta",
            "decided_long": "June 1, 2026",
            "cite": "609 U. S. ___",
            "pdf_url": "https://www.supremecourt.gov/opinions/25pdf/25-1_abcd.pdf",
        }
        return doc, meta

    def test_settle_breaks_moves_mid_word_break_to_word_end(self):
        runs = [{"t": "con"}, {"pb": "4", "mid": True}, {"t": "stitution says"}]
        settled = ro.settle_breaks(runs)
        self.assertEqual(
            settled,
            [{"t": "con"}, {"t": "stitution"}, {"pb": "4"}, {"t": " says"}],
        )

    def test_body_html_and_markdown_escape_and_link_notes(self):
        doc, meta = self._sample()
        html_out = ro.body_html(doc, meta)
        self.assertIn("<em>Marbury</em>", html_out)
        self.assertIn("&lt;v.&gt;", html_out)
        self.assertNotIn("<v.>", html_out)
        self.assertIn('href="#court-n1"', html_out)
        self.assertIn('id="court-n1"', html_out)
        self.assertIn("<blockquote><p>It is emphatically the province.</p></blockquote>", html_out.replace("\n", ""))

        md_out = ro.markdown(doc, meta)
        self.assertIn("# Alpha v. Beta", md_out)
        self.assertIn("*Marbury*", md_out)
        self.assertIn("[^court-1]", md_out)

    def test_epub_produces_valid_archive_and_xhtml(self):
        doc, meta = self._sample()
        with tempfile.TemporaryDirectory() as tmp:
            out_path = os.path.join(tmp, "sample.epub")
            ro.epub(doc, meta, out_path)
            with zipfile.ZipFile(out_path, "r") as zf:
                names = set(zf.namelist())
                self.assertIn("mimetype", names)
                self.assertIn("META-INF/container.xml", names)
                self.assertEqual(zf.read("mimetype"), b"application/epub+zip")
                xhtml_files = [n for n in names if n.endswith(".xhtml")]
                self.assertTrue(xhtml_files)
                for xf in xhtml_files:
                    ET.fromstring(zf.read(xf))


if __name__ == "__main__":
    unittest.main()
