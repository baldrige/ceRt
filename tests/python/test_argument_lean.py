import importlib.util
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MOD_PATH = ROOT / ".github" / "scripts" / "argument_lean" / "score_site.py"
spec = importlib.util.spec_from_file_location("score_site", MOD_PATH)
ss = importlib.util.module_from_spec(spec)
spec.loader.exec_module(ss)


class TestArgumentLeanScorer(unittest.TestCase):
    def test_advocate_surnames_and_anonymization(self):
        segs = [
            {"segment": 1, "advocate": "Thomas H. Dupree, Jr.", "side": "pet", "amicus": False},
            {"segment": 2, "advocate": "Elizabeth B. Prelogar", "side": "resp", "amicus": True},
        ]
        surnames = ss.advocate_surnames(segs)
        self.assertEqual(surnames, ["Prelogar", "Dupree"])
        out = ss.anonymize_text("Mr. Dupree, how do you answer General Prelogar's point?", surnames)
        self.assertEqual(out, "Counsel, how do you answer Counsel's point?")

    def test_expected_score_from_probs(self):
        probs = {
            "much_harder_on_pet": 0.0,
            "harder_on_pet": 0.1,
            "balanced_or_unclear": 0.2,
            "harder_on_resp": 0.5,
            "much_harder_on_resp": 0.2,
        }
        # -1*0.1 + 1*0.5 + 2*0.2 = +0.8
        self.assertAlmostEqual(ss.expected_score_from_probs(probs), 0.8, places=4)
        self.assertEqual(ss.expected_score_from_probs(None, "much_harder_on_pet"), -2.0)

    def test_build_justice_prompts_compact_and_missing_side(self):
        doc = {
            "segments": [
                {"segment": 1, "advocate": "Paul D. Clement", "side": "pet", "amicus": False},
                {"segment": 2, "advocate": "Sarah M. Harris", "side": "pet", "amicus": True},
                {"segment": 3, "advocate": "Neal K. Katyal", "side": "resp", "amicus": False},
            ],
            "turns": [
                {"s": 1, "r": "j", "sp": "Kagan", "w": 20, "x": "Mr. Clement, I have real trouble with your reading of the text here."},
                {"s": 2, "r": "j", "sp": "Kagan", "w": 18, "x": "Amicus question that should be excluded from party-only prompts."},
                {"s": 3, "r": "j", "sp": "Kagan", "w": 19, "x": "Mr. Katyal, would you agree that the statute reads naturally your way?"},
                {"s": 1, "r": "j", "sp": "Thomas", "w": 3, "x": "Thank you."},
            ],
        }
        prompts = ss.build_justice_prompts(doc)
        self.assertEqual(list(prompts.keys()), ["Kagan"])
        self.assertIn("QUESTIONS TO PETITIONER'S COUNSEL:", prompts["Kagan"])
        self.assertIn("QUESTIONS TO RESPONDENT'S COUNSEL:", prompts["Kagan"])
        self.assertNotIn("Clement", prompts["Kagan"])
        self.assertNotIn("Katyal", prompts["Kagan"])
        self.assertNotIn("Amicus question", prompts["Kagan"])

        # Deterministic hash
        self.assertEqual(ss.argument_input_hash(prompts), ss.argument_input_hash(dict(prompts)))

        # Missing respondent side yields empty dict
        doc_incomplete = {
            "segments": [{"segment": 1, "advocate": "Paul D. Clement", "side": "pet", "amicus": False}],
            "turns": doc["turns"],
        }
        self.assertEqual(ss.build_justice_prompts(doc_incomplete), {})

    def test_trim_turns_keeps_head_and_tail(self):
        lines = [f"Turn {i} " + "word " * 40 for i in range(60)]
        trimmed = ss.trim_turns(lines, max_words=200)
        self.assertIn("Turn 0", trimmed)
        self.assertIn("- [...]", trimmed)
        self.assertIn("Turn 59", trimmed)


if __name__ == "__main__":
    unittest.main()
