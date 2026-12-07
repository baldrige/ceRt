"""Keep arguments/lean_scores.json current: one anonymized Jev questioning-stance
score per speaking Justice for every parsed argument on the site.

Incremental and never fatal:
  * Only arguments whose anonymized Justice prompts changed (or whose model /
    rubric version changed) trigger Jev API calls.
  * Without TYPESAFE_API_KEY (or ~/.typesafe_key), logs a short note and exits 0
    so site renders gracefully fall back to the Option A statistical model.
  * Pure prompt-building and scoring helpers live at module top level so unit
    tests can import them without pydantic_ai installed.

Usage:
    python .github/scripts/argument_lean/score_site.py --site site [--max-new 200]
"""
import argparse
import asyncio
import datetime as dt
import glob
import hashlib
import json
import os
import re
from pathlib import Path

os.environ.setdefault("PYDANTIC_AI_NO_BANNER", "1")

# Pinned model version (same rationale as subject_area/classify.py: an unpinned
# alias shifts distributions without notice).
DEFAULT_MODEL = "typesafe:jev-1.13.0"
MIN_JUSTICE_WORDS = 15
MAX_WORDS_PER_SIDE = 1200

SCORE_WEIGHTS = {
    "much_harder_on_pet": -2.0,
    "harder_on_pet": -1.0,
    "balanced_or_unclear": 0.0,
    "harder_on_resp": 1.0,
    "much_harder_on_resp": 2.0,
}

_SUFFIX_STOP = {"JR", "SR", "II", "III", "IV", "ESQ"}
_SPACE_RE = re.compile(r"\s+")


def api_key() -> str | None:
    key = os.getenv("TYPESAFE_API_KEY")
    for name in (".typesafe_key", ".typesafe_key.txt"):
        p = Path.home() / name
        if not key and p.exists():
            key = p.read_text(encoding="utf-8-sig").strip()
    return key or None


def advocate_surnames(segments: list[dict]) -> list[str]:
    names = set()
    for seg in segments or []:
        adv = str(seg.get("advocate") or "").strip()
        if not adv:
            continue
        parts = [
            p.strip(".,")
            for p in adv.split()
            if p.strip(".,").upper() not in _SUFFIX_STOP
        ]
        if parts and len(parts[-1]) >= 3:
            names.add(parts[-1])
    return sorted(names, key=len, reverse=True)


def anonymize_text(text: str, surnames: list[str]) -> str:
    s = _SPACE_RE.sub(" ", str(text or "")).strip()
    for nm in surnames:
        s = re.sub(
            rf"\b(?:Mr\.|Ms\.|Mrs\.|Miss|General)\s+{re.escape(nm)}\b",
            "Counsel",
            s,
            flags=re.IGNORECASE,
        )
    return s


def trim_turns(lines: list[str], max_words: int = MAX_WORDS_PER_SIDE) -> str:
    if not lines:
        return "(no questions asked to this side)"
    total = sum(len(l.split()) for l in lines)
    if total <= max_words:
        return "\n".join(f"- {l}" for l in lines)
    half = max_words // 2
    head, hw = [], 0
    for l in lines:
        w = len(l.split())
        if hw + w > half and head:
            break
        head.append(l)
        hw += w
    tail, tw = [], 0
    for l in reversed(lines[len(head):]):
        w = len(l.split())
        if tw + w > half and tail:
            break
        tail.append(l)
        tw += w
    tail.reverse()
    out = [f"- {l}" for l in head]
    if len(head) + len(tail) < len(lines):
        out.append("- [...]")
    out.extend(f"- {l}" for l in tail)
    return "\n".join(out)


def build_justice_prompts(doc: dict) -> dict[str, str]:
    """Build anonymized {justice -> prompt} map from one argument JSON doc.

    Accepts both gh-pages compact shape (turns[].r=='j', .sp, .s, .x) and
    parse_transcript() shape (turns[].role=='justice', .speaker, .segment, .text).
    Returns {} if the argument does not have both petitioner and respondent
    party segments.
    """
    segs_raw = doc.get("segments") or []
    segs = {}
    has_pet = False
    has_resp = False
    for s in segs_raw:
        if not isinstance(s, dict) or "segment" not in s:
            continue
        sid = int(s["segment"])
        amicus = bool(s.get("amicus"))
        side = s.get("side")
        segs[sid] = {"side": side, "amicus": amicus}
        if not amicus and side == "pet":
            has_pet = True
        elif not amicus and side == "resp":
            has_resp = True
    if not (has_pet and has_resp):
        return {}

    surnames = advocate_surnames(segs_raw)
    by_j: dict[str, dict[str, list[str]]] = {}
    for t in doc.get("turns") or []:
        if not isinstance(t, dict):
            continue
        is_j = t.get("r") == "j" or t.get("role") == "justice"
        if not is_j:
            continue
        sp = str(t.get("sp") or t.get("speaker") or "").strip()
        sid = int(t.get("s") if "s" in t else (t.get("segment") or 0))
        seg = segs.get(sid)
        if not sp or not seg or seg["amicus"] or seg["side"] not in ("pet", "resp"):
            continue
        txt = anonymize_text(t.get("x") if "x" in t else t.get("text", ""), surnames)
        if not txt:
            continue
        by_j.setdefault(sp, {"pet": [], "resp": []})[seg["side"]].append(txt)

    prompts = {}
    for j in sorted(by_j):
        sides = by_j[j]
        w_tot = sum(len(x.split()) for x in sides["pet"] + sides["resp"])
        if w_tot < MIN_JUSTICE_WORDS:
            continue
        prompts[j] = (
            "Compare how this Supreme Court Justice questioned petitioner's counsel versus "
            "respondent's counsel during oral argument.\n\n"
            "QUESTIONS TO PETITIONER'S COUNSEL:\n"
            f"{trim_turns(sides['pet'])}\n\n"
            "QUESTIONS TO RESPONDENT'S COUNSEL:\n"
            f"{trim_turns(sides['resp'])}"
        )
    return prompts


def argument_input_hash(prompts: dict[str, str]) -> str:
    blob = json.dumps(prompts, sort_keys=True, ensure_ascii=False).encode("utf-8")
    return hashlib.sha256(blob).hexdigest()[:16]


def expected_score_from_probs(probs: dict | None, fallback_label: str | None = None) -> float:
    """Expected value on [-2, +2] (+2 = much harder on respondent = favors pet)."""
    if isinstance(probs, dict) and probs:
        total = 0.0
        for k, w in SCORE_WEIGHTS.items():
            total += w * float(probs.get(k) or 0.0)
        return round(total, 4)
    return round(float(SCORE_WEIGHTS.get(fallback_label or "", 0.0)), 4)


def load_json_safe(p: Path) -> dict:
    try:
        data = json.loads(p.read_text(encoding="utf-8"))
        return data if isinstance(data, dict) else {}
    except (OSError, ValueError):
        return {}


def write_if_changed(p: Path, payload: dict) -> bool:
    p.parent.mkdir(parents=True, exist_ok=True)
    text = json.dumps(payload, ensure_ascii=False, indent=2, sort_keys=True) + "\n"
    new_b = text.encode("utf-8")
    if p.exists():
        try:
            if p.read_bytes() == new_b:
                return False
        except OSError:
            pass
    p.write_bytes(new_b)
    return True


async def score_prompts_jev(
    flat_tasks: dict[str, str],
    model: str = DEFAULT_MODEL,
    concurrency: int = 14,
) -> dict[str, dict]:
    from pydantic_ai import Agent
    from schema import JusticeStance

    agent = Agent(model, output_type=JusticeStance)
    sem = asyncio.Semaphore(concurrency)
    results: dict[str, dict] = {}
    failures = 0

    async def one(task_id: str, prompt: str):
        nonlocal failures
        async with sem:
            try:
                res = await agent.run(prompt)
                label = res.output.harder_on.value
                pd = dict(res.response.provider_details or {})
                conf = pd.get("confidence")
                if isinstance(conf, dict):
                    conf = conf.get("harder_on")
                probs = pd.get("probabilities")
                if isinstance(probs, dict) and "harder_on" in probs and isinstance(probs["harder_on"], dict):
                    probs = probs["harder_on"]
                results[task_id] = {
                    "score": expected_score_from_probs(probs, label),
                    "label": label,
                    "confidence": round(float(conf), 3) if conf is not None else None,
                }
            except Exception as e:
                failures += 1
                results[task_id] = {"error": repr(e)[:300]}

    await asyncio.gather(*(one(k, v) for k, v in flat_tasks.items()))
    if failures:
        print(f"argument_lean: {failures} of {len(flat_tasks)} Justice call(s) failed")
    return results


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--site", default="site")
    ap.add_argument("--model", default=DEFAULT_MODEL)
    ap.add_argument("--max-new", type=int, default=200,
                    help="Max arguments to score in one run (newest first).")
    ap.add_argument("--concurrency", type=int, default=14)
    ap.add_argument("--dry-run", action="store_true")
    args = ap.parse_args()

    site = Path(args.site)
    arg_dir = site / "arguments"
    out_path = arg_dir / "lean_scores.json"
    prev = load_json_safe(out_path)
    prev_meta = prev.pop("_meta", {})

    # Import schema DEFS (requires pydantic_ai only if actually calling Jev;
    # compute hash directly from schema.py so --dry-run works anywhere).
    schema_path = Path(__file__).parent / "schema.py"
    defs = hashlib.sha256(schema_path.read_bytes().replace(b"\r\n", b"\n")).hexdigest()[:12]
    by = f"{args.model}|{defs}"

    # Scan parsed argument JSONs newest first (skip *.chapters.json).
    arg_files = []
    for p in glob.glob(str(arg_dir / "[0-9][0-9][0-9][0-9]" / "*.json")):
        if p.endswith(".chapters.json"):
            continue
        pp = Path(p)
        key = f"{pp.parent.name}/{pp.stem}"
        arg_files.append((key, pp))
    arg_files.sort(key=lambda x: x[0], reverse=True)

    out = dict(prev)
    todo: list[tuple[str, str, dict[str, str]]] = []
    for key, pp in arg_files:
        doc = load_json_safe(pp)
        prompts = build_justice_prompts(doc)
        if not prompts:
            continue
        h = argument_input_hash(prompts)
        old = prev.get(key)
        if isinstance(old, dict) and old.get("hash") == h and old.get("by") == by and old.get("justices"):
            out[key] = old
            continue
        todo.append((key, h, prompts))

    todo = todo[: args.max_new]
    print(f"argument_lean: {len(out)} cached, {len(todo)} argument(s) to score (by={by})")
    if args.dry_run or not todo:
        return

    key_val = api_key()
    if not key_val:
        print("argument_lean: no TYPESAFE_API_KEY; keeping existing arguments/lean_scores.json")
        return
    os.environ.setdefault("TYPESAFE_API_KEY", key_val)

    flat: dict[str, str] = {}
    meta_by_key: dict[str, tuple[str, list[str]]] = {}
    for key, h, prompts in todo:
        meta_by_key[key] = (h, list(prompts.keys()))
        for j, pr in prompts.items():
            flat[f"{key}|{j}"] = pr

    scored = asyncio.run(score_prompts_jev(flat, model=args.model, concurrency=args.concurrency))

    n_saved = 0
    for key, (h, justices) in meta_by_key.items():
        j_map = {}
        ok = True
        for j in justices:
            rec = scored.get(f"{key}|{j}")
            if not rec or "error" in rec:
                ok = False
                break
            j_map[j] = rec
        if ok and j_map:
            out[key] = {"hash": h, "by": by, "justices": j_map}
            n_saved += 1

    if n_saved > 0 or not out_path.exists():
        payload = {"_meta": {"model": args.model, "defs": defs, "updated": dt.date.today().isoformat()}}
        for k in sorted(out):
            payload[k] = out[k]
        write_if_changed(out_path, payload)
    print(f"argument_lean: scored {n_saved} of {len(todo)} argument(s) -> {out_path}")


if __name__ == "__main__":
    main()
