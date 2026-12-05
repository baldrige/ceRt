"""Build the Supreme Court Report Oral Arguments podcast feed, chapters, and
synchronized WebVTT transcripts from aligned argument JSONs.

    python .github/scripts/build_podcast.py SITE_DIR [--cover podcast-cover.png]
                                                     [--max-episodes 100]
                                                     [--max-head 120]
                                                     [--no-fetch]

Reads aligned transcripts under SITE_DIR/arguments/<yyyy>/<dkt>.json (written by
R/argument_transcript.R and timed by .github/scripts/align_arguments.py) and
emits, all byte-stable when inputs are unchanged:

  * SITE_DIR/arguments/<yyyy>/<dkt>.chapters.json  Podcasting 2.0 JSON chapters
  * SITE_DIR/arguments/<yyyy>/<dkt>.vtt            Synchronized WebVTT transcript
  * SITE_DIR/arguments/podcast.xml                 RSS 2.0 + iTunes + Podcasting 2.0
                                                   + Podlove Simple Chapters feed
  * SITE_DIR/arguments/podcast_enclosures.json     Cached MP3 Content-Length map

Zero third-party dependencies (Python 3 stdlib only), so align-arguments.yml's
publish job can refresh the podcast feed within an hour of a new argument
without installing R.
"""
import argparse
import datetime
import email.utils
import glob
import json
import os
import re
import shutil
import time
import urllib.request
import xml.etree.ElementTree as ET
from xml.sax.saxutils import escape as xml_escape

SITE_URL = "https://supremecourt.report"
UA = "Mozilla/5.0 (ceRt SCOTUS research; +https://supremecourt.report)"
ENCLOSURES_FILE = "podcast_enclosures.json"
FEED_FILE = "podcast.xml"
COVER_FILE = "podcast-cover.png"

_CTRL_RE = re.compile(r"[\x00-\x08\x0b\x0c\x0e-\x1f]")
_SPACE_RE = re.compile(r"\s+")


def clean_xml(text):
    if text is None:
        return ""
    return _CTRL_RE.sub("", str(text))


def esc(text):
    return xml_escape(clean_xml(text), {'"': "&quot;", "'": "&apos;"})


def _is_us_eastern_dst(d):
    """True when date `d` (at noon) falls in US Eastern Daylight Time (UTC-4)."""
    # 2nd Sunday in March through 1st Sunday in November (post-2007 US rule).
    y = d.year
    mar1 = datetime.date(y, 3, 1)
    # weekday(): Monday=0 .. Sunday=6
    days_to_sun_mar = (6 - mar1.weekday()) % 7
    dst_start = mar1 + datetime.timedelta(days=days_to_sun_mar + 7)
    nov1 = datetime.date(y, 11, 1)
    days_to_sun_nov = (6 - nov1.weekday()) % 7
    dst_end = nov1 + datetime.timedelta(days=days_to_sun_nov)
    return dst_start <= d < dst_end


def rfc2822_noon_et(iso_date):
    """RFC 2822 pubDate pinned to 12:00:00 America/New_York for byte stability."""
    d = datetime.date.fromisoformat(str(iso_date)[:10])
    offset_hours = -4 if _is_us_eastern_dst(d) else -5
    tz = datetime.timezone(datetime.timedelta(hours=offset_hours))
    dt = datetime.datetime(d.year, d.month, d.day, 12, 0, 0, tzinfo=tz)
    return email.utils.format_datetime(dt)


def format_speaker(turn):
    """Readable speaker name matching arguments/reader.js."""
    role = turn.get("r")
    sp = str(turn.get("sp") or "").strip()
    if role == "j":
        return "Chief Justice Roberts" if sp == "Roberts" else f"Justice {sp}"
    sp = re.sub(r"^GENERAL\s+", "General ", sp)
    sp = re.sub(
        r"^(MR|MS|MRS|MISS)\.\s+",
        lambda m: m.group(1)[0] + m.group(1)[1:].lower() + ". ",
        sp,
    )
    sp = re.sub(
        r"([A-Z])([A-Z'-]+)$",
        lambda m: m.group(1) + m.group(2).lower(),
        sp,
    )
    return sp


def fmt_mmss(seconds):
    s = max(0, int(round(seconds)))
    h, rem = divmod(s, 3600)
    m, sec = divmod(rem, 60)
    if h:
        return f"{h}:{m:02d}:{sec:02d}"
    return f"{m}:{sec:02d}"


def fmt_psc_time(seconds):
    s = max(0, int(round(seconds)))
    h, rem = divmod(s, 3600)
    m, sec = divmod(rem, 60)
    return f"{h:02d}:{m:02d}:{sec:02d}.000"


def fmt_vtt_time(seconds):
    ms_total = max(0, int(round(float(seconds) * 1000)))
    h, rem = divmod(ms_total, 3600 * 1000)
    m, rem = divmod(rem, 60 * 1000)
    s, ms = divmod(rem, 1000)
    return f"{h:02d}:{m:02d}:{s:02d}.{ms:03d}"


def chapter_title(seg):
    """Clear editorial chapter title for an argument segment."""
    adv = str(seg.get("advocate") or "").strip()
    side = seg.get("side")
    rebuttal = bool(seg.get("rebuttal"))
    amicus = bool(seg.get("amicus"))

    side_word = "Petitioner" if side == "pet" else ("Respondent" if side == "resp" else None)

    if rebuttal:
        base = f"Rebuttal — {adv}" if adv else "Rebuttal"
        return f"{base} ({side_word})" if side_word else base
    if amicus:
        base = f"Amicus — {adv}" if adv else "Amicus Curiae"
        if side_word:
            return f"{base} (for {side_word})"
        return f"{base} (neither side)"
    if side_word:
        return f"{side_word} — {adv}" if adv else side_word
    return f"Argument — {adv}" if adv else "Oral Argument"


def build_chapters(doc, reader_url=None):
    """Compute ordered chapter dicts [{startTime, title, url?}] from an aligned doc."""
    turns = doc.get("turns") or []
    segs = {int(s["segment"]): s for s in (doc.get("segments") or []) if "segment" in s}

    # First numeric timestamp per segment, in order of appearance.
    first_t = {}
    order = []
    for t in turns:
        ts = t.get("t")
        if not isinstance(ts, (int, float)):
            continue
        seg_id = int(t.get("s") or 0)
        if seg_id not in first_t:
            first_t[seg_id] = float(ts)
            order.append(seg_id)

    chapters = []
    # Keep only meaningful segments (drop s == 0 unless segment 1 starts > 10s in).
    named_ids = [sid for sid in order if sid > 0 and sid in segs]
    if 0 in first_t and named_ids and first_t[named_ids[0]] > 10.0:
        ch = {"startTime": 0, "title": "Opening"}
        if reader_url:
            ch["url"] = reader_url
        chapters.append(ch)

    for idx, sid in enumerate(named_ids):
        start = int(round(max(0.0, first_t[sid])))
        if idx == 0 and not chapters and start <= 10:
            start = 0
        # Enforce strictly non-decreasing chapter start times.
        if chapters and start < chapters[-1]["startTime"]:
            start = chapters[-1]["startTime"]
        ch = {"startTime": start, "title": chapter_title(segs[sid])}
        if reader_url:
            ch["url"] = reader_url
        chapters.append(ch)

    return chapters


def chapters_json_text(chapters):
    payload = {"version": "1.2.0", "chapters": chapters}
    return json.dumps(payload, ensure_ascii=False, indent=2) + "\n"


def build_vtt(doc):
    """Build a synchronized WebVTT transcript with <v Speaker> tags."""
    turns = [t for t in (doc.get("turns") or []) if isinstance(t.get("t"), (int, float))]
    if not turns:
        return ""
    align = doc.get("align") or {}
    dur = float(align.get("duration") or 0.0)

    lines = ["WEBVTT", ""]
    for i, t in enumerate(turns):
        start = max(0.0, float(t["t"]))
        if i + 1 < len(turns):
            nxt = float(turns[i + 1]["t"])
            end = max(start + 0.5, nxt)
        else:
            est = start + max(3.0, float(t.get("w") or 10) / 2.6)
            end = max(start + 2.0, dur) if dur > start else est
        speaker = format_speaker(t).replace(">", "").replace("<", "")
        text = _SPACE_RE.sub(" ", clean_xml(t.get("x") or "")).strip()
        text = text.replace("-->", "->")
        text = xml_escape(text)
        lines.append(f"{fmt_vtt_time(start)} --> {fmt_vtt_time(end)}")
        lines.append(f"<v {speaker}>{text}</v>")
        lines.append("")
    return "\n".join(lines)


def write_if_changed(path, content):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    new_bytes = content.encode("utf-8")
    if os.path.exists(path):
        try:
            with open(path, "rb") as f:
                if f.read() == new_bytes:
                    return False
        except OSError:
            pass
    with open(path, "wb") as f:
        f.write(new_bytes)
    return True


def fetch_content_length(url, timeout=15):
    req = urllib.request.Request(url, method="HEAD", headers={"User-Agent": UA})
    with urllib.request.urlopen(req, timeout=timeout) as resp:
        raw = resp.headers.get("Content-Length")
        if raw and raw.isdigit() and int(raw) > 0:
            return int(raw)
    return None


def strip_caption_roles(caption):
    if not caption:
        return ""
    s = re.sub(r",\s*Petitioners?|,\s*Respondents?|,\s*Applicants?|,\s*Appellants?", "", str(caption))
    return _SPACE_RE.sub(" ", s).strip()


def load_json_safe(path):
    if not os.path.exists(path):
        return {}
    try:
        with open(path, encoding="utf-8") as f:
            data = json.load(f)
            return data if isinstance(data, dict) else {}
    except Exception:
        return {}


def extract_qp_line(qp_entry):
    if not qp_entry:
        return ""
    raw = qp_entry.get("qp") if isinstance(qp_entry, dict) else qp_entry
    if isinstance(raw, list):
        raw = " ".join(str(x) for x in raw if x)
    if not isinstance(raw, str):
        return ""
    txt = _SPACE_RE.sub(" ", clean_xml(raw)).strip()
    if len(txt) > 500:
        cut = txt[:499].rsplit(" ", 1)[0]
        txt = (cut or txt[:499]) + "\u2026"
    return txt


def build_episode_description(caption, dkt, term, posted, chapters, qp_text, reader_url, case_url):
    """Plain-text and HTML show notes with clickable timestamps for Apple/Spotify."""
    plain = [f"{caption} (No. {dkt}), argued {posted} (OT{term})."]
    html = [f"<p><strong>{esc(caption)}</strong> (No. {esc(dkt)}), argued {esc(posted)} (OT{term}).</p>"]

    if qp_text:
        plain.append("")
        plain.append(f"Question presented: {qp_text}")
        html.append(f"<p><em>Question presented:</em> {esc(qp_text)}</p>")

    if chapters:
        plain.append("")
        plain.append("Chapters:")
        html.append("<p><strong>Chapters</strong></p><ul>")
        for ch in chapters:
            ts = fmt_mmss(ch["startTime"])
            plain.append(f"{ts} — {ch['title']}")
            html.append(f"<li>{esc(ts)} &mdash; {esc(ch['title'])}</li>")
        html.append("</ul>")

    plain.append("")
    plain.append(f"Interactive transcript & bench lean: {reader_url}")
    plain.append(f"Case docket & filings: {case_url}")
    html.append(
        f"<p><a href=\"{esc(reader_url)}\">Interactive transcript &amp; bench lean</a>"
        f" &middot; <a href=\"{esc(case_url)}\">Case docket &amp; filings</a></p>"
    )
    return "\n".join(plain), "".join(html)


def build_rss_xml(episodes, cover_exists=True):
    """Render the complete RSS 2.0 + iTunes + Podcasting 2.0 + Podlove XML."""
    feed_url = f"{SITE_URL}/arguments/{FEED_FILE}"
    cover_url = f"{SITE_URL}/arguments/{COVER_FILE}"
    last_build = episodes[0]["pub_date"] if episodes else ""

    lines = [
        '<?xml version="1.0" encoding="utf-8"?>',
        '<rss version="2.0"'
        ' xmlns:itunes="http://www.itunes.com/dtds/podcast-1.0.dtd"'
        ' xmlns:podcast="https://podcastindex.org/namespace/1.0"'
        ' xmlns:psc="http://podlove.org/simple-chapters"'
        ' xmlns:atom="http://www.w3.org/2005/Atom"'
        ' xmlns:content="http://purl.org/rss/1.0/modules/content/">',
        "  <channel>",
        "    <title>Supreme Court Report \u2014 Oral Arguments</title>",
        f"    <link>{SITE_URL}/arguments/</link>",
        f'    <atom:link href="{esc(feed_url)}" rel="self" type="application/rss+xml"/>',
        "    <language>en-us</language>",
        "    <description>Official U.S. Supreme Court oral argument recordings with chapter markers for each side, synchronized Heritage Reporting transcripts, and links to bench-lean analysis on supremecourt.report.</description>",
        "    <itunes:author>Supreme Court Report</itunes:author>",
        "    <itunes:summary>Official U.S. Supreme Court oral argument recordings with chapter markers for each side and synchronized official transcripts.</itunes:summary>",
        "    <itunes:explicit>false</itunes:explicit>",
        "    <itunes:type>episodic</itunes:type>",
        "    <itunes:owner>",
        "      <itunes:name>Supreme Court Report</itunes:name>",
        "      <itunes:email>tbbennett@smu.edu</itunes:email>",
        "    </itunes:owner>",
        '    <itunes:category text="Government"/>',
        '    <itunes:category text="News">',
        '      <itunes:category text="Politics"/>',
        "    </itunes:category>",
        "    <podcast:locked>no</podcast:locked>",
    ]
    if cover_exists:
        lines.append(f'    <itunes:image href="{esc(cover_url)}"/>')
    if last_build:
        lines.append(f"    <lastBuildDate>{esc(last_build)}</lastBuildDate>")

    for ep in episodes:
        lines.extend([
            "    <item>",
            f"      <title>{esc(ep['title'])}</title>",
            f"      <link>{esc(ep['reader_url'])}</link>",
            f'      <guid isPermaLink="false">{esc(ep["guid"])}</guid>',
            f"      <pubDate>{esc(ep['pub_date'])}</pubDate>",
            f"      <description>{esc(ep['desc_plain'])}</description>",
            f"      <content:encoded><![CDATA[{ep['desc_html'].replace(']]>', ']]]]><![CDATA[>')}]]></content:encoded>",
            f'      <enclosure url="{esc(ep["mp3_url"])}" length="{ep["bytes"]}" type="audio/mpeg"/>',
            f"      <itunes:duration>{ep['duration']}</itunes:duration>",
            f"      <itunes:season>{ep['term']}</itunes:season>",
            "      <itunes:episodeType>full</itunes:episodeType>",
            "      <itunes:explicit>false</itunes:explicit>",
        ])
        if ep["chapters_url"]:
            lines.append(
                f'      <podcast:chapters url="{esc(ep["chapters_url"])}" type="application/json+chapters"/>'
            )
        if ep["vtt_url"]:
            lines.append(
                f'      <podcast:transcript url="{esc(ep["vtt_url"])}" type="text/vtt" language="en"/>'
            )
        if ep["chapters"]:
            lines.append('      <psc:chapters version="1.2">')
            for ch in ep["chapters"]:
                href_attr = f' href="{esc(ch["url"])}"' if ch.get("url") else ""
                lines.append(
                    f'        <psc:chapter start="{fmt_psc_time(ch["startTime"])}"'
                    f' title="{esc(ch["title"])}"{href_attr}/>'
                )
            lines.append("      </psc:chapters>")
        lines.append("    </item>")

    lines.extend(["  </channel>", "</rss>", ""])
    xml_text = "\n".join(lines)
    # Fail loudly before publishing if XML is ever malformed.
    ET.fromstring(xml_text.encode("utf-8"))
    return xml_text


def build_podcast(site_dir, cover_src=None, max_episodes=100, max_head=120, fetch_sizes=True, pace=0.25):
    arg_dir = os.path.join(site_dir, "arguments")
    os.makedirs(arg_dir, exist_ok=True)

    cover_dest = os.path.join(arg_dir, COVER_FILE)
    if cover_src and os.path.exists(cover_src):
        with open(cover_src, "rb") as f_src:
            src_bytes = f_src.read()
        dst_bytes = None
        if os.path.exists(cover_dest):
            with open(cover_dest, "rb") as f_dst:
                dst_bytes = f_dst.read()
        if dst_bytes != src_bytes:
            with open(cover_dest, "wb") as f_out:
                f_out.write(src_bytes)
    cover_exists = os.path.exists(cover_dest)

    tx_index = load_json_safe(os.path.join(arg_dir, "transcripts.json"))
    search_caps = load_json_safe(os.path.join(site_dir, "cases", "search.json"))
    qp_arg = load_json_safe(os.path.join(arg_dir, "qp_cache.json"))
    qp_conf = load_json_safe(os.path.join(site_dir, "conferences", "qp_cache.json"))

    enc_path = os.path.join(arg_dir, ENCLOSURES_FILE)
    enc_cache = load_json_safe(enc_path)
    enc_dirty = False

    candidates = []
    for p in sorted(glob.glob(os.path.join(arg_dir, "[0-9][0-9][0-9][0-9]", "*.json"))):
        if p.endswith(".chapters.json"):
            continue
        doc = load_json_safe(p)
        align = doc.get("align")
        if not isinstance(align, dict) or not align.get("ok"):
            continue
        mp3_url = align.get("url")
        dur = align.get("duration")
        dkt = str(doc.get("dkt") or "").strip()
        term = int(doc.get("term") or 0)
        if not mp3_url or not dkt or not term or not isinstance(dur, (int, float)) or dur <= 0:
            continue
        key = f"{term}/{dkt}"
        posted = str((tx_index.get(key) or {}).get("posted") or doc.get("posted") or "")[:10]
        if not re.match(r"^\d{4}-\d{2}-\d{2}$", posted):
            continue
        candidates.append((posted, key, p, doc))

    # Deterministic order: argument date descending, then key descending.
    candidates.sort(key=lambda x: (x[0], x[1]), reverse=True)
    selected = candidates[:max_episodes]

    episodes = []
    head_count = 0
    written_chapters = 0
    written_vtt = 0

    for posted, key, json_path, doc in selected:
        dkt = str(doc["dkt"])
        term = int(doc["term"])
        align = doc["align"]
        mp3_url = str(align["url"])

        nbytes = align.get("bytes")
        if not (isinstance(nbytes, int) and nbytes > 0):
            cached = enc_cache.get(mp3_url)
            if isinstance(cached, int) and cached > 0:
                nbytes = cached
            elif fetch_sizes and head_count < max_head:
                try:
                    nbytes = fetch_content_length(mp3_url)
                    head_count += 1
                    if nbytes:
                        enc_cache[mp3_url] = nbytes
                        enc_dirty = True
                    if pace > 0:
                        time.sleep(pace)
                except Exception:
                    nbytes = None
        if not (isinstance(nbytes, int) and nbytes > 0):
            continue

        reader_url = f"{SITE_URL}/arguments/{term}/{dkt}.html"
        case_url = f"{SITE_URL}/cases/{dkt}.html"
        chapters = build_chapters(doc, reader_url=reader_url)

        chapters_url = None
        if chapters:
            ch_path = os.path.join(arg_dir, str(term), f"{dkt}.chapters.json")
            if write_if_changed(ch_path, chapters_json_text(chapters)):
                written_chapters += 1
            chapters_url = f"{SITE_URL}/arguments/{term}/{dkt}.chapters.json"

        vtt_url = None
        vtt_text = build_vtt(doc)
        if vtt_text:
            vtt_path = os.path.join(arg_dir, str(term), f"{dkt}.vtt")
            if write_if_changed(vtt_path, vtt_text):
                written_vtt += 1
            vtt_url = f"{SITE_URL}/arguments/{term}/{dkt}.vtt"

        raw_cap = search_caps.get(dkt) or dkt
        caption = strip_caption_roles(raw_cap) or dkt
        qp_text = extract_qp_line(qp_arg.get(dkt) or qp_conf.get(dkt))
        desc_plain, desc_html = build_episode_description(
            caption, dkt, term, posted, chapters, qp_text, reader_url, case_url
        )

        episodes.append({
            "key": key,
            "guid": f"scr-arg-{term}-{dkt}",
            "title": f"{caption} (No. {dkt})",
            "term": term,
            "pub_date": rfc2822_noon_et(posted),
            "mp3_url": mp3_url,
            "bytes": int(nbytes),
            "duration": max(1, int(round(float(align["duration"])))),
            "reader_url": reader_url,
            "chapters": chapters,
            "chapters_url": chapters_url,
            "vtt_url": vtt_url,
            "desc_plain": desc_plain,
            "desc_html": desc_html,
        })

    if enc_dirty:
        sorted_cache = {k: enc_cache[k] for k in sorted(enc_cache)}
        write_if_changed(enc_path, json.dumps(sorted_cache, indent=2) + "\n")

    feed_written = False
    if episodes:
        rss_xml = build_rss_xml(episodes, cover_exists=cover_exists)
        feed_written = write_if_changed(os.path.join(arg_dir, FEED_FILE), rss_xml)

    return {
        "episodes": len(episodes),
        "candidates": len(candidates),
        "written_chapters": written_chapters,
        "written_vtt": written_vtt,
        "head_requests": head_count,
        "feed_written": feed_written,
    }


def main():
    ap = argparse.ArgumentParser(description="Build Supreme Court Report oral argument podcast feed.")
    ap.add_argument("site_dir", help="Published site directory containing arguments/")
    ap.add_argument("--cover", default="podcast-cover.png", help="Path to 3000x3000 cover PNG")
    ap.add_argument("--max-episodes", type=int, default=100, help="Max episodes in podcast.xml")
    ap.add_argument("--max-head", type=int, default=120, help="Max HEAD requests for uncached MP3 byte sizes")
    ap.add_argument("--no-fetch", action="store_true", help="Disable network HEAD requests (offline/test mode)")
    args = ap.parse_args()

    res = build_podcast(
        args.site_dir,
        cover_src=args.cover,
        max_episodes=args.max_episodes,
        max_head=args.max_head,
        fetch_sizes=not args.no_fetch,
    )
    print(
        f"Podcast feed: {res['episodes']} episode(s) (of {res['candidates']} aligned) | "
        f"+{res['written_chapters']} chapter file(s), +{res['written_vtt']} VTT file(s) | "
        f"{res['head_requests']} HEAD lookup(s) | feed {'updated' if res['feed_written'] else 'unchanged'}"
    )


if __name__ == "__main__":
    main()
