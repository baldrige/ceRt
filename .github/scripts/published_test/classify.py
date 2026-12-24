#!/usr/bin/env python3
"""Published, unpublished or unclear, from what a petition says of the decision
below (excerpts from fetch_opinions_below.R). Tuned on one half of the petitions
matched to CourtListener, against its status and never against outcomes; the
other half gives the agreement rate. See docs/published-below-test.md.

Usage: classify.py DIR_OF_EXCERPTS [--errors]   (from the repo root)
Writes data-raw/published_test/petition_status.json: docket -> status
"""
import collections
import glob
import hashlib
import json
import re
import sys

I = re.I
FED = re.compile(r'\d+\s*F\.?\s?(?:3d|4th|2d)|_+\s*F\.?\s?(?:3d|4th)|\bF\.?\s?(?:3d|4th)\s*_+', I)
APPX = re.compile(r"F(?:ed(?:eral|\.)?)?\.?\s*(?:App['’]?x|Appendix|App\.)", I)
UNPUB = re.compile(r'un-?\s?(?:published|reported)|not (?:been |yet |officially |selected |designated |recommended |intended )*(?:for |to be |be )?(?:full-text )?(?:publi|report)|'
                   r'(?:not|non)-?\s?precedential|summary order|memorandum (?:disposition|decision|opinion)|without (?:an )?(?:published )?opinion|rule 36', I)
ONLINE = re.compile(r'\bWL\b|LEXIS', I)
PUB = re.compile(r'\b(?:published|reported)\b', I)
APPEALS = re.compile(r'circuit|courts? of appeals|appeals court|appellate|\bpanel|opinions? below|decision below|summary order', I)
NOT_IT = re.compile(r'rehear|en banc|certificate of appealab|\bstay\b|mandate|motion', I)
LOWER = re.compile(r'district court|bankruptcy|magistrate|trial court|board|tax court|claims|court of international trade|D\. ?[A-Z][a-z]+\.', I)
CUT = re.compile(r'\b(?:STATEMENT OF )?JURISDICTION|\bBASIS (?:FOR|OF) JURISDICTION|CONSTITUTIONAL (?:AND|PROVISION)')
ABBR = r'(?:App|Pet|No|Nos|pp?|v|vs|Cir|Inc|Co|Corp|Ltd|Fed|Supp|Appx|U|S|F|D|N|E|W|C|A|Ct|Cl|Dist|Ex|id|Id|Jr|Sr|Dr|Mr|Mrs|Ms|St|Dept|Jan|Feb|Mar|Apr|Aug|Sept|Oct|Nov|Dec|Ann|Civ|Cr|Crim|Rev|Stat)'
STRONG = re.compile(r'NOT (?:RECOMMENDED )?FOR (?:FULL-TEXT )?PUBLICATION|not (?:recommended )?for publication|NOT PRECEDENTIAL|nonprecedential|'
                    r'unpublished opinions are not (?:binding )?precedent|not appropriate for publication|should not be published|SUMMARY ORDER|summary order[^.]{0,40}not have precedential', 0)

# A sentence ends after a long word, a number or a bracket, not "Constr." or "U.S."
SPLIT = re.compile(r'(?:(?<=[a-z]{4}\.)|(?<=[)\d”"]\.)|(?<=\.\)))\s+(?=[A-Z“"(1-9])')
CASE_NO = re.compile(r'\bv\.|\bNo\.|\d\d-\d{3}')


def sentences(s):
    s = re.sub(r'(\w)[-\u00ad] (?=[a-z])', r'\1', s)   # words broken across lines
    s = re.sub(r'\b' + ABBR + r'\.', lambda m: m[0][:-1] + '\x01', s)
    # A sentence ends after a long word, a number or a bracket, not "Constr." or "U.S."
    return [x.replace('\x01', '.') for x in SPLIT.split(s)]


def reading(s):
    """One sentence about the court of appeals' decision."""
    # A sentence on both courts: the half that is about the appeals court.
    m = LOWER.search(s)
    a = APPEALS.search(s)
    if m and a:
        parts = re.split(r'(?:, and |; | and (?=the (?:district|opinion|order|decision|judgment)))', s)
        s = next((p for p in parts if APPEALS.search(p) and (UNPUB.search(p) or FED.search(p) or APPX.search(p) or PUB.search(p) or ONLINE.search(p))), s)
    if FED.search(APPX.sub(' ', s)):
        return 'published'
    if APPX.search(re.sub(r'(?:Pet(?:itioner)?s?[\'’]?\.?|infra,?|\()\s*App\.', ' ', s)) and re.search(r'\d+\s*F(?:ed)?[\w.]*\s*App', s, I):
        return 'unpublished'
    if UNPUB.search(s):
        return 'unpublished'
    if ONLINE.search(s):
        return 'unpublished'
    # "reported as X v. Y, No. 18-2878" is a petitioner's way of citing any decision.
    if PUB.search(s) and not CASE_NO.search(s):
        return 'published'
    return None


def classify(p):
    for b in p['below']:
        m = CUT.search(b, 25)
        sec = b[:m.start()] if m else b[:900]
        if re.search(r'(?:\. ?){6}|…{2}', sec[:200]):
            continue
        ss = sentences(sec)
        if not re.search(r'report|publi|F\.|WL|LEXIS|App|preced', sec):
            continue
        for s in ss:
            if APPEALS.search(s) and not NOT_IT.search(s) and not (LOWER.search(s) and not APPEALS.search(s[:LOWER.search(s).start()])):
                r = reading(s)
                if r:
                    return r
        for s in ss:   # "The decision of the court of appeals and its order denying rehearing ..."
            if APPEALS.search(s) and not LOWER.search(s) and not re.match(r'[^.]{0,40}(?:deni|order)', s, I):
                r = reading(s)
                if r:
                    return r
        # Otherwise the text from the appeals court's first mention to the next court's.
        a = APPEALS.search(sec)
        if a:
            rest = sec[a.start():]
            stop = LOWER.search(rest) or re.search(r'rehear', rest, I)
            part = rest[:stop.start()] if stop else rest
            if FED.search(APPX.sub(' ', part)) or APPX.search(part) or UNPUB.search(part) or ONLINE.search(part):
                r = reading(part)
                if r:
                    return r
        if re.search(r'\b(?:all|both|none|neither)\b[^.]*(?:' + UNPUB.pattern + r'|published|reported)', sec, I) and UNPUB.search(sec) and not FED.search(APPX.sub(' ', sec)):
            return 'unpublished'
    if any(STRONG.search(m) for m in p['marks']):
        return 'unpublished'
    return None


def main():
    P = {}
    for f in glob.glob(sys.argv[1] + '/*/*.json'):
        P.update(json.load(open(f, encoding='utf-8')))
    C = {k: v[2].lower() for k, v in json.load(open('data-raw/published_test/cl_status.json')).items()
         if v and v[2] in ('Published', 'Unpublished')}
    R = {k: classify(p) or 'unclear' for k, p in P.items()}
    half = lambda k: int(hashlib.md5(k.encode()).hexdigest(), 16) % 2
    print(len(P), 'petitions:', dict(collections.Counter(R.values())))
    for h, nm in ((0, 'tuning half'), (1, 'held-out half')):
        t = collections.Counter((C[k], R[k]) for k in P if k in C and half(k) == h)
        clear = sum(n for (c, r), n in t.items() if r != 'unclear')
        print(f'{nm}: {sum(t.values())} petitions, {clear} read, agreement {(t["published", "published"] + t["unpublished", "unpublished"]) / clear:.3f}', dict(t))
        if '--errors' in sys.argv and h == 0:
            sys.stdout.reconfigure(encoding='utf-8')
            bad = [k for k in P if k in C and half(k) == 0 and R[k] != C[k]]
            for k in sorted(bad, key=lambda k: hashlib.md5(k.encode()).hexdigest())[:45]:
                q = [b[:260] for b in P[k]['below'] if re.search('report|publi|F\\.|WL', b[:260])][:1] or [b[:120] for b in P[k]['below'][:2]]
                print(f'{k} CL={C[k]} read={R[k]} | {q} | {len(P[k]["marks"])}')
    json.dump(R, open('data-raw/published_test/petition_status.json', 'w', newline='\n'), separators=(',', ':'))


if __name__ == '__main__':
    main()
