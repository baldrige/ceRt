#!/usr/bin/env python3
"""How well does the state-court lookup in decision_below.py work? Looks up every
OT2025-on state petition and records what CourtListener returned under each court
and number form, so the forms that never match can be dropped and wrong matches
seen. Writes a CSV; publishes nothing. About 750 requests, 45 minutes.

Usage: COURTLISTENER_TOKEN=... python measure_state_below.py CASES_DIR OUT.csv
(CASES_DIR: cases/ from gh-pages.) Resumes from OUT.csv.
"""
import csv
import html
import json
import os
import re
import sys
import urllib.parse
from pathlib import Path

import decision_below as db

FIELDS = ['dkt', 'title', 'court', 'nums', 'judgment', 'tried', 'form', 'gap_days', 'case_name', 'status', 'url', 'n_returned', 'other_dates']


class Client(db.Client):
    """As the live client, but also asks for the case name."""
    def clusters(self, court, num):
        real = urllib.parse.urlencode
        db.urllib.parse.urlencode = lambda q: real({**q, 'fields': q['fields'] + ',case_name'})
        try:
            return super().clusters(court, num)
        finally:
            db.urllib.parse.urlencode = real


def main():
    cases, out = Path(sys.argv[1]), Path(sys.argv[2])
    done = {r['dkt'] for r in csv.DictReader(open(out, encoding='utf-8'))} if out.exists() else set()
    c = Client(os.environ['COURTLISTENER_TOKEN'].strip())
    with open(out, 'a', newline='', encoding='utf-8') as f:
        w = csv.DictWriter(f, FIELDS)
        if not done:
            w.writeheader()
        for page in sorted(cases.glob('*.html')):
            m = db.PAGE_RX.match(page.name)
            if not m or int(m[1]) < db.MIN_TERM or int(m[2]) >= 5000 or page.stem in done:
                continue
            text = page.read_text(encoding='utf-8', errors='replace')
            p = db.parse_posture(text)
            if not p or 'ids' not in p:
                continue
            t = re.search(r'<title>(.*?)</title>', text, re.S)
            row = {'dkt': page.stem, 'title': html.unescape(t[1]).strip() if t else '', 'court': p['court'],
                   'nums': ' | '.join(p['nums']), 'judgment': p['date'], 'tried': 0, 'n_returned': 0}
            seen, hit = [], None
            try:
                for num in p['nums'][:db.MAX_NUMBERS]:
                    for court in p['ids']:
                        for form in db.state_courts.number_forms(p['court'], num):
                            got = c.clusters(court, form)
                            row['tried'] += 1
                            seen += got
                            hit = db.choose(got, p['date'])
                            if hit:
                                break
                        if hit:
                            break
                    if hit:
                        break
            except RuntimeError as e:
                print(page.stem, e, file=sys.stderr, flush=True)   # not recorded: retried on the next run
                continue
            row['n_returned'] = len(seen)
            if hit:
                full = next(x for x in got if f"/opinion/{hit['id']}/" in x['absolute_url'])
                gap = (db.dt.date.fromisoformat(hit['filed']) - db.dt.date.fromisoformat(p['date'])).days
                row.update(form=f'{court}:{form}', gap_days=gap, case_name=full.get('case_name'),
                           status=full.get('precedential_status'), url='https://www.courtlistener.com' + full['absolute_url'])
            else:
                row['other_dates'] = json.dumps([[x['date_filed'], x.get('case_name')] for x in seen[:5]])
            w.writerow(row)
            f.flush()


if __name__ == '__main__':
    main()
