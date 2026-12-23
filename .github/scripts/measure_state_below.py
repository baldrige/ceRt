#!/usr/bin/env python3
"""How well does the state-court lookup in decision_below.py work? Looks up every
OT2025-on state petition and records how each
match was made, its name, and its length, so wrong matches and one-line orders
can be seen. Writes a CSV; publishes nothing. About 2,000 requests, two hours.

Usage: COURTLISTENER_TOKEN=... python measure_state_below.py CASES_DIR OUT.csv
(CASES_DIR: cases/ from gh-pages.) Resumes from OUT.csv.
"""
import csv
import os
import re
import sys
from pathlib import Path

import decision_below as db

FIELDS = ['dkt', 'title', 'court', 'nums', 'judgment', 'requests', 'how', 'filed', 'case_name', 'status', 'chars', 'start', 'url']


class Client(db.Client):
    """The live client, noting the last thing asked, which is what matched."""
    def clusters(self, court, num):
        self.how = f'{court}:{num}'
        return super().clusters(court, num)

    def docket_number(self, i):
        n = super().docket_number(i)
        self.how = f'by date: {n}'
        return n


def main():
    cases, out = Path(sys.argv[1]), Path(sys.argv[2])
    done = {r['dkt'] for r in csv.DictReader(open(out, encoding='utf-8'))} if out.exists() else set()
    c = Client(os.environ['COURTLISTENER_TOKEN'].strip())
    api = db.API[:-len('clusters/')]
    with open(out, 'a', newline='', encoding='utf-8') as f:
        w = csv.DictWriter(f, FIELDS)
        if not done:
            w.writeheader()
        for page in sorted(cases.glob('*.html')):
            m = db.PAGE_RX.match(page.name)
            if not m or int(m[1]) < db.MIN_TERM or int(m[2]) >= 5000 or page.stem in done:
                continue
            p = db.parse_posture(page.read_text(encoding='utf-8', errors='replace'))
            if not p or 'ids' not in p:
                continue
            n0 = c.n
            row = {'dkt': page.stem, 'title': p['title'].strip(), 'court': p['court'],
                   'nums': ' | '.join(p['nums']), 'judgment': p['date']}
            try:
                hit = db.look_up(c, p)
                row['requests'] = c.n - n0
                if hit:   # its name, and how long it is: a one-line order is not a decision
                    k = c.get(f"{api}clusters/{hit['id']}/?fields=case_name,precedential_status,sub_opinions", 'cluster')
                    text = ''
                    for u in k['sub_opinions'][:1]:
                        o = c.get(f"{api}opinions/{re.search(r'(\d+)/?$', str(u))[1]}/?fields=plain_text,html_with_citations", 'opinion')
                        text = o.get('plain_text') or re.sub(r'<[^>]+>', ' ', o.get('html_with_citations') or '')
                    text = ' '.join(text.split())
                    row.update(how=c.how, filed=hit['filed'], case_name=k['case_name'], status=k['precedential_status'],
                               chars=len(text), start=text[:1500] if len(text) < 4000 else text[:150],
                               url=f"https://www.courtlistener.com/opinion/{hit['id']}/{hit['slug']}/")
            except RuntimeError as e:
                print(page.stem, e, file=sys.stderr, flush=True)   # not recorded: retried on the next run
                continue
            w.writerow(row)
            f.flush()


if __name__ == '__main__':
    main()
