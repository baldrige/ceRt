#!/usr/bin/env python3
"""Which decisions below have a dissent on CourtListener, for the dissent-below
test (docs/dissent-below-test.md). Resumable; a failed request records nothing.

One request per docket number lists its opinions with their types. Only where one
is a dissent (040) or an "in part" opinion (035) are more made: the date of its
cluster, and for an "in part" its text, since that type also covers a judge who
concurs in part and does not dissent.

Output, data-raw/dissent_test/cl.json:
  docket -> {"n": opinions found (0 = CourtListener has none: unknown, not "no
             dissent"), "d": [[cluster, date, type, author, says "dissent"], ...]}
The dates are applied at evaluation, not here.
"""
import argparse
import csv
import importlib.util
import json
import os
import re
import sys
import time
import urllib.error
import urllib.parse
import urllib.request
from pathlib import Path

HERE = Path(__file__).resolve()
spec = importlib.util.spec_from_file_location('decision_below', HERE.parents[1] / 'decision_below.py')
db = importlib.util.module_from_spec(spec)
spec.loader.exec_module(db)
API = 'https://www.courtlistener.com/api/rest/v4/'
WAIT = 3.9


class Client:
    def __init__(self, token):
        self.token, self.last, self.n = token, 0.0, 0

    def get(self, path, **q):
        req = urllib.request.Request(f'{API}{path}/?' + urllib.parse.urlencode(q), headers={
            'Authorization': 'Token ' + self.token, 'User-Agent': db.UA})
        err = None
        for _ in range(4):
            time.sleep(max(0.0, WAIT - (time.monotonic() - self.last)))
            self.last, self.n = time.monotonic(), self.n + 1
            try:
                with urllib.request.urlopen(req, timeout=45) as r:
                    return json.load(r)
            except urllib.error.HTTPError as e:
                if e.code in (400, 401, 403):
                    raise db.Fatal(f'HTTP {e.code}: {e.read()[:200]!r}') from None
                err = e
                if e.code == 429:
                    w = e.headers.get('Retry-After') or ''
                    time.sleep(min(int(w) if w.isdigit() else 60, 1800))
            except (OSError, ValueError) as e:
                err = e
        raise RuntimeError(repr(err))


def make_way():
    """The nightly decision-below run (02:47 UTC) shares this token's quota and
    feeds the live site, so stand aside while it works."""
    now = time.gmtime()
    m = now.tm_hour * 60 + now.tm_min
    if 160 <= m < 210:
        print('  pausing for the nightly decision-below run', flush=True)
        time.sleep((210 - m) * 60)


def look_up(c, court, nums):
    ops = {}
    for num in nums[:4]:
        for form in db.number_forms(num):
            for o in c.get('opinions', cluster__docket__court=court, cluster__docket__docket_number=form,
                           fields='id,cluster_id,type,author_str')['results']:
                ops[o['id']] = o
        if ops:
            break
    out, dates = [], {}
    for o in ops.values():
        if o['type'] not in ('040dissent', '035concurrenceinpart'):
            continue
        cid = o['cluster_id']
        if cid not in dates:
            dates[cid] = c.get(f'clusters/{cid}', fields='date_filed')['date_filed']
        says = True
        if o['type'] == '035concurrenceinpart':
            t = c.get(f"opinions/{o['id']}", fields='plain_text,html_with_citations')
            text = t.get('plain_text') or re.sub(r'<[^>]+>', ' ', t.get('html_with_citations') or '')
            says = bool(re.search(r'dissent', text[:1500], re.I))
        out.append([cid, dates[cid], o['type'][:3], o.get('author_str') or '', says])
    return {'n': len(ops), 'd': out}


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--dir', default='data-raw/dissent_test')
    ap.add_argument('--max-minutes', type=float, default=320)
    ap.add_argument('--limit', type=int, default=0)
    a = ap.parse_args()
    d, t0 = Path(a.dir), time.monotonic()
    out = d / 'cl.json'
    have = json.loads(out.read_text(encoding='utf-8')) if out.exists() else {}
    todo = []
    with open(d / 'targets.csv', encoding='utf-8') as f:
        for r in csv.DictReader(f):
            m = db.COURT_RX.search(r['lower'])
            nums = list(dict.fromkeys(db.NUMBER_RX.findall(r['lower_dkt'])))
            if m and m.group(1) in db.COURTS and nums and r['dkt'] not in have:
                todo.append((r['dkt'], db.COURTS[m.group(1)], nums))
    # Every Term advances together, so a partial fetch is still a fair sample.
    todo.sort(key=lambda t: (int(t[0].split('-')[1]), t[0]))
    if a.limit:
        todo = todo[:a.limit]
    print(f'{len(have)} done, {len(todo)} to go', flush=True)
    c, streak, errors = Client(os.environ['COURTLISTENER_TOKEN'].strip()), 0, 0
    for i, (dkt, court, nums) in enumerate(todo, 1):
        if time.monotonic() - t0 > a.max_minutes * 60:
            print('time budget reached')
            break
        make_way()
        try:
            have[dkt] = look_up(c, court, nums)
            streak = 0
        except RuntimeError as e:
            errors, streak = errors + 1, streak + 1
            print(f'  {dkt}: {e}', file=sys.stderr, flush=True)
            if streak >= 10:
                print('::warning::CourtListener is not answering; stopping')
                break
        if i % 100 == 0:
            db.write_json(out, have)
            print(f'  {i}/{len(todo)}, {c.n} requests, {errors} errors', flush=True)
    db.write_json(out, have)
    print(f'{len(have)} done; {sum(1 for v in have.values() if v["n"])} on CourtListener, '
          f'{sum(1 for v in have.values() if v["d"])} with a dissent or "in part" entry; {c.n} requests')


if __name__ == '__main__':
    main()
