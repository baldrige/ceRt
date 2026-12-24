#!/usr/bin/env python3
"""CourtListener's published/unpublished status for the decision each petition
challenges, for docs/published-below-test.md. Resumable; an error records nothing.

Output, data-raw/published_test/cl_status.json:
  docket -> [cluster id, date filed, status], or [] if none was filed within
  MAX_GAP days of the judgment.
"""
import argparse
import csv
import importlib.util
import json
import os
import sys
import time
import urllib.request
from pathlib import Path

HERE = Path(__file__).resolve()
spec = importlib.util.spec_from_file_location('fetch_cl', HERE.parents[1] / 'dissent_test' / 'fetch_cl.py')
f = importlib.util.module_from_spec(spec)
spec.loader.exec_module(f)
db = f.db
RUNS = 'https://api.github.com/repos/{}/actions/workflows/decision-below.yml/runs?status=in_progress&per_page=1'


def nightly_running():
    repo, token = os.getenv('GITHUB_REPOSITORY'), os.getenv('GITHUB_TOKEN')
    if not repo or not token:
        return False
    try:
        req = urllib.request.Request(RUNS.format(repo), headers={
            'Authorization': 'Bearer ' + token, 'User-Agent': db.UA})
        with urllib.request.urlopen(req, timeout=30) as r:
            return json.load(r)['total_count'] > 0
    except (OSError, ValueError, KeyError) as e:
        print(f'  could not check for the nightly run: {e!r}', file=sys.stderr, flush=True)
        return False


def look_up(c, court, nums, date):
    for num in nums[:db.MAX_NUMBERS]:
        for form in db.number_forms(num):
            rows = c.get('clusters', docket__court=court, docket__docket_number=form,
                         fields='id,date_filed,absolute_url,precedential_status')['results']
            hit = db.choose(rows, date)
            if hit:
                status = next(r['precedential_status'] for r in rows if r['id'] == hit['id'])
                return [hit['id'], hit['filed'], status]
    return []


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--max-minutes', type=float, default=320)
    ap.add_argument('--limit', type=int, default=0)
    ap.add_argument('--out', default='data-raw/published_test/cl_status.json')
    a = ap.parse_args()
    until, out = time.monotonic() + a.max_minutes * 60, Path(a.out)
    have = json.loads(out.read_text(encoding='utf-8')) if out.exists() else {}
    known = json.loads(Path('data-raw/dissent_test/cl.json').read_text(encoding='utf-8'))
    todo = []
    with open('data-raw/dissent_test/targets.csv', encoding='utf-8') as fh:
        for r in csv.DictReader(fh):
            m = db.COURT_RX.search(r['lower'])
            nums = list(dict.fromkeys(db.NUMBER_RX.findall(r['lower_dkt'])))
            if (m and m.group(1) in db.COURTS and nums and r['lower_date'] and r['dkt'] not in have
                    and known.get(r['dkt'], {}).get('n')):
                todo.append((r['dkt'], db.COURTS[m.group(1)], nums, r['lower_date'][:10]))
    # Every Term advances together, so a partial fetch is still a fair sample.
    todo.sort(key=lambda t: (int(t[0].split('-')[1]), t[0]))
    todo = todo[:a.limit] if a.limit else todo
    print(f'{len(have)} done, {len(todo)} to go', flush=True)
    c, errors, streak, n = f.Client(os.environ['COURTLISTENER_TOKEN'].strip()), 0, 0, 0
    for i, (dkt, court, nums, date) in enumerate(todo, 1):
        while i % 10 == 1 and time.monotonic() < until and nightly_running():
            print('  waiting for the nightly decision-below run', flush=True)
            time.sleep(120)
        if time.monotonic() > until:
            print('time budget reached')
            break
        try:
            have[dkt] = look_up(c, court, nums, date)
            streak, n = 0, n + 1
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
    print(f'{n} read, {errors} errors, {c.n} requests; {len(have)} done, {sum(1 for v in have.values() if v)} matched')


if __name__ == '__main__':
    main()
