#!/usr/bin/env python3
"""Find the federal or state appellate decision under review for each paid petition, on
CourtListener (Free Law Project), so its case page can link to it.

Input: the published case pages themselves. The posture line of cases/<d>.html
already states the court, its docket number and the judgment date, so this needs
no R, no docket fetch and no snapshot.

Lookup: GET /api/rest/v4/clusters/?docket__court=..&docket__docket_number=..
A cluster is accepted only when the court and docket number match exactly AND it
was filed within MAX_GAP days of the judgment date the Supreme Court docket
gives. State courts have a fallback, look_up_by_date(). In the circuit sample this was measured on (80 paid OT2025 petitions, 2026-12-22)
every match was on the very day. A petition with no judgment date is before
judgment (or its docket does not say), so there is nothing to look for.

Output, under --site:
  cases/below.json          the cache, hits and misses, read only by this script
  cases/below/<tt>-<b>.json docket -> [cluster id, slug, what is known of it], 100
                            docket numbers to a file: what /below.js loads. The
                            third item is below_details.py's, and may be missing

Incremental and resumable. A hit is kept until the docket's own court, number or
date changes; a miss is retried after 7, 14, 28 and 56 days, then left alone. A
request that ERRORS is never recorded as a miss.

Do not feed "has a match" to the cert model: granted petitions match more often
than denied ones, so its absence carries the outcome. See docs/decision-below.md.

Usage: COURTLISTENER_TOKEN=... python decision_below.py --site site
"""
import argparse
import datetime as dt
import html
import json
import os
import re
import sys
import time
import urllib.error
import urllib.parse
import urllib.request
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import below_details  # noqa: E402
import state_courts  # noqa: E402

API = 'https://www.courtlistener.com/api/rest/v4/clusters/'
UA = 'ceRt SCOTUS research (+https://supremecourt.report)'
MIN_TERM = 25          # also in below.js: earlier Terms have no files to load
BUCKET = 100           # also in below.js
MAX_GAP = 3            # days between the judgment date and the cluster's
MIN_WAIT = 3.7         # seconds between requests: under both 20/min and 1,000/hour
RETRY_DAYS = (7, 14, 28, 56)
MAX_CHECKS = 4         # same-day decisions whose docket number is fetched
FIELDS = 'id,date_filed,absolute_url,precedential_status'
MAX_NUMBERS = 8        # docket numbers tried for one consolidated judgment

COURTS = {'First': 'ca1', 'Second': 'ca2', 'Third': 'ca3', 'Fourth': 'ca4', 'Fifth': 'ca5',
          'Sixth': 'ca6', 'Seventh': 'ca7', 'Eighth': 'ca8', 'Ninth': 'ca9', 'Tenth': 'ca10',
          'Eleventh': 'ca11', 'District of Columbia': 'cadc', 'Federal': 'cafc'}
POSTURE_RX = re.compile(r"<p class='posture'>(.*?)</p>", re.S)
COURT_RX = re.compile(r'Court of Appeals for the (.+?) Circuit\b')
NUMBER_RX = re.compile(r'\b(?:\d{4}|\d{2})-\d{1,5}\b')
JUDGMENT_RX = re.compile(r'judgment ([A-Z][a-z]+ \d{1,2}, \d{4})')
PAGE_RX = re.compile(r'^(\d{2})-(\d{1,4})\.html$')


class Fatal(Exception):
    """The token or the request is wrong: no later request can succeed."""


def parse_posture(page):
    """{'court', 'nums', 'date'} from a case page, or None if it is not a paid
    petition from a covered court with a docket number and a judgment date.
    A state court also has 'ids', the CourtListener courts to try (state_courts.py)."""
    m = POSTURE_RX.search(page)
    if not m:
        return None
    line = html.unescape(re.sub(r'<[^>]+>', '', m.group(1)))
    if not line.startswith('Paid petition'):
        return None
    c, j = COURT_RX.search(line), JUDGMENT_RX.search(line)
    if not j:
        return None
    if not c:
        return parse_state(line, j, page)
    if c.group(1) not in COURTS or ', No. ' not in line:
        return None
    nums = list(dict.fromkeys(NUMBER_RX.findall(line[c.end():j.start()])))
    if not nums:
        return None
    return {'court': COURTS[c.group(1)], 'nums': nums,
            'date': dt.datetime.strptime(j.group(1), '%B %d, %Y').date().isoformat()}


def parse_state(line, judgment, page):
    m = re.match(r'Paid petition \u00b7 (.+?), Nos?\. (.+?) \u00b7 ', line)
    ids = state_courts.court_ids(m[1]) if m else []
    nums = state_courts.split_numbers(m[1], m[2]) if ids else []
    if not nums:
        return None
    t = re.search(r'<title>(.*?)</title>', page, re.S)
    return {'court': ids[0], 'ids': ids, 'nums': nums, 'title': html.unescape(t[1]) if t else '',
            'date': dt.datetime.strptime(judgment.group(1), '%B %d, %Y').date().isoformat()}


def number_forms(num):
    """The forms CourtListener may hold. The Federal Circuit writes 2024-1407 and
    CourtListener files most of them as 24-1407."""
    year, seq = num.split('-', 1)
    return [year[2:] + '-' + seq, num] if len(year) == 4 else [num]


def choose(clusters, judgment):
    """The cluster decided on (or within MAX_GAP days of) the judgment date."""
    want, best = dt.date.fromisoformat(judgment), None
    for c in clusters:
        try:
            gap = abs((dt.date.fromisoformat(c['date_filed'][:10]) - want).days)
        except (KeyError, TypeError, ValueError):
            continue
        m = re.match(r'^/opinion/(\d+)/([\w-]+)/$', c.get('absolute_url') or '')
        if gap > MAX_GAP or not m:
            continue
        rank = (gap, c.get('precedential_status') != 'Published', int(m.group(1)))
        if best is None or rank < best[0]:
            best = (rank, {'id': int(m.group(1)), 'slug': m.group(2), 'filed': c['date_filed'][:10]})
    return best[1] if best else None


def due(entry, key, today):
    """Does this docket need a lookup?"""
    if not entry or entry.get('key') != key:
        return True
    if entry.get('id'):
        return False
    n = entry.get('tries', 1)
    if n > len(RETRY_DAYS):
        return False
    return today >= dt.date.fromisoformat(entry['tried']) + dt.timedelta(days=RETRY_DAYS[n - 1])


class Client:
    def __init__(self, token):
        self.token, self.last, self.n = token, 0.0, 0

    def clusters(self, court, num):
        return self.get(API + '?' + urllib.parse.urlencode({
            'docket__court': court, 'docket__docket_number': num, 'fields': FIELDS}), f'{court} {num}')['results']

    def on_date(self, court, date):
        """Every decision of a court on one day (at most 60)."""
        url, out = API + '?' + urllib.parse.urlencode({
            'docket__court': court, 'date_filed': date, 'fields': FIELDS + ',case_name,docket_id'}), []
        for _ in range(3):
            page = self.get(url, f'{court} {date}')
            out += page['results']
            url = page.get('next')
            if not url or not url.startswith(API):
                break
        return out

    def text(self, cluster_id):
        """The text of a decision's first opinion; '' if CourtListener has no text."""
        subs = self.get(f'{API}{int(cluster_id)}/?fields=sub_opinions', f'cluster {cluster_id}').get('sub_opinions') or []
        m = re.search(r'/(\d+)/?$', str(subs[0])) if subs else None
        if not m:
            return ''
        return self.opinion_text(m[1])

    def opinion_text(self, opinion_id):
        o = self.get(f'{API[:-len("clusters/")]}opinions/{int(opinion_id)}/?fields=plain_text,html_with_citations',
                     f'opinion {opinion_id}')
        return o.get('plain_text') or re.sub(r'<[^>]+>', ' ', o.get('html_with_citations') or '')

    def status(self, cluster_id):
        return self.get(f'{API}{int(cluster_id)}/?fields=precedential_status', f'cluster {cluster_id}').get('precedential_status')

    def opinions(self, cluster_id):
        return self.get(f'{API[:-len("clusters/")]}opinions/?cluster={int(cluster_id)}&fields=id,type,author_str,per_curiam',
                        f'opinions of {cluster_id}')['results']

    def docket_number(self, docket_id):
        return self.get(f'{API[:-len("clusters/")]}dockets/{int(docket_id)}/?fields=docket_number',
                        f'docket {docket_id}').get('docket_number')

    def get(self, url, what):
        req = urllib.request.Request(url, headers={
            'Authorization': 'Token ' + self.token, 'User-Agent': UA})
        err = None
        for attempt in range(3):
            time.sleep(max(0.0, MIN_WAIT - (time.monotonic() - self.last)))
            self.last = time.monotonic()
            self.n += 1
            try:
                with urllib.request.urlopen(req, timeout=30) as r:
                    got = json.load(r)
                    if not isinstance(got, dict):
                        raise ValueError('not an object')
                    return got
            except urllib.error.HTTPError as e:
                if e.code in (400, 401, 403):
                    raise Fatal(f'HTTP {e.code} from CourtListener: {e.read()[:200]!r}') from None
                err = e
                if e.code == 429:
                    wait = e.headers.get('Retry-After') or ''
                    time.sleep(min(int(wait) if wait.isdigit() else 60, 900))
            except (OSError, ValueError, KeyError) as e:   # timeouts are OSErrors
                err = e
        raise RuntimeError(f'{what}: {err!r}')


def look_up(client, p):
    hit = find(client, p)
    # Read only a state high court's: an intermediate or federal court has no review to deny.
    if hit and 'ids' in p and p['court'] in state_courts.HIGH_IDS \
            and state_courts.denies_review(p['court'], client.text(hit['id'])):
        return None
    return hit


def find(client, p):
    for num in p['nums'][:MAX_NUMBERS]:
        forms = state_courts.number_forms(p['court'], num) if 'ids' in p else number_forms(num)
        for court in p.get('ids', [p['court']]):
            for form in forms:
                hit = choose(client.clusters(court, form), p['date'])
                if hit:
                    return hit
    return look_up_by_date(client, p) if 'ids' in p else None


def look_up_by_date(client, p):
    """State courts: CourtListener may write the number in a way no list of forms
    foresees. So take the court's decisions on the very day of the judgment, those
    sharing a party's name first, and accept one only if its docket number is ours."""
    names = state_courts.name_words(p['title'])
    for court in p['ids']:
        day = client.on_date(court, p['date'])
        named = [c for c in day if names & state_courts.name_words(c.get('case_name'))]
        for c in (named or (day if len(day) <= MAX_CHECKS else []))[:MAX_CHECKS]:
            if not c.get('docket_id'):
                continue
            theirs = client.docket_number(c['docket_id'])
            if any(state_courts.same_number(p['court'], n, theirs, bool(named)) for n in p['nums'][:MAX_NUMBERS]):
                hit = choose([c], p['date'])
                if hit:
                    return hit
    return None


def bucket_file(dkt):
    tt, n = dkt.split('-')
    return f'{tt}-{int(n) // BUCKET}.json'


def write_json(path, obj):
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_suffix('.tmp')
    tmp.write_text(json.dumps(obj, separators=(',', ':'), ensure_ascii=False), encoding='utf-8')
    tmp.replace(path)   # never a half-written file, even if the job is killed


def dkt_order(d):
    tt, n = d.split('-')
    return int(tt), int(n)


def write_outputs(site, cache):
    write_json(site / 'cases' / 'below.json', {d: cache[d] for d in sorted(cache, key=dkt_order)})
    files = {}
    for d in sorted(cache, key=dkt_order):
        if cache[d].get('id'):
            files.setdefault(bucket_file(d), {})[d] = [cache[d]['id'], cache[d]['slug']] + (
                [cache[d]['about']] if cache[d].get('about') else [])
    out = site / 'cases' / 'below'
    out.mkdir(parents=True, exist_ok=True)
    for f, rows in files.items():
        write_json(out / f, rows)
    for old in out.glob('*.json'):
        if old.name not in files:
            old.unlink()


def read_details(client, site, cache, today, until):
    """What is known of each matched decision, newest petitions first, in the time
    left. An error records nothing. False if no later request can succeed."""
    todo = [d for d in sorted(cache, key=dkt_order, reverse=True) if below_details.due(cache[d], today, RETRY_DAYS)]
    done, errors, streak, federal = 0, 0, 0, set(COURTS.values())
    for d in todo:
        if time.monotonic() > until:
            break
        e, court = cache[d], cache[d]['key'].split('|')[0]
        try:
            about = below_details.details(client, court, court in federal, e['id'])
        except Fatal as err:
            print(f'stopping: {err}', file=sys.stderr)
            write_outputs(site, cache)
            return False
        except RuntimeError as err:
            print(f'  {d}: {err}', file=sys.stderr, flush=True)
            errors, streak = errors + 1, streak + 1
            if streak >= 8:
                print('::warning::CourtListener is not answering; stopping until the next run')
                break
            continue
        streak = 0
        e.update(about=about, looked=today.isoformat(), looks=e.get('looks', 0) + 1)
        done += 1
        if done % 50 == 0:
            write_outputs(site, cache)
    write_outputs(site, cache)
    print(f'details: {done} read, {errors} errors, {len(todo) - done} left for later runs')
    return True


def main(argv=None):
    ap = argparse.ArgumentParser()
    ap.add_argument('--site', default='site')
    ap.add_argument('--max-new', type=int, default=5000, help='cap on petitions looked up this run')
    ap.add_argument('--max-minutes', type=float, default=150, help='stop cleanly after this long')
    ap.add_argument('--dry-run', action='store_true', help='count what would be looked up, call nothing')
    a = ap.parse_args(argv)
    cases, today, t0 = Path(a.site) / 'cases', dt.date.today(), time.monotonic()

    cp = cases / 'below.json'
    # An unreadable cache stops the run: starting over would drop every link.
    cache = json.loads(cp.read_text(encoding='utf-8')) if cp.exists() else {}
    todo, n_pages = [], 0
    for f in cases.iterdir():
        m = PAGE_RX.match(f.name)
        if not m or int(m.group(1)) < MIN_TERM or int(m.group(2)) >= 5000:
            continue
        p = parse_posture(f.read_text(encoding='utf-8', errors='replace'))
        if not p:
            continue
        n_pages += 1
        dkt, key = f.stem, '|'.join([p['court'], ','.join(p['nums']), p['date']])
        if due(cache.get(dkt), key, today):
            todo.append((dkt, key, p))
    todo.sort(key=lambda t: dkt_order(t[0]), reverse=True)   # newest petitions first
    batch = todo[:a.max_new]
    print(f'{n_pages} paid petitions from the courts covered; {len(todo)} to look up '
          f'({len(batch)} this run)', flush=True)
    if a.dry_run:
        return 0
    token = os.getenv('COURTLISTENER_TOKEN', '').strip()
    if (batch or any(below_details.due(v, today, RETRY_DAYS) for v in cache.values())) and not token:
        print('COURTLISTENER_TOKEN is not set', file=sys.stderr)
        return 1

    client, found, missed, errors, streak = Client(token), 0, 0, 0, 0
    for i, (dkt, key, p) in enumerate(batch, 1):
        if time.monotonic() - t0 > a.max_minutes * 60:
            print(f'time budget reached; {len(batch) - i + 1} left for the next run')
            break
        try:
            hit = look_up(client, p)
        except Fatal as e:
            print(f'stopping: {e}', file=sys.stderr)
            write_outputs(Path(a.site), cache)
            return 1
        except RuntimeError as e:
            print(f'  {dkt}: {e}', file=sys.stderr, flush=True)
            errors, streak = errors + 1, streak + 1
            if streak >= 8:
                print('::warning::CourtListener is not answering; stopping until the next run')
                break
            continue
        streak = 0
        old = cache.get(dkt) or {}
        if hit:
            cache[dkt], found = {'key': key, **hit}, found + 1
        else:
            tries = old.get('tries', 0) + 1 if old.get('key') == key else 1
            cache[dkt], missed = {'key': key, 'tried': today.isoformat(), 'tries': tries}, missed + 1
        if i % 50 == 0:
            write_outputs(Path(a.site), cache)
            print(f'  {i}/{len(batch)}: {found} found, {missed} not, {errors} errors', flush=True)
    write_outputs(Path(a.site), cache)
    if streak < 8 and not read_details(client, Path(a.site), cache, today, t0 + a.max_minutes * 60):
        return 1
    total = sum(1 for v in cache.values() if v.get('id'))
    print(f'{found} found, {missed} not found, {errors} errors in {client.n} requests; '
          f'{total} petitions now link to the decision below')
    return 0


if __name__ == '__main__':
    sys.exit(main())
