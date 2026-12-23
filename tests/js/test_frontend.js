'use strict';

const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const vm = require('node:vm');

const ROOT = path.resolve(__dirname, '..', '..');
const S = require(path.join(ROOT, 'search.js'));
const Q = require(path.join(ROOT, 'qp.js'));
const W = require(path.join(ROOT, 'watch.js'));

function makeEl(id, extra = {}) {
  const listeners = {};
  let _innerHTML = '';
  let writes = 0;
  return Object.assign({
    id,
    value: '',
    checked: false,
    hidden: false,
    textContent: '',
    classList: {
      _set: new Set(),
      add(c) { this._set.add(c); },
      remove(c) { this._set.delete(c); },
      contains(c) { return this._set.has(c); }
    },
    attributes: {},
    setAttribute(k, v) { this.attributes[k] = String(v); },
    getAttribute(k) { return k in this.attributes ? this.attributes[k] : null; },
    removeAttribute(k) { delete this.attributes[k]; },
    querySelector() { return null; },
    querySelectorAll() { return []; },
    getBoundingClientRect() { return { left: 0, top: 0 }; },
    addEventListener(ev, fn) { (listeners[ev] = listeners[ev] || []).push(fn); },
    emit(ev, e = {}) { (listeners[ev] || []).forEach(fn => fn.call(this, e)); },
    get innerHTML() { return _innerHTML; },
    set innerHTML(v) { _innerHTML = String(v); writes++; },
    get _writes() { return writes; },
    resetWrites() { writes = 0; }
  }, extra);
}

test('all root browser scripts parse cleanly', () => {
  for (const file of ['analytics.js', 'below.js', 'justices_network.js', 'live.js', 'qp.js', 'search.js', 'watch.js']) {
    const src = fs.readFileSync(path.join(ROOT, file), 'utf8');
    assert.doesNotThrow(() => new vm.Script(src, { filename: file }), `${file} failed syntax check`);
  }
});

test('search.js: normalization, aliases, docket detection, and original-docket Terms', () => {
  assert.equal(S.normalise('Díaz-Colón v. United States'), 'diaz colon united states us');
  assert.equal(S.normalise('U.S. Dept. of Commerce'), 'us dept of commerce');
  assert.equal(S.looksLikeDocket('24-1046'), true);
  assert.equal(S.looksLikeDocket('No. 25A312'), true);
  assert.equal(S.looksLikeDocket('22O141'), true);
  assert.equal(S.looksLikeDocket('Wolford v. Lopez'), false);

  const orig = S.originalTerms({
    '22O141': { filed: '2013-01-08' },  // before July 1 -> OT2012
    '22O164': { filed: '2026-07-02' }   // on/after July 1 -> OT2026
  });
  assert.deepEqual(orig, { '22O141': 2012, '22O164': 2026 });
});

test('search.js: exact, prefix, reversed-party, typo, and paid-over-app ranking', () => {
  const index = {
    '23-477': 'United States v. Skrmetti',
    '25A312': 'Trump v. Cook',
    '25A999': 'Doe v. Skrmetti',
    '24-1046': 'Wolford v. Lopez',
    '22-451': 'Loper Bright Enterprises v. Raimondo',
    '26-5122': 'Díaz-Colón v. United States'
  };
  const E = S.build(index);

  // Docket forms
  assert.equal(S.query(E, '24-1046')[0].e.d, '24-1046');
  assert.equal(S.query(E, 'No. 241046')[0].e.d, '24-1046');
  assert.equal(S.query(E, '25a312')[0].e.d, '25A312');

  // Reversed party & prefix match
  assert.equal(S.query(E, 'lopez wolford')[0].e.d, '24-1046');
  assert.equal(S.query(E, 'wolf lop')[0].e.d, '24-1046');

  // Paid petition ranks above newer application with same surname
  assert.equal(S.query(E, 'Skrmetti')[0].e.d, '23-477');

  // Typo fallback & alias expansion
  assert.equal(S.query(E, 'Skermetti')[0].e.d, '23-477');
  assert.equal(S.query(E, 'US v Skrmetti')[0].e.d, '23-477');
  assert.equal(S.query(E, 'Loper Brigth')[0].e.d, '22-451');

  // Diacritics stripped
  assert.equal(S.query(E, 'Diaz Colon')[0].e.d, '26-5122');

  // Non-match
  assert.equal(S.query(E, 'xyzzyqq').length, 0);

  // Highlighting escapes HTML
  const hl = S.highlight('Alpha <script> v. Beta', ['alpha']);
  assert.ok(hl.includes('<mark>Alpha</mark>'));
  assert.ok(!hl.includes('<script>'));

  // Prefix-index path (E.K) matches brute-force scan (without E.K) identically
  const ENoK = E.slice();
  ENoK.T = E.T;
  ENoK.L = E.L;
  for (const probe of ['wolf lop', 'lopez wolford', 'Skrmetti', 'US v Skrmetti', 'Diaz Colon', 'Loper Brigth', 'xyzzyqq']) {
    const a = S.query(E, probe, 40).map(h => `${h.e.d}:${h.s}`);
    const b = S.query(ENoK, probe, 40).map(h => `${h.e.d}:${h.s}`);
    assert.deepEqual(a, b, `prefix-index results must match full scan for "${probe}"`);
  }
});

test('search.js browser wiring: combobox ARIA, outside-click dismissal, and refocus restore', async () => {
  const q = makeEl('cq');
  const r = makeEl('cres');
  const docListeners = {};
  const ctx = {
    window: null,
    document: {
      getElementById: id => ({ cq: q, cres: r })[id] || null,
      addEventListener(ev, fn) { (docListeners[ev] = docListeners[ev] || []).push(fn); }
    },
    fetch(url) {
      if (url.endsWith('search.json')) {
        return Promise.resolve({ ok: true, json: async () => ({ '25-1': 'Alpha v. Beta' }) });
      }
      return Promise.resolve({ ok: true, json: async () => ({}) });
    },
    setTimeout, clearTimeout, Promise, Date, Math, RegExp, Object, Array, String, Number, parseInt, encodeURIComponent,
    location: { href: '' }
  };
  ctx.window = ctx;
  vm.runInNewContext(fs.readFileSync(path.join(ROOT, 'search.js'), 'utf8'), ctx);

  assert.equal(q.getAttribute('role'), 'combobox');
  assert.equal(q.getAttribute('aria-controls'), 'cres');
  assert.equal(q.getAttribute('aria-expanded'), 'false');

  q.emit('focus');
  q.value = 'alpha';
  q.emit('input');
  await new Promise(res => setTimeout(res, 130));
  assert.equal(q.getAttribute('aria-expanded'), 'true');
  assert.ok(r.innerHTML.includes('Alpha'));

  // Clicking outside dismisses the dropdown while keeping the query text
  (docListeners.click || []).forEach(fn => fn({ target: makeEl('outside') }));
  assert.equal(q.getAttribute('aria-expanded'), 'false');
  assert.equal(r.innerHTML, '');
  assert.equal(q.value, 'alpha');

  // Refocusing restores the results without re-fetching
  q.emit('focus');
  assert.equal(q.getAttribute('aria-expanded'), 'true');
  assert.ok(r.innerHTML.includes('Alpha'));
});

test('search.js browser wiring: deduplicates in-flight fetches and recovers after failure', async () => {
  const q = makeEl('cq');
  const r = makeEl('cres');
  let searchFetches = 0;
  let resolveFirst;
  let failFirst = true;

  const ctx = {
    window: null,
    document: { getElementById: id => ({ cq: q, cres: r })[id] || null },
    fetch(url) {
      if (url.endsWith('search.json')) {
        searchFetches++;
        if (failFirst) {
          return new Promise(res => {
            resolveFirst = () => res({ ok: false, status: 503 });
          });
        }
        return Promise.resolve({ ok: true, json: async () => ({ '25-1': 'Alpha v. Beta' }) });
      }
      return Promise.resolve({ ok: true, json: async () => ({}) });
    },
    setTimeout, clearTimeout, Promise, Date, Math, RegExp, Object, Array, String, Number, parseInt, encodeURIComponent,
    location: { href: '' }
  };
  ctx.window = ctx;
  vm.runInNewContext(fs.readFileSync(path.join(ROOT, 'search.js'), 'utf8'), ctx);

  q.emit('focus');
  q.value = 'alpha';
  q.emit('input');
  assert.equal(searchFetches, 1, 'focus + input before resolution must only issue one fetch');

  // Fail first fetch, then verify a retry succeeds cleanly
  resolveFirst();
  await new Promise(res => setTimeout(res, 120));
  assert.equal(q.classList.contains('loading'), false);

  failFirst = false;
  q.emit('focus');
  await new Promise(res => setTimeout(res, 120));
  assert.equal(searchFetches, 2);
  assert.ok(r.innerHTML.includes('Alpha'));
});

test('qp.js: parse, search, filters, partial fallback, snippet escaping, nearFile', () => {
  const docs = [
    Q.makeDoc(['22-451', 'Loper Bright v. Raimondo', 'Administrative', 1,
      'Whether the Court should overrule Chevron deference to agency interpretations.']),
    Q.makeDoc(['21-869', 'Andy Warhol Foundation v. Goldsmith', 'Intellectual Property', 1,
      'Whether a work is transformative under the "fair use" doctrine in copyright law.']),
    Q.makeDoc(['25-5519', 'Smith v. United States', 'Criminal', 0,
      'Whether 18 U.S.C. § 922(g)(1) violates the Second Amendment after Bruen.'])
  ];

  // Quoted phrase with curly quotes
  const phr = Q.parse('\u201cfair use\u201d copyright');
  const r1 = Q.search(docs, phr, {});
  assert.equal(r1.total, 1);
  assert.equal(r1.hits[0].e.d, '21-869');

  // Statutory citation phrase
  const r2 = Q.search(docs, Q.parse('922(g)(1) bruen'), {});
  assert.equal(r2.total, 1);
  assert.equal(r2.hits[0].e.d, '25-5519');

  // Filters
  const r3 = Q.search(docs, Q.parse('overrule'), { filter: { granted: true, term: '22' } });
  assert.equal(r3.total, 1);
  assert.equal(Q.search(docs, Q.parse('bruen'), { filter: { granted: true } }).total, 0);

  // All-but-one partial fallback
  const fb = Q.search(docs, Q.parse('chevron overrule xyzzyqq'), {});
  assert.equal(fb.partial, true);
  assert.equal(fb.total, 1);
  assert.equal(Q.search(docs, Q.parse('chevron xyzzyqq qqzzyx'), {}).total, 0);

  // Snippet escaping & highlighting
  const sn = Q.snippet('Whether 18 U.S.C. § 922(g)(1) <b>violates</b> the Second Amendment.', Q.parse('922(g)(1) "second amendment"'));
  assert.match(sn, /<mark>922\(g\)\(1\)<\/mark>/);
  assert.match(sn, /<mark>Second<\/mark> <mark>Amendment\.<\/mark>/);
  assert.ok(!sn.includes('<b>'));

  assert.equal(Q.nearFile('25-170'), '25-1.json');
  assert.equal(Q.nearFile('25A12'), null);
});

test('qp.js browser wiring: cached shards run once per keystroke', async () => {
  const qpq = makeEl('qpq');
  const qpres = makeEl('qpres');
  const els = {
    qpq,
    qpres,
    qpstat: makeEl('qpstat'),
    qpmore: makeEl('qpmore'),
    qplike: makeEl('qplike'),
    qpterm: makeEl('qpterm'),
    qpsubj: makeEl('qpsubj'),
    qpgr: makeEl('qpgr'),
    qpsort: makeEl('qpsort')
  };
  const terms = [25, 24, 23, 22, 21];
  const ctx = {
    window: null,
    document: { getElementById: id => els[id] || null },
    location: { search: '', pathname: '/questions/' },
    history: { replaceState() {} },
    fetch(url) {
      if (url.endsWith('meta.json')) {
        return Promise.resolve({ ok: true, json: async () => ({ terms: terms.map(t => ({ t })) }) });
      }
      const m = /text\/(\d+)\.json$/.exec(url);
      if (m) {
        return Promise.resolve({
          ok: true,
          json: async () => [[`${m[1]}-1`, `Case ${m[1]}`, '', 0, `Whether commerce clause applies in OT${m[1]}.`]]
        });
      }
      return Promise.resolve({ ok: false, status: 404 });
    },
    setTimeout, clearTimeout, Promise, Date, Math, RegExp, Object, Array, String, Number, parseInt,
    encodeURIComponent, decodeURIComponent
  };
  ctx.window = ctx;
  vm.runInNewContext(fs.readFileSync(path.join(ROOT, 'qp.js'), 'utf8'), ctx);

  qpq.emit('focus');
  await new Promise(res => setTimeout(res, 60));
  qpres.resetWrites();

  qpq.value = 'commerce';
  qpq.emit('input');
  await new Promise(res => setTimeout(res, 220));
  assert.equal(qpres._writes, 1, 'cached shards must trigger exactly one render per keystroke');
  assert.ok(qpres.innerHTML.includes('Case 25'));
});

test('justices_network.js: renders cleanly at slider max (95%) with zero NaN', () => {
  const netData = {
    short: ['A', 'B', 'C'],
    names: ['Justice A', 'Justice B', 'Justice C'],
    judg: [[1, 0.95, 0.98], [0.95, 1, 0.70], [0.98, 0.70, 1]],
    full: [[1, 0.95, 0.96], [0.95, 1, 0.65], [0.96, 0.65, 1]],
    n: [[10, 10, 10], [10, 10, 10], [10, 10, 10]],
    in_maj: [0.9, 0.85, 0.8],
    portraits: {}
  };
  const jxSvg = makeEl('jx-svg');
  const jxThr = makeEl('jx-thr', { min: '40', max: '95', value: '50' });
  const jxEls = {
    'jx-net': makeEl('jx-net', { textContent: JSON.stringify(netData) }),
    'jx-svg': jxSvg,
    'jx-stage': makeEl('jx-stage'),
    'jx-tip': makeEl('jx-tip'),
    'jx-thr': jxThr,
    'jx-thrv': makeEl('jx-thrv')
  };
  const ctx = {
    window: null,
    document: {
      getElementById: id => jxEls[id] || null,
      querySelectorAll: () => []
    },
    JSON, Math, Object, Array, String, Number, parseInt
  };
  ctx.window = ctx;
  vm.runInNewContext(fs.readFileSync(path.join(ROOT, 'justices_network.js'), 'utf8'), ctx);
  assert.ok(!jxSvg.innerHTML.includes('NaN'));

  jxThr.value = '95';
  jxThr.emit('input');
  assert.ok(!jxSvg.innerHTML.includes('NaN'), 'slider at 95% must not produce NaN');
  assert.ok(jxSvg.innerHTML.includes("stroke-width='8.0'"));
  assert.ok(jxSvg.innerHTML.includes("tabindex='0' role='button'"));
});

test('justices_network.js: keyboard focus, Enter pin/unpin, Escape clear, and live tip', () => {
  const netData = {
    short: ['A', 'B', 'C'],
    names: ['Justice A', 'Justice B', 'Justice C'],
    judg: [[1, 0.90, 0.60], [0.90, 1, 0.70], [0.60, 0.70, 1]],
    full: [[1, 0.85, 0.55], [0.85, 1, 0.65], [0.55, 0.65, 1]],
    n: [[10, 10, 10], [10, 10, 10], [10, 10, 10]],
    in_maj: [0.9, 0.85, 0.8],
    portraits: {}
  };
  const nodes = [0, 1, 2].map(i => makeEl(`n${i}`, { attributes: { 'data-i': String(i) } }));
  const edges = [
    makeEl('e01', { attributes: { 'data-i': '0', 'data-j': '1' } }),
    makeEl('e12', { attributes: { 'data-i': '1', 'data-j': '2' } })
  ];
  const jxSvg = makeEl('jx-svg', {
    getBoundingClientRect() { return { left: 0, top: 0, width: 860, height: 560 }; },
    querySelectorAll(sel) { return sel === '.jx-node' ? nodes : sel === '.jx-edge' ? edges : []; }
  });
  const jxStage = makeEl('jx-stage', {
    getBoundingClientRect() { return { left: 0, top: 0, width: 860, height: 560 }; }
  });
  const jxTip = makeEl('jx-tip', { style: {} });
  const jxThr = makeEl('jx-thr', { min: '40', max: '95', value: '50' });
  const jxEls = {
    'jx-net': makeEl('jx-net', { textContent: JSON.stringify(netData) }),
    'jx-svg': jxSvg,
    'jx-stage': jxStage,
    'jx-tip': jxTip,
    'jx-thr': jxThr,
    'jx-thrv': makeEl('jx-thrv')
  };
  const ctx = {
    window: null,
    document: {
      getElementById: id => jxEls[id] || null,
      querySelectorAll: () => []
    },
    JSON, Math, Object, Array, String, Number, parseInt
  };
  ctx.window = ctx;
  vm.runInNewContext(fs.readFileSync(path.join(ROOT, 'justices_network.js'), 'utf8'), ctx);

  assert.equal(jxTip.getAttribute('role'), 'status');
  assert.equal(jxTip.getAttribute('aria-live'), 'polite');

  // Keyboard focus highlights node 0 and shows summary tooltip
  nodes[0].emit('focus');
  assert.equal(nodes[0].classList.contains('hot'), true);
  assert.equal(jxTip.classList.contains('on'), true);
  assert.ok(jxTip.textContent.includes('Justice A'));

  // Blur clears unpinned focus
  nodes[0].emit('blur');
  assert.equal(jxTip.classList.contains('on'), false);

  // Enter pins node 0 so blur keeps it active
  nodes[0].emit('keydown', { key: 'Enter', preventDefault() {} });
  assert.equal(nodes[0].getAttribute('aria-pressed'), 'true');
  nodes[0].emit('blur');
  assert.equal(jxTip.classList.contains('on'), true);

  // Escape unpins and clears
  nodes[0].emit('keydown', { key: 'Escape', preventDefault() {} });
  assert.equal(nodes[0].getAttribute('aria-pressed'), 'false');
  assert.equal(jxTip.classList.contains('on'), false);

  // Tap/click pins and stage click clears
  nodes[1].emit('click', { stopPropagation() {} });
  assert.equal(nodes[1].getAttribute('aria-pressed'), 'true');
  jxStage.emit('click');
  assert.equal(nodes[1].getAttribute('aria-pressed'), 'false');
  assert.equal(jxTip.classList.contains('on'), false);
});

test('watch.js: docket normalization, path parsing, and date helpers', () => {
  assert.equal(W.normalizeDocket('25-123'), '25-123');
  assert.equal(W.normalizeDocket('No. 25a312'), '25A312');
  assert.equal(W.normalizeDocket(' 22o158 '), '22O158');
  assert.equal(W.normalizeDocket('25m42'), '25M42');
  assert.equal(W.normalizeDocket('../etc/passwd'), '');
  assert.equal(W.normalizeDocket('<script>'), '');
  assert.equal(W.docketFromPath('/cases/25-123.html'), '25-123');
  assert.equal(W.docketFromPath('/cases/25A312.html'), '25A312');
  assert.equal(W.docketFromPath('/cases/index.html'), '');
  assert.equal(W.docketFromPath('/cases/ot25.html'), '');
  assert.equal(W.formatShortDate('2026-12-11'), 'Dec 11, 2026');
  assert.equal(W.parseHumanDate('Dec 4, 2026'), '2026-12-04');
  assert.equal(W.parseHumanDate('September 28, 2026'), '2026-09-28');
});

test('watch.js: storage adapter CRUD, notes, markSeen, and corrupt storage resilience', () => {
  const bag = {};
  const fakeStorage = {
    getItem(k) { return Object.prototype.hasOwnProperty.call(bag, k) ? bag[k] : null; },
    setItem(k, v) { bag[k] = String(v); }
  };
  const store = W.createLocalStore(fakeStorage);
  assert.deepEqual(store.load(), {});

  assert.equal(store.add('25-123', { caption: 'Doe v. Roe', today: '2026-12-01', lastSeen: '2026-12-01' }), true);
  assert.equal(store.add('not-a-docket'), false);
  assert.equal(store.has('25-123'), true);
  assert.equal(store.setNote('25-123', 'Watch for GVR'), true);
  assert.equal(store.load()['25-123'].note, 'Watch for GVR');

  // isUpdated fires only when status.ld advances past lastSeen
  assert.equal(W.isUpdated(store.load()['25-123'], { ld: '2026-12-01' }), false);
  assert.equal(W.isUpdated(store.load()['25-123'], { ld: '2026-12-04' }), true);
  assert.equal(store.markSeen('25-123', '2026-12-04'), true);
  assert.equal(W.isUpdated(store.load()['25-123'], { ld: '2026-12-04' }), false);

  const removed = store.remove('25-123');
  assert.equal(removed.note, 'Watch for GVR');
  assert.equal(store.has('25-123'), false);

  // Corrupt JSON does not throw
  bag[W.STORAGE_KEY] = '{not valid json';
  assert.deepEqual(store.load(), {});
});

test('watch.js: priority sorting puts updated first, then soonest upcoming, then active', () => {
  const rows = [
    { dkt: '24-100', saved: { savedAt: '2026-11-01' }, status: { k: 'decided', ld: '2026-11-10' }, updated: false },
    { dkt: '25-200', saved: { savedAt: '2026-11-02' }, status: { k: 'active', nd: '2026-12-18', ld: '2026-11-15' }, updated: false },
    { dkt: '25-300', saved: { savedAt: '2026-11-03' }, status: { k: 'active', nd: '2026-12-11', ld: '2026-11-12' }, updated: false },
    { dkt: '25-400', saved: { savedAt: '2026-11-04' }, status: { k: 'active', ld: '2026-12-04' }, updated: true }
  ];
  const sorted = W.sortCases(rows, 'priority', '2026-12-04');
  assert.deepEqual(sorted.map(r => r.dkt), ['25-400', '25-300', '25-200', '24-100']);
  assert.deepEqual(W.sortCases(rows, 'docket', '2026-12-04').map(r => r.dkt), ['25-400', '25-300', '25-200', '24-100']);
});

test('watch.js: Tier 2 share hash encode/decode sanitizes dockets and preserves title', () => {
  const h = W.encodeShareHash(['25-123', '25a45', '25-123', 'evil<script>'], 'OT26 Tech Cases');
  assert.equal(h, '#cases=25-123,25A45&title=OT26%20Tech%20Cases');
  const parsed = W.parseShareHash(h);
  assert.deepEqual(parsed, { dockets: ['25-123', '25A45'], title: 'OT26 Tech Cases' });
  assert.equal(W.parseShareHash('#cases=bad,nope'), null);
  assert.equal(W.parseShareHash(''), null);
});

test('watch.js: Tier 2 .ics export emits RFC 5545 events only for upcoming dates', () => {
  const rows = [
    {
      dkt: '25-123', caption: 'Alpha, Inc. v. Beta',
      saved: { note: 'Check amici; important' },
      status: { c: 'Alpha, Inc. v. Beta', s: 'Relisted', nd: '2026-12-11', nl: 'Conference' }
    },
    {
      dkt: '25-100', caption: 'Past Case',
      saved: {},
      status: { c: 'Past Case', s: 'Pending', nd: '2026-11-01', nl: 'Conference' }
    }
  ];
  const ics = W.buildIcs(rows, '2026-12-04', '20261204T120000Z');
  assert.ok(ics.startsWith('BEGIN:VCALENDAR\r\n'));
  assert.ok(ics.includes('DTSTART;VALUE=DATE:20261211\r\n'));
  assert.ok(ics.includes('DTEND;VALUE=DATE:20261212\r\n'));
  assert.ok(ics.includes('SUMMARY:SCOTUS Conference: Alpha\\, Inc. v. Beta (No. 25-123)\r\n'));
  assert.ok(ics.includes('Check amici\\; important'));
  assert.ok(!ics.includes('25-100'));
  assert.equal(W.buildIcs([rows[1]], '2026-12-04'), null);
});

test('watch.js: Tier 2 JSON backup export and safe import merge', () => {
  const cur = {
    '25-123': { savedAt: '2026-11-01', lastSeen: '2026-11-10', note: 'Keep my note', caption: 'A v. B' }
  };
  const backup = W.exportBackup({
    '25-123': { savedAt: '2026-11-01', lastSeen: '2026-12-01', note: 'Other note', caption: 'A v. B' },
    '25A99':  { savedAt: '2026-12-02', lastSeen: '2026-12-02', note: 'Stay app', caption: 'C v. D' }
  }, new Date('2026-12-04T12:00:00Z'));

  const res = W.mergeImport(cur, backup, new Date('2026-12-04T12:00:00Z'));
  assert.equal(res.invalid, false);
  assert.equal(res.added, 1);
  assert.equal(res.updated, 1);
  // Existing non-empty note is preserved while newer lastSeen advances
  assert.equal(res.merged['25-123'].note, 'Keep my note');
  assert.equal(res.merged['25-123'].lastSeen, '2026-12-01');
  assert.equal(res.merged['25A99'].note, 'Stay app');
  assert.equal(W.mergeImport(cur, null).invalid, true);
});

test('watch.js: quick-add matcher ranks exact docket ahead of caption match', () => {
  const idx = {
    '23-477': 'United States v. Skrmetti',
    '25-123': 'Alpha v. Beta',
    '25-1234': 'Gamma v. Delta'
  };
  const hits = W.matchSearchIndex(idx, '25-123', 5);
  assert.equal(hits[0].d, '25-123');
  assert.equal(W.matchSearchIndex(idx, 'skrmetti', 5)[0].d, '23-477');
});

// ---- below.js -----------------------------------------------------------------
const B = require(path.join(ROOT, 'below.js'));
const POSTURE = 'Paid petition \u00b7 United States Court of Appeals for the Fourth Circuit, No. 23-2235 \u00b7 judgment June 3, 2025';

// Run below.js as a case page would; resolves to the posture line's children.
async function runBelow({ pathname = '/cases/25-767.html', posture = POSTURE, files = {}, times = 1 } = {}) {
  const added = [], asked = [];
  const line = { textContent: posture, parentNode: { insertBefore(n) { added.push(n); } } };
  const window = { location: { pathname } };
  const ctx = vm.createContext({
    window,
    document: {
      querySelector: () => line,
      createElement: tag => ({ tag, kids: [], appendChild(n) { this.kids.push(n); } }),
      createTextNode: text => ({ text })
    },
    fetch: async u => {
      asked.push(u);
      return u in files ? { ok: true, json: async () => files[u] } : { ok: false };
    }
  });
  const src = fs.readFileSync(path.join(ROOT, 'below.js'), 'utf8');
  for (let i = 0; i < times; i++) vm.runInContext(src, ctx);
  await new Promise(r => setTimeout(r, 5));
  return { added, asked };
}

test('below.js: docket, file and URL helpers', () => {
  assert.equal(B.docketOf('/cases/25-767.html'), '25-767');
  assert.equal(B.docketOf('/cases/25-767'), '25-767');
  assert.equal(B.docketOf('/cases/25A767.html'), null);
  assert.equal(B.belowFile('25-767'), '25-7.json');
  assert.equal(B.belowFile('26-5'), '26-0.json');
  assert.equal(B.belowFile('24-767'), null);   // no files before OT2025
  assert.equal(B.belowFile('25-5767'), null);  // IFP
  assert.equal(B.opinionURL([10598451, 'a-v-b']), 'https://www.courtlistener.com/opinion/10598451/a-v-b/');
  assert.equal(B.opinionURL([1, '../../evil']), null);
  assert.equal(B.opinionURL(undefined), null);
});

test('below.js: links a matched petition once, even when loaded twice', async () => {
  const files = { '/cases/below/25-7.json': { '25-767': [10598451, 'a-v-b'] } };
  const { added, asked } = await runBelow({ files, times: 2 });
  assert.deepEqual(asked, ['/cases/below/25-7.json']);
  assert.equal(added.length, 1);
  const [a, text] = added[0].kids;
  assert.equal(a.href, 'https://www.courtlistener.com/opinion/10598451/a-v-b/');
  assert.equal(a.rel, 'noopener');
  assert.equal(text.text, ' (CourtListener)');
});

test('below.js: says only what is recorded of the decision', async () => {
  const say = about => B.describe([1, 'a', about]);
  assert.equal(say({ s: 'published', by: 'Porter', dis: [['Roth', 0]] }), 'published, opinion by Judge Porter; Judge Roth dissented');
  assert.equal(say({ s: 'published', by: 'per curiam', dis: [['Lynch', 1]] }), 'published, per curiam; Judge Lynch dissented in part');
  assert.equal(say({ s: 'unpublished' }), 'unpublished');
  assert.equal(say({ by: 'Oxley', dis: [['McDermott', 0]] }), 'opinion by Oxley; McDermott dissented');
  assert.equal(say({ s: 'published', by: 'Graber', dis: [['Nelson', 0], ['', 0]] }), 'published, opinion by Judge Graber, with dissents');
  assert.equal(say({ by: 'Kelsey', dis: [['', 0]] }), 'opinion by Kelsey, with a dissent');
  assert.equal(say({ dis: [['', 0]] }), 'with a dissent');
  assert.equal(say({}), '');
  assert.equal(B.describe([1, 'a']), '');
  assert.equal(B.describe(undefined), '');
  const { added } = await runBelow({ files: { '/cases/below/25-7.json': { '25-767': [5, 'a-v-b', { s: 'unpublished' }] } } });
  assert.equal(added[0].kids[1].text, ': unpublished (CourtListener)');
});

test('below.js: leaves an unmatched or ineligible page alone', async () => {
  assert.equal((await runBelow({ files: { '/cases/below/25-7.json': {} } })).added.length, 0);
  assert.equal((await runBelow()).added.length, 0);   // no file: 404
  const line = 'Paid petition \u00b7 Supreme Court of Ohio, No. 2024-1 \u00b7 judgment June 3, 2025';
  assert.equal((await runBelow({ posture: line })).asked.length, 1);   // state courts too
  assert.equal((await runBelow({ posture: line.replace('Paid', 'IFP') })).asked.length, 0);
  assert.equal((await runBelow({ posture: line.split(' \u00b7 judgment')[0] })).asked.length, 0);
});
