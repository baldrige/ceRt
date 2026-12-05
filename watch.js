// watch.js --------------------------------------------------------------------
// Client-side Saved Cases / Watchlist for supremecourt.report.
//
// Zero backend, zero cookies, zero login:
//   * Stores followed dockets, lastSeen dates and private notes in localStorage
//     behind a small storage adapter (so a future sync backend can plug in
//     without changing the UI).
//   * Joins local saves against /cases/watch_status.json (falling back to
//     /cases/search.json for older back-catalog dockets) to show live posture,
//     upcoming Court dates, grant forecasts, and "Updated" badges.
//   * Tier 2 portability: shareable URL hash lists (#cases=...), RFC 5545 .ics
//     calendar export, and JSON backup/import.
//
// Pure helpers are exported under module.exports for Node unit tests.
(function (root, factory) {
  var api = factory();
  if (typeof module === 'object' && module.exports) {
    module.exports = api;
  }
  if (typeof window !== 'undefined' && typeof document !== 'undefined') {
    window.SCRWatch = api;
    window.__scrWatchLoaded = true;
    if (document.readyState === 'loading') {
      document.addEventListener('DOMContentLoaded', api.boot);
    } else {
      api.boot();
    }
  }
})(typeof globalThis !== 'undefined' ? globalThis : this, function () {
  'use strict';

  var STORAGE_KEY = 'scr_watchlist_v1';
  var DOCKET_RE = /^\d{2}(?:-\d{1,5}|[AOM]\d{1,5})$/i;
  var ISO_DATE_RE = /^\d{4}-\d{2}-\d{2}$/;
  var MONTHS = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun',
                'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'];
  var MAX_NOTE = 280;
  var MAX_TITLE = 80;
  var MAX_IMPORT = 500;

  // ---- Pure helpers ---------------------------------------------------------

  function todayIso(now) {
    var d = now instanceof Date ? now : new Date();
    var y = d.getFullYear();
    var m = String(d.getMonth() + 1).padStart(2, '0');
    var day = String(d.getDate()).padStart(2, '0');
    return y + '-' + m + '-' + day;
  }

  function normalizeDocket(raw) {
    if (typeof raw !== 'string') return '';
    var s = raw.trim().replace(/^No\.?\s*/i, '').replace(/\s+/g, '');
    if (!DOCKET_RE.test(s)) return '';
    return s.replace(/[aom]/i, function (ch) { return ch.toUpperCase(); });
  }

  function isValidDocket(raw) {
    return normalizeDocket(raw) !== '';
  }

  function docketFromPath(pathname) {
    if (typeof pathname !== 'string') return '';
    var m = pathname.match(/\/cases\/([^/?#]+)\.html$/i);
    if (!m) return '';
    var d = decodeURIComponent(m[1]);
    return normalizeDocket(d);
  }

  function escHtml(s) {
    return String(s == null ? '' : s)
      .replace(/&/g, '&amp;')
      .replace(/</g, '&lt;')
      .replace(/>/g, '&gt;')
      .replace(/"/g, '&quot;')
      .replace(/'/g, '&#39;');
  }

  function formatShortDate(iso) {
    if (!iso || !ISO_DATE_RE.test(iso)) return '';
    var p = iso.split('-');
    var y = parseInt(p[0], 10);
    var mo = parseInt(p[1], 10) - 1;
    var da = parseInt(p[2], 10);
    if (mo < 0 || mo > 11 || da < 1 || da > 31) return '';
    return MONTHS[mo] + ' ' + da + ', ' + y;
  }

  function formatCompactDate(iso) {
    if (!iso || !ISO_DATE_RE.test(iso)) return '';
    var p = iso.split('-');
    var mo = parseInt(p[1], 10) - 1;
    var da = parseInt(p[2], 10);
    if (mo < 0 || mo > 11 || da < 1 || da > 31) return '';
    return MONTHS[mo] + ' ' + da;
  }

  function parseHumanDate(str) {
    if (typeof str !== 'string') return '';
    var s = str.trim();
    if (ISO_DATE_RE.test(s)) return s;
    var m = s.match(/^([A-Z][a-z]{2})[a-z]*\.?\s+(\d{1,2}),?\s+(\d{4})$/);
    if (!m) return '';
    var mo = MONTHS.indexOf(m[1]);
    if (mo < 0) return '';
    return m[3] + '-' + String(mo + 1).padStart(2, '0') + '-' + String(parseInt(m[2], 10)).padStart(2, '0');
  }

  function isUpdated(savedRec, statusRec) {
    if (!savedRec || !statusRec || !statusRec.ld || !ISO_DATE_RE.test(statusRec.ld)) return false;
    var baseline = savedRec.lastSeen && ISO_DATE_RE.test(savedRec.lastSeen)
      ? savedRec.lastSeen
      : (savedRec.savedAt && ISO_DATE_RE.test(savedRec.savedAt) ? savedRec.savedAt : '');
    if (!baseline) return false;
    return statusRec.ld > baseline;
  }

  function docketSortKey(dkt) {
    var m = String(dkt).match(/^(\d{2})([-AOM])(\d+)$/i);
    if (!m) return [0, 0, 0];
    var bucket = m[2] === '-' ? 3 : (m[2].toUpperCase() === 'A' ? 2 : 1);
    return [parseInt(m[1], 10), bucket, parseInt(m[3], 10)];
  }

  function compareDocketsDesc(a, b) {
    var ka = docketSortKey(a);
    var kb = docketSortKey(b);
    for (var i = 0; i < 3; i++) {
      if (ka[i] !== kb[i]) return kb[i] - ka[i];
    }
    return a < b ? -1 : (a > b ? 1 : 0);
  }

  function sortCases(rows, mode, today) {
    var td = today || todayIso();
    var copy = rows.slice();
    copy.sort(function (a, b) {
      if (mode === 'docket') return compareDocketsDesc(a.dkt, b.dkt);
      if (mode === 'saved') {
        var sa = a.saved.savedAt || '';
        var sb = b.saved.savedAt || '';
        if (sa !== sb) return sa < sb ? 1 : -1;
        return compareDocketsDesc(a.dkt, b.dkt);
      }
      if (mode === 'recent') {
        var la = (a.status && a.status.ld) || '';
        var lb = (b.status && b.status.ld) || '';
        if (la !== lb) return la < lb ? 1 : -1;
        return compareDocketsDesc(a.dkt, b.dkt);
      }
      // Default: 'priority' -- updated first, then soonest upcoming date,
      // then active before decided, then most recent docket action.
      if (a.updated !== b.updated) return a.updated ? -1 : 1;
      var na = a.status && a.status.nd && a.status.nd >= td ? a.status.nd : '';
      var nb = b.status && b.status.nd && b.status.nd >= td ? b.status.nd : '';
      if (na && nb && na !== nb) return na < nb ? -1 : 1;
      if (na !== nb) return na ? -1 : 1;
      var aa = !a.status || a.status.k !== 'decided';
      var ab = !b.status || b.status.k !== 'decided';
      if (aa !== ab) return aa ? -1 : 1;
      var da = (a.status && a.status.ld) || a.saved.savedAt || '';
      var db = (b.status && b.status.ld) || b.saved.savedAt || '';
      if (da !== db) return da < db ? 1 : -1;
      return compareDocketsDesc(a.dkt, b.dkt);
    });
    return copy;
  }

  // ---- Tier 2: Share URL hash (#cases=...) ----------------------------------

  function encodeShareHash(dockets, title) {
    var seen = Object.create(null);
    var clean = [];
    for (var i = 0; i < (dockets || []).length; i++) {
      var d = normalizeDocket(dockets[i]);
      if (d && !seen[d]) {
        seen[d] = true;
        clean.push(d);
      }
    }
    if (!clean.length) return '';
    var h = '#cases=' + clean.join(',');
    var t = typeof title === 'string' ? title.trim().slice(0, MAX_TITLE) : '';
    if (t) h += '&title=' + encodeURIComponent(t);
    return h;
  }

  function parseShareHash(hash) {
    if (typeof hash !== 'string' || !hash) return null;
    var raw = hash.charAt(0) === '#' ? hash.slice(1) : hash;
    if (!raw) return null;
    var parts = raw.split('&');
    var dockets = [];
    var seen = Object.create(null);
    var title = '';
    for (var i = 0; i < parts.length; i++) {
      var eq = parts[i].indexOf('=');
      if (eq < 0) continue;
      var k = parts[i].slice(0, eq).toLowerCase();
      var v = parts[i].slice(eq + 1);
      if (k === 'cases') {
        var decoded = '';
        try { decoded = decodeURIComponent(v); } catch (_) { decoded = v; }
        var items = decoded.split(',');
        for (var j = 0; j < items.length; j++) {
          var d = normalizeDocket(items[j]);
          if (d && !seen[d] && dockets.length < MAX_IMPORT) {
            seen[d] = true;
            dockets.push(d);
          }
        }
      } else if (k === 'title') {
        try { title = decodeURIComponent(v.replace(/\+/g, ' ')).trim().slice(0, MAX_TITLE); }
        catch (_) { title = ''; }
      }
    }
    if (!dockets.length) return null;
    return { dockets: dockets, title: title };
  }

  // ---- Tier 2: RFC 5545 iCalendar (.ics) export -----------------------------

  function icsEscape(s) {
    return String(s == null ? '' : s)
      .replace(/\\/g, '\\\\')
      .replace(/\r?\n/g, '\\n')
      .replace(/;/g, '\\;')
      .replace(/,/g, '\\,');
  }

  function addOneDayIso(iso) {
    var p = iso.split('-');
    var dt = new Date(Date.UTC(parseInt(p[0], 10), parseInt(p[1], 10) - 1, parseInt(p[2], 10) + 1));
    return dt.getUTCFullYear() +
      String(dt.getUTCMonth() + 1).padStart(2, '0') +
      String(dt.getUTCDate()).padStart(2, '0');
  }

  function buildIcs(rows, today, stampIso) {
    var td = today || todayIso();
    var events = [];
    for (var i = 0; i < (rows || []).length; i++) {
      var r = rows[i];
      if (!r || !r.status || !r.status.nd || !ISO_DATE_RE.test(r.status.nd)) continue;
      if (r.status.nd < td) continue;
      var dkt = normalizeDocket(r.dkt);
      if (!dkt) continue;
      var start = r.status.nd.replace(/-/g, '');
      var end = addOneDayIso(r.status.nd);
      var label = r.status.nl || 'Court date';
      var cap = r.caption || r.status.c || dkt;
      var url = 'https://supremecourt.report/cases/' + encodeURIComponent(dkt) + '.html';
      var desc = 'Supreme Court ' + label + ' for ' + cap + ' (No. ' + dkt + ').';
      if (r.status.s) desc += ' Status: ' + r.status.s + '.';
      if (r.saved && r.saved.note) desc += ' Note: ' + r.saved.note;
      desc += ' ' + url;
      events.push([
        'BEGIN:VEVENT',
        'UID:scr-' + dkt + '-' + start + '@supremecourt.report',
        'DTSTAMP:' + (stampIso || (td.replace(/-/g, '') + 'T120000Z')),
        'DTSTART;VALUE=DATE:' + start,
        'DTEND;VALUE=DATE:' + end,
        'SUMMARY:' + icsEscape('SCOTUS ' + label + ': ' + cap + ' (No. ' + dkt + ')'),
        'DESCRIPTION:' + icsEscape(desc),
        'URL:' + url,
        'END:VEVENT'
      ].join('\r\n'));
    }
    if (!events.length) return null;
    return [
      'BEGIN:VCALENDAR',
      'VERSION:2.0',
      'PRODID:-//Supreme Court Report//Saved Cases//EN',
      'CALSCALE:GREGORIAN',
      'X-WR-CALNAME:Supreme Court Report Watchlist',
      events.join('\r\n'),
      'END:VCALENDAR',
      ''
    ].join('\r\n');
  }

  // ---- Tier 2: JSON backup export & import merge ----------------------------

  function exportBackup(casesMap, now) {
    var out = {};
    var keys = Object.keys(casesMap || {}).sort(compareDocketsDesc);
    for (var i = 0; i < keys.length; i++) {
      var d = normalizeDocket(keys[i]);
      if (!d) continue;
      var rec = casesMap[keys[i]] || {};
      out[d] = {
        savedAt: ISO_DATE_RE.test(rec.savedAt || '') ? rec.savedAt : todayIso(now),
        lastSeen: ISO_DATE_RE.test(rec.lastSeen || '') ? rec.lastSeen : '',
        note: typeof rec.note === 'string' ? rec.note.slice(0, MAX_NOTE) : '',
        caption: typeof rec.caption === 'string' ? rec.caption.slice(0, 200) : ''
      };
    }
    return {
      version: 1,
      source: 'supremecourt.report',
      exportedAt: todayIso(now),
      cases: out
    };
  }

  function mergeImport(currentCases, payload, now) {
    var merged = Object.assign({}, currentCases || {});
    var td = todayIso(now);
    var added = 0;
    var updated = 0;
    var incoming = null;

    if (payload && typeof payload === 'object') {
      if (payload.cases && typeof payload.cases === 'object' && !Array.isArray(payload.cases)) {
        incoming = payload.cases;
      } else if (Array.isArray(payload.dockets)) {
        incoming = {};
        for (var i = 0; i < payload.dockets.length; i++) incoming[payload.dockets[i]] = {};
      } else if (!Array.isArray(payload)) {
        incoming = payload;
      }
    }
    if (!incoming) return { merged: merged, added: 0, updated: 0, invalid: true };

    var keys = Object.keys(incoming);
    var count = 0;
    for (var j = 0; j < keys.length && count < MAX_IMPORT; j++) {
      var d = normalizeDocket(keys[j]);
      if (!d) continue;
      count++;
      var src = incoming[keys[j]] && typeof incoming[keys[j]] === 'object' ? incoming[keys[j]] : {};
      var note = typeof src.note === 'string' ? src.note.trim().slice(0, MAX_NOTE) : '';
      var cap = typeof src.caption === 'string' ? src.caption.trim().slice(0, 200) : '';
      var savedAt = ISO_DATE_RE.test(src.savedAt || '') ? src.savedAt : td;
      var lastSeen = ISO_DATE_RE.test(src.lastSeen || '') ? src.lastSeen : '';

      if (!merged[d]) {
        merged[d] = { savedAt: savedAt, lastSeen: lastSeen || savedAt, note: note, caption: cap };
        added++;
      } else {
        var cur = Object.assign({}, merged[d]);
        var changed = false;
        if (!cur.note && note) { cur.note = note; changed = true; }
        if (!cur.caption && cap) { cur.caption = cap; changed = true; }
        if (lastSeen && (!cur.lastSeen || lastSeen > cur.lastSeen)) { cur.lastSeen = lastSeen; changed = true; }
        if (changed) { merged[d] = cur; updated++; }
      }
    }
    return { merged: merged, added: added, updated: updated, invalid: false };
  }

  // ---- Storage Adapter (swappable for future Tier 3 sync) -------------------

  function createLocalStore(storage) {
    var mem = { v: 1, cases: {} };
    function getStorage() {
      if (storage) return storage;
      try { return typeof window !== 'undefined' ? window.localStorage : null; }
      catch (_) { return null; }
    }
    function load() {
      var st = getStorage();
      if (!st) return Object.assign({}, mem.cases);
      try {
        var raw = st.getItem(STORAGE_KEY);
        if (!raw) return {};
        var parsed = JSON.parse(raw);
        if (!parsed || typeof parsed !== 'object' || !parsed.cases || typeof parsed.cases !== 'object') {
          return {};
        }
        var clean = {};
        var ks = Object.keys(parsed.cases);
        for (var i = 0; i < ks.length; i++) {
          var d = normalizeDocket(ks[i]);
          if (!d) continue;
          var r = parsed.cases[ks[i]] || {};
          clean[d] = {
            savedAt: ISO_DATE_RE.test(r.savedAt || '') ? r.savedAt : todayIso(),
            lastSeen: ISO_DATE_RE.test(r.lastSeen || '') ? r.lastSeen : '',
            note: typeof r.note === 'string' ? r.note.slice(0, MAX_NOTE) : '',
            caption: typeof r.caption === 'string' ? r.caption.slice(0, 200) : ''
          };
        }
        mem.cases = clean;
        return clean;
      } catch (_) {
        return Object.assign({}, mem.cases);
      }
    }
    function save(casesMap) {
      mem = { v: 1, cases: Object.assign({}, casesMap || {}) };
      var st = getStorage();
      if (!st) return false;
      try {
        st.setItem(STORAGE_KEY, JSON.stringify(mem));
        return true;
      } catch (_) {
        return false;
      }
    }
    return {
      load: load,
      save: save,
      has: function (dkt) {
        var d = normalizeDocket(dkt);
        return !!(d && load()[d]);
      },
      add: function (dkt, opts) {
        var d = normalizeDocket(dkt);
        if (!d) return false;
        var map = load();
        var o = opts || {};
        var td = o.today || todayIso();
        var existing = map[d];
        map[d] = {
          savedAt: (existing && existing.savedAt) || td,
          lastSeen: (o.lastSeen && ISO_DATE_RE.test(o.lastSeen))
            ? o.lastSeen
            : ((existing && existing.lastSeen) || td),
          note: typeof o.note === 'string' ? o.note.slice(0, MAX_NOTE) : ((existing && existing.note) || ''),
          caption: (o.caption || (existing && existing.caption) || '').slice(0, 200)
        };
        save(map);
        return true;
      },
      remove: function (dkt) {
        var d = normalizeDocket(dkt);
        if (!d) return null;
        var map = load();
        var prev = map[d] || null;
        if (prev) {
          delete map[d];
          save(map);
        }
        return prev;
      },
      setNote: function (dkt, note) {
        var d = normalizeDocket(dkt);
        var map = load();
        if (!d || !map[d]) return false;
        map[d].note = String(note == null ? '' : note).trim().slice(0, MAX_NOTE);
        save(map);
        return true;
      },
      markSeen: function (dkt, seenDate) {
        var d = normalizeDocket(dkt);
        var map = load();
        if (!d || !map[d]) return false;
        var dt = (seenDate && ISO_DATE_RE.test(seenDate)) ? seenDate : todayIso();
        if (!map[d].lastSeen || dt > map[d].lastSeen) {
          map[d].lastSeen = dt;
          save(map);
          return true;
        }
        return false;
      }
    };
  }

  // ---- Lightweight quick-add matcher for /saved.html ------------------------

  function matchSearchIndex(idx, query, limit) {
    var q = String(query || '').trim().toLowerCase();
    if (!q || !idx) return [];
    var lim = limit || 10;
    var qNorm = q.replace(/^no\.?\s*/, '').replace(/\s+/g, '');
    var tokens = q.split(/\s+/).filter(Boolean);
    var scored = [];
    var keys = Object.keys(idx);
    for (var i = 0; i < keys.length; i++) {
      var d = keys[i];
      var cap = String(idx[d] || '');
      var dl = d.toLowerCase();
      var cl = cap.toLowerCase();
      var score = 0;
      if (dl === qNorm) score = 100;
      else if (dl.indexOf(qNorm) === 0) score = 80;
      else if (cl.indexOf(q) === 0) score = 60;
      else if (tokens.every(function (t) { return cl.indexOf(t) >= 0 || dl.indexOf(t) >= 0; })) {
        score = cl.indexOf(q) >= 0 ? 45 : 30;
      }
      if (score > 0) scored.push({ d: d, c: cap, s: score });
    }
    scored.sort(function (a, b) {
      if (a.s !== b.s) return b.s - a.s;
      return compareDocketsDesc(a.d, b.d);
    });
    return scored.slice(0, lim);
  }

  // ---- Browser runtime ------------------------------------------------------

  var _statusPromise = null;
  var _searchPromise = null;

  function fetchJson(url) {
    return fetch(url).then(function (r) {
      if (!r.ok) throw new Error('HTTP ' + r.status);
      return r.json();
    });
  }

  function loadWatchStatus() {
    if (!_statusPromise) {
      _statusPromise = fetchJson('/cases/watch_status.json').catch(function () { return {}; });
    }
    return _statusPromise;
  }

  function loadSearchIndex() {
    if (!_searchPromise) {
      _searchPromise = fetchJson('/cases/search.json').catch(function () { return {}; });
    }
    return _searchPromise;
  }

  function trackEvent(name, params) {
    try {
      if (typeof window !== 'undefined' && typeof window.gtag === 'function') {
        window.gtag('event', name, params || {});
      }
    } catch (_) {}
  }

  function injectFallbackCss() {
    if (document.getElementById('scr-watch-css')) return;
    var st = document.createElement('style');
    st.id = 'scr-watch-css';
    // Uses only site CSS custom properties defined in cases/style.css & page_style.R
    // so there are zero hardcoded palette colours outside R/palette.R.
    st.textContent =
      '.kicker.has-wbtn{display:flex;align-items:baseline;justify-content:space-between;flex-wrap:wrap;gap:.45rem 1rem}' +
      '.wbtn{font:600 .7rem/1 "Newsreader",Georgia,serif;letter-spacing:.14em;text-transform:uppercase;' +
      'padding:.36rem .7rem;border:1px solid var(--rule);background:var(--panel);color:var(--ink-soft);' +
      'cursor:pointer;display:inline-flex;align-items:center;gap:.35rem;vertical-align:baseline}' +
      '.wbtn:hover{border-color:var(--accent);color:var(--accent)}' +
      '.wbtn:focus-visible{outline:2px solid var(--accent);outline-offset:2px}' +
      '.wbtn[aria-pressed="true"]{background:var(--accent);border-color:var(--accent);color:var(--panel)}' +
      '.wbtn-star{font-size:.88em;line-height:1}' +
      '.snav-badge{font-variant-numeric:tabular-nums;font-size:.78em;color:var(--accent);margin-left:.3rem}';
    document.head.appendChild(st);
  }

  function updateMastheadBadge(store) {
    var count = Object.keys(store.load()).length;
    var link = document.querySelector('.snav-drop a[href="/saved.html"]');
    if (!link) return;
    var existing = link.querySelector('.snav-badge');
    if (count > 0) {
      if (!existing) {
        existing = document.createElement('span');
        existing.className = 'snav-badge';
        link.appendChild(existing);
      }
      existing.textContent = '(' + count + ')';
    } else if (existing) {
      existing.remove();
    }
  }

  function renderFollowButton(btn, saved) {
    btn.setAttribute('aria-pressed', saved ? 'true' : 'false');
    btn.innerHTML = '<span class="wbtn-star" aria-hidden="true">' + (saved ? '\u2605' : '\u2606') +
      '</span> ' + (saved ? 'Following' : 'Follow');
    btn.title = saved ? 'Remove from Saved Cases' : 'Save this case to follow updates';
  }

  function mountCaseButton(store, dkt) {
    var kicker = document.querySelector('main.case .kicker');
    if (!kicker || document.getElementById('scr-follow-btn')) return null;
    injectFallbackCss();

    // Wrap existing kicker children so flex justify-content pushes the Follow
    // button cleanly to the right edge of the broadsheet column.
    if (!kicker.querySelector('.kicker-txt')) {
      var wrap = document.createElement('span');
      wrap.className = 'kicker-txt';
      while (kicker.firstChild) wrap.appendChild(kicker.firstChild);
      kicker.appendChild(wrap);
    }
    kicker.classList.add('has-wbtn');

    var h1 = document.querySelector('main.case h1');
    var caption = h1 ? h1.textContent.trim() : dkt;

    // Latest proceedings date visible on the page (first .tl-date or max).
    var pageDate = '';
    var dates = document.querySelectorAll('.timeline .tl-date');
    for (var i = 0; i < dates.length; i++) {
      var parsed = parseHumanDate(dates[i].textContent);
      if (parsed && parsed > pageDate) pageDate = parsed;
    }

    // Visiting a followed case page marks it seen through its latest entry.
    if (store.has(dkt) && pageDate) {
      store.markSeen(dkt, pageDate);
    }

    var btn = document.createElement('button');
    btn.id = 'scr-follow-btn';
    btn.type = 'button';
    btn.className = 'wbtn';
    renderFollowButton(btn, store.has(dkt));

    btn.addEventListener('click', function () {
      var nowSaved = !store.has(dkt);
      if (nowSaved) {
        store.add(dkt, { caption: caption, lastSeen: pageDate || todayIso() });
        trackEvent('case_follow', { docket: dkt, action: 'follow' });
      } else {
        store.remove(dkt);
        trackEvent('case_follow', { docket: dkt, action: 'unfollow' });
      }
      renderFollowButton(btn, nowSaved);
      updateMastheadBadge(store);
    });

    kicker.appendChild(btn);
    return btn;
  }

  function mountHomePanel(store) {
    var panel = document.getElementById('watch-home');
    var listEl = document.getElementById('watch-home-list');
    var metaEl = document.getElementById('watch-home-meta');
    if (!panel || !listEl) return;

    function refresh() {
      var saved = store.load();
      var dkts = Object.keys(saved);
      if (!dkts.length) {
        panel.hidden = true;
        listEl.innerHTML = '';
        return;
      }
      loadWatchStatus().then(function (statusMap) {
        var missing = dkts.filter(function (d) { return !statusMap[d] && !saved[d].caption; });
        var searchP = missing.length ? loadSearchIndex() : Promise.resolve({});
        return searchP.then(function (searchMap) {
          var td = todayIso();
          var rows = dkts.map(function (d) {
            var st = statusMap[d] || null;
            return {
              dkt: d,
              saved: saved[d],
              status: st,
              caption: (st && st.c) || saved[d].caption || searchMap[d] || d,
              updated: isUpdated(saved[d], st)
            };
          });
          var sorted = sortCases(rows, 'priority', td);
          var nUpd = sorted.filter(function (r) { return r.updated; }).length;
          if (metaEl) {
            metaEl.textContent = sorted.length + ' following' +
              (nUpd ? ' \u00b7 ' + nUpd + ' updated' : '');
          }
          var top = sorted.slice(0, 5);
          listEl.innerHTML = top.map(function (r) {
            var bits = [];
            if (r.status && r.status.s) {
              var stLab = r.status.s + (r.status.rl ? ' \u00d7' + r.status.rl : '');
              bits.push(escHtml(stLab));
            }
            if (r.status && r.status.nd && r.status.nd >= td) {
              bits.push(escHtml((r.status.nl || 'Next') + ' ' + formatCompactDate(r.status.nd)));
            } else if (r.status && r.status.ld) {
              bits.push(escHtml(formatCompactDate(r.status.ld)));
            }
            if (r.status && typeof r.status.p === 'number') {
              bits.push(Math.round(r.status.p * 100) + '%');
            }
            var updHtml = r.updated ? '<span class="wpanel-upd">Updated</span> ' : '';
            return '<li><a href="/cases/' + encodeURIComponent(r.dkt) + '.html">' +
              '<span class="wpanel-cap">' + updHtml + escHtml(r.caption) + '</span>' +
              '<span class="wpanel-sub">' + escHtml(r.dkt) +
              (bits.length ? ' \u00b7 ' + bits.join(' \u00b7 ') : '') + '</span></a></li>';
          }).join('');
          panel.hidden = false;
        });
      });
    }

    refresh();
    window.addEventListener('storage', function (e) {
      if (!e.key || e.key === STORAGE_KEY) refresh();
    });
  }

  function downloadBlob(filename, content, mime) {
    var blob = new Blob([content], { type: mime });
    var url = URL.createObjectURL(blob);
    var a = document.createElement('a');
    a.href = url;
    a.download = filename;
    document.body.appendChild(a);
    a.click();
    setTimeout(function () {
      a.remove();
      URL.revokeObjectURL(url);
    }, 100);
  }

  function mountSavedPage(store) {
    var listEl = document.getElementById('w-list');
    if (!listEl) return;

    var emptyEl = document.getElementById('w-empty');
    var barEl = document.getElementById('w-toolbar');
    var toolsEl = document.getElementById('w-tools');
    var toastEl = document.getElementById('w-toast');
    var sortEl = document.getElementById('w-sort');
    var markAllBtn = document.getElementById('w-mark-seen');
    var shareTitleEl = document.getElementById('w-share-title');
    var copyLinkBtn = document.getElementById('w-copy-link');
    var exportIcsBtn = document.getElementById('w-export-ics');
    var exportJsonBtn = document.getElementById('w-export-json');
    var importBtn = document.getElementById('w-import-btn');
    var emptyImportBtn = document.getElementById('w-empty-import');
    var importFileEl = document.getElementById('w-import-file');
    var tabBtns = Array.prototype.slice.call(document.querySelectorAll('.w-tab[data-filter]'));

    var sharedBox = document.getElementById('w-shared');
    var sharedTitleEl = document.getElementById('w-shared-title');
    var sharedDekEl = document.getElementById('w-shared-dek');
    var sharedListEl = document.getElementById('w-shared-list');
    var sharedAddBtn = document.getElementById('w-shared-add');
    var sharedDismissBtn = document.getElementById('w-shared-dismiss');

    var addInput = document.getElementById('w-add-in');
    var addRes = document.getElementById('w-add-res');

    var filter = 'all';
    var sortMode = (sortEl && sortEl.value) || 'priority';
    var statusMap = {};
    var searchMap = {};
    var lastRemoved = null;
    var toastTimer = null;

    function showToast(msg, undoCb) {
      if (!toastEl) return;
      if (toastTimer) clearTimeout(toastTimer);
      toastEl.innerHTML = escHtml(msg);
      if (undoCb) {
        var u = document.createElement('button');
        u.type = 'button';
        u.textContent = 'Undo';
        u.addEventListener('click', function () {
          undoCb();
          toastEl.textContent = '';
        });
        toastEl.appendChild(u);
      }
      toastTimer = setTimeout(function () { toastEl.textContent = ''; }, 6000);
    }

    function buildRows() {
      var saved = store.load();
      return Object.keys(saved).map(function (d) {
        var st = statusMap[d] || null;
        return {
          dkt: d,
          saved: saved[d],
          status: st,
          caption: (st && st.c) || saved[d].caption || searchMap[d] || d,
          updated: isUpdated(saved[d], st)
        };
      });
    }

    function render() {
      var td = todayIso();
      var allRows = sortCases(buildRows(), sortMode, td);
      var nAll = allRows.length;
      var nUpd = allRows.filter(function (r) { return r.updated; }).length;
      var nAct = allRows.filter(function (r) { return !r.status || r.status.k !== 'decided'; }).length;
      var nDec = nAll - nAct;

      updateMastheadBadge(store);
      if (emptyEl) emptyEl.hidden = nAll > 0;
      if (barEl) barEl.hidden = nAll === 0;
      if (toolsEl) toolsEl.hidden = nAll === 0;
      if (markAllBtn) markAllBtn.hidden = nUpd === 0;

      var counts = { all: nAll, updated: nUpd, active: nAct, decided: nDec };
      var labels = { all: 'All', updated: 'Updated', active: 'Active', decided: 'Decided' };
      tabBtns.forEach(function (b) {
        var f = b.getAttribute('data-filter');
        b.setAttribute('aria-pressed', f === filter ? 'true' : 'false');
        b.textContent = labels[f] + ' (' + counts[f] + ')';
      });

      var shown = allRows.filter(function (r) {
        if (filter === 'updated') return r.updated;
        if (filter === 'active') return !r.status || r.status.k !== 'decided';
        if (filter === 'decided') return r.status && r.status.k === 'decided';
        return true;
      });

      if (!nAll) {
        listEl.innerHTML = '';
        return;
      }
      if (!shown.length) {
        listEl.innerHTML = '<li class="w-item"><p class="w-entry">No saved cases match this filter.</p></li>';
        return;
      }

      listEl.innerHTML = shown.map(function (r) {
        var st = r.status;
        var chips = [];
        if (r.updated) chips.push('<span class="w-upd">Updated</span>');
        if (st && st.s) {
          var slab = st.s + (st.rl ? ' \u00d7' + st.rl : '');
          var cls = st.k === 'active' ? 'w-chip act' : 'w-chip';
          chips.push('<span class="' + cls + '">' + escHtml(slab) + '</span>');
        } else {
          chips.push('<span class="w-chip">Archive docket</span>');
        }
        if (st && st.nd && st.nd >= td) {
          chips.push('<span>' + escHtml((st.nl || 'Next') + ': ' + formatShortDate(st.nd)) + '</span>');
        }
        if (st && typeof st.p === 'number') {
          chips.push('<span>' + Math.round(st.p * 100) + '% grant est.</span>');
        }

        var entryHtml = '';
        if (st && (st.ld || st.le)) {
          entryHtml = '<p class="w-entry">' +
            (st.ld ? '<time datetime="' + escHtml(st.ld) + '">' + escHtml(formatShortDate(st.ld)) + '</time>' : '') +
            escHtml(st.le || '') + '</p>';
        }

        var links = [];
        if (st && st.ar) links.push('<a href="' + escHtml(st.ar) + '">Argument transcript &amp; audio</a>');
        if (st && st.op) links.push('<a href="' + escHtml(st.op) + '">Read opinion</a>');
        var linksHtml = links.length ? '<p class="w-links">' + links.join(' &middot; ') + '</p>' : '';

        return '<li class="w-item' + (r.updated ? ' is-upd' : '') + '" data-dkt="' + escHtml(r.dkt) + '">' +
          '<div class="w-top">' +
            '<div><a class="w-title" href="/cases/' + encodeURIComponent(r.dkt) + '.html">' +
              escHtml(r.caption) + '</a><span class="w-dkt">No. ' + escHtml(r.dkt) + '</span></div>' +
            '<button type="button" class="w-btn quiet w-rm" data-rm="' + escHtml(r.dkt) +
              '" aria-label="Remove ' + escHtml(r.dkt) + ' from saved cases">Remove</button>' +
          '</div>' +
          '<div class="w-meta">' + chips.join('') + '</div>' +
          entryHtml +
          linksHtml +
          '<div class="w-note-row">' +
            '<input type="text" class="w-note-in" data-note="' + escHtml(r.dkt) +
              '" maxlength="' + MAX_NOTE + '" value="' + escHtml(r.saved.note || '') +
              '" placeholder="Add a private note (stored only in this browser)\u2026" ' +
              'aria-label="Private note for ' + escHtml(r.dkt) + '">' +
          '</div>' +
        '</li>';
      }).join('');
    }

    function renderSharedPreview() {
      var parsed = parseShareHash(window.location.hash);
      if (!parsed || !sharedBox) return;
      var saved = store.load();
      var toAdd = parsed.dockets.filter(function (d) { return !saved[d]; });
      sharedTitleEl.textContent = parsed.title || 'Shared watchlist';
      sharedDekEl.textContent = parsed.dockets.length + ' case' +
        (parsed.dockets.length === 1 ? '' : 's') + ' in this shared link' +
        (toAdd.length < parsed.dockets.length
          ? ' (' + (parsed.dockets.length - toAdd.length) + ' already saved)' : '') + '.';
      sharedListEl.innerHTML = parsed.dockets.map(function (d) {
        var st = statusMap[d];
        var cap = (st && st.c) || searchMap[d] || d;
        var tag = st && st.s ? st.s : (saved[d] ? 'Saved' : '');
        return '<li><span><a href="/cases/' + encodeURIComponent(d) + '.html">' + escHtml(cap) +
          '</a> <span class="w-add-dkt">No. ' + escHtml(d) + '</span></span>' +
          '<span class="w-add-dkt">' + escHtml(tag) + '</span></li>';
      }).join('');
      sharedAddBtn.disabled = toAdd.length === 0;
      sharedAddBtn.textContent = toAdd.length
        ? 'Add ' + toAdd.length + ' case' + (toAdd.length === 1 ? '' : 's') + ' to my saved list'
        : 'All cases already saved';
      sharedBox.hidden = false;
    }

    function clearHash() {
      if (sharedBox) sharedBox.hidden = true;
      try {
        if (window.history && window.history.replaceState) {
          window.history.replaceState(null, '', window.location.pathname + window.location.search);
        }
      } catch (_) {}
    }

    if (sharedAddBtn) {
      sharedAddBtn.addEventListener('click', function () {
        var parsed = parseShareHash(window.location.hash);
        if (!parsed) return;
        var td = todayIso();
        var n = 0;
        parsed.dockets.forEach(function (d) {
          if (!store.has(d)) {
            var st = statusMap[d];
            store.add(d, {
              caption: (st && st.c) || searchMap[d] || '',
              lastSeen: (st && st.ld) || td
            });
            n++;
          }
        });
        clearHash();
        render();
        showToast('Added ' + n + ' case' + (n === 1 ? '' : 's') + ' to your saved list.');
      });
    }
    if (sharedDismissBtn) {
      sharedDismissBtn.addEventListener('click', clearHash);
    }

    // Filter tabs & sort
    tabBtns.forEach(function (b) {
      b.addEventListener('click', function () {
        filter = b.getAttribute('data-filter') || 'all';
        render();
      });
    });
    if (sortEl) {
      sortEl.addEventListener('change', function () {
        sortMode = sortEl.value || 'priority';
        render();
      });
    }
    if (markAllBtn) {
      markAllBtn.addEventListener('click', function () {
        var td = todayIso();
        var map = store.load();
        Object.keys(map).forEach(function (d) {
          var ld = statusMap[d] && statusMap[d].ld;
          store.markSeen(d, ld && ld > td ? ld : td);
        });
        render();
        showToast('Marked all saved cases as seen.');
      });
    }

    // List interactions: remove, click-through marks seen, inline note save
    listEl.addEventListener('click', function (e) {
      var rm = e.target.closest && e.target.closest('[data-rm]');
      if (rm) {
        var dkt = rm.getAttribute('data-rm');
        lastRemoved = { dkt: dkt, rec: store.remove(dkt) };
        render();
        showToast('Removed No. ' + dkt + '.', function () {
          if (lastRemoved && lastRemoved.rec) {
            store.add(lastRemoved.dkt, lastRemoved.rec);
            lastRemoved = null;
            render();
          }
        });
        return;
      }
      var link = e.target.closest && e.target.closest('a.w-title');
      if (link) {
        var li = link.closest('.w-item');
        var d = li && li.getAttribute('data-dkt');
        if (d) {
          var ld = statusMap[d] && statusMap[d].ld;
          store.markSeen(d, ld || todayIso());
        }
      }
    });

    listEl.addEventListener('change', function (e) {
      if (e.target && e.target.hasAttribute('data-note')) {
        store.setNote(e.target.getAttribute('data-note'), e.target.value);
      }
    });
    listEl.addEventListener('keydown', function (e) {
      if (e.key === 'Enter' && e.target && e.target.hasAttribute('data-note')) {
        e.target.blur();
      }
    });

    // Tier 2: Copy share link
    if (copyLinkBtn) {
      copyLinkBtn.addEventListener('click', function () {
        var dkts = Object.keys(store.load());
        var hash = encodeShareHash(dkts, shareTitleEl ? shareTitleEl.value : '');
        if (!hash) return;
        var url = window.location.origin + window.location.pathname + hash;
        if (navigator.clipboard && navigator.clipboard.writeText) {
          navigator.clipboard.writeText(url).then(function () {
            showToast('Shareable link copied (' + dkts.length + ' cases).');
          }).catch(function () {
            window.prompt('Copy this shareable link:', url);
          });
        } else {
          window.prompt('Copy this shareable link:', url);
        }
        trackEvent('watchlist_share', { count: dkts.length });
      });
    }

    // Tier 2: Calendar (.ics) export
    if (exportIcsBtn) {
      exportIcsBtn.addEventListener('click', function () {
        var ics = buildIcs(buildRows(), todayIso());
        if (!ics) {
          showToast('None of your saved cases currently have an upcoming conference or argument date.');
          return;
        }
        downloadBlob('supremecourt-watchlist.ics', ics, 'text/calendar;charset=utf-8');
        showToast('Downloaded calendar file (.ics) for upcoming Court dates.');
        trackEvent('watchlist_ics', { count: Object.keys(store.load()).length });
      });
    }

    // Tier 2: Export / Import JSON
    if (exportJsonBtn) {
      exportJsonBtn.addEventListener('click', function () {
        var data = exportBackup(store.load());
        downloadBlob('supremecourt-saved-cases.json', JSON.stringify(data, null, 2), 'application/json');
        showToast('Exported ' + Object.keys(data.cases).length + ' saved cases as JSON.');
      });
    }

    function triggerImport() {
      if (importFileEl) {
        importFileEl.value = '';
        importFileEl.click();
      }
    }
    if (importBtn) importBtn.addEventListener('click', triggerImport);
    if (emptyImportBtn) emptyImportBtn.addEventListener('click', triggerImport);
    if (importFileEl) {
      importFileEl.addEventListener('change', function () {
        var f = importFileEl.files && importFileEl.files[0];
        if (!f) return;
        var reader = new FileReader();
        reader.onload = function () {
          try {
            var parsed = JSON.parse(String(reader.result || ''));
            var res = mergeImport(store.load(), parsed);
            if (res.invalid) {
              showToast('Could not read that file as a Saved Cases backup.');
              return;
            }
            store.save(res.merged);
            render();
            showToast('Imported ' + res.added + ' new case' + (res.added === 1 ? '' : 's') +
              (res.updated ? ' and merged ' + res.updated + ' note/update' + (res.updated === 1 ? '' : 's') : '') + '.');
          } catch (_) {
            showToast('That file is not valid JSON.');
          }
        };
        reader.readAsText(f);
      });
    }

    // Quick-add search combobox
    if (addInput && addRes) {
      var activeIdx = -1;
      var currentHits = [];

      function closeRes() {
        addRes.hidden = true;
        addRes.innerHTML = '';
        addInput.setAttribute('aria-expanded', 'false');
        activeIdx = -1;
        currentHits = [];
      }

      function addFromHit(hit) {
        if (!hit) return;
        var st = statusMap[hit.d];
        store.add(hit.d, { caption: (st && st.c) || hit.c, lastSeen: (st && st.ld) || todayIso() });
        addInput.value = '';
        closeRes();
        render();
        showToast('Added ' + hit.c + ' (No. ' + hit.d + ').');
      }

      function renderHits(hits) {
        currentHits = hits;
        activeIdx = -1;
        if (!hits.length) { closeRes(); return; }
        var saved = store.load();
        addRes.innerHTML = hits.map(function (h, idx) {
          var isSaved = !!saved[h.d];
          return '<li role="option" id="w-opt-' + idx + '" data-idx="' + idx + '" aria-selected="false">' +
            '<span><span class="w-add-cap">' + escHtml(h.c) + '</span> ' +
            '<span class="w-add-dkt">No. ' + escHtml(h.d) + '</span></span>' +
            '<span class="w-add-tag">' + (isSaved ? '\u2605 Following' : '+ Follow') + '</span></li>';
        }).join('');
        addRes.hidden = false;
        addInput.setAttribute('aria-expanded', 'true');
      }

      addInput.addEventListener('focus', function () {
        loadSearchIndex().then(function (idx) { searchMap = idx; });
      });
      addInput.addEventListener('input', function () {
        var q = addInput.value.trim();
        if (q.length < 2) { closeRes(); return; }
        loadSearchIndex().then(function (idx) {
          searchMap = idx;
          if (addInput.value.trim() !== q) return;
          renderHits(matchSearchIndex(idx, q, 8));
        });
      });
      addInput.addEventListener('keydown', function (e) {
        if (addRes.hidden || !currentHits.length) return;
        if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
          e.preventDefault();
          activeIdx = e.key === 'ArrowDown'
            ? (activeIdx + 1) % currentHits.length
            : (activeIdx <= 0 ? currentHits.length - 1 : activeIdx - 1);
          Array.prototype.forEach.call(addRes.children, function (li, idx) {
            li.setAttribute('aria-selected', idx === activeIdx ? 'true' : 'false');
          });
        } else if (e.key === 'Enter' && activeIdx >= 0) {
          e.preventDefault();
          addFromHit(currentHits[activeIdx]);
        } else if (e.key === 'Escape') {
          closeRes();
        }
      });
      addRes.addEventListener('click', function (e) {
        var li = e.target.closest && e.target.closest('li[data-idx]');
        if (!li) return;
        addFromHit(currentHits[parseInt(li.getAttribute('data-idx'), 10)]);
      });
      document.addEventListener('click', function (e) {
        if (!addRes.hidden && !addInput.contains(e.target) && !addRes.contains(e.target)) {
          closeRes();
        }
      });
    }

    // Initial load: fetch status, plus search.json only if any saved/shared docket needs a caption.
    loadWatchStatus().then(function (st) {
      statusMap = st || {};
      var saved = store.load();
      var shared = parseShareHash(window.location.hash);
      var allDkts = Object.keys(saved).concat(shared ? shared.dockets : []);
      var needSearch = allDkts.some(function (d) {
        return !statusMap[d] && !(saved[d] && saved[d].caption);
      });
      return needSearch ? loadSearchIndex().then(function (si) { searchMap = si || {}; }) : null;
    }).then(function () {
      render();
      renderSharedPreview();
    });

    window.addEventListener('hashchange', renderSharedPreview);
    window.addEventListener('storage', function (e) {
      if (!e.key || e.key === STORAGE_KEY) render();
    });
  }

  function boot() {
    var store = createLocalStore();
    updateMastheadBadge(store);
    var dkt = docketFromPath(window.location.pathname);
    if (dkt) mountCaseButton(store, dkt);
    if (document.getElementById('watch-home')) mountHomePanel(store);
    if (document.getElementById('w-list')) mountSavedPage(store);
  }

  return {
    STORAGE_KEY: STORAGE_KEY,
    normalizeDocket: normalizeDocket,
    isValidDocket: isValidDocket,
    docketFromPath: docketFromPath,
    formatShortDate: formatShortDate,
    formatCompactDate: formatCompactDate,
    parseHumanDate: parseHumanDate,
    isUpdated: isUpdated,
    sortCases: sortCases,
    encodeShareHash: encodeShareHash,
    parseShareHash: parseShareHash,
    buildIcs: buildIcs,
    exportBackup: exportBackup,
    mergeImport: mergeImport,
    createLocalStore: createLocalStore,
    matchSearchIndex: matchSearchIndex,
    mountCaseButton: mountCaseButton,
    boot: boot
  };
});
