/* below.js -- the link from a case page to the decision under review.
 *
 * A paid petition's posture line names the court below, its docket number and
 * the judgment date. Where CourtListener (Free Law Project) has that
 * decision, /cases/below/<tt>-<b>.json holds its address and this adds a
 * line under it: the link, then what CourtListener records of the decision (see
 * describe()). Without a match the page stays as it is.
 *
 * Read at load time rather than baked into the page, like "Similar questions"
 * (qp.js): a match found later needs no re-render. The files are built by
 * .github/scripts/decision_below.py; see docs/decision-below.md.
 *
 * Loaded by the page template, and by qp.js on pages rendered before the
 * template carried the tag; the second load does nothing.
 */
(function (root) {
  'use strict';

  var MIN_TERM = 25, BUCKET = 100;   // as in decision_below.py

  function docketOf(path) {
    var m = /\/cases\/(\d{2}-\d{1,4})(?:\.html)?$/.exec(path || '');
    return m ? m[1] : null;
  }
  function belowFile(d) {
    var m = /^(\d{2})-(\d{1,4})$/.exec(d || '');
    if (!m || +m[1] < MIN_TERM || +m[2] >= 5000) return null;
    return m[1] + '-' + Math.floor(+m[2] / BUCKET) + '.json';
  }
  // Built from the parts, never from a stored URL, so the link can only ever
  // point at an opinion page on courtlistener.com.
  function opinionURL(e) {
    if (!Array.isArray(e) || !/^\d+$/.test(String(e[0])) || !/^[\w-]+$/.test(String(e[1]))) return null;
    return 'https://www.courtlistener.com/opinion/' + e[0] + '/' + e[1] + '/';
  }
  // [id, slug, {s: status, by: author, dis: [[name, in part?], ...]}] in words.
  // Only what is recorded: a missing piece says nothing, never "no dissent".
  // `s` is set for the federal circuits alone, whose authors are all "Judge".
  function describe(e) {
    var a = Array.isArray(e) && e[2] || {}, t = a.s ? 'Judge ' : '', out = [], say, d;
    if (a.s === 'published' || a.s === 'unpublished') out.push(a.s);
    if (typeof a.by === 'string' && a.by) out.push(a.by === 'per curiam' ? a.by : 'opinion by ' + t + a.by);
    say = out.join(', ');
    d = Array.isArray(a.dis) ? a.dis : [];
    if (d.length === 1 && d[0][0]) say += (say ? '; ' : '') + t + d[0][0] + ' dissented' + (d[0][1] ? ' in part' : '');
    else if (d.length) say += (say ? ', ' : '') + (d.length > 1 ? 'with dissents' : d[0][1] ? 'with a dissent in part' : 'with a dissent');
    return say;
  }
  function eligible(text) {
    return /^\s*Paid petition/.test(text) && /, No\. /.test(text) && /judgment /.test(text);
  }

  var api = { docketOf: docketOf, belowFile: belowFile, opinionURL: opinionURL, describe: describe, eligible: eligible };
  if (typeof module !== 'undefined' && module.exports) { module.exports = api; return; }
  if (root.__scrBelow) return;
  root.__scrBelow = true;

  var line = document.querySelector('main.case .posture'), d = docketOf(root.location.pathname), f = belowFile(d);
  if (!line || !f || !eligible(line.textContent)) return;
  fetch('/cases/below/' + f).then(function (r) { return r.ok ? r.json() : {}; }).then(function (j) {
    var u = opinionURL(j[d]);
    if (!u) return;
    var p = document.createElement('p'), a = document.createElement('a'), say = describe(j[d]);
    p.className = 'posture';
    a.href = u; a.target = '_blank'; a.rel = 'noopener';
    a.textContent = 'Decision below';
    p.appendChild(a);
    p.appendChild(document.createTextNode((say ? ': ' + say : '') + ' (CourtListener)'));
    line.parentNode.insertBefore(p, line.nextSibling);
  }).catch(function () { /* no link */ });
})(typeof window !== 'undefined' ? window : this);
