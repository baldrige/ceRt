/* below.js -- the link from a case page to the decision under review.
 *
 * A paid petition's posture line names the court of appeals, its docket number
 * and the judgment date. Where CourtListener (Free Law Project) has that
 * decision, /cases/below/<tt>-<b>.json holds its address and this adds a link
 * to the end of the line; otherwise the line stays as it is.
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
  function eligible(text) {
    return /^\s*Paid petition/.test(text) && /Court of Appeals for the .+ Circuit/.test(text) && /judgment /.test(text);
  }

  var api = { docketOf: docketOf, belowFile: belowFile, opinionURL: opinionURL, eligible: eligible };
  if (typeof module !== 'undefined' && module.exports) { module.exports = api; return; }
  if (root.__scrBelow) return;
  root.__scrBelow = true;

  var line = document.querySelector('main.case .posture'), d = docketOf(root.location.pathname), f = belowFile(d);
  if (!line || !f || !eligible(line.textContent)) return;
  fetch('/cases/below/' + f).then(function (r) { return r.ok ? r.json() : {}; }).then(function (j) {
    var u = opinionURL(j[d]);
    if (!u) return;
    var a = document.createElement('a');
    a.href = u; a.target = '_blank'; a.rel = 'noopener';
    a.textContent = 'Decision below (CourtListener)';
    line.appendChild(document.createTextNode(' ' + String.fromCharCode(0xb7) + ' '));
    line.appendChild(a);
  }).catch(function () { /* no link */ });
})(typeof window !== 'undefined' ? window : this);
