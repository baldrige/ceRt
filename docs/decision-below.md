# The decision below: links to CourtListener

A paid petition's case page ends its posture line with a link to the court of
appeals decision under review, on CourtListener (Free Law Project), where
CourtListener has it. OT2025 on, federal circuits only.

| piece | what it does |
| --- | --- |
| `.github/scripts/decision_below.py` | reads the court, docket number and judgment date off the published case pages, looks each up, writes the files below |
| `.github/workflows/decision-below.yml` | runs it daily (02:47 UTC) and publishes; needs the `COURTLISTENER_TOKEN` secret, and without it warns and does nothing |
| `cases/below.json` | the cache: hits, and misses with the date and number of tries |
| `cases/below/<tt>-<b>.json` | docket → `[cluster id, slug]`, 100 docket numbers to a file: what a case page loads |
| `below.js` | adds the link at read time |

The link is **not a page input**. It is loaded like "Similar questions", so a
decision found later needs no re-render and no `PAGE_TEMPLATE_VERSION` bump.
Pages rendered before the template carried the `/below.js` tag get it from
`qp.js`, which 97% of the OT2025–26 paid pages already load; the rest pick it up
when they next render.

## What counts as a match

The court and docket number must match exactly, and the decision must be dated
within three days of the judgment date on the Supreme Court's docket. The date
is what separates the decision under review from another in the same appeal.

- A consolidated judgment is tried under each of its numbers (up to eight).
- The Federal Circuit writes `2024-1407`; CourtListener files it as `24-1407`.
  Both are tried.
- A petition with no judgment date (cert before judgment, mostly) is skipped.

Measured 2026-12-22 on OT2025 paid petitions from the circuits: 27 of 30 grants
and 39 of 50 others, every one dated the very day. (That run did not try the
short Federal Circuit form, and counted petitions with no judgment date.) With
the rules above, 42 of 47 across OT2025–26, all with a party name in common.
Some misses are on CourtListener under another number of a consolidated appeal.

## Limits

- **Not a model feature.** Grants match more often than denials, so whether a
  petition *has* a match carries the outcome.
- State-court decisions and IFP petitions are not looked up. Neither has been
  measured.
- The API allows 20 requests a minute and 1,000 an hour; the script waits 3.7
  seconds between requests. The first fill is ~1,600 petitions, about two hours;
  a run stops at 150 minutes and the next one resumes.
- Use `/clusters/`, not `/search/`: opinion searches timed out at 40 seconds
  when this was built, and `/clusters/` mostly answered in under one.
- A miss is retried after 7, 14, 28 and 56 days, then left. To retry them all,
  delete the entries without an `id` from `cases/below.json`.

`audit_site.R` checks that the cache and the served files agree and that
`below.js` is on the site. Tests: `tests/python/test_decision_below.py`, and the
`below.js` cases in `tests/js/test_frontend.js`.
