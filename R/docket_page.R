# docket_page.R ----------------------------------------------------------------
# Generate a lightweight single-case "docket page" from a case record (as built
# by scotus_dash_new.R's build_case) plus the enrichments we already compute:
# cert forecast, Rule 10 signals, Questions Presented, conference history, and
# the argument/decision lifecycle -- in the site's editorial theme.
#
# Design goals (keep loads manageable at ~tens of thousands of pages):
#   * PURE / no per-case network -- forecast comes from in-memory models, QP and
#     Rule 10 signals from caches passed in; a page just omits a section it lacks.
#   * ONE shared stylesheet (cases/style.css), linked (not inlined) by every page.
#   * Minimal markup; a denial is a few KB, a fully-litigated case ~30KB.
#   * Incremental: render_docket_pages() skips a docket whose content is unchanged
#     (a manifest of per-page hashes), so re-runs rewrite only active cases.
#
# Depends (sourced alongside): cert_funnel.R (classify_petitions/_argument helpers
# live in argument_nav.R + cert_funnel.R), cert_model.R (score_case/score_disposition),
# argument_nav.R (classify_argument, extract_advocates, argument_term),
# interactive_theme.R (petitioner_counsel_html), qp_extract.R (reflow/strip QP).

suppressPackageStartupMessages({ library(tidyverse); library(htmltools) })

# Sitewide nav. Loaded here as well as from page_style.R because the backfill and
# re-render entry points source THIS file without that one, and a case page that
# silently lost its masthead would be indistinguishable from one that never had
# it -- which is the bug this whole change exists to fix.
local({
  here <- tryCatch(dirname(sys.frame(1)$ofile), error = function(e) NA)
  find <- function(f) {
    if (!is.na(here) && file.exists(file.path(here, f))) file.path(here, f)
    else if (file.exists(file.path("R", f))) file.path("R", f) else f
  }
  sys.source(find("palette.R"),  envir = globalenv())
  sys.source(find("site_nav.R"), envir = globalenv())
  sys.source(find("site_meta.R"), envir = globalenv())   # social_meta()
  # The original docket's lifecycle (22O###) -- classify_original_events() and
  # its status words. Named here for the same reason as the nav: the back-catalog
  # entry points source this file alone.
  sys.source(find("original_dockets.R"), envir = globalenv())
  # orders_docket_index(): which order lists acted on each docket.
  if (!exists("orders_docket_index")) sys.source(find("orders_list.R"), envir = globalenv())
  # load_subjects() / refresh_subjects(): the Case panel's "Subject area" row.
  sys.source(find("subject_area.R"), envir = globalenv())
  # application_profile(): every NNA### docket's disposition (see
  # classify_application_events()). Named here, not left to the caller: a
  # back-catalog render that lacked it would publish every application as
  # pending rather than fail.
  if (!exists("application_profile")) sys.source(find("applications.R"), envir = globalenv())
})

# A procedural entry is marked with a TICK across the timeline rule, not a dot.
# Bone & Cochineal moved --paper to near-white and the petition cover is
# --c-white, so the two markers came to differ by a fraction of a percent of
# fill and a hairline of ring colour -- which is to say not at all. The
# parchment palette's cream --paper had been carrying that distinction, so the
# recolour broke this without touching it.
#
# (Those two values were written out here as hex when this comment was first
# drafted, and audit_site.R failed on it. Correctly: a colour spelled anywhere
# but palette.R is a copy, and a copy in a COMMENT is the worst kind -- nothing
# renders from it, so it just quietly becomes untrue at the next recolour.)
#
# Shrinking the circle was tried first and is not enough -- both markers still
# read as empty rings, and a white cover cannot show as a white fill on
# near-white paper at any size. A tick is categorically not a dot: filings are
# circles, procedural steps are marks on the line, and the eye separates them
# without comparing sizes. The legend swatch matches.
#
# ---- shared stylesheet (written once per output dir) --------------------------
# Colours come from palette.R, which is also where the note about the two WCAG
# corrections now lives. Token NAMES were unified at the same time this file and
# interactive_theme.R stopped spelling the accent --ox and the muted ink --soft:
# a nav component shared across three stylesheets cannot carry two spellings of
# its own accent colour. The accent is now --accent; --ox is long gone.
#
# 54rem is the case-page measure, and the ten --c-* event categories ride along
# because they appear on this page type only.
DOCKET_CSS <- paste0(palette_root(extra = PALETTE_EVENTS), "
*{box-sizing:border-box}html{-webkit-text-size-adjust:100%}
body{font-family:'Newsreader',Georgia,serif;font-size:19px;line-height:1.6;color:var(--ink);background:var(--paper);margin:0;font-feature-settings:'onum' 1}
body::before{content:'';position:fixed;inset:0;z-index:-1;pointer-events:none;opacity:.5;mix-blend-mode:multiply;background-image:url(\"data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='140' height='140'%3E%3Cfilter id='n'%3E%3CfeTurbulence type='fractalNoise' baseFrequency='0.9' numOctaves='2' stitchTiles='stitch'/%3E%3C/filter%3E%3Crect width='100%25' height='100%25' filter='url(%23n)' opacity='0.045'/%3E%3C/svg%3E\")}
.case{max-width:54rem;margin:0 auto;padding:2.8rem 1.5rem 4rem}
a{color:var(--accent)}
.kicker{font:600 .74rem/1 'Newsreader';letter-spacing:.22em;text-transform:uppercase;color:var(--accent);margin:0 0 .8rem}
.kicker.has-wbtn{display:flex;align-items:baseline;justify-content:space-between;flex-wrap:wrap;gap:.45rem 1rem}
.wbtn{font:600 .7rem/1 'Newsreader',Georgia,serif;letter-spacing:.14em;text-transform:uppercase;padding:.36rem .7rem;border:1px solid var(--rule);background:var(--panel);color:var(--ink-soft);cursor:pointer;display:inline-flex;align-items:center;gap:.35rem;vertical-align:baseline}
.wbtn:hover{border-color:var(--accent);color:var(--accent)}
.wbtn:focus-visible{outline:2px solid var(--accent);outline-offset:2px}
.wbtn[aria-pressed='true']{background:var(--accent);border-color:var(--accent);color:var(--panel)}
.wbtn-star{font-size:.88em;line-height:1}
h1{font-family:'Fraunces',Georgia,serif;font-weight:600;font-size:clamp(1.8rem,4.5vw,2.8rem);line-height:1.05;letter-spacing:-.015em;margin:0 0 .5rem}
.posture{font-size:1.02rem;color:var(--ink-soft);margin:.2rem 0 0}
.brule{border:0;border-top:2px solid var(--ink);margin:1.2rem 0 1.4rem;position:relative}
.brule::after{content:'';position:absolute;left:0;top:4px;width:100%;border-top:1px solid var(--rule)}
h2{font-family:'Fraunces',Georgia,serif;font-weight:600;font-size:1.02rem;text-transform:uppercase;letter-spacing:.12em;color:var(--accent);margin:2rem 0 .7rem;padding-bottom:.35rem;border-bottom:1px solid var(--rule)}
h3{font-family:'Fraunces',Georgia,serif;font-weight:600;font-size:.82rem;text-transform:uppercase;letter-spacing:.14em;color:var(--faint);margin:0 0 .6rem}
p{margin:.5rem 0}
.disp{display:flex;align-items:center;gap:1.2rem;background:var(--panel);border:1px solid var(--rule);border-left:4px solid var(--accent);padding:1rem 1.3rem;margin:.4rem 0 0}
.disp-num{font-family:'Fraunces',Georgia,serif;font-weight:600;font-size:2.9rem;line-height:.9;color:var(--accent);white-space:nowrap}
.disp-lab{font-size:.98rem;color:var(--ink)}
.disp-lab span{color:var(--faint);font-size:.86rem}
.disp-sig{font-size:.9rem;color:var(--ink-soft);font-style:italic;margin-top:.15rem}
.disp-sub{font-size:.86rem;color:var(--faint);margin-top:.15rem}
.disp-conf{font-size:.9rem;color:var(--ink-soft);margin-top:.4rem;padding-top:.35rem;border-top:1px solid var(--rule)}
.disp-word{font-family:'Fraunces',Georgia,serif;font-weight:600;font-size:1.5rem;color:var(--accent);line-height:1.1}
.forecast-why{margin:.55rem 0 0;font-size:.95rem;line-height:1.5;color:var(--ink-soft);max-width:46rem}
.disp-filing{margin:.35rem 0 0;font-size:.86rem;color:var(--faint);max-width:46rem}
.disp-word a{color:inherit;text-decoration:underline;text-decoration-color:rgba(@accent:rgb@,.4);text-underline-offset:4px}
.qp{font-size:1.05rem;line-height:1.55}.qp ol,.qp ul{padding-left:1.2rem;margin:.3rem 0}.qp li{margin:.35rem 0}.qp p{margin:.4rem 0}
.qpsim ul{list-style:none;margin:.2rem 0 0;padding:0}.qpsim li{padding:.4rem 0;border-bottom:1px solid var(--rule);line-height:1.35}
.qpsim li a{color:var(--ink);text-decoration:none;font-weight:600}.qpsim li a:hover{color:var(--accent)}
.qpsim .qm{display:block;font-size:.84rem;color:var(--faint);font-variant-numeric:tabular-nums}.qpsim .qg{color:var(--accent);font-weight:600}
.qpsim-note,.qpsim-more{font-size:.86rem;color:var(--faint);margin:.5rem 0 0}.qpsim-more a{color:var(--link);border-bottom:1px solid rgba(@link:rgb@,.4);text-decoration:none}
.grid{display:grid;grid-template-columns:1fr 1fr;gap:1.5rem;margin-top:1.6rem}
.panel{background:var(--panel);border:1px solid var(--rule);padding:1rem 1.2rem}
.panel.wide{grid-column:1/-1}
.side{font:600 .72rem/1.3 'Newsreader';letter-spacing:.1em;text-transform:uppercase;color:var(--faint)}
.cslot{margin:.2rem 0 .9rem}.cname{font-weight:600}.firm{color:var(--ink-soft);font-size:.94rem}
.cparty{font-style:italic}.cnote{color:var(--faint);font-size:.86rem}.cside>.cslot:first-child{margin-bottom:.15rem}
.cmore summary{cursor:pointer;color:var(--link);font-size:.94rem;margin:0 0 .7rem}
.amic-side{font-size:.86rem;color:var(--faint)}
.timeline{list-style:none;margin:.4rem 0 0;padding:0;position:relative}
.timeline::before{content:'';position:absolute;left:7.4rem;top:.3rem;bottom:.3rem;border-left:1px solid var(--rule)}
.timeline li{display:grid;grid-template-columns:7rem 1fr;gap:1.1rem;padding:.4rem 0;position:relative}
.tl-date{font-variant-numeric:tabular-nums;font-size:.86rem;color:var(--faint);text-align:right;padding-top:.1rem;padding-right:.28rem}
.tl-body{font-size:.98rem;position:relative}
.tl-body::before{content:'';position:absolute;left:-.9rem;top:.5rem;width:8px;height:8px;border-radius:50%;background:var(--dot,var(--link));border:1px solid rgba(@ink:rgb@,.45);box-shadow:0 0 0 3px var(--paper)}
.timeline li.proc .tl-body::before{width:11px;height:0;left:-1.05rem;top:.82rem;border-radius:0;background:none;border:0;border-top:1.5px solid var(--faint);opacity:.7;box-shadow:none}
.tl-legend{display:flex;flex-wrap:wrap;gap:.3rem 1.1rem;margin:.1rem 0 1rem;font-size:.78rem;color:var(--faint)}
.tl-legend span{display:inline-flex;align-items:center;gap:.35rem;white-space:nowrap}
.tl-legend i{width:9px;height:9px;border-radius:50%;border:1px solid rgba(@ink:rgb@,.45);flex:none}
.tl-legend i.hollow{width:11px;height:0;border-radius:0;background:none;border:0;border-top:1.5px solid var(--faint);opacity:.7;align-self:center}
.tl-none{font-size:.94rem;color:var(--faint);font-style:italic;margin:.2rem 0 0}
.tl-docs{margin-top:.2rem;display:flex;flex-wrap:wrap;gap:.2rem .8rem}
.tl-docs a{font-size:.85rem;color:var(--link);border-bottom:1px solid rgba(@link:rgb@,.4);text-decoration:none}
.kicker a{color:inherit;border-bottom:1px solid rgba(@accent:rgb@,.4)}
@media(max-width:640px){.grid{grid-template-columns:1fr}.timeline li{grid-template-columns:5rem 1fr}.timeline::before{left:5.4rem}}") |> fill_palette()

DOCKET_FONTS <- "https://fonts.googleapis.com/css2?family=Fraunces:ital,opsz,wght@0,9..144,500;0,9..144,600;1,9..144,500&family=Newsreader:ital,opsz,wght@0,6..72,400;0,6..72,500;0,6..72,600;1,6..72,400&display=swap"

write_docket_css <- function(out_dir) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  writeLines(enc2utf8(paste0(DOCKET_CSS, NAV_CSS)),
             file.path(out_dir, "style.css"), useBytes = TRUE)
}

# Bumped whenever the markup/CSS changes, to force a one-time full re-render.
# v5: plain-English forecast description on pending paid-petition pages, plus the
# NA-safe elite_counsel fix (more cases now score, so more get an estimate).
# v6: retrospective forecast description on DECIDED paid-petition pages too.
# v7: strip_qp_heading anchored to the start -- a QP whose body repeats the
# phrase "question presented" no longer loses everything before the repetition.
# v8: brief-cover dots -- each proceedings-timeline dot is tinted to the Court's
# Rule 33.1(g) booklet-cover color for that filing (petition white, opposition
# orange, merits briefs blue/red, amicus cream/green, reply yellow), procedural
# entries hollow, with a compact legend under the Proceedings heading.
# v9: split merits amicus by side using Rule 37 timing (dark green once the
# respondent's merits brief is filed, light green before), since the docket text
# rarely states the side; explicit "in support of ..." still overrides.
# v10: use the LATEST respondent merits brief as that split point, so a respondent
# aligned with the petitioner (e.g. private plaintiffs when the US is petitioner,
# 23-477) filing on the petitioner's earlier schedule no longer mis-dates it.
# v11: Case panel gains an "Amicus briefs" tally (cert-stage vs merits, merits
# split by Rule 37 side), counted from the same brief_cover classification as the
# timeline dots so the numbers always agree with the colors.
# v12: stamp the template version into each page's <head> as
# <meta name='tv' content='vNN'>, so the fill-throttled mop-up can detect a page
# left behind by a version bump (a throttle casualty keeps its OLD stamp) instead
# of relying only on the pre-v8 bare-<li> heuristic. See docs/docket-pages.md.
# v13: two-tier conference forecast (P(granted here) / P(granted ever)), a 95%
# interval on the case-page estimate, and a GVR line scored at the conference the
# petition actually faces rather than max() of every conference on the docket.
# v14: load /analytics.js, which every OTHER page on the site has carried since
# 2026-07-17 but these did not -- the GA4 wiring covered the index/dashboard/
# funnel generators and missed this one. The omission was invisible because
# nothing reads the analytics data back, until the landing page's Most-Read
# Cases panel asked GA which case pages were popular and correctly got nothing:
# /cases/ had never reported a single view. See R/site_analytics.R.
# v15: sitewide navigation. Until now a case page linked NOWHERE internally --
# its only anchors went off-site to supremecourt.gov -- so all 55,167 of them were
# terminal nodes, and they are the site's entire search surface. Adds the shared
# masthead, a Home > Cases > No. NN-NNNN breadcrumb (plus BreadcrumbList JSON-LD,
# which turns the bare URL in a Google result into a labelled path), and a footer
# that keeps the supremecourt.gov link primary while offering the five sections
# beneath it. Also normalises --ox/--soft onto --oxblood/--ink-soft and corrects
# --faint and --sienna to clear WCAG AA (both since renamed --accent/--link).
# See docs/navigation.md and R/site_nav.R.
# v16: an About page joins SITE_SECTIONS, so every case page's masthead and
# footer now carry a route to the contact address. Deliberately not left on the
# landing page alone: 99.5% of this site is case pages, a reader who spots a
# wrong caption or a misread docket entry got there from a search result, and
# giving them nowhere to report it wastes the only error-detection channel a
# 55,000-page generated site has.
# v17: merits amicus side. resp_brief_on required the docket to use the WORD
# "respondent", and the Court often names the party instead -- 25-170's respondent
# brief reads "Brief of Cty. Comm'rs of Boulder Cty., et al. submitted", so the
# date came out NA and all 21 of its respondent-side amici rendered light green,
# indistinguishable from the 41 petitioner-side ones. Falls back to the date the
# Court states when it extends the merits schedule. Re-render needed because the
# manifest keys on this constant and the docket events themselves did not change.
# v18: the docket has two phrasings for an amicus brief and we matched one.
# "Amicus brief of X submitted" -- the newer e-filing wording -- fell through to
# a hollow procedural dot, so 25-170 showed seven of its respondent-side amici
# uncoloured. Rejected tenders ("not accepted for filing") are excluded with it:
# the new wording is used for those MORE often than for accepted briefs, and the
# corrected brief re-appears under its own entry, so counting both double-counts.
# v19: feed autodiscovery in the <head>. A markup change, so it bumps -- roll it
# with rerender-dockets.yml (reuse_from_runs, ~20 min, no re-fetch).
# v20: direct appeals. Their jurisdictional statement now fills the petition slot
# (document link + QP + Rule 10 signals) and its docket entry takes the white
# petition cover instead of rendering hollow. Only ~34 pages in the whole
# back-catalogue change, but the bump is still the right call: `qp` and `sig` are
# in the manifest key, so without it those pages would re-render one at a time as
# their QP cache happened to refill -- some appeals fixed, some not, for as long
# as the caps took. Roll it with rerender-dockets.yml (reuse_from_runs).
# v21: social metadata in the <head> -- description, canonical, og:*, twitter:*.
# A markup change on all 55k case pages, and the whole point of it is that case
# pages are the unit people share, so it has to reach the back-catalogue rather
# than only pages a daily happens to touch.
#
# v22: no markup change at all -- the CLASSIFIER changed underneath the pages.
# GRANT_FORMS gained three wording families it could not read (#93), which moved
# four petitions: 18-6943 pending -> granted, 21-1087 gvr -> granted (and its
# date back sixteen months), 24-1177 and 24-1246 pending -> gvr.
#
# This bump exists because the manifest key CANNOT see that change. It digests
# the page's INPUTS -- caption, events, parties, lower court, qp, sig, model_id,
# and this constant -- not the classifier's OUTPUT. A fix that reinterprets the
# same docket entries leaves every hashed input byte-identical, so the key
# matches and the page is skipped forever. 18-6943 sat at "Pending" on a page
# that also said "Decided June 1, 2020" three lines down, because the argument
# block reads the events through classify_argument() and never went through the
# broken pattern. Two readings of one docket, one of them wrong, and nothing in
# the incremental path could tell.
#
# So: bump on a logic change that alters what a page SAYS, not only on markup.
# The alternative -- adding the classified outcome to the key -- would re-render
# a page every time a forecast moved, which is what the key is designed to avoid.
#
# v20 and v21 have not been rolled out either (55,345 of 55,498 pages are still
# v19 as of the 2026-08-19 audit), so one re-render now carries all three --
# rerender-dockets.yml with reuse_from_runs, ~20 min, no re-fetch.
#
# v23: application dispositions (classify_application_events). A pure classifier
# change over unchanged docket text -- exactly the case this constant exists for,
# and one nothing in the incremental path could have caught on its own. Corrects
# 9 pages that said the Court GRANTED an application it had denied (two of them
# capital stays) and resolves 85 of the 119 pages stuck at "Application pending",
# NFIB v. OSHA among them. The whole back-catalogue is at v22 as of the
# 2026-08-30 audit, so the stamp check in fetch_missing_dockets.R flags every
# affected page without an explicit docket list.
#
# v24: a docket with no proceedings says so, instead of rendering a bare
# "Proceedings" heading over an empty <ol>. Markup + one CSS rule; it reaches a
# single page (22A226, whose JSON returns "ProceedingsandOrder":[] and whose
# official HTML docket is equally empty -- an upstream absence, not a fetch
# failure). Bumped anyway for the usual reason: the manifest digests inputs, and
# that page's inputs have not moved since v23, so without a bump it keeps the
# empty list forever.
#
# v25: surface the docket's linked application/petition ("Linked docket"), from
# the top-level `Links` field build_case() now carries. See #99 -- it is a
# DIFFERENT relationship from `related` and is kept in its own field and its own
# row, because hold_signal()'s companion tier reads `related` and would score a
# case's own stay application as a companion grant.
#
# ⚠️ Unlike v23 and v24, this one CANNOT be rolled out with reuse_from_runs. The
# existing cases-*.rds snapshots were built before build_case() read the field,
# so they carry no `linked` column and a render-only pass would publish nothing
# new. Needs a full-fetch rerender.
#
# v26: the Related and Linked docket rows link to the referenced case pages
# (#101). Markup only over data already in the snapshots, so this one CAN roll
# out with reuse_from_runs -- unlike v25. The set of linkable dockets is resolved
# once per batch (resolvable_dockets) and each page's slice of it is part of its
# manifest key, so a reference that could not resolve on one run becomes a link
# on the run after its target appears, instead of being skipped forever.
#
# v27: classify_argument() takes a case's LAST argument, not its first, and the
# decision after it -- a reargued case (Knick, Callais) was dated to its first
# argument and, for Callais, to the reargument order. A classifier change, so a
# bump (see docs/docket-pages.md); it moves a handful of pages, and rolls out
# with reuse_from_runs. Measured in docs/granted-noted.md.
#
# v28: the funnel reads the first-person summary disposition ("we reverse the
# District Court's judgment", 25-845), so a page that said "Pending" over a
# reversal says GVR'd. A classifier change; a handful of pages.
#
# v29: the disposition box names the summary form the order used -- "Summarily
# reversed", "Summarily affirmed", "Vacated as moot", "Vacated and remanded" --
# instead of "GVR'd" for the whole bucket. Wording only; the funnel bucket and
# its fingerprint are unchanged. Rolls out with reuse_from_runs; touches only
# the bucket's pages.
#
# v30: the counsel panel knows the original action's side words. The Court's
# JSON heads the moving side "Attorneys for Plaintiff" and the moving-side
# pattern knew Petitioner, Applicant and Appellant only, so 22O164 published
# counsel for the respondent and a dash for the plaintiffs. The side labels
# now use the Court's own word ("For plaintiff", "For applicant"). Wording and
# one regex; the back-catalog changes only on the original docket, which the
# daily renders by name.
#
# v31: on an original action the second side is "For defendant". The Court's
# JSON heads it "Attorneys for Respondent" even there, and v30 had followed
# the JSON. Original docket only.
# v32: a granted case dismissed after it was set for argument reads
# "Dismissed · <date of the Court's entry>", not "Set for argument · <the day
# it will not be heard>" (Genalo v. Black, 25-886, Rule 46, 11 Sep 2026).
# classify_argument() ranks Dismissed above Argued and Scheduled and records
# the date; the bump is what lets a page whose data has not changed since
# pick the new word up.
# v33: a question glued to the end of the one before it is split off again
# (unglue_enumerators in R/qp_extract.R). The QP extractor pasted continuation
# pages together with a space, so a question that closed one page and the
# "2." that opened the next shared a line, and the reflow -- which only sees an
# enumerator at a line start -- ran them together: 26-336 showed two questions
# for three. The join is fixed for new fetches; the reflow repair reaches the
# ~70 cached texts already glued (measured 2026-09-14) without a re-fetch. The
# heading's plural now follows the rendered list rather than the raw text. The
# cached QP is a manifest input and does not change, so only the bump gets
# these pages re-rendered.
# v34: merits-amicus side. resp_merits_brief_on() no longer takes a respondent
# brief filed "in support of petitioner" as the opposing respondent's brief, and
# reads the Court's "respondents' briefs on the merits ... extended to" date
# (plural) as well as the singular. 25-1017 had 17 petitioner-side amici
# coloured as the respondent's. A classifier change with the events unchanged,
# so only the bump re-renders the pages that carry it.
# v35: a scheduling order is procedural. "The time to file ... is extended to
# and including ... The reply brief shall be filed pursuant to Rule 25.3"
# (25-6623, Jul 20) took the yellow reply cover on "reply brief"; the reply rule
# is anchored to the filing entry and extension orders return early. Rolled
# with v34 in one pass -- v34 never reached the archive.
# v36: a merits brief is recognised by the PARTY'S NAME when the entry omits
# the role. The e-filing form "Brief of Apple Inc. submitted." (25-1311, Sep 14)
# rendered hollow until the Clerk's correction to "Brief of petitioner Apple
# Inc. filed." days later; the caption's two sides now colour it (blue / red),
# and the respondent's such brief also anchors the Rule 37 split. The joint
# appendix is labelled as itself. Rolled with v34 and v35 in one pass.
# v37: papers on a stay application docketed beside a petition are procedural.
# "Reply of applicant Apple Inc. filed." (25-1311, Aug 13, application 26A194)
# opened "Reply" after the grant and took the yellow merits-reply cover.
# v38: from an audit of all 21 OT2026 argument dockets (2026-09-16). A rejected
# tender ("not accepted for filing") is no filing; a respondent brief
# "supporting vacatur / reversal" is a side-switch and does not anchor the
# Rule 37 split (25-5343, 25-5930); the Court-appointed amicus defending the
# judgment is coloured and anchors it instead; and the Court's "is granted and
# the time is extended to" due-date wording is read (25-1003). Rolled with
# v34-v37 in one pass.
# v39: a re-render, not a template change. From 2026-09-16 to 22 the forecast
# on every page was scored with the petitioner mistyped (#192): the fix was to
# scoring code, which this key does not hash -- only the template, the model
# artifacts and the case's own data -- so every page rendered in that window
# hashed as unchanged and kept its wrong number through two fixed runs (26-304:
# 32% on the page, 73% in the manifest beside it). Also folds in gvr_ask and
# the below-base-rate reasons (#187, #191), which pages missed the same way.
# v40: the Case panel's "Orders" row -- each order list or miscellaneous order
# that named this docket, linked to the docket's own row on that page
# (orders/<date>.html#d-<docket>). The docket's slice of orders_docket_index()
# is in the manifest key, so a page re-renders when a new list names it; the
# bump carries the row to the back-catalog.
# v41: the conference forecast on pending paid petitions. The page already
# scored each petition at its next conference and kept only the GVR hazard (and
# P(granted ever), shown only 2pp off the headline); it now shows the whole
# competing-risks split -- granted / GVR / relisted / denied at that conference
# -- and P(granted ever), the conference report's row for the case. Read as of
# the render date, which the manifest key does not hash; a page re-renders when
# the docket moves, which after a conference it normally does (an order, or a
# fresh DISTRIBUTED entry).
# v42: the Case panel's "Subject area" row -- which of the Supreme Court
# Database's 14 issue areas the case is about, estimated from the caption and
# questions presented (R/subject_area.R, docs/subject-areas.md). Shown only at
# confidence >= SUBJECT_MIN_CONFIDENCE and never for an unreadable QP. The label
# as displayed is in the manifest key, so a page re-renders when it gains one;
# the bump carries the row to the back-catalog once subjects.json is filled.
# v43: applications the Court treated as petitions and granted (26A406 -> 26-426,
# 25A952/25A999 -> 25-1083/25-1084, 25A264 -> 25-332). Each side now links the
# other ("Granted as petition" / "Began as application"; conversion_dockets()),
# and the petition's page shows the questions the Court set in granting, not
# text extracted from the stay application (court_directed_qp()).
# v44: "Distributed for N conferences" counts distinct conferences, not
# DISTRIBUTED entries (25-1349 went to September 28, 2026 twice and read "2
# conferences"), noting the entries when they differ; reads the OT2017 archive's
# spelled-out dates too.
# v45: the "Rule 10:" line under the forecast reads the v2 petition cues, not
# v1. On the conference cache v1 claimed a dissent below on 437 petitions and v2
# on 124 -- the rest were citations to this Court's dissents -- and the v2 split
# cue now ignores a split the petition denies (PETITION_SIGNALS_VERSION 4).
# v46: application dispositions come from application_profile() (R/applications.R),
# the Interim tracker's grammar, which changes 25 application pages -- each one
# wrong before (refiled and live again, deferred to argument, treated as a
# petition; docs/applications.md). Also carries the masthead's tenth link,
# "Interim", to the case pages, which hold the masthead inline.
# v47: the headline forecast is the best estimate the site has, not the
# at-filing number for the petition's whole life. Before distribution it is the
# petition-stage figure, now labelled "at filing"; once distributed, the
# conference-stage P(granted ever) the conference report prints, labelled with
# its conference (or the SG-recommendation rate once the SG has answered), with
# the at-filing figure beneath. A decided page states the last forecast LOGGED
# before the decision (cases/forecasts.json) where there is one, and calls the
# petition-stage figure "At-filing estimate" rather than "Pre-decision
# estimate", which it never was. The manifest key gains the next conference
# still ahead, so a page re-renders when one passes. Chosen over a new
# day-indexed model after an adversarial review: the hybrid keeps most of the
# measured gain and one number per petition across the site.
# v48: the Court-appointed amicus is matched by its own brief, not by any entry
# that names it (COURT_APPOINTED_BRIEF_RX). The loose match painted "Argued."
# lines, scheduling orders and motion papers as dark-green amicus briefs (and
# counted them in the Case panel), took a lower court's appointee for the
# Court's, and dated the Rule 37 split at the argument where the appointee was
# the only anchor. Rendering only; 25 dockets carry the appointee.
# v49: the grant date that splits cert-stage from merits briefs is read with the
# funnel's GRANT_FORMS (docket_granted_on()). The loose "petition ... grant"
# match took sealing motions, distribution delays and "would grant" dissents
# for grants, so a denied petition's amici and opposition coloured as merits
# briefs; appeals had no grant date at all. Rendering only.
# v50: a distributed petition's forecast box puts the sentence explaining the
# headline directly after it, and the at-filing figure after that with its own
# base rate; each base rate names its population. Rendering only.
# v51: a petition with a Question Presented carries an empty, hidden "Similar
# questions" section and loads /qp.js, which fills it at read time from
# /questions/near/ (R/qp_index.R). The neighbours are deliberately NOT a page
# input: baked in, a list would go stale the day a newer petition asked the same
# question, since the daily re-renders only what it fetched. Markup only.
# v52: typographic quotation marks and apostrophes in the page's text and its
# title (smarten_html(), page_style.R). The case pages were the one large
# family written without it: "Jackson Women's Health", &quot;undue burden&quot;.
# Rendering only.
PAGE_TEMPLATE_VERSION <- "v52"

# ---- small helpers ------------------------------------------------------------
# A probability at significant figures, as the conference report prints it
# (conference_dash.R, where the reasoning lives): a GVR hazard is nearly always
# under 1%, and whole percents render it as a false "0%".
.pct_sig <- function(p) if (is.na(p)) "&mdash;" else
  if (p >= 0.10) sprintf("%.0f%%", 100 * p) else
  if (p >= 0.01) sprintf("%.1f%%", 100 * p) else
  if (p >= 1e-4) sprintf("%.2f%%", 100 * p) else "0%"
.esc <-function(x) { x <- x %||% ""; x[is.na(x)] <- ""; htmltools::htmlEscape(x) }
# Date -> "June 5, 2025" (no %e double-space); "" for missing.
.fmtdate <- function(d) {
  if (is.null(d) || length(d) == 0 || all(is.na(d))) return("")
  str_squish(format(as.Date(d[1]), "%B %e, %Y"))
}
.mdq <- function(x) {                    # QP markdown -> HTML (reflowed)
  if (is.null(x) || length(x) == 0) return("")
  x <- x[1]
  if (is.na(x) || x %in% c("", "-")) return("")
  commonmark::markdown_html(reflow_qp(strip_qp_heading(x)))
}

# ---- brief-cover classification (Rule 33.1(g)) --------------------------------
# The Court prints each filing on a fixed booklet-cover color. We have no
# structured "brief type" field -- only the docket's regular `Proceedings and
# Orders` phrasing -- so a small ordered set of patterns resolves each entry to
# its cover, and the grant date splits the cert-stage covers (cream amicus /
# orange opposition) from the merits covers (green amicus / blue-red briefs).
# Returns list(color, label) for a filed brief, or NULL for a procedural entry
# (order, application, distribution, waiver, argument) -- which renders hollow.
# The Court-appointed amicus's own brief, in the three forms the docket uses
# (measured over every archive, 2026-10-29: 13, 7 and 1 entries) -- and only
# when the appointee IS the filer, named straight after "of". Lower case: both
# callers match against a lowered entry.
COURT_APPOINTED_BRIEF_RX <- paste0(
  "^(brief (of|for) (the )?|brief amic(us|i) curiae of (the )?|amicus brief of (the )?)",
  "court-?appointed amic")

brief_cover <- function(text, granted_on = as.Date(NA), entry_date = as.Date(NA),
                        resp_brief_on = as.Date(NA), sides = NULL) {
  t <- text %||% ""
  if (length(t) == 0 || is.na(t)) return(NULL)
  t <- str_squish(str_replace_all(t, "<[^>]*>", ""))
  if (!nzchar(t)) return(NULL)
  low <- tolower(t)
  has <- function(rx) str_detect(low, rx)
  cov <- function(tok, lab) list(color = sprintf("var(--c-%s)", tok), label = lab)
  merits <- !is.na(granted_on) && !is.na(entry_date) && entry_date >= granted_on

  # Motions and applications are procedural even when they name a brief.
  if (has("^(joint |unopposed |consent )?motion\\b") || has("^application\\b")) return(NULL)
  # So is a scheduling order, which names every brief it schedules: 25-6623's
  # "The time to file the joint appendix and petitioner's brief on the merits
  # is extended to ... The reply brief shall be filed pursuant to Rule 25.3"
  # took the yellow reply cover on the words "reply brief" (2026-09-16).
  if (has("^the time to file") || has("is extended to and including")) return(NULL)
  # And so are the papers on a stay application docketed alongside a petition
  # (Rule 33.1(g) gives them no booklet cover): 25-1311's "Reply of applicant
  # Apple Inc. filed." (Aug 13, on application 26A194) took the yellow merits-
  # reply cover because it opened "Reply" after the grant (2026-09-16).
  if (has("\\bapplicants?\\b") || has("^(opposition|response) to (the )?(request for|application)"))
    return(NULL)
  # A rejected tender is not a filing: "Brief of Kendrick Beaird not accepted
  # for filing. (To be corrected - July 09, 2026)" sat beside the corrected
  # brief as a second blue dot on 25-5343, and likewise red on 25-170, 25-352
  # and 25-498 (audit of the OT2026 argument docket, 2026-09-16). The amicus
  # rule already excluded it; now every rule does.
  if (has("not accepted for filing")) return(NULL)
  # Amicus: cream at the petition stage; green on the merits. Dark green =
  # supporting respondent, light green = supporting petitioner or neither party.
  # The docket text usually omits the side, so Rule 37's schedule is the tell:
  # amici for petitioner/neither are due after the PETITIONER's merits brief,
  # amici for respondent after the RESPONDENT's -- so a merits amicus filed on or
  # after the respondent's brief supports the respondent. An explicit "in support
  # of ..." in the text (rare) overrides the timing.
  # Two phrasings, and the docket uses both. The long-standing one is "Brief
  # amicus curiae of X filed."; the newer electronic-filing one reverses it to
  # "Amicus brief of X submitted." Only the first was matched, so 25-170's seven
  # Aug 3 amici -- filed the day the respondent's amici were due -- rendered as
  # hollow procedural dots instead of dark green. The new wording appears in 9 of
  # 14 argued cases sampled, back to Sep 2025.
  #
  # "not accepted for filing" is excluded, and that matters more than it looks:
  # in the sample the new wording is used for REJECTED tenders more often than
  # for accepted ones (10 vs 7), because it is the e-filing intake record rather
  # than the docket entry. A rejected brief is corrected and re-filed under its
  # own entry, so counting the rejection double-counts the brief -- 25-170's one
  # rejected new-wording entry is Professor Jason Johnston, already on the docket
  # from Oct 9. The old wording never carries a rejection (0 across the sample),
  # so this guard only ever bites the new one; it is applied to both for safety.
  #
  # Anchored at the start so "Motion for leave to file an amicus brief" does not
  # match (motions already return procedural above, but only just).
  # An amicus the Court appointed to defend the judgment below, where the
  # respondent has abandoned it (25-5343, Beaird v. United States: the
  # government filed "Supporting Vacatur" and the Court appointed counsel to
  # argue the other side). The entry reads "Brief of Court-appointed amicus
  # curiae filed", which neither amicus form matched, so it rendered hollow. It
  # argues the respondent's side by construction, so it takes that shade, and
  # it anchors the Rule 37 split the way the respondent's brief would (see
  # resp_merits_brief_on()).
  #
  # Anchored to the FILING (COURT_APPOINTED_BRIEF_RX). Matched anywhere, the rule
  # painted 26 entries dark green that are not briefs at all -- the "Argued."
  # line naming the appointee as an advocate, "The brief of Court-Appointed
  # amicus ... shall be filed" orders, oppositions and replies about the
  # appointee's motions -- and one that is an ordinary amicus: "Brief amicus
  # curiae of Third Circuit Court-Appointed Amicus Curiae supporting neither
  # party" is a LOWER court's appointee, and takes the general rule below.
  if (str_detect(low, COURT_APPOINTED_BRIEF_RX) && !has("not accepted for filing"))
    return(cov("dgreen", "Court-appointed amicus brief (defending the judgment below)"))
  if ((has("brief\\s+amic(us|i)\\s+curiae") || has("^amicus\\s+brief\\b")) &&
      !has("not accepted for filing")) {
    if (merits) {
      resp_lab <- "Amicus brief (supporting respondent)"
      pet_lab  <- "Amicus brief (supporting petitioner or neither party)"
      if (has("in support of respond")) return(cov("dgreen", resp_lab))
      if (has("in support of (petition|neither)")) return(cov("lgreen", pet_lab))
      if (!is.na(resp_brief_on) && !is.na(entry_date) && entry_date >= resp_brief_on)
        return(cov("dgreen", resp_lab))
      return(cov("lgreen", pet_lab))
    }
    return(cov("cream", "Amicus brief (petition stage)"))
  }
  # Respondent's cert-stage answer.
  if (has("in opposition") || has("motion to dismiss or affirm"))
    return(cov("orange", "Brief in opposition"))
  # Merits reply (yellow) vs. cert-stage reply to the opposition (tan). A merits
  # reply reads "Reply brief of petitioner ..."; the cert reply, "Reply of ...".
  # Anchored: the filing entry OPENS with "Reply brief of ..."; an order that
  # merely mentions one ("The reply brief shall be filed ...") does not.
  if (has("^reply brief") || (has("^reply\\b") && merits))
    return(cov("yellow", "Reply brief on the merits"))
  if (has("^reply\\b"))
    return(cov("tan", "Reply to brief in opposition"))
  # The petition itself (and its jurisdictional-statement / extraordinary-writ
  # cousins), all three white under Rule 33.1(g). Guarded on "filed" so a
  # granted/denied ORDER line stays procedural.
  #
  # "^statement as to jurisdiction" is how the Court actually words a direct
  # appeal's opening filing; "^jurisdictional statement" is how this code assumed
  # it did, and matched 0 of the 34 appeals in the 2017-2024 archive, so their
  # opening filing has always rendered as a hollow procedural dot. The wrong
  # pattern is kept because it costs nothing and the docket's wording is not
  # guaranteed uniform.
  if (has("filed") && !has("rehearing") &&
      (has("^petition for (a )?writ of certiorari") ||
       has("^statement as to jurisdiction") ||
       has("^jurisdictional statement") ||
       has("^petition for an? extraordinary writ"))) {
    # Same cover, but name the document the reader is hovering over. The legend
    # is keyed on the colour ("Petition"), not on this label, so it stays true.
    js <- has("^statement as to jurisdiction") || has("^jurisdictional statement")
    return(cov("white", if (js) "Jurisdictional statement" else "Petition for certiorari"))
  }
  # Fixed tan (checked before the merits briefs so a "supplemental brief of
  # petitioner" isn't mistaken for the merits opener).
  # Anchored: "Joint motion ... to dispense with printing the joint appendix"
  # (25-840) is a motion, and the guard above now catches it, but the filing
  # itself always opens "Joint appendix".
  if (has("^joint appendix"))
    return(cov("tan", "Joint appendix"))
  if (has("supplemental brief") || has("petition for rehearing"))
    return(cov("tan", "Supplemental / rehearing filing"))
  # Merits briefs -- only after a grant; before it these strings don't occur.
  if (merits && has("brief (of|for) (the )?(petitioner|appellant)"))
    return(cov("blue", "Petitioner's brief on the merits"))
  if (merits && has("brief (of|for) (the )?(respondent|appellee)"))
    return(cov("red", "Respondent's brief on the merits"))
  # The role is often missing at filing time: the e-filing entry reads "Brief
  # of Apple Inc. submitted." and the Clerk corrects it to "Brief of petitioner
  # Apple Inc. filed." days later (25-1311, Sep 14 2026), so the page rendered
  # in between showed the petitioner's merits brief as a hollow procedural dot.
  # Same for the respondent (25-170's "Brief of Cty. Comm'rs of Boulder Cty.,
  # et al. submitted"). Match the PARTY instead, from the caption: a merits
  # "Brief of/for <name> ..." whose name is the petitioner's is blue, the
  # respondent's red. Anchored at the start and only after a grant, so an
  # amicus ("Brief amicus curiae of ...") or a cert-stage opposition never
  # reaches here.
  if (merits && !is.null(sides) && has("^brief (of|for) ")) {
    side <- party_side(str_remove(low, "^brief (of|for) "), sides)
    if (identical(side, "pet"))  return(cov("blue", "Petitioner's brief on the merits"))
    if (identical(side, "resp")) return(cov("red", "Respondent's brief on the merits"))
  }
  NULL
}

# The two sides' short names from a docket caption ("Apple Inc., Petitioner v.
# Epic Games, Inc." -> pet "apple inc", resp "epic games inc"): roles and
# punctuation stripped, lower case. NULL when the caption has no "v.".
#
# NOT caption_sides(). This was born under that name (#175, 2026-09-16) and
# every entry point sources this file after cert_model.R, so for six days it
# replaced the model's caption_sides() -- the one classify_entity() reads the
# petitioner from. Lower-cased, "United States" no longer matched the
# case-sensitive US_FED_RX, and every federal petitioner scored as a private
# individual: 26-304 fell from 75% to 32% and out of the "All pending" window
# it should have led. lint_r_names.py now fails the build on a top-level name
# defined in two R/ files.
.brief_caption_sides <- function(caption) {
  cap <- str_squish(str_remove_all(caption %||% "",
    regex(",\\s*(petitioners?|respondents?|appellants?|appellees?|applicants?|plaintiffs?|defendants?)\\b",
          ignore_case = TRUE)))
  if (is.na(cap) || !str_detect(cap, "\\bv\\.?\\s")) return(NULL)
  parts <- str_split_fixed(cap, "\\s+v\\.?\\s+", 2)
  norm <- function(x) str_squish(str_replace_all(tolower(x), "[^a-z0-9 ]", " "))
  list(pet = norm(parts[1, 1]), resp = norm(parts[1, 2]))
}

# How strongly `who` (the text after "brief of", lower case) names this party:
# 0 = not at all. The whole name as a phrase ("united states", "epic games
# inc") scores its length, so when one side's name contains the other's
# ("United States" v. "United States Postal Service") the longer, more specific
# match wins at the caller. Failing that, the docket abbreviates freely ("Cty.
# Comm'rs of Boulder Cty., et al." for "Board of County Commissioners of
# Boulder County"), so a distinctive word -- not an article, not the "of the
# united states" boilerplate, not a corporate suffix -- appearing as a whole
# word scores 1; two such words, 2. A caller treats a tie as no match.
party_score <- function(who, name) {
  if (is.null(name) || is.na(name) || !nzchar(name)) return(0)
  who_w <- str_squish(str_replace_all(who, "[^a-z0-9 ]", " "))
  core <- str_squish(str_remove(name, "\\bet al\\b.*$"))
  if (nzchar(core) && str_detect(who_w, paste0("\\b", core, "\\b"))) return(10 + nchar(core))
  stop_w <- c("the", "of", "a", "an", "and", "et", "al", "inc", "llc", "llp", "co", "corp",
              "corporation", "company", "ltd", "state", "states", "united", "in", "re", "ex", "rel")
  w <- setdiff(str_split(core, " ")[[1]], stop_w)
  w <- unique(w[nchar(w) >= 4])
  if (!length(w)) return(0)
  # Every distinctive word, not the first few: "Cty. Comm'rs of Boulder Cty."
  # keeps only the fourth word of "Board of County Commissioners of Boulder
  # County" intact.
  sum(vapply(w, function(x) str_detect(who_w, paste0("\\b", x, "\\b")), logical(1)))
}
# Which side `who` names: "pet", "resp", or NA when neither or both equally.
party_side <- function(who, sides) {
  if (is.null(sides)) return(NA_character_)
  sp <- party_score(who, sides$pet); sr <- party_score(who, sides$resp)
  if (sp == 0 && sr == 0 || sp == sr) return(NA_character_)
  if (sp > sr) "pet" else "resp"
}

# Amicus tallies for the Case panel, derived from the SAME brief_cover
# classification as the timeline dots (so the counts always match the colors):
# cert-stage amici (cream) and merits amici, the latter split by Rule 37 side
# (light green = petitioner/neither, dark green = respondent). Returns a list of
# integer counts; brief_cover is a cheap regex pass so re-classifying here (rather
# than threading counts back out of docket_timeline) keeps the two concerns clean.
# The respondent's merits-brief date: the Rule 37 split point for colouring
# merits amici (amici for respondent are due after it, amici for petitioner or
# neither party before it). NA if no opposing respondent brief is on the docket
# and the Court has stated no due date, in which case merits amici take the
# petitioner/neither (light-green) reading.
#
# (a) The role is stated: "Brief of respondents ... filed." LATEST, not
#     earliest: a respondent aligned WITH the petitioner (private plaintiffs
#     where the United States is petitioner, as in 23-477) files on the
#     petitioner's earlier schedule, so only the last respondent brief marks
#     the party actually opposing. And a respondent brief that SAYS it supports
#     the petitioner is not that party's brief at all -- 25-1017 (RNC v. Mi
#     Familia Vota) had three of them on Aug 28 ("Brief of respondent United
#     States in support of petitioner", "... in partial support of
#     petitioner") and nothing yet from the respondents actually opposing, due
#     Oct 13; taking the latest of the three dated the split Aug 28 and
#     coloured all 17 of the Sep 3-4 amici, Kansas et al. among them, as
#     supporting the respondent. Excluded (2026-09-16).
#
# (b) The Court often names the PARTY instead of its role, and then (a)
#     matches nothing at all. 25-170's respondent brief reads "Brief of Cty.
#     Comm'rs of Boulder Cty., et al. submitted." -- no "respondent", and not
#     even "filed" -- so the date came out NA and all 21 of its respondent-side
#     amici rendered light green.
#
#     The fix is not to loosen (a) to any "Brief of ...": on a VIDED cross-
#     petition that matches the wrong side. 24-1287 carries "Brief of State
#     Respondents in No. 25-250" and "Brief of private respondents V.O.S.
#     Selections (as to 25-250)" -- parties aligned WITH this docket's
#     petitioners -- and a loosened rule flipped 33 of its amici to the
#     respondent's side.
#
#     Use instead the date the Court states outright when it extends the merits
#     schedule. Where both signals exist they agree exactly (7 of 7 argued
#     cases sampled), so this only ever fills a gap. Take the EARLIER of the
#     two: Rule 37 keys amici off the date the brief was DUE, so 25-170's brief
#     -- rejected on its due date and corrected a week later -- still anchors
#     its Jul 31 amicus to Jul 27. The Court writes "respondents' briefs on the
#     merits" as often as "respondent's brief", so the pattern takes both;
#     the singular-only form is what left 25-1017's Oct 13 unread.
resp_merits_brief_on <- function(ev, granted_on = as.Date(NA), sides = NULL) {
  resp_brief_on <- as.Date(NA)
  if (!is.data.frame(ev) || is.na(granted_on)) return(resp_brief_on)
  et <- ev[["Proceedings and Orders"]] %||% ""; et[is.na(et)] <- ""
  ed <- suppressWarnings(lubridate::mdy(ev$Date))
  low <- tolower(str_squish(str_replace_all(et, "<[^>]*>", "")))
  # (c) The role is missing but the PARTY is the respondent by name -- the
  #     e-filing form "Brief of Epic Games, Inc. submitted." before the Clerk
  #     adds "respondent" (see brief_cover(), 25-1311). Same exclusions as (a).
  by_name <- if (is.null(sides)) rep(FALSE, length(low)) else
    str_detect(low, "^brief (of|for) ") &
    vapply(str_remove(low, "^brief (of|for) "),
           function(w) identical(party_side(w, sides), "resp"), logical(1))
  # A respondent that has switched sides is not the opposing party: "in
  # support of petitioner" (25-1017), and the confession-of-error forms
  # "supporting vacatur" / "supporting reversal" (25-5343, 25-5930: the
  # government and a warden filing on the petitioner's schedule, after which
  # every amicus for vacatur was coloured as the respondent's).
  aligned <- regex(paste0("in (partial )?support of (the )?(petitioner|appellant)|",
                          "support(ing|s) (vacatur|reversal|(the )?petitioner)"), ignore_case = TRUE)
  ri <- which((str_detect(et, regex("^brief (of|for) (the )?(respondent|appellee)", ignore_case = TRUE)) | by_name) &
              !str_detect(et, regex("in opposition|supplement|not accepted for filing", ignore_case = TRUE)) &
              !str_detect(et, aligned) &
              !is.na(ed) & ed >= granted_on)
  if (length(ri)) resp_brief_on <- suppressWarnings(max(ed[ri], na.rm = TRUE))
  if (is.infinite(resp_brief_on)) resp_brief_on <- as.Date(NA)
  # (d) A Court-appointed amicus defending the judgment files on the
  #     respondent's schedule and IS the opposing brief for Rule 37 purposes.
  #     The appointee's BRIEF, not any entry naming the appointee: matched
  #     loosely, the latest such entry was usually the "Argued." line, so where
  #     this was the only anchor every respondent-side amicus filed before
  #     argument took the petitioner's shade.
  ci <- which(str_detect(low, COURT_APPOINTED_BRIEF_RX) & !str_detect(low, "not accepted for filing") &
              !is.na(ed) & ed >= granted_on)
  if (length(ci)) {
    d_ci <- max(ed[ci])
    resp_brief_on <- if (is.na(resp_brief_on)) d_ci else min(resp_brief_on, d_ci)
  }
  due <- suppressWarnings(lubridate::mdy(str_match(et, regex(
    # ".{0,40}" between: the Court also writes "... brief on the merits is
    # granted and the time is extended to and including ..." (25-1003).
    paste0("respondents?.{0,3} briefs? on the merits.{0,40}?extended to and ",
           "including ([A-Z][a-z]+ \\d{1,2}, \\d{4})"),
    ignore_case = TRUE))[, 2]))
  due <- due[!is.na(due) & due >= granted_on]
  if (length(due)) {
    d_due <- max(due)   # the last extension granted is the operative deadline
    resp_brief_on <- if (is.na(resp_brief_on)) d_due else min(resp_brief_on, d_due)
  }
  resp_brief_on
}

# Cert-grant date -- the stage line for brief-cover coloring. Detected straight
# from the docket ("Petition GRANTED" / "certiorari ... granted"); NA if never
# granted, so an ungranted case keeps the safe cert-stage covers throughout.
# Shared with the amicus page (R/amicus.R), which must split cert-stage from
# merits briefs exactly where the case pages do.
docket_granted_on <- function(ev) {
  granted_on <- as.Date(NA)
  if (!is.data.frame(ev)) return(granted_on)
  po <- str_squish(coalesce(ev[["Proceedings and Orders"]] %||% "", ""))
  # A real grant of review, read with the funnel's own grammar (GRANT_FORMS),
  # which also knows an appeal's "probable jurisdiction noted" and an
  # application treated as a petition. This used to be any line naming the
  # petition and then "grant": "Motion (18M64) for leave to file a petition ...
  # under seal Granted", "Motion to delay distribution of the petition ...
  # granted", "Petition DENIED. Justice Alito would grant the petition" and
  # "DISMISSED as improvidently granted" all dated a grant. Measured
  # 2026-10-30 on OT17-OT26: 515 dockets carried a false grant (128 with
  # amici, whose cert-stage briefs then coloured as merits briefs), 25 a grant
  # months early, and 14 appeals none at all.
  gi <- which(rx_any(po, GRANT_FORMS))
  if (length(gi)) granted_on <- suppressWarnings(min(lubridate::mdy(ev$Date[gi]), na.rm = TRUE))
  if (is.infinite(granted_on)) granted_on <- as.Date(NA)
  granted_on
}

amicus_counts <- function(ev, granted_on = as.Date(NA), resp_brief_on = as.Date(NA), sides = NULL) {
  out <- list(cert = 0L, merits = 0L, mpet = 0L, mresp = 0L)
  if (!is.data.frame(ev) || nrow(ev) == 0) return(out)
  po <- ev[["Proceedings and Orders"]] %||% ""
  ed <- suppressWarnings(lubridate::mdy(ev$Date))
  for (i in seq_along(po)) {
    cv <- brief_cover(po[i], granted_on, ed[i], resp_brief_on, sides)
    if (is.null(cv)) next
    if (grepl("c-cream", cv$color, fixed = TRUE)) out$cert  <- out$cert  + 1L
    else if (grepl("c-lgreen", cv$color, fixed = TRUE)) out$mpet  <- out$mpet  + 1L
    else if (grepl("c-dgreen", cv$color, fixed = TRUE)) out$mresp <- out$mresp + 1L
  }
  out$merits <- out$mpet + out$mresp
  out
}

# Compact key shown once under the Proceedings heading (only on pages that carry
# at least one colored dot). aria-hidden: it re-states the per-entry tooltips.
DOCKET_LEGEND <- paste0(
  "<div class='tl-legend' aria-hidden='true'>",
  "<span><i style='background:var(--c-white)'></i>Petition</span>",
  "<span><i style='background:var(--c-orange)'></i>Opposition</span>",
  "<span><i style='background:var(--c-cream)'></i>Amicus (cert)</span>",
  "<span><i style='background:var(--c-blue)'></i>Petitioner brief</span>",
  "<span><i style='background:var(--c-red)'></i>Respondent brief</span>",
  "<span><i style='background:var(--c-lgreen)'></i>Amicus (for pet./neither)</span>",
  "<span><i style='background:var(--c-dgreen)'></i>Amicus (for resp.)</span>",
  "<span><i style='background:var(--c-yellow)'></i>Reply (merits)</span>",
  "<span><i style='background:var(--c-tan)'></i>Reply / other</span>",
  "<span><i class='hollow'></i>Procedural</span></div>")

# The two sides of a docket, by the role word the Court's JSON heads them with.
.SIDE_MOVING_RX   <- "Petitioner|Applicant|Appellant|Plaintiff|Movant"
.SIDE_OPPOSING_RX <- "Respondent|Appellee|Defendant"

# "For petitioner" / "For plaintiff" / "For applicant": the Court's own role
# word for the side matching `rx`, lower-cased, or `default` when the docket
# carries no such side.
docket_side_label <- function(parties, rx, default) {
  w <- if (is.data.frame(parties) && nrow(parties) && "type" %in% names(parties))
    parties$type[str_detect(parties$type %||% "", rx)] else character()
  w <- w[!is.na(w) & nzchar(w)]
  # Singular, whatever the Court's count: the panel names a side, not a
  # party list, and "For respondent" has been its wording on every page.
  word <- if (length(w)) str_remove(str_to_lower(str_squish(w[1])), "s$") else default
  paste0("For ", .esc(word))
}

# ---- counsel of record ---------------------------------------------------------
# The Court lists every attorney with the party they appear for. Until 2026-12-28
# the panel showed a side's first counsel of record and no party: 26-502 (Odom v.
# Oklahoma) named the child's lawyer, not the State's, and did not say which.

COUNSEL_SHOWN     <- 4L     # entries shown before the rest fold away
COUNSEL_PARTY_MAX <- 160L   # a party list longer than this is cut (one runs to 542)

# The words that identify a party, for telling one spelling of it from another:
# not titles, corporate suffixes or the "State of" and "County Board of" that
# unrelated parties share.
.PARTY_STOP <- c("et", "al", "the", "of", "and", "in", "his", "her", "their", "its", "for", "as", "on", "by",
                 "official", "capacity", "petitioner", "petitioners", "respondent", "respondents",
                 "appellant", "appellants", "appellee", "appellees", "inc", "llc", "corp", "co", "ltd", "lp",
                 "company", "corporation", "incorporated", "att", "atty", "gen", "attorney", "general", "acting",
                 "secretary", "sec", "director", "dir", "warden", "superintendent", "governor", "commissioner",
                 "state", "county", "city", "board", "department", "dept", "university", "univ")
.party_tokens <- function(x) {
  t <- str_split(str_squish(str_replace_all(str_to_lower(x %||% ""), "[^a-z0-9]+", " ")), " ")[[1]]
  setdiff(t[nchar(t) > 1], .PARTY_STOP)
}
# Do two names share more than half of the shorter one's identifying words?
# Initials have none ("D. V. D."), so those are compared letter for letter.
.counsel_same_party <- function(a, b) {
  bare <- function(x) str_remove_all(str_to_lower(str_remove(x %||% "", regex(",? et al\\b.*$", ignore_case = TRUE))), "[^a-z0-9]")
  if (nzchar(bare(a)) && bare(a) == bare(b)) return(TRUE)
  ta <- .party_tokens(a); tb <- .party_tokens(b)
  # The Court's short form of an officer, "Bonta, Att'y Gen. of CA".
  short <- function(x) str_to_lower(str_match(x %||% "", "^\\s*([A-Za-z'-]{3,}),")[1, 2])
  if (short(a) %in% tb || short(b) %in% ta) return(TRUE)
  length(ta) > 0 && length(tb) > 0 && length(intersect(ta, tb)) / min(length(ta), length(tb)) > 0.5
}

#' One side's lead counsel, a row per attorney: attys, firm, party (every party
#' the attorney is listed for), of_record. The party the caption names comes
#' first; otherwise the Court's order stands. A party with no counsel of record
#' is represented by its first attorney, of_record FALSE -- unless it is a
#' second spelling of a party already listed, or the attorney is a colleague of
#' one, which is how the Court's list carries co-counsel. A side with no counsel
#' of record at all (a pro se petitioner) keeps its first row.
side_counsel <- function(parties, rx, caption_party = NA_character_) {
  none <- tibble(attys = character(), firm = character(), party = character(), of_record = logical())
  if (!is.data.frame(parties) || nrow(parties) == 0 || !all(c("attys", "type") %in% names(parties))) return(none)
  s <- parties[which(str_detect(parties$type, rx)), , drop = FALSE]
  if (!nrow(s)) return(none)
  chr <- function(nm) { x <- if (nm %in% names(s)) as.character(s[[nm]]) else rep(NA_character_, nrow(s)); str_squish(coalesce(x, "")) }
  s <- tibble(attys = chr("attys"), firm = chr("firm"), party = str_replace(chr("names"), regex("(,? et al\\.?)+$", ignore_case = TRUE), ", et al."),
              of_record = if ("counsel_of_record" %in% names(s)) s$counsel_of_record %in% TRUE else FALSE)
  s <- s[nzchar(s$attys), , drop = FALSE]
  if (!nrow(s)) return(none)
  cor <- s[s$of_record, , drop = FALSE]
  if (nrow(cor)) {
    rest <- s[!s$of_record & nzchar(s$party), , drop = FALSE]
    for (i in seq_len(nrow(rest))) {
      known <- rest$attys[i] %in% cor$attys || (nzchar(rest$firm[i]) && rest$firm[i] %in% cor$firm) ||
        any(vapply(cor$party, function(p) .counsel_same_party(p, rest$party[i]), logical(1)))
      if (!known) cor <- rbind(cor, rest[i, ])
    }
    s <- cor
  } else s <- s[1, , drop = FALSE]
  out <- do.call(rbind, lapply(unique(s$attys), function(a) {
    r <- s[s$attys == a, , drop = FALSE]
    pn <- r$party[nzchar(r$party)]; pn <- pn[!duplicated(str_to_lower(pn))]
    tibble(attys = a, firm = c(r$firm[nzchar(r$firm)], "")[1], party = paste(pn, collapse = "; "), of_record = any(r$of_record))
  }))
  lead <- str_remove(caption_party %||% NA_character_, regex(",? et al\\.?.*$", ignore_case = TRUE))
  if (nrow(out) > 1 && !is.na(lead) && nzchar(lead)) {
    named <- vapply(out$party, function(p) .counsel_same_party(p, lead), logical(1))
    out <- out[order(!named), , drop = FALSE]
  }
  out
}

# The two sides of a caption; NA where there is no " v. " ("In re ...").
.caption_side <- function(caption, side = c("moving", "opposing")) {
  x <- str_split_fixed(as.character(caption %||% ""), " v\\. ", 2)[1, ]
  if (!nzchar(x[2])) return(NA_character_)
  str_squish(if (match.arg(side) == "moving") x[1] else x[2])
}

# Whether the party of a side's only listed party needs saying: the caption does
# not already say it, because it names someone else (the child in "Odom v.
# Oklahoma") or names others too ("Scutari, et al." where counsel appears for
# Scutari alone). With one named respondent the Solicitor General's client is no
# mystery ("SEC", "CIR"), and a bare title ("Warden") says nothing.
.party_needs_saying <- function(party, caption_party, firm = "") {
  if (is.na(caption_party) || !length(.party_tokens(party))) return(FALSE)
  several <- str_detect(caption_party, "et al\\b")
  if (!.counsel_same_party(party, caption_party)) return(several || !any(str_detect(firm, "^(Acting )?Solicitor General$")))
  several && !str_detect(party, regex("et al\\b|respondents|appellees|defendants", ignore_case = TRUE))
}

#' The counsel slot for one side: "" when it lists nobody. `label` is
#' docket_side_label()'s "For respondent". Where several parties have counsel
#' each entry is headed by its party; where one does, it is named only when
#' `name_lone` and the caption leaves it unclear.
docket_counsel_html <- function(cn, label, caption_party = NA_character_, name_lone = FALSE) {
  if (!nrow(cn)) return("")
  one <- function(i) {
    fm <- cn$firm[i]
    paste0("<span class='cname'>", .esc(cn$attys[i]), "</span>",
           if (nzchar(fm) && fm != cn$attys[i]) paste0("<br><span class='firm'>", .esc(fm), "</span>") else "",
           # A party appearing for itself has no counsel to be of record.
           if (nrow(cn) > 1 && !cn$of_record[i] && !.counsel_same_party(cn$attys[i], cn$party[i]))
             "<br><span class='cnote'>Not listed as counsel of record</span>" else "")
  }
  party <- function(p) {
    if (!nzchar(p)) return("")
    if (nchar(p) <= COUNSEL_PARTY_MAX) return(paste0("<span class='cparty'>", .esc(p), "</span><br>"))
    cut <- str_remove(str_sub(p, 1, COUNSEL_PARTY_MAX), "[,;]?\\s+\\S*$")
    paste0("<span class='cparty' title='", gsub("'", "&#39;", .esc(p), fixed = TRUE), "'>", .esc(cut), " &hellip;</span><br>")
  }
  # Two counsel for the same party share its heading.
  grp <- match(cn$party, unique(cn$party))
  who <- function(g) paste(vapply(which(grp == g), one, ""), collapse = "<br>")
  if (max(grp) == 1L) {
    p <- if (name_lone && .party_needs_saying(cn$party[1], caption_party, cn$firm)) party(cn$party[1]) else ""
    return(paste0("<p class='cslot'><span class='side'>", label, "</span><br>", p, who(1L), "</p>"))
  }
  items <- vapply(unique(grp), function(g) paste0("<p class='cslot'>", party(cn$party[match(g, grp)]), who(g), "</p>"), "")
  if (length(items) > COUNSEL_SHOWN + 1L)
    items <- c(items[seq_len(COUNSEL_SHOWN)],
               sprintf("<details class='cmore'><summary>%d more</summary>", length(items) - COUNSEL_SHOWN),
               items[-seq_len(COUNSEL_SHOWN)], "</details>")
  paste0("<div class='cside'><p class='cslot'><span class='side'>", str_replace(label, "s?$", "s"), "</span></p>",
         paste(items, collapse = ""), "</div>")
}

#' Both sides' counsel, as the Counsel of record panel prints them.
docket_counsel_sides <- function(parties, caption, labels) {
  cp <- .caption_side(caption, "moving"); co <- .caption_side(caption, "opposing")
  paste0(docket_counsel_html(side_counsel(parties, .SIDE_MOVING_RX, cp), labels[1], cp),
         docket_counsel_html(side_counsel(parties, .SIDE_OPPOSING_RX, co), labels[2], co, name_lone = TRUE))
}

# Proceedings timeline, newest first (by parsed date, so a bad source date can't
# scramble the order). Proceeding text is stripped of any inline HTML and escaped;
# document links come from the docs_/links_ (JSON) or Document_/links_ (historical
# scrape) columns. The links div is emitted only when there is at least one link.
docket_timeline <- function(ev, granted_on = as.Date(NA), resp_brief_on = as.Date(NA), sides = NULL) {
  if (!is.data.frame(ev) || nrow(ev) == 0) return("")
  dcols <- str_subset(names(ev), "^(docs_|Document_)"); lcols <- str_subset(names(ev), "^links_")
  edate <- suppressWarnings(lubridate::mdy(ev$Date))
  ord <- order(edate, decreasing = TRUE, na.last = TRUE)
  any_cover <- FALSE
  items <- map_chr(ord, function(i) {
    dt <- ev$Date[i] %||% ""
    raw <- ev[["Proceedings and Orders"]][i] %||% ""
    tx <- .esc(str_replace_all(raw, "<[^>]*>", ""))
    # Booklet-cover dot: colored + tooltipped for a filed brief, hollow (proc)
    # for orders/applications/etc.
    cov <- brief_cover(raw, granted_on, edate[i], resp_brief_on, sides)
    if (is.null(cov)) {
      li_open <- "<li class='proc'>"
    } else {
      any_cover <<- TRUE
      # single-quoted attribute, so escape any apostrophe in the label too.
      li_open <- sprintf("<li style='--dot:%s' title='%s'>", cov$color,
                         gsub("'", "&#39;", .esc(cov$label), fixed = TRUE))
    }
    docs <- ""
    if (length(lcols)) {
      ls <- unlist(ev[i, lcols], use.names = FALSE)
      ds <- if (length(dcols)) unlist(ev[i, dcols], use.names = FALSE) else rep(NA_character_, length(ls))
      k <- which(!is.na(ls))
      if (length(k)) {
        anchors <- sprintf("<a href='%s' target='_blank' rel='noopener'>%s</a>", ls[k],
          ifelse(is.na(ds[k]) | ds[k] == "", "Document", .esc(ds[k])))
        docs <- paste0("<div class='tl-docs'>", paste(anchors, collapse = ""), "</div>")
      }
    }
    sprintf("%s<div class='tl-date'>%s</div><div class='tl-body'>%s%s</div></li>", li_open, .esc(dt), tx, docs)
  })
  out <- paste(items, collapse = "")
  attr(out, "any_cover") <- any_cover
  out
}

# ---- application dispositions -------------------------------------------------
# Applications are excluded from classify_petitions(), so this is the ONLY
# classifier an NNA### docket gets. Since v46 it is application_profile() in
# R/applications.R -- the grammar the Interim tracker (/applications/) reads --
# so a case page and the tracker can no longer disagree about the same docket.
#
# Until v46 this file carried its own grammar. It is gone, but the dockets that
# shaped it are all still read correctly, and each is named in applications.R:
#
#  - 18A1238 (Dunn v. Price): a COLLATERAL motion granted in the order that
#    DENIES the application ("... The applications for leave to file ... under
#    seal ... are granted"). A stay of execution published as "Application
#    granted" until v23. Now: a sentence that numbers its own docket is
#    authoritative, and an unnumbered collateral sentence rules on nothing.
#  - 21A244 (NFIB v. OSHA): the per curiam's "The application(s) ..." voice,
#    which a "^Application" anchor never saw. 45 pages sat at "pending".
#  - 18A653: a word-limit request is collateral vocabulary AND an application
#    of its own, ruled on in a numbered sentence -- so it still reads granted.
#  - The extension precedence (22A209, 67 dockets): a granted extension
#    outranks a later refusal to extend further.
#
# What the shared grammar adds, measured over all 10,205 OT2017-OT2026
# application dockets against the classifier it replaced: 25 pages change, and
# each was wrong (docs/applications.md has the table) -- 7 refiled after a
# denial and live again ("denied"), 6 deferred to argument and 5 treated as cert
# petitions ("granted": the PETITION was granted), Trump v. United States's stay
# dismissed as moot ("granted"), a quorum closure, a withdrawn refiling, a
# partial grant, and two per curiam rulings the old one missed.
#
# Returns list(outcome, date); outcome NA means undisposed. The vocabulary is
# this page's: "granted in part" is "partial", and "deferred" / "converted"
# are new in v46.
classify_application_events <- function(et, ed, dkt = NA_character_) {
  none <- list(outcome = NA_character_, date = as.Date(NA))
  if (!length(et)) return(none)
  if (!exists("application_profile", mode = "function"))
    stop("classify_application_events(): R/applications.R is not loaded", call. = FALSE)
  ev <- data.frame(Date = format(as.Date(ed), "%b %d %Y"),
                   `Proceedings and Orders` = coalesce(as.character(et), ""),
                   check.names = FALSE, stringsAsFactors = FALSE)
  p <- application_profile(ev, dkt)
  out <- switch(p$outcome, pending = NA_character_, "granted in part" = "partial", p$outcome)
  list(outcome = out, date = if (is.na(out)) as.Date(NA) else p$outcome_date)
}

# Status-adaptive disposition box. Pending paid petitions get the forecast
# (a prediction); resolved cases lead with the outcome and keep the pre-decision
# estimate as a retrospective note.
# The funnel's "gvr" bucket is every summary merits disposition -- one bucket,
# because the statistics want one. The case page owes the reader the word the
# order actually used: 25-845 was a summary REVERSAL of a section 1253 appeal,
# with nothing granted and nothing sent back for reconsideration, and its page
# said "GVR'd"; a summary affirmance said the same. Reads the entry (or entries)
# dated to the disposition and names the form. The bucket itself is untouched:
# this is wording over data the funnel already classified, so the fingerprint
# the counsel-stats check digests does not move.
summary_disposition_word <- function(ev, outcome_date) {
  if (!is.data.frame(ev) || is.na(outcome_date)) return("GVR'd")
  d <- suppressWarnings(lubridate::mdy(ev$Date))
  txt <- str_remove_all(coalesce(ev[["Proceedings and Orders"]] %||% "", ""), "<[^>]+>")
  txt <- str_squish(txt[!is.na(d) & d == as.Date(outcome_date)])
  # The order that fired the bucket: a grant carrying a summary form, or one of
  # the standalone forms. Anything else dated the same day (a stay, a motion) is
  # noise for the question of which word to use.
  is_disp <- (rx_any(txt, GRANT_FORMS) & str_detect(txt, SUMMARY_RX)) |
    str_detect(txt, "^Judgments? VACATED and cases? REMANDED") |
    str_detect(txt, SUMMARY_PROSE_RX) | str_detect(txt, SUMMARY_FIRST_PERSON_RX) |
    str_detect(txt, "^Adjudged to be AFFIRMED")
  t <- txt[is_disp][1]
  if (is.na(t)) return("GVR'd")
  case_when(
    str_detect(t, regex("vacated as moot|instructions to dismiss[^.]{0,60}moot|Munsingwear", ignore_case = TRUE)) ~ "Vacated as moot",
    # 17-1364: "Adjudged to be AFFIRMED in part and REVERSED in part."
    str_detect(t, regex("affirmed in part[^.]{0,20}reversed in part", ignore_case = TRUE)) ~ "Affirmed in part, reversed in part",
    str_detect(t, regex("^Adjudged to be AFFIRMED|^the judgment is affirmed|\\bwe affirm\\b", ignore_case = TRUE)) ~ "Summarily affirmed",
    str_detect(t, regex("judgments?[^.]{0,120}\\breversed\\b|\\bwe reverse\\b", ignore_case = TRUE)) ~ "Summarily reversed",
    # The GVR proper: granted, and sent back "for further consideration in
    # light of" a decision the Court names.
    str_detect(t, regex("in light of", ignore_case = TRUE)) & rx_any(t, GRANT_FORMS) ~ "GVR'd",
    # Granted and vacated on the Court's own per curiam reasoning ("for further
    # proceedings consistent with this opinion"): a summary vacatur, not a GVR.
    rx_any(t, GRANT_FORMS) ~ "Summarily vacated",
    # The standalone appeal forms, no grant to speak of.
    TRUE ~ "Vacated and remanded")
}

docket_disposition <- function(outcome, outcome_date, arg, p_base, conf, sig, is_app = FALSE, why = "", why_retro = "",
                               p_lo = NA_real_, p_hi = NA_real_, p_ever = NA_real_,
                               word_override = NULL, sgv = NULL, sg_layer = FALSE,
                               ever_date = as.Date(NA), ever_why = "", logged = NULL,
                               base_rate = NA_real_, opinion = NA_character_) {
  # `word_override`: the box's word decided elsewhere, for a docket whose
  # lifecycle is neither a petition's nor an application's (an original action,
  # R/original_dockets.R). Used for the pending and the resolved forms alike.
  pct <- function(p) sprintf("%d%%", round(100 * p))
  # A 95% interval, shown only where it is wide enough to change how the number
  # reads. Measured widths: ~0.5pp below 1%, 3.5pp around 3%, 14pp around 16%,
  # 21pp above 25% -- so a bare "39%" asserts precision the model does not have,
  # while a bare "0.2%" is honest on its own. Case pages only: the dashboards and
  # conference tables stay scannable.
  ci_note <- if (!is.na(p_base) && !is.na(p_lo) && !is.na(p_hi) && p_base >= 0.05)
      sprintf("<div class='disp-sub'>95%% interval %s&ndash;%s</div>", pct(p_lo), pct(p_hi)) else ""
  # The box states facts about the petition, so it reads the v2 cues
  # (R/petition_signals.R), never the v1 ones the baseline model still scores:
  # v1 "dissent below" fires on citations to this Court's own dissents
  # ("(Alito, J., dissenting)") and v1 "split" on any "in conflict with the
  # Act". 26-491 read "dissent below, circuit split argued" with neither -- its
  # petition argues "the absence of a circuit conflict should not preclude
  # review" (2026-10-15). An entry older than v2 shows no line at all.
  sig_txt <- if (!is.null(sig) && isTRUE((sig$sig_v %||% 1L) >= 2L)) {
    bits <- c(if (isTRUE(sig$dissent_below2)) "dissent below",
              if (isTRUE(sig$split_argued2)) "circuit split argued")
    if (length(bits)) paste0("Rule 10: ", paste(bits, collapse = ", ")) else NULL
  } else NULL
  # The SG's answer to a CVSG (R/sg_views.R): what was recommended, linked to the
  # brief. A brief on file but not yet read says only that it was filed.
  sg_line <- function(tense) {
    if (is.null(sgv)) return("")
    when <- if (!is.na(sgv$filed)) .fmtdate(sgv$filed) else ""
    brief <- if (!is.na(sgv$url %||% NA))
      sprintf("<a href='%s' target='_blank' rel='noopener'>brief</a>", .esc(sgv$url)) else "brief"
    if (is.na(sgv$rec %||% NA))
      return(sprintf("<div class='disp-sub'>The Solicitor General's %s was filed %s</div>", brief, when))
    sprintf("<div class='disp-sub'>The Solicitor General %s %s (%s filed %s)</div>",
            tense, dplyr::coalesce(unname(SG_REC_WORDS[sgv$rec]), "another disposition"),
            brief, when)
  }
  # The headline figure: below 1% it reads "<1%", not a bare "0%".
  head_pct <- function(p) if (p < 0.01) "&lt;1%" else pct(p)
  ival <- function() if (!is.na(p_lo) && !is.na(p_hi) && !is.na(p_base) && p_base >= 0.05)
    sprintf(" (95%% interval %s&ndash;%s)", pct(p_lo), pct(p_hi)) else ""
  fmt_d <- function(d) sprintf("%s %d", format(d, "%b"), as.integer(format(d, "%d")))
  # Decided: the last forecast the site LOGGED before the decision, where the
  # ledger has one, then the at-filing estimate. Until v47 this read "Pre-decision
  # estimate" over the petition-stage number, which is the docketing-day figure,
  # not the last thing said before the Court acted.
  logged_note <- if (!is.null(logged))
    sprintf("<div class='disp-sub'>Last forecast logged before the decision: %s to be granted (%s conference)%s</div>",
            .pct_sig(logged$p_ever), fmt_d(logged$conf),
            if (isTRUE(logged$caveat)) "; scored without the petition&rsquo;s Rule 10 cues" else "") else ""
  est_note <- paste0(logged_note, if (!is.na(p_base))
    sprintf("<div class='disp-sub'>At-filing estimate: %s cert probability%s</div>", pct(p_base), ival()) else "")

  if (is.na(outcome) || outcome %in% c("pending", "relisted")) {
    if (!is.na(p_base)) {
      sg  <- if (!is.null(sig_txt)) sprintf("<div class='disp-sig'>%s</div>", .esc(sig_txt)) else ""
      # The conference report scores the same petition with far more information
      # (relists, a reply brief, an opposition) and publishes a different number.
      # Showing only the petition-stage figure here left the two pages
      # contradicting each other -- median 2.7% on the case page against 16.1% on
      # the conference report for the same relisted petition. Surface both, each
      # labelled with the stage it belongs to.
      #
      # The conference block is the report's own row for this petition: the
      # competing-risks split of what happens at the conference in front of it
      # (granted / GVR / relisted / denied, summing to 1 short of a Rule 46
      # dismissal) and the at-risk P(granted ever). It used to be a lone "GVR
      # risk" line plus "Granted ever" only where that moved 2pp off the
      # headline; the other three hazards were scored and thrown away. Only
      # for a conference still ahead -- `conf$date` is NULL once the last one
      # has passed with nothing new on the docket, since "at the Oct 3
      # conference" would then describe a Friday already gone.
      conf_html <- if (!is.null(conf) && !is.null(conf$date) && !is.na(conf$date)) {
        # unname(): each hazard arrives named from its matrix column, and c()
        # would join the names ("granted.granted").
        parts <- c(granted = unname(conf$grant), GVR = unname(conf$gvr),
                   relisted = unname(conf$relist), denied = unname(conf$denied))
        parts <- parts[!is.na(parts)]
        here <- if (length(parts)) sprintf(
          "<div class='disp-conf'><b>At the %s conference:</b> %s</div>",
          sprintf("%s %d", format(conf$date, "%b"), as.integer(format(conf$date, "%d"))),
          paste(names(parts), vapply(parts, .pct_sig, ""), collapse = " &middot; ")) else ""
        here
      } else ""
      conf_html <- paste0(sg_line("recommends"), conf_html)
      # v47. The headline is the best estimate the site has for the petition.
      # Before it is distributed that is the petition-stage model scored at
      # filing; once it is distributed, the conference-stage P(granted ever) --
      # the number the conference report and the Relist Tracker print for it,
      # which out of time beats keeping the at-filing figure (pending-day log loss
      # 0.1246 -> 0.1222, rolling origin OT2020-24; docs/cert_model.md) -- and
      # agrees with the report to rounding -- or, once the SG has answered a CVSG, the rate for
      # the recommendation. The at-filing number stays, labelled as such. Until
      # v47 the headline stayed at filing for the petition's whole life, and the
      # better number sat in a sub-line (or nowhere, within 2pp).
      staged <- !is.na(p_ever) && !is.na(ever_date)
      if (staged) {
        lab <- if (sg_layer) "(given the Solicitor General&rsquo;s recommendation)"
               else sprintf("(as of the %s conference)", fmt_d(ever_date))
        # v50. The sentence explaining the headline follows the box directly,
        # and the at-filing figure comes after it with its own base rate. Until
        # v50 "At filing" was the box's last line, so the headline's sentence
        # ("About 4.9x the 7.8% base rate", the conference model's) read as the
        # explanation of the at-filing 60% -- which is 15x the petition-stage
        # model's 4.1%, the base rate the homepage prints (26-210, 2026-10-30).
        filing <- if (!is.na(p_base)) sprintf("<p class='disp-filing'>At filing: %s%s%s</p>",
          pct(p_base), ival(),
          if (!is.na(base_rate)) sprintf(", against the %.1f%% base rate for a petition at filing", 100 * base_rate) else "") else ""
        box <- sprintf("<div class='disp'><div class='disp-num'>%s</div><div class='disp-lab'><div>estimated chance of a grant<br><span>%s</span></div>%s%s</div></div>",
                       head_pct(p_ever), lab, conf_html, sg)
        why_html <- if (nzchar(ever_why %||% "")) sprintf("<p class='forecast-why'>%s</p>", ever_why) else ""
        return(paste0(box, why_html, filing))
      } else {
        box <- sprintf("<div class='disp'><div class='disp-num'>%s</div><div class='disp-lab'><div>estimated cert probability<br><span>(at filing, petition-stage)</span></div>%s%s%s</div></div>",
                       head_pct(p_base), ci_note, sg, conf_html)
        why_txt <- why
      }
      why_html <- if (nzchar(why_txt %||% "")) sprintf("<p class='forecast-why'>%s</p>", why_txt) else ""
      return(paste0(box, why_html))
    }
    return(sprintf("<div class='disp'><div class='disp-word'>%s</div></div>",
                   word_override %||% if (is_app) "Application pending" else "Pending"))
  }
  # Resolved: lead with a word + date, keep the estimate as a footnote.
  word <- if (!is.null(word_override)) word_override
    else if (is_app) switch(outcome, granted = "Application granted", denied = "Application denied",
                              dismissed = "Application dismissed",
                              # "granted in part and denied in part" is neither, and
                              # flattening it to "granted" overstates what the Court did.
                              partial = "Application granted in part",
                              withdrawn = "Application withdrawn",
                              closed = "Application closed",
                              # v46. Neither is a ruling on the application: a
                              # deferred one is decided with the argued case (Trump
                              # v. CASA), and a converted one became the petition
                              # its "Granted as petition" row links to.
                              deferred = "Application deferred to argument",
                              converted = "Application treated as a petition",
                              "Application acted on")
    else switch(outcome,
      # Dismissed sits between Decided and Argued, as in classify_argument():
      # a granted case withdrawn under Rule 46 after being set for argument
      # (Genalo v. Black, 25-886) read "Set for argument" for the date it
      # would no longer be heard.
      granted = if (!is.na(arg$decided_date)) "Decided"
                else if (identical(arg$status, "Dismissed")) "Dismissed"
                else if (!is.na(arg$argued_date)) "Argued"
                else if (!is.na(arg$scheduled_date)) "Set for argument" else "Certiorari granted",
      denied = "Certiorari denied", dismissed = "Dismissed", gvr = "GVR'd", outcome)
  # Link the "Decided" word to the slip opinion (the primary way to reach it).
  # The site's own page where there is one; the Court's PDF otherwise.
  if (identical(word, "Decided") && !is.na(opinion))
    word <- sprintf("<a href='%s'>Decided</a>", opinion)
  else if (identical(word, "Decided") && !is.na(arg$opinion_url))
    word <- sprintf("<a href='%s' target='_blank' rel='noopener'>Decided</a>", arg$opinion_url)
  dt <- if (!is_app && identical(outcome, "granted"))
    coalesce(arg$decided_date,
             if (identical(arg$status, "Dismissed")) as.Date(arg$dismissed_date %||% NA) else as.Date(NA),
             arg$argued_date, arg$scheduled_date, as.Date(outcome_date)) else as.Date(outcome_date)
  when <- if (length(dt) && !is.na(dt)) paste0(" &middot; ", .fmtdate(dt)) else ""
  box <- sprintf("<div class='disp'><div class='disp-word'>%s%s</div>%s%s</div>", word, when, est_note,
                 if (!is_app) sg_line("had recommended") else "")
  # Retrospective forecast note for decided paid petitions: what the model
  # predicted before the ruling, and why. Same layout as the pending note.
  why_html <- if (nzchar(why_retro %||% "")) sprintf("<p class='forecast-why'>%s</p>", why_retro) else ""
  paste0(box, why_html)
}

# ---- the page -----------------------------------------------------------------
# `cx` is a one-row case record. `cls_row` is its classify_petitions() row
# (outcome/outcome_date); if NULL it is computed. `models`/`signals`/`qp` are
# optional enrichments (no network is ever performed here).
docket_page <- function(cx, out_dir, models = NULL, cls_row = NULL,
                        signals = NULL, qp = NA_character_, rendered = Sys.Date(),
                        available = character(), orders = NULL, subject = NA_character_,
                        reader = NA_character_, ledger = NULL, opinion = NA_character_) {
  # `ledger`: this docket's forecast-log entries (cases/forecasts.json), if any.
  # `opinion`: the site's own page for this case's opinion (opinions/index.json,
  # R/opinion_page.R), where one has been built.
  opinion <- opinion %||% NA_character_
  dkt <- cx$dkt; ev <- cx$events[[1]]; par <- cx$parties[[1]]; rel <- cx$related %||% ""
  # The linked application/petition docket. NA-safe on purpose: %||% catches a
  # snapshot rendered before build_case() carried the column, but a present-and-NA
  # value survives it, and nzchar(NA) is TRUE -- the same trap that silently made
  # related_present a constant (cert_model.R:427). Strip the "Linked with "
  # prefix; the row is already labelled.
  lnk <- cx$linked %||% ""
  lnk <- if (length(lnk) == 0 || is.na(lnk[1])) "" else
    str_squish(str_remove(lnk[1], regex("^linked with\\s*", ignore_case = TRUE)))
  if (length(qp) > 1) qp <- paste(qp, collapse = "\n")   # a qp_map value may be a vector
  is_app <- identical(cx$type %||% "", "app")
  # An original action (22O###). Typed from the docket number as well as from
  # the JSON's case type, because the historical snapshots predate the type.
  is_orig <- identical(cx$type %||% "", "orig") || is_original_docket(dkt)
  if (is.null(cls_row) && !is_app && !is_orig && exists("classify_petitions"))
    cls_row <- tryCatch(classify_petitions(cx)[1, ], error = function(e) NULL)
  outcome <- cls_row$outcome %||% NA_character_
  outcome_date <- cls_row$outcome_date %||% as.Date(NA)
  arg <- if (exists("classify_argument")) classify_argument(ev) else
    list(argued_date = as.Date(NA), decided_date = as.Date(NA), scheduled_date = as.Date(NA),
         dismissed_date = as.Date(NA), status = "Granted",
         argued_text = NA, opinion_author = NA, opinion_url = NA)

  granted_on <- docket_granted_on(ev)

  # Respondent's merits-brief date -- the split point for coloring merits amicus
  # (Rule 37: amici for respondent are due after it, amici for petitioner/neither
  # before it), taking the LATEST "Brief of/for respondent" on or after the grant
  # (minus the cert-stage opposition and any supplemental brief). Latest, not
  # earliest: a respondent aligned WITH the petitioner (e.g. private plaintiffs
  # when the United States is petitioner, as in 23-477) files on the petitioner's
  # earlier schedule, so only the last respondent brief marks the party actually
  # opposing the petitioner. NA if the respondent filed no merits brief, in which
  # case merits amici default to the petitioner/neither (light-green) reading.
  sides <- tryCatch(.brief_caption_sides(cx$caption), error = function(e) NULL)
  resp_brief_on <- resp_merits_brief_on(ev, granted_on, sides)

  # Applications are excluded from classify_petitions; derive their disposition
  # from the docket text. See classify_application_events() for why this is not
  # simply "does the entry contain the word granted".
  if (is_app && is.na(outcome) && is.data.frame(ev)) {
    ac <- classify_application_events(ev[["Proceedings and Orders"]] %||% "",
                                      suppressWarnings(lubridate::mdy(ev$Date)), dkt)
    outcome <- ac$outcome; outcome_date <- ac$date
  }
  # An original action has its own lifecycle (motion for leave -> Special Master
  # -> exceptions -> argument -> decree), classified in R/original_dockets.R. The
  # box word comes from there; the argument block below still reads the events
  # through classify_argument(), which knows "Argued." and "delivered the
  # opinion" whatever the docket. A granted motion for leave is the merits
  # boundary for brief-cover colouring, the way a cert grant is.
  orig_word <- NULL
  if (is_orig && is.data.frame(ev)) {
    oc <- classify_original_events(ev[["Proceedings and Orders"]] %||% "",
                                   suppressWarnings(lubridate::mdy(ev$Date)))
    outcome <- oc$outcome; outcome_date <- original_status_date(oc)
    orig_word <- original_status_word(oc)
    if (is.na(granted_on) && !is.na(oc$leave_granted)) granted_on <- oc$leave_granted
  }
  # A summary disposition gets the word its order used (see summary_disposition_word).
  if (is.null(orig_word) && !is_app && identical(outcome, "gvr"))
    orig_word <- tryCatch(summary_disposition_word(ev, outcome_date), error = function(e) NULL)

  # Forecast (paid only; pure, from in-memory models).
  p_base <- NA_real_; conf <- NULL; fc_why <- ""; fc_why_retro <- ""; sc_base <- NULL
  p_lo <- NA_real_; p_hi <- NA_real_; p_ever <- NA_real_
  sgv <- NULL; sg_layer <- FALSE; ever_date <- as.Date(NA); ever_why <- ""
  if (!is.null(models) && !is.null(models$baseline) && identical(cx$type %||% "", "paid") &&
      exists("score_case")) {
    sc_base <- tryCatch(score_case(models$baseline, cx$caption, cx$lower, par, cx$date,
                cx$lower_date, rel, signals = signals,
                counsel_index = models$counsel_index), error = function(e) NULL)
    p_base <- if (!is.null(sc_base)) sc_base$prob else NA_real_
    p_lo   <- if (!is.null(sc_base)) sc_base$ci_low  %||% NA_real_ else NA_real_
    p_hi   <- if (!is.null(sc_base)) sc_base$ci_high %||% NA_real_ else NA_real_
    if (!is.null(sc_base) && exists("describe_forecast")) {
      fc_why       <- tryCatch(describe_forecast(sc_base), error = function(e) "")
      fc_why_retro <- tryCatch(describe_forecast(sc_base, retrospective = TRUE),
                               error = function(e) "")
    }
    # GVR risk, scored at the conference this petition is actually facing.
    # Previously as_of = max(case_conference_dates(ev)), which had three faults:
    # max() of an empty Date is -Inf (36% of pending paid petitions have never
    # been distributed), the LAST conference is after the disposition for 6.5% of
    # decided petitions, and case_conference_dates() lives in conference_dash.R,
    # which three of the four render entry points never source -- so every docket
    # page the daily job wrote silently lost this line.
    cds <- if (exists("conference_dates_from_events")) conference_dates_from_events(ev)
           else as.Date(character())
    as_of_conf <- if (length(cds) == 0) as.Date(NA) else {
      ahead <- cds[cds >= rendered]
      if (length(ahead)) min(ahead) else max(cds)
    }
    if (!is.na(as_of_conf) && exists("score_conference")) {
      s <- tryCatch(score_conference(models, cx$caption, cx$lower, par, cx$date,
             cx$lower_date, rel, events = ev, as_of = as_of_conf,
             signals = signals),
             error = function(e) NULL)
      if (!is.null(s)) {
        p_ever <- s$p_grant_ever
        sgv <- s[["sg_view"]]; sg_layer <- isTRUE(s[["sg_layer"]])
        # v47: once distributed, this is the page's headline -- the same number
        # the conference report and the Relist Tracker print for the petition --
        # so it is explained in its own terms. Under the SG layer the number is
        # the rate for the recommendation, which the SG line already explains.
        ever_date <- as_of_conf
        if (!sg_layer && !is.null(s[["score_ever"]]) && exists("describe_forecast"))
          ever_why <- tryCatch(describe_forecast(s[["score_ever"]],
                                 base_of = "for a petition at conference"),
                               error = function(e) "")
        # The per-conference hazards are published only for a conference still
        # ahead of the render; see docket_disposition().
        conf <- list(date = if (as_of_conf >= rendered) as_of_conf else NULL,
                     grant = s$p_grant_now, gvr = s$p_gvr_now,
                     relist = s$p_relist_now, denied = s$p_denied_now)
      }
    }
  }

  # A decided petition the SG had answered states what the SG recommended, beside
  # the pre-decision estimate. Read as of the decision, so a merits-stage brief
  # never stands in for the CVSG brief.
  if (is.null(sgv) && !is_app && !is.null(models) && length(models$sg_views) &&
      identical(cx$type %||% "", "paid") && !is.na(outcome) &&
      !outcome %in% c("pending", "relisted") && exists("sg_view_for"))
    sgv <- tryCatch(sg_view_for(ev, models$sg_views, as.Date(outcome_date)),
                    error = function(e) NULL)

  # A decided petition's last LOGGED forecast (cases/forecasts.json, R/forecast_log.R):
  # what the site actually said before the Court acted, rather than a number
  # re-scored now by a model that has seen the outcome. The latest conference on
  # or before the decision, its `final` block where it has one.
  logged <- NULL
  if (!is_app && length(ledger) && !is.na(outcome) && !outcome %in% c("pending", "relisted")) {
    od <- as.Date(outcome_date)
    es <- Filter(function(e) !is.null(e$conf_date) && is.null(e$void) &&
                   !is.na(od) && as.Date(e$conf_date) <= od, ledger)
    if (length(es)) {
      e <- es[[which.max(as.Date(vapply(es, function(z) z$conf_date, "")))]]
      f <- e$final %||% e
      if (!is.null(f$p_grant_ever) && !is.na(f$p_grant_ever))
        logged <- list(conf = as.Date(e$conf_date), p_ever = f$p_grant_ever,
                       on = as.Date(f$scored_on %||% e$scored_on),
                       caveat = !is.null(f$caveat %||% e$caveat))
    }
  }

  disp <- docket_disposition(opinion = opinion, outcome, outcome_date, arg, p_base, conf, signals,
                             is_app = is_app, why = fc_why, why_retro = fc_why_retro,
                             p_lo = p_lo, p_hi = p_hi, p_ever = p_ever,
                             word_override = orig_word, sgv = sgv, sg_layer = sg_layer,
                             ever_date = ever_date, ever_why = ever_why, logged = logged,
                             base_rate = if (!is.null(sc_base)) sc_base$base_rate %||% NA_real_ else NA_real_)
  # Conference history: the number of distinct conferences, and the number of
  # DISTRIBUTED entries when that is more. They differ when a petition is sent
  # to the same conference twice -- 25-1349 was distributed for September 28,
  # the Court called for a response, and it was distributed for September 28
  # again -- and the page used to count entries, so it read "2 conferences".
  # Both date forms are read: the OT2017 archive writes the long conference out
  # ("September 25, 2017"), which conference_dates_from_events() does not parse.
  dist_txt <- if (is.data.frame(ev)) (ev[["Proceedings and Orders"]] %||% character()) else character()
  dist_txt <- dist_txt[!is.na(dist_txt) & str_detect(dist_txt, "DISTRIBUTED for Conference")]
  n_entries <- length(dist_txt)
  conf_raw <- str_match(dist_txt, "DISTRIBUTED for Conference of ([0-9/]+|[A-Z][a-z]+ \\d{1,2}, \\d{4})")[, 2]
  conf_d <- suppressWarnings(lubridate::parse_date_time(conf_raw, c("mdy"), quiet = TRUE))
  # An entry whose date cannot be read still counts as a conference of its own.
  n_dist <- length(unique(conf_d[!is.na(conf_d)])) + sum(is.na(conf_d))
  # An application converted into a petition (conversion_dockets()): the other
  # side's docket(s), and -- on the petition -- the questions the Court set.
  conv <- tryCatch(conversion_dockets(ev, dkt), error = function(e) character())
  court_qp <- if (!is_app && length(conv)) tryCatch(court_directed_qp(ev), error = function(e) NA_character_)
              else NA_character_
  qp_html <- if (!is.na(court_qp))
    paste0("<p><em>As set by the Court in granting the application", if (length(conv) > 1) "s" else "",
           " (", paste(.esc(conv), collapse = ", "), "):</em></p>", .mdq(court_qp))
  else .mdq(qp)
  tl <- docket_timeline(ev, granted_on, resp_brief_on, sides)
  tl_legend <- if (isTRUE(attr(tl, "any_cover"))) DOCKET_LEGEND else ""
  # A docket with no proceedings at all renders a bare "Proceedings" heading over
  # an empty <ol>, which reads as a broken page rather than as an absence. Say
  # what is true instead: the Court's own record is empty here, not ours.
  #
  # 22A226 is the only one of 55,686 pages in this state -- its JSON returns
  # "ProceedingsandOrder":[] and the official HTML docket goes straight from the
  # heading to the attorney table -- so this is a rare-but-real upstream
  # condition, not a fetch failure. A throttled fetch never lands here: it fails
  # the case outright and leaves the previous page standing.
  tl_body <- if (!nzchar(str_trim(tl %||% "")))
    paste0("<p class='tl-none'>No proceedings are recorded on this docket. ",
           "The Court's docket for this case lists no entries.</p>")
  else paste0("<ol class='timeline'>", tl, "</ol>")
  amic <- amicus_counts(ev, granted_on, resp_brief_on, sides)
  adv <- if (exists("extract_advocates")) extract_advocates(arg$argued_text) else NA

  # Argument & decision -- only for a genuine merits track (suppressed for GVR /
  # dismissed, whose "Judgment VACATED" order otherwise reads as a decision).
  ad <- c()
  # The site's own argument page (R/argument_reader.R) where the weekly run has
  # built one -- the recording with the transcript, and the bench's lean --
  # else the Court's audio page.
  if (!is.na(arg$argued_date))
    ad <- c(ad, if (!is.na(reader %||% NA))
      sprintf("<p><b>Argued</b> %s%s. <a href='%s'>Listen and read along</a> &middot; <a href='https://www.supremecourt.gov/oral_arguments/audio/%s/%s' target='_blank' rel='noopener'>the Court&rsquo;s audio</a></p>",
        .fmtdate(arg$argued_date), if (!is.na(adv)) paste0(" &mdash; ", .esc(adv)) else "",
        reader, argument_term(arg$argued_date), dkt)
    else sprintf("<p><b>Argued</b> %s%s. <a href='https://www.supremecourt.gov/oral_arguments/audio/%s/%s' target='_blank' rel='noopener'>Audio and transcript</a></p>",
      .fmtdate(arg$argued_date), if (!is.na(adv)) paste0(" &mdash; ", .esc(adv)) else "",
      argument_term(arg$argued_date), dkt))
  if (!is.na(arg$decided_date)) {
    dword <- if (!is.na(opinion)) sprintf("<a href='%s'>Decided</a>", opinion)
      else if (!is.na(arg$opinion_url))
      sprintf("<a href='%s' target='_blank' rel='noopener'>Decided</a>", arg$opinion_url) else "Decided"
    # With a page of our own: read it here, or as an EPUB, with the Court's PDF
    # still one click away (it is the authoritative text).
    oread <- if (!is.na(opinion)) paste0(
      " <a href='", opinion, "'>Read the opinion</a> &middot; <a href='", sub("[.]html$", ".epub", opinion), "'>EPUB</a>",
      if (!is.na(arg$opinion_url)) sprintf(" &middot; <a href='%s' target='_blank' rel='noopener'>the Court&rsquo;s PDF</a>", arg$opinion_url) else "") else ""
    ad <- c(ad, sprintf("<p><b>%s</b> %s.%s%s</p>", dword, .fmtdate(arg$decided_date),
      if (!is.na(arg$opinion_author)) paste0(" Opinion by <b>", .esc(arg$opinion_author), "</b>.") else "", oread))
  }
  # An original action's "dismissed" comes AFTER its argument and opinion (No.
  # 142, Florida v. Georgia), so the block stays for those -- but only where the
  # case was set for argument or argued: a denied motion for leave with a
  # dissent's PDF linked (No. 158) reads as "decided" to the argument grammar,
  # and there was no argument to report.
  show_arg <- if (is_orig) !is.na(arg$argued_date) || !is.na(arg$scheduled_date)
              else !(outcome %in% c("gvr", "dismissed"))
  argsec <- if (length(ad) && show_arg)
    paste0("<section><h2>Argument &amp; decision</h2>", paste(ad, collapse = ""), "</section>") else ""
  # An application, or a petition denied over a dissent, has no argument block
  # to carry the link; where the site has the opinion as a page of its own
  # (the longer opinions relating to orders, R/opinion_page.R), say so here.
  if (!nzchar(argsec) && !is.na(opinion))
    argsec <- paste0("<section><h2>Opinion</h2><p><a href='", opinion, "'>Read the opinion</a> &middot; <a href='",
                     sub("[.]html$", ".epub", opinion), "'>EPUB</a></p></section>")

  ty <- cx$type %||% "paid"; if (is.na(ty)) ty <- "paid"
  if (is_orig) ty <- "orig"
  ptype <- unname(c("paid" = "Paid petition", "ifp" = "IFP petition", "app" = "Application",
                    "orig" = "Original jurisdiction")[ty])
  if (is.na(ptype)) ptype <- "Petition"
  posture <- str_squish(paste0(ptype,
    if (!is.na(cx$lower) && nzchar(cx$lower)) paste0(" &middot; ", .esc(cx$lower)),
    if (!is.null(cx$lower_dkt) && !is.na(cx$lower_dkt) && nzchar(cx$lower_dkt)) paste0(", No. ", .esc(cx$lower_dkt)),
    if (!is.na(cx$lower_date)) paste0(" &middot; judgment ", .fmtdate(cx$lower_date))))
  conf_line <- if (n_dist > 0) sprintf("Distributed for %d conference%s%s", n_dist, if (n_dist == 1) "" else "s",
                                       if (n_entries > n_dist) sprintf(" (%d distributions)", n_entries) else "") else "&mdash;"

  # Counsel of record -- omit the panel entirely when we hold no counsel data
  # (rather than showing misleading em-dashes for both sides).
  # The side words are the Court's own: its JSON heads each side "Attorneys
  # for Petitioner", "... Applicant", "... Appellant" -- and, on an original
  # action, "... Plaintiff" and "... Defendant", which the moving-side pattern
  # did not know. 22O164 (Iowa and Montana v. Arizona) published with counsel
  # for the respondent and a dash for the plaintiffs. The label under the
  # heading follows the same word, so an original action says "For plaintiff"
  # and an application "For applicant".
  # An original action has plaintiffs and defendants. The Court's JSON heads
  # the second side "Attorneys for Respondent" even there, so on that docket
  # the labels follow the posture, not the JSON.
  side_labels <- if (is_orig) c("For plaintiff", "For defendant") else
    c(docket_side_label(par, .SIDE_MOVING_RX, "petitioner"),
      docket_side_label(par, .SIDE_OPPOSING_RX, "respondent"))
  counsel <- docket_counsel_sides(par, cx$caption %||% "", side_labels)
  counsel_panel <- if (nzchar(counsel))
    paste0("<div class='panel'><h3>Counsel of record</h3>", counsel, "</div>") else ""
  # Amicus tally -- shown only when the case drew at least one amicus. The stage
  # segments (cert / merits) and, under the merits, the Rule 37 side split mirror
  # the timeline's cream / light-green / dark-green dots; each segment appears only
  # when nonzero, so an ungranted petition reads "N cert-stage" alone.
  amicus_line <- ""
  if (amic$cert + amic$merits > 0) {
    seg <- c(if (amic$cert > 0)   sprintf("%d cert-stage", amic$cert),
             if (amic$merits > 0) sprintf("%d merits", amic$merits))
    side <- if (amic$merits > 0) {
      sp <- c(if (amic$mpet > 0)  sprintf("%d supporting pet./neither", amic$mpet),
              if (amic$mresp > 0) sprintf("%d respondent", amic$mresp))
      if (length(sp)) paste0("<br><span class='amic-side'>(", paste(sp, collapse = ", "), ")</span>") else ""
    } else ""
    amicus_line <- paste0("<p><span class='side'>Amicus briefs</span><br>",
                          paste(seg, collapse = " &middot; "), side, "</p>")
  }
  case_panel <- paste0("<div class='panel", if (!nzchar(counsel_panel)) " wide" else "", "'><h3>Case</h3>",
    docket_subject_html(subject),
    "<p><span class='side'>Conference history</span><br>", conf_line, "</p>",
    amicus_line,
    if (nzchar(rel)) paste0("<p><span class='side'>Related</span><br>",
                            docket_refs_html(rel, available), "</p>") else "",
    # A separate row from Related, not merged into it: "Vide, 25-566" is a
    # companion petition, "Linked with 22A539" is this case's own stay or
    # extension application. Labelled for what it is so the two never read as
    # one. %||% guards a snapshot rendered before build_case() carried the field.
    if (nzchar(lnk)) paste0("<p><span class='side'>Linked docket</span><br>",
                            docket_refs_html(lnk, available), "</p>") else "",
    # The application the Court treated as this petition, or the petition this
    # application became. Its own row: neither is "Related" or "Linked" in the
    # Court's sense, and the reader arriving at one needs to find the other.
    if (length(conv)) paste0("<p><span class='side'>",
                             if (is_app) "Granted as petition" else "Began as application",
                             if (length(conv) > 1) "s" else "", "</span><br>",
                             docket_refs_html(paste(conv, collapse = ", "), available), "</p>") else "",
    docket_orders_html(orders, dkt),
    "</div>")
  cap <- .esc(str_squish(str_remove_all(cx$caption %||% dkt, ", Petitioners?|, Respondents?")))
  dkurl <- paste0("https://www.supremecourt.gov/search.aspx?filename=/docket/docketfiles/html/public/", dkt, ".html")

  page <- paste0(
    "<!DOCTYPE html><html lang='en'><head>",
    # Root-absolute so it resolves from /cases/ as well as the site root; async so
    # it never blocks rendering. Same one line every other page carries.
    "<script async src='/analytics.js'></script>",
    "<meta charset='utf-8'>",
    "<meta name='viewport' content='width=device-width, initial-scale=1'>",
    # Machine-readable template-version stamp: the fill-throttled scanner reads it
    # to spot a page a version bump left behind (see fetch_missing_dockets.R).
    "<meta name='tv' content='", PAGE_TEMPLATE_VERSION, "'>",
    # The shared-link card for a case page, which is the unit people actually
    # post. Built from what the docket already knows -- number, court below,
    # docketing date -- rather than a generic line, so a shared link says which
    # case it is. Same argument as the feed autodiscovery below: these pages are
    # 99.5% of the site and the ones a search result lands on.
    if (exists("social_meta")) social_meta(
      # (An attribute, which smarten_html() below leaves alone.)
      (if (exists("smarten")) smarten else identity)(
        paste0(str_squish(str_remove_all(cx$caption %||% dkt,
                                         ", Petitioners?|, Respondents?")),
               " — No. ", dkt)),
      paste0("Supreme Court docket No. ", dkt,
             if (!is.na(cx$lower %||% NA) && nzchar(cx$lower %||% ""))
               paste0(", on review from ", str_squish(cx$lower)) else "",
             if (!is.na(cx$date %||% NA))
               paste0(". Docketed ", format(cx$date, "%B %e, %Y")) else "",
             ". Filings, proceedings timeline and questions presented."),
      paste0("/cases/", dkt, ".html"), "article") else "",
    # The FOURTH hand-built <head> on this site, and the last to get feed
    # autodiscovery -- which means 55,357 pages, 99.5% of the site, carried none
    # while the eight index pages read green. These matter most, not least: a
    # search result lands a reader on a case page, never on /cases/.
    #
    # Guarded because docket_page.R is sourced by entry points that may not have
    # loaded page_style.R; those emit no links rather than failing.
    if (exists("feed_autodiscovery_links")) feed_autodiscovery_links() else "",
    "<title>", cap, " &mdash; No. ", dkt, "</title>",
    "<link rel='preconnect' href='https://fonts.googleapis.com'>",
    "<link rel='stylesheet' href='", DOCKET_FONTS, "'>",
    "<link rel='stylesheet' href='style.css'>",
    site_breadcrumb_jsonld(paste0("No. ", dkt), CASES_CRUMB),
    "</head><body>",
    site_masthead(),
    "<main class='case' id='main'>",
    site_breadcrumb(paste0("No. ", dkt), CASES_CRUMB),
    # The docket number moved to the breadcrumb; printing it again 8px below
    # would be the same string twice. The kicker keeps the LINK, which does a
    # different job -- it leaves the site for the official docket.
    "<p class='kicker'>Supreme Court of the United States &middot; <a href='", dkurl, "' target='_blank' rel='noopener'>Official docket &rarr;</a></p>",
    "<h1>", cap, "</h1>",
    "<p class='posture'>", posture, "</p><hr class='brule'>",
    disp,
    # Plural iff the RENDERED list has two or more items -- counted on the raw
    # text, a question glued mid-line to the end of the one before it (26-336)
    # was invisible, and the heading disagreed with the list beneath it.
    if (nzchar(qp_html)) paste0("<section><h2>Question", if (str_count(qp_html, fixed("<li>")) >= 2) "s" else "", " presented</h2><div class='qp'>", qp_html, "</div></section>") else "",
    # Filled by /qp.js, or left hidden: only a petition whose own question
    # passed the index's gate has neighbours (R/qp_index.R). Keyed on the
    # PETITION's question, so a page showing a Court-directed question from an
    # application still gets none.
    if (!is_app && nzchar(.mdq(qp))) paste0(
      "<section id='qpsim' class='qpsim' data-d='", dkt, "' hidden><h2>Similar questions</h2>",
      "<p class='qpsim-note'>Other petitions whose question is worded like this one.</p>",
      "<ul></ul><p class='qpsim-more'></p></section>",
      "<script src='/qp.js' defer></script>") else "",
    "<div class='grid'>", counsel_panel, case_panel, "</div>",
    argsec,
    "<section><h2>Proceedings</h2>", tl_legend, tl_body, "</section>",
    case_footer(dkurl, .fmtdate(rendered)),
    "<script src='/watch.js' defer></script>",
    # Adds the link to the decision under review to the posture line, where
    # CourtListener has it (docs/decision-below.md). Like the neighbours above,
    # NOT a page input. No version bump: /qp.js loads it on the pages rendered
    # before this tag.
    if (ty == "paid") "<script src='/below.js' defer></script>" else "",
    "</main></body></html>")
  # Guarded like the feed links above: an entry point without page_style.R
  # writes straight marks rather than failing.
  if (exists("smarten_html")) page <- smarten_html(page)
  writeLines(enc2utf8(page), file.path(out_dir, paste0(dkt, ".html")), useBytes = TRUE)
  invisible(nchar(page))
}

# ---- cross-links between case pages -------------------------------------------
# The Related ("Vide, 25-566") and Linked docket ("21A758, 22A226") rows name
# other dockets in this corpus, so each one that has a page becomes a link.
#
# The set of linkable dockets is resolved ONCE per batch, before any page
# renders, and that is the whole point of doing it here rather than inside
# docket_page(). A file.exists() check per page would depend on render ORDER: a
# page could fall back to plain text purely because its target had not been
# written yet this run. And the manifest key digests a page's INPUTS, so that
# page would keep the hash it already has, be skipped on every later run, and
# stay unlinked forever -- the 18-6943 failure mode again, in new clothes. A set
# fixed before the loop is order-independent, and each page's slice of it goes
# into the key, so a page really does re-render when its target appears.
resolvable_dockets <- function(cases, out_dir) {
  ipath <- file.path(out_dir, "search.json")
  known <- if (file.exists(ipath))
    tryCatch(names(as.list(jsonlite::fromJSON(ipath))), error = function(e) character())
  else character()
  # search.json accumulates across runs and can outlive a renumbered docket, so
  # confirm the page is actually on disk -- write_cases_index() does the same,
  # for the same reason: linking one that isn't there publishes a 404.
  if (length(known))
    known <- known[file.exists(file.path(out_dir, paste0(known, ".html")))]
  # This batch's own dockets will exist by the time the run finishes, so they are
  # linkable even though they may not be written yet.
  unique(c(known, cases$dkt %||% character()))
}

# The dockets a given page will actually link to. Part of its manifest key.
link_targets <- function(cx, available) {
  conv <- tryCatch(conversion_dockets(cx$events[[1]], cx$dkt), error = function(e) character())
  refs <- c(cx$related %||% "", cx$linked %||% "", paste(conv, collapse = ", "))
  refs <- refs[!is.na(refs) & nzchar(refs)]
  if (!length(refs) || !length(available)) return(character())
  toks <- unlist(str_extract_all(paste(refs, collapse = ", "), "[0-9]{2}[-A][0-9]+"))
  sort(unique(toks[toks %in% available]))
}

# An emergency application the Court treated as a petition for certiorari and
# granted, opening a new petition docket: 26A406 became 26-426 (DHS v. D.V.D.,
# 29 Sep 2026), 25A952/25A999 became 25-1083/25-1084, 25A264 became 25-332. The
# Court's JSON links neither side ("Linked" is empty), so the two pages never
# pointed at each other. The order itself names both -- "Application (26A406)
# ... is also treated as a petition for a writ of certiorari, and the petition is
# granted (case No. 26-426)" -- and it is entered on both dockets. So: every
# docket that order names, of the OTHER kind (a petition's page lists its
# applications, an application's its petitions; a companion petition is the
# Related row's business), minus this one.
.CONVERSION_RX <- regex("treat(ed|ing|s)?[^.]{0,40}as (a )?petitions? for (a )?writs? of certiorari",
                        ignore_case = TRUE)
conversion_dockets <- function(events, dkt) {
  if (!is.data.frame(events) || !("Proceedings and Orders" %in% names(events))) return(character())
  txt <- str_remove_all(coalesce(events[["Proceedings and Orders"]], ""), "<[^>]+>")
  hit <- txt[str_detect(txt, .CONVERSION_RX)]
  if (!length(hit)) return(character())
  refs <- unique(unlist(str_extract_all(hit, "\\b\\d{2}A\\d{1,5}\\b|\\b\\d{2}-\\d{1,5}\\b")))
  want_app <- !str_detect(dkt, "^\\d{2}A\\d+$")
  refs <- refs[refs != dkt & str_detect(refs, "^\\d{2}A\\d+$") == want_app]
  sort(refs)
}

# The questions the Court itself set when it granted -- "The parties are
# directed to brief and argue the following questions: (1) ... (2) ..." --
# which for a converted application ARE the questions presented: its
# "petition" is the stay application, whose text is no statement of the
# question (25-1083's extracted QP began "If the Court grants certiorari before
# judgment, the Court should review..."). NA when the grant sets none.
court_directed_qp <- function(events) {
  if (!is.data.frame(events) || !("Proceedings and Orders" %in% names(events))) return(NA_character_)
  txt <- str_squish(str_remove_all(coalesce(events[["Proceedings and Orders"]], ""), "<[^>]+>"))
  m <- str_match(txt, regex("directed to brief and argue the following questions?:\\s*(.+?)(?=\\s+The Clerk is directed|\\s+The stay shall|\\s+(Justice|The Chief Justice)\\s[A-Z][a-z]+[^.]{0,80}would|$)",
                            ignore_case = TRUE))[, 2]
  m <- m[!is.na(m) & nzchar(m)]
  if (!length(m)) return(NA_character_)
  q <- m[1]
  # One numbered question to a paragraph: "(1) ... (2) ..." -> "(1) ...\n\n(2) ...".
  q <- str_replace_all(q, "\\s+(?=\\(\\d+\\)\\s)", "\n\n")
  str_squish_lines <- function(s) paste(str_squish(str_split(s, "\n\n")[[1]]), collapse = "\n\n")
  str_squish_lines(q)
}

# Render a comma-separated docket reference with the resolvable dockets linked.
# Prose in the field is preserved: "Vide, 25-566" keeps its "Vide," and links
# only the number. An unresolvable docket (pre-OT2017, renumbered, never
# fetched) stays plain text rather than becoming a 404.
docket_refs_html <- function(x, available = character()) {
  if (is.null(x) || !length(x) || is.na(x[1]) || !nzchar(x[1])) return("")
  parts <- str_split(x[1], ",")[[1]]
  out <- vapply(parts, function(p) {
    d <- str_squish(p)
    if (!nzchar(d)) return("")
    ok <- str_detect(d, "^[0-9]{2}[-A][0-9]+$") && d %in% available
    if (ok) sprintf("<a href='%s.html'>%s</a>", d, .esc(d)) else .esc(d)
  }, character(1), USE.NAMES = FALSE)
  paste(out[nzchar(out)], collapse = ", ")
}

# The Case panel's "Orders" row: every order list or miscellaneous order that
# named this docket, oldest first, each linked to the docket's own row on that
# page. `orders` is this docket's slice of orders_docket_index(). Empty when no
# parsed document names it (pre-OT17, or a docket the Court has not acted on).
docket_orders_html <- function(orders, dkt) {
  if (!is.data.frame(orders) || !nrow(orders)) return("")
  items <- vapply(seq_len(nrow(orders)), function(i) {
    o <- orders[i, ]
    # The link names the document; the section it was listed under follows,
    # except the pending-case housekeeping ("Order"), which says nothing more.
    paste0(sprintf("<a href='/orders/%s#d-%s'>%s, %s</a>", .esc(o$page), .esc(dkt),
                   .esc(o$kind), .fmtdate(as.Date(o$date))),
           if (!identical(o$word, "Order")) paste0(" &middot; ", .esc(o$word)) else "")
  }, character(1))
  paste0("<p><span class='side'>Order", if (nrow(orders) > 1) "s" else "",
         "</span><br>", paste(items, collapse = "<br>"), "</p>")
}

# ---- batch render (incremental) -----------------------------------------------
# Renders a page per row of `cases`. `qp_map`/`signals_map` are named by docket;
# absent entries just omit that section. A manifest of per-page content hashes
# (cases/.manifest.json) makes re-runs rewrite only dockets whose page changed.
render_docket_pages <- function(cases, out_dir, models = NULL, qp_map = NULL,
                                signals_map = NULL, orders_map = NULL, subject_map = NULL,
                                incremental = TRUE, rendered = Sys.Date()) {
  write_docket_css(out_dir)
  mpath <- file.path(out_dir, ".manifest.json")
  # Always load the existing manifest and MERGE this batch into it, so rendering
  # one term (or subset) doesn't wipe another term's hashes from a shared /cases/.
  manifest <- if (file.exists(mpath))
    tryCatch(as.list(jsonlite::fromJSON(mpath)), error = function(e) list()) else list()
  # Classify the whole batch once (cheaper than per-page).
  cls <- tryCatch(classify_petitions(cases), error = function(e) NULL)
  cls_by <- if (!is.null(cls)) split(cls, cls$dkt) else list()
  # Stable model id so retraining invalidates pending-case (forecast) pages.
  # The SG layer and its labels are left out of it: they bear on the ~1% of
  # pages whose docket carries an SG brief, and are hashed into those pages' keys
  # below -- folding them in here would re-render every page in the back-catalog
  # each time the conferences run reads a new brief.
  model_id <- if (!is.null(models))
    digest::digest(models[setdiff(names(models), c("sg", "sg_views"))]) else ""
  # Linkable dockets, fixed before the loop so no page's markup depends on the
  # order pages happen to be written in. See resolvable_dockets().
  available <- resolvable_dockets(cases, out_dir)
  # Which dockets have an argument page (arguments/readers.json, written by the
  # weekly arguments run before it renders these): {dkt: href}.
  # The forecast ledger (R/forecast_log.R), grouped by docket: a decided page
  # states the last forecast logged before the decision.
  lp <- file.path(out_dir, "forecasts.json")
  ledger_all <- if (file.exists(lp)) tryCatch(jsonlite::fromJSON(lp, simplifyVector = FALSE),
                                              error = function(e) list()) else list()
  ledger_by <- if (length(ledger_all))
    split(unname(ledger_all), vapply(ledger_all, function(e) e$docket %||% "", "")) else list()
  rp <- file.path(dirname(out_dir), "arguments", "readers.json")
  readers <- if (file.exists(rp)) tryCatch(jsonlite::fromJSON(rp, simplifyVector = FALSE), error = function(e) list()) else list()
  # Which dockets have an opinion page (opinions/index.json, R/opinion_page.R):
  # {dkt: {href, ...}}; a companion case's entry points at its lead's page.
  op_path <- file.path(dirname(out_dir), "opinions", "index.json")
  op_idx <- if (file.exists(op_path)) tryCatch(jsonlite::fromJSON(op_path, simplifyVector = FALSE), error = function(e) list()) else list()

  n_written <- 0L; new_manifest <- manifest   # preserve entries for cases not in this batch
  for (i in seq_len(nrow(cases))) {
    cx <- cases[i, ]; dkt <- cx$dkt
    sig <- if (!is.null(signals_map)) signals_map[[dkt]] else NULL
    qp  <- if (!is.null(qp_map)) qp_map[[dkt]] %||% NA_character_ else NA_character_
    # Trimmed before it is hashed: the 713 cached texts that open on the
    # heading's stray ":" re-key, and only they re-render -- the rest are
    # unchanged by the trim, so their keys are too.
    qp  <- qp_trim_lead(qp)
    clr <- if (length(cls_by)) cls_by[[dkt]][1, ] else NULL
    ords <- if (!is.null(orders_map)) orders_map[[dkt]] else NULL
    # The label as displayed (already thresholded), so a page re-renders when it
    # gains, changes or loses one -- not when only the confidence moves.
    subj <- if (length(subject_map) && dkt %in% names(subject_map)) subject_map[[dkt]] else NA_character_
    # Hash every page-determining input (+ template + model); skip if unchanged.
    # link_targets() is in here because WHICH of this page's references resolve
    # is page-determining too: without it, a page that rendered a reference as
    # plain text would never re-render once that target's page appeared.
    # The SG's brief and its label, and the layer's rates and split, for a docket that has
    # one. Appended only when present, so every other page keeps its key.
    sgk <- if (!is.null(models$sg) && exists("sg_view_for"))
      tryCatch(sg_view_for(cx$events[[1]], models$sg_views), error = function(e) NULL) else NULL
    # v47. The next conference still ahead of the render: the headline is scored
    # as of it and the "At the <date> conference" line names it, so a page must
    # re-render when one passes even if the docket has not moved. Before v47 the
    # key could not see that, and a held petition kept "At the Oct 9 conference"
    # for weeks after October 9.
    cds_k <- if (exists("conference_dates_from_events")) conference_dates_from_events(cx$events[[1]]) else as.Date(character())
    nxt <- if (length(cds_k)) { a <- cds_k[cds_k >= rendered]; if (length(a)) min(a) else as.Date(NA) } else NULL
    # Only a decided page shows its ledger line, and a pending petition's entry
    # is rewritten nightly (its `final` block), so it is hashed for decided
    # dockets only -- otherwise every logged pending page would re-render nightly.
    led <- ledger_by[[dkt]]
    if (is.null(clr) || clr$outcome[[1]] %in% c("pending", "relisted") ||
        is.na(clr$outcome[[1]])) led <- NULL
    key <- digest::digest(c(list(PAGE_TEMPLATE_VERSION, model_id, cx$caption, cx$events,
             cx$parties, cx$lower, cx$lower_dkt, cx$lower_date, cx$date, cx$type,
             qp, sig, cx$related, cx$linked, link_targets(cx, available), ords, subj,
             readers[[dkt]]), if (!is.null(sgk)) list(sgk, models$sg[c("rates", "hazard")]),
             if (!is.null(nxt)) list(nxt), if (length(led)) list(led),
             # Appended only where there is one, like the entries beside it: a
             # NULL added for every docket would re-key the whole back-catalogue.
             if (!is.null(op_idx[[dkt]]$href)) list(opinion = op_idx[[dkt]]$href),
             # A docket with a dismissal as to one party re-keys once: its page
             # was rendered "Dismissed" from the same events before
             # classify_argument() learned the partial form (25-238).
             if (exists("PARTY_DISMISSAL_RX") &&
                 any(str_detect(cx$events[[1]][["Proceedings and Orders"]] %||% character(),
                                PARTY_DISMISSAL_RX), na.rm = TRUE))
               list(partial_dismissal = TRUE),
             # The forecast and its reasons read court_bucket(), which the key
             # cannot see: these pages said "no court below" or named a federal
             # circuit for a state court (corrected 2026-12-26).
             if (exists("COURT_RELABELLED_RX") &&
                 any(str_detect(as.character(unlist(cx$lower)), COURT_RELABELLED_RX), na.rm = TRUE))
               list(court_label = 2L),
             # The counsel panel changed (2026-12-28) only where a side lists
             # several counsel or the caption leaves a lone one's client unclear.
             if (str_detect(docket_counsel_sides(cx$parties[[1]], cx$caption %||% "", c("", "")),
                            "class='cparty|</span><br><span class='cname'>[^<]*</span>(<br><span class='firm'>[^<]*</span>)?<br><span class='cname'>"))
               list(counsel_parties = 1L)))
    if (incremental && identical(manifest[[dkt]] %||% "", key) &&
        file.exists(file.path(out_dir, paste0(dkt, ".html")))) {
      new_manifest[[dkt]] <- key; next
    }
    tryCatch({ docket_page(cx, out_dir, models = models, cls_row = clr, signals = sig,
                           qp = qp, rendered = rendered, available = available,
                           orders = ords, subject = subj,
                           reader = readers[[dkt]] %||% NA_character_, ledger = led,
                           opinion = op_idx[[dkt]]$href %||% NA_character_)
               n_written <- n_written + 1L }, error = function(e)
      message("docket_page failed for ", dkt, ": ", conditionMessage(e)))
    new_manifest[[dkt]] <- key
  }
  jsonlite::write_json(new_manifest, mpath, auto_unbox = TRUE)
  message("docket pages: ", n_written, " written / ", nrow(cases), " total (",
          nrow(cases) - n_written, " unchanged)")
  invisible(n_written)
}

# CI convenience: render docket pages for `cases` into `site_dir/cases`, loading
# the models and the on-site QP/Rule-10 caches. Called at the end of the daily
# and conference build scripts so any freshly-fetched case gets a current page
# (incremental -- only changed dockets rewrite). Defensive: never fatal.
render_dockets_for <- function(cases, site_dir, model_dir = "data") {
  if (is.null(cases) || nrow(cases) == 0) return(invisible(0L))
  tryCatch({
    models <- if (exists("load_cert_models")) load_cert_models(model_dir, site_dir) else NULL
    read_qpc <- function(p) if (file.exists(p))
      tryCatch(jsonlite::fromJSON(p, simplifyVector = FALSE), error = function(e) list()) else list()
    # Merge the QP caches. Conferences/arguments cover distributed/granted cases;
    # the daily's own cache (dashboards/qp_cache.json) covers RECENT paid petitions
    # that haven't reached a conference yet -- without it those docket pages show
    # no QP even though the dashboard extracted it. Listed last so a recent case
    # that later reaches conference keeps the same QP.
    qp_map <- list()
    for (p in c(file.path(site_dir, "conferences", "qp_cache.json"),
                file.path(site_dir, "arguments", "qp_cache.json"),
                file.path(site_dir, "dashboards", "qp_cache.json"))) {
      qc <- read_qpc(p); for (d in names(qc)) if (!is.null(qc[[d]]$qp)) qp_map[[d]] <- qc[[d]]$qp
    }
    # A cached text that is a counsel block, a table of contents or the OCR of
    # handwriting is not printed as the question (usable_qp_map(), R/qp_extract.R).
    # Never fatal: a gate that errors leaves the map as it was.
    qp_map <- tryCatch(usable_qp_map(qp_map), error = function(e) {
      message("QP gate skipped: ", conditionMessage(e)); qp_map })
    # The cache is a JSON object keyed by docket -> {dissent_below, split_argued,
    # ...}, so load it as a named list (NOT a data frame); score_case reads
    # signals[[feature]].
    signals_map <- tryCatch(
      jsonlite::fromJSON("data-raw/petition_signals.json", simplifyVector = FALSE),
      error = function(e) NULL)
    if (is.null(signals_map)) signals_map <- list()
    # The bulk data-raw file only covers historical terms (the enrich-petitions
    # workflow runs per closed term). The daily resolves FRESH Rule 10 signals
    # for each day's current-term paid petitions into this on-site cache and
    # threads them into the dashboard forecast. Merge the cache OVER data-raw so
    # a docket page uses the SAME signals as the dashboard -- otherwise a current
    # petition with a dissent/split reads structural-only here (e.g. 2%) but
    # signal-boosted on the dashboard (e.g. 5%).
    #
    # Both on-site caches, the conferences run's last so it wins. The daily's
    # covers only the trailing window of each bucket; a petition distributed
    # for conference is past that window within weeks, and its page is then
    # rendered by the conferences run from the conferences cache. Reading only
    # the daily's here left 26-139 -- cache entry refreshed to v3, gvr_ask TRUE
    # in conferences/ -- scored without the cue on its own page (2026-09-22).
    # A newer entry (higher sig_v) is never overwritten by an older one.
    for (cache_p in file.path(site_dir, c("dashboards", "conferences"), "petition_signals_cache.json")) {
      if (!file.exists(cache_p)) next
      fresh <- tryCatch(jsonlite::fromJSON(cache_p, simplifyVector = FALSE),
                        error = function(e) NULL)
      if (is.null(fresh) || !length(fresh)) next
      for (dk in names(fresh)) {
        have <- signals_map[[dk]]
        if (is.null(have) || (fresh[[dk]]$sig_v %||% 1L) >= (have$sig_v %||% 1L))
          signals_map[[dk]] <- fresh[[dk]]
      }
    }
    # The certified word counts, merged in as `words` (see R/word_count.R):
    # the committed file, then every on-site cache a workflow may have written.
    # Gated on score_case(), not on attach_word_counts(): the two live in the
    # same file (cert_model.R), so a run that can score a case always attaches
    # the counts. Gating on attach_word_counts() itself let the back-catalog
    # re-render score every page without them (see its definition).
    if (exists("score_case")) {
      signals_map <- attach_word_counts(signals_map, load_word_counts())
      for (wp in file.path(site_dir, c("dashboards", "conferences"), "word_counts_cache.json")) {
        signals_map <- attach_word_counts(signals_map, site_word_counts(wp))
      }
    }
    # The order lists that named each docket (R/orders_list.R). Read from the
    # site, so a run sees whatever the daily has parsed; never fatal.
    orders_map <- if (exists("orders_docket_index"))
      tryCatch(orders_docket_index(site_dir), error = function(e) {
        message("orders index unavailable: ", conditionMessage(e)); NULL }) else NULL
    # Subject areas (R/subject_area.R): classify any QP the caches gained since
    # the last run, then read the labels. Both steps are never fatal; without a
    # key the pages carry the labels subjects.json already holds.
    refresh_subjects(site_dir)
    subject_map <- tryCatch(load_subjects(site_dir), error = function(e) {
      message("subjects unavailable: ", conditionMessage(e)); character() })
    render_docket_pages(cases, file.path(site_dir, "cases"),
                        models = models, qp_map = qp_map, signals_map = signals_map,
                        orders_map = orders_map, subject_map = subject_map)
    write_search_index(cases, file.path(site_dir, "cases"))
  }, error = function(e) message("render_dockets_for failed: ", conditionMessage(e)))
}

# ---- /cases/ browse index -----------------------------------------------------
# /cases/ held 55,167 files and no index.html, so it returned a 404 while every
# other section had one. That was survivable while nothing linked there; the case
# breadcrumb's middle crumb now does.
#
# Writes cases/index.html (the current term, by bucket, plus a term list) and one
# cases/ot<NN>.html per term (that term in full). Sourced entirely from
# search.json, which write_search_index() already maintains across the whole
# corpus -- no second index to keep in sync, and no filesystem walk of 55k files.
#
# Bucket rules mirror the fetcher's docket ranges (see scotus_dash_new.R):
# paid NN-1..NN-4999, IFP NN-5001.., applications NNA### (an "A", not a dash).
.docket_bucket <- function(dkt) {
  ifelse(grepl("^\\d{2}A\\d+$", dkt), "applications",
    ifelse(grepl("^\\d{2}O\\d+$", dkt), "original",
    ifelse(grepl("^\\d{2}-\\d+$", dkt),
      ifelse(suppressWarnings(as.integer(sub("^\\d{2}-", "", dkt))) >= 5000L,
             "ifp", "paid"),
      NA_character_)))
}
# The original docket's "22" is a fixed prefix, not a Term (R/original_dockets.R),
# so its Term is NA and it is listed on the hub alone, never on an ot page.
.docket_term <- function(dkt)
  ifelse(grepl("^\\d{2}O", dkt), NA_integer_, suppressWarnings(as.integer(substr(dkt, 1, 2))))
.docket_seq  <- function(dkt)
  suppressWarnings(as.integer(sub("^\\d{2}[-AO]", "", dkt)))

BUCKET_LABELS <- list(paid = "Paid petitions", ifp = "In forma pauperis",
                      applications = "Applications")

write_cases_index <- function(cases_dir, n_recent = 60L) {
  ipath <- file.path(cases_dir, "search.json")
  if (!file.exists(ipath)) {
    message("write_cases_index(): no ", ipath, " -- skipping the /cases/ index.")
    return(invisible(NULL))
  }
  idx <- tryCatch(as.list(jsonlite::fromJSON(ipath)), error = function(e) NULL)
  if (is.null(idx) || !length(idx)) {
    message("write_cases_index(): search.json is empty or unreadable -- skipping.")
    return(invisible(NULL))
  }
  dkt <- names(idx)
  df <- data.frame(dkt = dkt, cap = unlist(idx, use.names = FALSE),
                   bucket = .docket_bucket(dkt), term = .docket_term(dkt),
                   seq = .docket_seq(dkt), stringsAsFactors = FALSE)
  df <- df[!is.na(df$bucket) & !is.na(df$seq), , drop = FALSE]
  # A page is only listed if it actually exists: search.json accumulates across
  # runs and can outlive a renumbered docket, and linking one would publish a 404.
  df <- df[file.exists(file.path(cases_dir, paste0(df$dkt, ".html"))), , drop = FALSE]
  # The original docket has no Term: its own hub section, all of it, newest first.
  orig <- df[df$bucket == "original", , drop = FALSE]
  orig <- orig[order(-orig$seq), , drop = FALSE]
  df <- df[df$bucket != "original" & !is.na(df$term), , drop = FALSE]
  if (!nrow(df)) return(invisible(NULL))

  row_html <- function(d) paste0(
    "<li><a class='row' href='", d$dkt, ".html'>",
    "<span class='d'>", htmlEscape(d$cap), "</span>",
    "<span class='count'>No. ", d$dkt, "</span></a></li>")
  section <- function(d, heading, note = NULL) {
    if (!nrow(d)) return("")
    paste0("<h2 class='csec'>", heading, "</h2>",
           if (!is.null(note)) paste0("<p class='cnote'>", note, "</p>") else "",
           "<ul class='idx'>",
           paste(vapply(seq_len(nrow(d)), function(i) row_html(d[i, ]), character(1)),
                 collapse = ""), "</ul>")
  }
  terms <- sort(unique(df$term), decreasing = TRUE)
  ot <- function(t) paste0("OT", if (t >= 90L) 1900L + t else 2000L + t)

  # ---- per-term pages ----
  for (t in terms) {
    dt <- df[df$term == t, , drop = FALSE]
    body <- paste0(vapply(names(BUCKET_LABELS), function(b) {
      d <- dt[dt$bucket == b, , drop = FALSE]
      d <- d[order(-d$seq), , drop = FALSE]
      section(d, paste0(BUCKET_LABELS[[b]], " <span class='cn'>",
                        format(nrow(d), big.mark = ","), "</span>"))
    }, character(1)), collapse = "")
    .write_cases_page(
      file.path(cases_dir, paste0("ot", t, ".html")),
      title = paste0(ot(t), " cases — Supreme Court Report"),
      heading = paste0(ot(t)), kicker = "Cases",
      dek = paste0(format(nrow(dt), big.mark = ","),
                   " dockets from October Term ", substr(ot(t), 3, 6), "."),
      crumb_label = ot(t), body = body,
      search = FALSE)
  }

  # ---- the hub ----
  cur <- terms[1]
  dc <- df[df$term == cur, , drop = FALSE]
  hub <- paste0(vapply(names(BUCKET_LABELS), function(b) {
    d <- dc[dc$bucket == b, , drop = FALSE]
    d <- d[order(-d$seq), , drop = FALSE]
    total <- nrow(d)
    shown <- utils::head(d, n_recent)
    note <- if (total > nrow(shown)) paste0(
      "Most recent ", nrow(shown), " of ", format(total, big.mark = ","),
      " &mdash; <a href='ot", cur, ".html'>see all of ", ot(cur), "</a>.") else NULL
    section(shown, paste0(BUCKET_LABELS[[b]], " <span class='cn'>",
                          format(total, big.mark = ","), "</span>"), note)
  }, character(1)), collapse = "")
  # Original actions: the whole docket, since it is 44 cases across a century
  # and has no Term to browse by.
  origsec <- section(orig, paste0("Original jurisdiction <span class='cn'>",
                                  format(nrow(orig), big.mark = ","), "</span>"),
                     if (nrow(orig)) "Cases between States, and the occasional State against the United States, that begin in this Court. Numbered 22O plus a sequence number; the 22 is not a Term." else NULL)
  termlist <- paste0(
    "<h2 class='csec'>By Term</h2><ul class='terms'>",
    paste(vapply(terms, function(t) paste0(
      "<li><a href='ot", t, ".html'>", ot(t), "</a> <span class='cn'>",
      format(sum(df$term == t), big.mark = ","), "</span></li>"), character(1)),
      collapse = ""), "</ul>")
  .write_cases_page(
    file.path(cases_dir, "index.html"),
    title = "Cases — Supreme Court Report",
    heading = "Cases", kicker = "Supreme Court of the United States",
    dek = paste0("Every docket the Court has opened since ", ot(min(terms)),
                 " &mdash; ", format(nrow(df) + nrow(orig), big.mark = ","),
                 " in all. Search by name or number, or browse by Term."),
    crumb_label = "Cases", body = paste0(hub, origsec, termlist), search = TRUE)
  message("cases index: ", nrow(df), " dockets across ", length(terms), " term(s)",
          if (nrow(orig)) paste0(" + ", nrow(orig), " original") else "")
  invisible(nrow(df))
}

# Small bespoke page writer: styled_index_page() renders one flat list, and these
# pages are grouped by bucket with per-section counts and notes. Reuses
# page_head() so the palette, fonts and NAV_CSS stay in one place.
.write_cases_page <- function(out_path, title, heading, kicker, dek,
                              crumb_label, body, search = FALSE) {
  crumb <- if (identical(crumb_label, "Cases")) NULL else CASES_CRUMB
  html <- paste0(
    "<!DOCTYPE html>\n<html lang=\"en\">\n",
    page_head(title, site_breadcrumb_jsonld(crumb_label, crumb)),
    "<body>", site_masthead(),
    "<main class='wrap' id='main'>",
    site_breadcrumb(crumb_label, crumb),
    "<p class='kicker'>", kicker, "</p><h1>", heading, "</h1>",
    "<hr class='brule'><p class='dek'>", dek, "</p>",
    if (isTRUE(search)) SEARCH_HTML else "",
    body,
    if (isTRUE(search)) search_script("search.json", "") else "",
    "</main></body>\n</html>\n")
  if (exists("smarten_html")) html <- smarten_html(html)
  writeLines(enc2utf8(html), out_path, useBytes = TRUE)
  invisible(out_path)
}

# Maintain cases/search.json (docket -> caption) for the home-page search box,
# merged across batches so it accumulates the whole corpus and stays current as
# workflows render newly-fetched cases.
write_search_index <- function(cases, cases_dir) {
  if (is.null(cases) || nrow(cases) == 0) return(invisible(0L))
  ipath <- file.path(cases_dir, "search.json")
  idx <- if (file.exists(ipath))
    tryCatch(as.list(jsonlite::fromJSON(ipath)), error = function(e) list()) else list()
  cap <- str_squish(str_remove_all(cases$caption %||% NA_character_, ", Petitioners?|, Respondents?"))
  cap <- ifelse(is.na(cap) | cap == "", cases$dkt, cap)
  for (i in seq_len(nrow(cases))) idx[[cases$dkt[i]]] <- cap[i]
  dir.create(cases_dir, recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(idx, ipath, auto_unbox = TRUE)
  invisible(length(idx))
}
