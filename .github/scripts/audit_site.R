#!/usr/bin/env Rscript
# audit_site.R -----------------------------------------------------------------
# Check the published site for the failure modes this pipeline actually has.
#
#   SITE_DIR=site Rscript .github/scripts/audit_site.R
#
# Written because a claim about coverage got made three times from arithmetic --
# "total files minus v15 minus v16 = 11 stale pages" -- and was wrong every time.
# The residual was the /cases/ browse pages, which carry no template stamp
# because they are not docket pages. One command listing the files would have
# settled it. That is what this is: the commands, run every time, so a coverage
# claim is something the site reports rather than something anyone infers.
#
# Deliberately dependency-light -- base R plus jsonlite. An audit that fails
# because tidyverse would not install tells you nothing about the site.
#
# FAIL = a broken invariant; exits 1. WARN = a coverage gap worth a number but
# expected transiently (a template bump before its re-render lands, dated leaves
# predating the prev/next slot). A permanently red audit is an ignored audit.

suppressPackageStartupMessages(library(jsonlite))

site <- Sys.getenv("SITE_DIR", unset = "site")
if (!dir.exists(site)) stop("SITE_DIR does not exist: ", site)

# Read the template version out of the source rather than duplicating it. Parsed,
# not sourced: docket_page.R pulls in tidyverse and the whole model stack, and
# this script must not be able to fail for a reason unrelated to the site.
tv_src <- grep("^PAGE_TEMPLATE_VERSION <- ",
               readLines("R/docket_page.R", warn = FALSE), value = TRUE)
CUR_TV <- sub('.*"(v[0-9]+)".*', "\\1", tv_src[1])

# Colour tokens. Needed twice over, and this file went without them from #36
# until the next morning's run: site_nav.R now builds NAV_CSS with
# fill_palette(), so merely SOURCING it below dies with "could not find function
# fill_palette", and the one-colour-source check further down reads PALETTE and
# friends directly. The audit fell over at line 34 and ran zero checks.
#
# It caught itself, which is the system working -- but note what that means: an
# audit that cannot start is indistinguishable from a red build, so a failure
# here says nothing about the site. Read the log, not the badge.
source("R/palette.R")

# SITE_SECTIONS is the source of truth for what the masthead links to. The env is
# isolated so a stray global in site_nav.R cannot shadow anything here, but its
# parent chain still reaches globalenv, which is where palette.R just landed.
local({ e <- new.env(); sys.source("R/site_nav.R", envir = e)
        assign("SECTIONS", e$SITE_SECTIONS, envir = globalenv()) })

results <- list()
record <- function(level, check, detail) {
  results[[length(results) + 1L]] <<- list(level = level, check = check, detail = detail)
  cat(sprintf("  [%-4s] %-34s %s\n", level, check, detail))
}
ok   <- function(check, detail) record("ok",   check, detail)
warn <- function(check, detail) record("WARN", check, detail)
fail <- function(check, detail) record("FAIL", check, detail)

# First `n` bytes of a file. Docket pages are a single long line, so readLines()
# would pull the whole ~30KB page; the <meta name='tv'> sits in the first ~250.
head_bytes <- function(path, n = 600L) {
  con <- file(path, "rb"); on.exit(close(con))
  r <- readBin(con, "raw", n = n)
  # Drop a multi-byte UTF-8 character that the fixed-size read cut in half.
  #
  # This killed the 2026-08-20 audit outright. Byte 600 of 26-5322.html landed
  # inside the em dash in "In Re Ricardo Villanueva-Martinez \u2014 No. 26-5322",
  # leaving a lone 0xE2; rawToChar() produced invalid UTF-8 and the sub() below
  # errored with "input string 55219 is invalid". One page in 55,539, and the
  # whole audit stopped before its FIRST check -- exactly the failure this file's
  # header warns about, since a run that cannot finish looks the same as a red one.
  #
  # It only started biting when the social <head> block landed: before that the
  # 600-byte window ended in ASCII markup, and now it can end inside a caption.
  # Reading more bytes would just move the boundary, not remove it.
  if (length(r)) {
    i <- length(r)
    # Walk back over continuation bytes (10xxxxxx).
    while (i > 0L && r[i] >= as.raw(0x80) && r[i] <= as.raw(0xBF)) i <- i - 1L
    if (i > 0L) {
      lead <- as.integer(r[i])
      need <- if (lead >= 0xF0) 4L else if (lead >= 0xE0) 3L else
              if (lead >= 0xC0) 2L else 1L
      if (need > length(r) - i + 1L) r <- utils::head(r, i - 1L)
    }
  }
  rawToChar(r)
}

# Whole file as one string. Lives HERE, with the other helpers, and not beside
# its first heavy user.
#
# It was defined in the feeds section, 67 lines below the placeholder check that
# also calls it, and the 2026-08-11 audit died at "could not find function
# slurp" after twelve green checks. This file already carries the lesson at the
# top -- an audit that cannot finish is indistinguishable from a red build -- and
# had already been bitten once the same way, when fill_palette() was missing.
# Helpers go at the top; sections below may use them, never define them.
slurp <- function(p) paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

# Values of a repeated simple tag, e.g. every <loc> in a sitemap.
tagvals <- function(txt, tag) {
  m <- regmatches(txt, gregexpr(paste0("<", tag, ">[^<]*</", tag, ">"), txt))[[1]]
  sub(paste0("^<", tag, ">"), "", sub(paste0("</", tag, ">$"), "", m))
}

# An absolute site URL back to a path resolve() understands.
SITE_BASE <- "https://supremecourt.report"
unbase <- function(u) sub(paste0("^", SITE_BASE), "", u)

cat("Auditing ", normalizePath(site), " against ", CUR_TV, "\n\n", sep = "")

# ---- 1. docket pages: template coverage --------------------------------------
cat("Docket pages\n")
cases_dir <- file.path(site, "cases")
all_html <- list.files(cases_dir, pattern = "\\.html$")
# The browse pages are NOT docket pages and carry no template stamp by design.
browse <- c("index.html", grep("^ot[0-9]+\\.html$", all_html, value = TRUE))
docket_files <- setdiff(all_html, browse)

if (!length(docket_files)) {
  fail("docket pages present", "no docket pages found under cases/")
} else {
  heads <- vapply(file.path(cases_dir, docket_files), head_bytes, character(1),
                  USE.NAMES = FALSE)
  tv <- sub(".*name='tv' content='([^']*)'.*", "\\1", heads)
  tv[!grepl("name='tv'", heads)] <- "(unstamped)"
  tab <- sort(table(tv), decreasing = TRUE)
  stale <- sum(tv != CUR_TV)
  if (stale == 0) {
    ok("template version", sprintf("all %s docket pages at %s",
                                   format(length(docket_files), big.mark = ","), CUR_TV))
  } else {
    warn("template version",
         sprintf("%s of %s not at %s -- %s", format(stale, big.mark = ","),
                 format(length(docket_files), big.mark = ","), CUR_TV,
                 paste(sprintf("%s:%s", names(tab), as.integer(tab)), collapse = " ")))
  }
  ok("browse pages excluded",
     sprintf("%d (index + per-Term) correctly carry no tv stamp", length(browse)))

  # Pre-v8 pages predate the template entirely and render as a bare <li> list.
  pre <- sum(grepl("<li>Petition for a writ", heads, fixed = TRUE))
  if (pre) fail("pre-template pages", sprintf("%d bare-<li> page(s) remain", pre))
  else     ok("pre-template pages", "none")
}

# ---- 2. index integrity ------------------------------------------------------
cat("\nIndex integrity\n")
sj_path <- file.path(cases_dir, "search.json")
if (!file.exists(sj_path)) {
  fail("search.json", "missing -- home-page search and the /cases/ index are both dead")
} else {
  idx <- tryCatch(names(fromJSON(sj_path, simplifyVector = TRUE)),
                  error = function(e) NULL)
  if (is.null(idx)) {
    fail("search.json", "unreadable / not valid JSON")
  } else {
    pages <- sub("\\.html$", "", docket_files)
    orphan <- setdiff(pages, idx)   # page exists but nothing links to it
    ghost  <- setdiff(idx, pages)   # indexed but absent -> a published 404
    if (length(orphan))
      fail("pages reachable from index",
           sprintf("%d page(s) absent from search.json, e.g. %s",
                   length(orphan), paste(utils::head(sort(orphan), 5), collapse = ", ")))
    else ok("pages reachable from index", "every docket page is indexed")
    if (length(ghost))
      fail("index entries resolve",
           sprintf("%d entr(y/ies) have no page -- would publish a 404, e.g. %s",
                   length(ghost), paste(utils::head(sort(ghost), 5), collapse = ", ")))
    else ok("index entries resolve", sprintf("all %s entries have a page",
                                             format(length(idx), big.mark = ",")))
  }
}

# ---- 3. navigation targets ---------------------------------------------------
# The failure this catches is the one that nearly shipped: every case page
# linking to /cases/, which did not exist. Root-absolute hrefs resolve against
# the site root, so a missing target is a 404 on every page that carries it.
cat("\nNavigation targets\n")
resolve <- function(href) {
  # A fragment names a place in the page, not a file: the case pages link
  # /orders/<date>.html#d-<docket>.
  p <- sub("[?#].*$", "", sub("^/", "", href))
  if (p == "" || grepl("/$", p)) p <- paste0(p, "index.html")
  file.exists(file.path(site, p))
}
# /404.html is in this list because nothing links to it -- GitHub Pages reaches
# it by convention alone, so a build that stopped writing it would break the one
# page a lost reader sees, silently and for as long as nobody typed a bad URL.
targets <- c("/", vapply(SECTIONS, function(s) s$href, character(1)),
             "/cases/", "/404.html")
bad <- targets[!vapply(targets, resolve, logical(1))]
if (length(bad)) {
  fail("nav targets resolve", paste("404:", paste(bad, collapse = ", ")))
} else {
  ok("nav targets resolve", sprintf("all %d resolve", length(targets)))
}

# Do the pages actually emit only targets that exist? Case pages share one
# template, so a sample settles it; the non-case pages are all scanned.
scan_hrefs <- function(paths) unique(unlist(lapply(paths, function(p) {
  txt <- paste(readLines(p, warn = FALSE), collapse = " ")
  m <- regmatches(txt, gregexpr("href=['\"]/[^'\"]*['\"]", txt))[[1]]
  sub("^href=['\"]", "", sub("['\"]$", "", m))
})))
n_sample <- min(40L, length(docket_files))
sample_files <- file.path(cases_dir, docket_files[
  round(seq(1, length(docket_files), length.out = n_sample))])
others <- Filter(file.exists, file.path(site, c(
  "index.html", "about.html", "saved.html", "methods.html", "cases/index.html",
  "dashboards/index.html", "conferences/index.html", "arguments/index.html",
  "funnel/index.html", "relists/index.html", "applications/index.html",
  "justices/index.html", "justices/opinion-watch.html",
  "counsel/index.html", "counsel/amicus.html", "orders/index.html",
  "scorecard/index.html", "opinions/index.html", "questions/index.html")))
emitted <- setdiff(scan_hrefs(c(sample_files, others)), c("/favicon.svg", "/favicon.ico",
                                                          "/analytics.js"))
dangling <- emitted[!vapply(emitted, resolve, logical(1))]
if (length(dangling)) {
  fail("emitted links resolve",
       paste("404:", paste(utils::head(dangling, 6), collapse = ", ")))
} else {
  ok("emitted links resolve",
     sprintf("%d distinct root-absolute link(s); case pages sampled at %d of %s",
             length(emitted), n_sample, format(length(docket_files), big.mark = ",")))
}

# Straight quotation marks in what a reader sees. Case pages at the current
# template (an older page is the re-render's business, not this check's) and
# the static index pages; scripts, styles and tags are not text.
local({
  straight <- function(p) {
    x <- slurp(p)
    x <- gsub("(?is)<(script|style|pre|code|textarea)\\b.*?</\\1>", "", x, perl = TRUE)
    x <- gsub("<[^>]*>", "\u0001", x, perl = TRUE)
    lengths(regmatches(x, gregexpr("['\"]|&quot;|&#39;|&apos;", x, perl = TRUE)))
  }
  cur <- Filter(function(p) grepl(paste0("name='tv' content='", CUR_TV, "'"), slurp(p), fixed = TRUE), sample_files)
  pages <- c(cur, Filter(file.exists, file.path(site, c("cases/index.html", "scorecard/index.html", "opinions/index.html"))))
  if (!length(pages)) return(invisible())
  n <- vapply(pages, straight, integer(1))
  bad <- pages[n > 0]
  if (length(bad)) warn("typographic quotes", sprintf("%d of %d page(s) checked show a straight quotation mark or apostrophe, e.g. %s (%d)",
                                                     length(bad), length(pages), sub(paste0("^", site, "/?"), "", bad[1]), n[n > 0][1]))
  else ok("typographic quotes", sprintf("no straight mark in the text of %d page(s) (%d case pages at %s)", length(pages), length(cur), CUR_TV))
})

# ---- 4. navigation presence --------------------------------------------------
cat("\nNavigation presence\n")
has <- function(path, needle) file.exists(path) &&
  grepl(needle, paste(readLines(path, warn = FALSE), collapse = " "), fixed = TRUE)
missing_mast <- Filter(function(p) !has(p, "smast-wm"), others)
if (length(missing_mast)) {
  fail("masthead on key pages",
       paste("absent:", paste(sub(paste0("^", site, "/"), "", missing_mast), collapse = ", ")))
} else {
  ok("masthead on key pages", sprintf("present on all %d", length(others)))
}

if (length(docket_files)) {
  s <- sample_files
  no_mast  <- sum(!vapply(s, has, logical(1), "class='smast-wm'"))
  no_crumb <- sum(!vapply(s, has, logical(1), "class='bcrumb'"))
  no_foot  <- sum(!vapply(s, has, logical(1), "class='cfoot'"))
  if (no_mast + no_crumb + no_foot > 0)
    fail("case-page nav (sampled)",
         sprintf("of %d sampled: %d without masthead, %d without breadcrumb, %d without footer",
                 n_sample, no_mast, no_crumb, no_foot))
  else ok("case-page nav (sampled)",
          sprintf("masthead, breadcrumb and footer on all %d sampled", n_sample))
}

# ---- 5. dated-leaf prev/next coverage ---------------------------------------
# WARN, not FAIL: leaves rendered before the slot existed have nothing to patch,
# and patch_prev_next() correctly declines to guess. The number is the point.
cat("\nDated leaves\n")
for (spec in list(list("conferences", "^conf_.*\\.html$", "conference"),
                  list("dashboards",  "^dash_.*\\.html$", "dashboard"),
                  list("arguments",   "^arg_.*\\.html$",  "argument"))) {
  d <- file.path(site, spec[[1]])
  f <- if (dir.exists(d)) list.files(d, pattern = spec[[2]]) else character()
  if (!length(f)) { warn(paste(spec[[3]], "leaves"), "none found"); next }
  withslot <- sum(vapply(file.path(d, f), has, logical(1), "<!--PNAV-->"))
  msg <- sprintf("%d of %d carry the prev/next slot", withslot, length(f))
  if (withslot == length(f)) ok(paste(spec[[3]], "leaves"), msg)
  else warn(paste(spec[[3]], "leaves"),
            paste(msg, "-- the rest predate it and need a re-render to gain it"))
}

# ---- one colour source -------------------------------------------------------
# R/palette.R is the only place a colour may be written down. This check exists
# because the alternative is what the tree looked like before it: five :root
# blocks, 33 literals inside gt calls, and 33 more hidden in var(--token,
# #fallback) where a stale one would have gone on painting the OLD palette,
# silently, and only on the pages that happened to omit that token.
#
# Source files, not the rendered site -- the point is to stop a literal being
# COMMITTED, and by the time it is on gh-pages the palette has already forked.
# #fff/#000 are exempt: three-digit structural values (a print background, the
# black end of a mask gradient) that are not palette colours.
#
# Hex is not the only spelling. The first version of this check looked for
# #rrggbb only and passed a clean tree that still held 19 copies of the palette
# written as decimal -- rgba(138,43,43,.05) is --accent, rgba(35,38,45,.45) is
# --ink, and neither is legible as such. Those are exactly the copies that go
# stale, so a colour is stray whether it is written in hex or in decimal.
src <- c(list.files("R", pattern = "\\.R$", full.names = TRUE),
         "docs/make_methods_note.R")
src <- setdiff(src[file.exists(src)], "R/palette.R")

# The palette in decimal, so an rgb()/rgba() copy is recognisable.
pal_dec <- vapply(
  c(PALETTE, PALETTE_FUNNEL, PALETTE_UI, PALETTE_EVENTS, PALETTE_SCORECARD, PALETTE_NETWORK,
    as.list(c(GRANT_RAMP, TYPE_CHIPS, STATUS_FILL, CHART_SERIES))),
  function(h) paste(as.vector(grDevices::col2rgb(h)), collapse = ","),
  character(1))

# Unresolved @token@ placeholders in PUBLISHED HTML.
#
# The "one colour source" check below enforces that no colour is written down
# outside palette.R. It is what caused this: it flagged a literal
# rgba(138,43,43,...) in cert_funnel.R's relist table, the fix replaced it with
# @accent:rgb@, and nothing verified that the placeholder is ever substituted in
# that file -- cert_funnel.R never called fill_palette() at all.
#
# A placeholder that reaches the browser is not a wrong colour, it is NO colour:
# the declaration is invalid and drops. On the funnel's relist table the
# background dropped while the color:var(--paper) set for contrast against it
# survived, so three of six Granted figures were near-white text on the
# near-white page -- in the DOM, invisible on screen, and reported by a reader
# rather than by any check.
#
# fill_palette() already stop()s on leftovers, but only for strings handed TO it.
# This is the same invariant enforced where it actually matters: the output.
cat("\nBuild-time substitution\n")
ph_files <- Filter(file.exists, c(
  file.path(site, c("index.html", "about.html", "funnel/index.html",
                    "conferences/index.html", "arguments/index.html",
                    "dashboards/index.html", "cases/index.html",
                    "relists/index.html", "counsel/index.html", "counsel/amicus.html",
                    "scorecard/index.html",
                    "applications/index.html", "justices/opinion-watch.html",
                    # The leaves' theme now lives here, not in each page, so a
                    # leaked placeholder would be in this file and nowhere the
                    # sampled leaves below could show it.
                    "leaf.css", "cases/style.css")),
  head(list.files(file.path(site, "cases"), pattern = "^[0-9]", full.names = TRUE), 5),
  head(sort(list.files(file.path(site, "conferences"),
                       pattern = "^conf_", full.names = TRUE), decreasing = TRUE), 2),
  head(sort(list.files(file.path(site, "dashboards"),
                       pattern = "^dash_", full.names = TRUE), decreasing = TRUE), 2)))
ph_hits <- unlist(lapply(ph_files, function(f) {
  m <- regmatches(slurp(f), gregexpr("@[a-z0-9]+(:rgb)?@", slurp(f)))[[1]]
  if (length(m)) sprintf("%s (%s)", sub(paste0("^", site, "/"), "", f),
                         paste(unique(m), collapse = " ")) else NULL
}))
if (length(ph_hits)) {
  fail("placeholders substituted",
       sprintf("%d page(s) ship an unresolved @token@: %s", length(ph_hits),
               paste(utils::head(ph_hits, 4), collapse = "; ")))
} else {
  ok("placeholders substituted",
     sprintf("no unresolved @token@ in %d sampled page(s)", length(ph_files)))
}

# Double-escaped HTML entities. "&amp;mdash;" in the output means an entity went
# through an escaper that treated it as literal text, so the page prints
# "&mdash;" at the reader instead of an em dash.
#
# Two of these shipped, from different causes, which is why it is worth a check
# rather than a fix: htmltools escapes the text children of a tag, so a bare
# "&larr;" handed to tags$a() became "&amp;larr;" on the 404; and social_meta()
# escaped titles without first decoding them, so nine argument pages advertised
# og:title="OT2025 &amp;mdash; Oral Arguments".
#
# The pattern is deliberately anchored to a KNOWN entity name. A bare "&amp;"
# is correct and extremely common here -- "Hanzada for Import &amp; Export" is
# right -- so matching "&amp;" alone would fail on hundreds of real captions.
cat("\nEntity escaping\n")
ent_files <- Filter(file.exists, c(
  ph_files,
  file.path(site, "404.html"),
  head(sort(list.files(file.path(site, "arguments"), pattern = "^arg_",
                       full.names = TRUE), decreasing = TRUE), 3)))
ENT_RE <- paste0("&amp;(larr|rarr|mdash|ndash|nbsp|amp|lt|gt|quot|rsquo|lsquo|",
                 "ldquo|rdquo|middot|hellip|times|prop|asymp|bull);")
ent_hits <- unlist(lapply(ent_files, function(f) {
  m <- regmatches(slurp(f), gregexpr(ENT_RE, slurp(f)))[[1]]
  if (length(m)) sprintf("%s (%s)", sub(paste0("^", site, "/"), "", f),
                         paste(unique(m), collapse = " ")) else NULL
}))
if (length(ent_hits)) {
  fail("no double-escaped entities",
       sprintf("%d page(s): %s", length(ent_hits),
               paste(utils::head(ent_hits, 4), collapse = "; ")))
} else {
  ok("no double-escaped entities",
     sprintf("none in %d sampled page(s)", length(ent_files)))
}

stray <- unlist(lapply(src, function(f) {
  ln <- readLines(f, warn = FALSE)
  hit <- grep("#[0-9a-fA-F]{6}\\b", ln)
  dec <- which(vapply(ln, function(l)
    any(vapply(pal_dec, function(d) grepl(paste0("rgba?(", d), l, fixed = TRUE),
               logical(1))), logical(1), USE.NAMES = FALSE))
  hit <- sort(unique(c(hit, dec)))
  if (!length(hit)) return(NULL)
  sprintf("%s:%d", basename(f), hit)
}))
if (!length(stray)) {
  ok("one colour source", sprintf("no colour literals outside palette.R (%d files)",
                                  length(src)))
} else {
  fail("one colour source",
       sprintf("%d colour literal(s) outside R/palette.R: %s",
               length(stray), paste(utils::head(stray, 8), collapse = ", ")))
}

# ---- one source for model figures --------------------------------------------
# The same rule as the colours, for the same reason. The methods note said one
# relist means "about 20%" for three months after the rate became 42%, said GVRs
# are left out of training after they became negatives, and the reference quoted
# gap_na at +0.98 through two retrains: each a number typed into a sentence, and
# a retrain does not re-type sentences. Now every prose figure is a fact in
# data/model_facts.json, written by the trainer beside the artifacts
# (R/model_facts.R), and four things can go wrong:
#
#   * the facts were computed for other artifacts than the ones committed;
#   * a document was generated from other facts than the ones committed;
#   * a figure in a document disagrees with its fact (hand-edited output);
#   * a sentence carries a figure that came from no fact at all.
#
# Source files, like the colour check: the documents are committed under docs/
# and copied to the site, so the place to stop a stale one is the commit.
cat("\nModel figures\n")
local({
  source("R/model_facts.R", local = TRUE)
  mf <- tryCatch(read_model_facts("data", verify = FALSE), error = function(e) e)
  if (inherits(mf, "error")) return(fail("model facts", conditionMessage(mf)))

  now <- tryCatch(model_fingerprint("data"), error = function(e) e)
  if (inherits(now, "error")) {
    fail("model facts: artifacts", conditionMessage(now))
  } else if (!identical(unlist(mf$fingerprint[MODEL_FACT_ARTIFACTS]), unlist(now))) {
    fail("model facts: artifacts",
         "data/model_facts.json was computed for different artifacts than data/cert_model_*.rds -- rerun the trainer or make_model_facts.R, then both document generators")
  } else {
    ok("model facts: artifacts", sprintf("%d facts, computed for the committed artifacts (trained %s)",
                                         length(mf$facts) + length(mf$measured), mf$trained_on))
  }

  id <- fingerprint_id(mf$fingerprint)
  for (doc in c("docs/cert_model_methods.html", "docs/cert_model_reference.html")) {
    name <- paste("model figures:", sub("^cert_model_", "", sub("\\.html$", "", basename(doc))))
    if (!file.exists(doc)) { fail(name, paste(doc, "is missing")); next }
    r <- check_model_prose(doc, mf)
    bad <- c(
      if (!identical(r$meta, id)) "generated from other facts than data/model_facts.json (regenerate it)",
      if (length(r$wrong)) paste("disagrees with its fact:", paste(utils::head(r$wrong, 4), collapse = "; ")),
      if (length(r$stray)) paste("figure(s) in the prose from no fact:", paste(utils::head(r$stray, 8), collapse = ", ")),
      if (!r$n) "no data-fact spans at all")
    if (length(bad)) fail(name, paste(bad, collapse = " | "))
    else ok(name, sprintf("%d figures, each equal to its fact; none unsourced", r$n))
  }

  # A hand-run measurement older than the models it is quoted for. WARN: it is
  # probably still close, and only a person can re-run it.
  old <- Filter(function(k) as.Date(mf$measured[[k]]$as_of) < as.Date(mf$trained_on), names(mf$measured))
  if (length(old)) {
    warn("model facts: measured", sprintf("%d hand-measured figure(s) predate the %s models: %s",
                                          length(old), mf$trained_on, paste(old, collapse = ", ")))
  } else if (length(mf$measured)) {
    ok("model facts: measured", sprintf("%d hand-measured figure(s), none older than the models", length(mf$measured)))
  }

  # The published copy. WARN, not FAIL: the daily copies docs/ to the site, so a
  # retrain merged this afternoon is legitimately not there until tonight.
  pub <- file.path(site, "methods.html")
  if (file.exists(pub)) {
    pid <- read_model_facts_meta(paste(readLines(pub, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
    if (identical(pid, id)) ok("model figures: published", "methods.html describes the committed artifacts")
    else warn("model figures: published",
              "methods.html on the site was generated for other artifacts than the committed ones (the next daily copies it)")
  }
})

# ---- 9. feeds and sitemaps ---------------------------------------------------
# Base R, like the rest of this file -- no xml2. These are not a schema check;
# they are the three ways THIS pipeline can break these files.
cat("\nFeeds and sitemaps\n")

# slurp / tagvals / unbase / SITE_BASE are defined with the other helpers at the
# top of this file. They were here, which is what broke the 2026-08-11 run.

# feed.xml must exist -- it is built from directory listings that are never empty.
# grants.xml legitimately may not: it is built from cases/grants.json, which only
# a full-term run (conferences.yml) can populate, so on a fresh site it is absent
# until the first weekly run. That is a transient coverage gap, which is a WARN
# here, not a broken invariant.
feeds <- c("feed.xml", "grants.xml")[file.exists(file.path(site, c("feed.xml", "grants.xml")))]
if (!file.exists(file.path(site, "feed.xml"))) {
  fail("feeds present", "feed.xml absent")
} else if (!file.exists(file.path(site, "grants.xml"))) {
  ng <- if (file.exists(file.path(site, "cases/grants.json")))
    length(fromJSON(file.path(site, "cases/grants.json"))) else 0L
  warn("feeds present",
       sprintf("feed.xml only; grants.xml awaits a grant (cases/grants.json holds %d)",
               ng))
} else {
  ok("feeds present", paste(feeds, collapse = ", "))
}

if (length(feeds)) {

  # THE anti-churn invariant. The feed-level <updated> must equal the newest
  # entry's, never the build time -- a build-time stamp would re-notify every
  # subscriber three times a day and add a gh-pages commit per run whose only
  # content is a timestamp. Expressed as a property of the published file so it
  # survives someone "fixing" write_atom_feed() later.
  bad_stamp <- character()
  for (f in feeds) {
    txt <- slurp(file.path(site, f))
    up <- tagvals(txt, "updated")
    if (length(up) < 2) { bad_stamp <- c(bad_stamp, paste0(f, " (no entries)")); next }
    if (up[1] != max(up[-1]))
      bad_stamp <- c(bad_stamp, sprintf("%s (feed %s, newest entry %s)", f, up[1],
                                        max(up[-1])))
  }
  if (length(bad_stamp)) {
    fail("feed <updated> is an event date", paste(bad_stamp, collapse = "; "))
  } else {
    ok("feed <updated> is an event date", "matches the newest entry in each feed")
  }

  # No entry may be dated in the future. Conference reports are published before
  # the conference they cover, so an unfiltered feed put its newest entry -- and
  # its own <updated> -- seven weeks ahead of today, which pins that entry to the
  # top of every reader that sorts by date.
  ahead <- unlist(lapply(feeds, function(f) {
    up <- as.Date(substr(tagvals(slurp(file.path(site, f)), "updated"), 1, 10))
    if (any(up > Sys.Date())) sprintf("%s (%d entr(y/ies), newest %s)", f,
                                      sum(up > Sys.Date()), max(up)) else NULL
  }))
  if (length(ahead)) {
    fail("no future-dated entries", paste(ahead, collapse = "; "))
  } else {
    ok("no future-dated entries", "every entry dated today or earlier")
  }

  # The feed keeps up with the site. Every check above passes on a FROZEN feed --
  # internally consistent, just old -- and that is exactly how feed.xml sat at
  # 2026-09-03 for 26 days while the daily kept publishing dashboards: the feed
  # step threw, a tryCatch turned it into one log line, and nothing here looked.
  # So: the newest dated page (a dashboard, or a conference already held) must
  # not be newer than the feed's own <updated>. A conference page is published
  # ahead of its date, and today's conference has not been held until the
  # refresh after it -- counting it made a 04:00 UTC audit fail on 2026-10-09.
  if ("feed.xml" %in% feeds) {
    today_et <- as.Date(format(Sys.time(), tz = "America/New_York"))
    page_dates <- function(dir, rx, through) {
      f <- list.files(file.path(site, dir), pattern = rx)
      d <- as.Date(sub(".*(\\d{4}-\\d{2}-\\d{2}).*", "\\1", f))
      d[!is.na(d) & d <= through]
    }
    # A conference page exists weeks before the conference, so one dated today
    # is not yet held: the audit's 04:00 UTC run is midnight ET, before the
    # day's first daily, and counting it failed every conference day
    # (2026-10-09, 2026-10-16) on a feed that was current.
    newest <- suppressWarnings(max(c(
      page_dates("dashboards", "^dash_\\d{4}-\\d{2}-\\d{2}\\.html$", today_et),
      page_dates("conferences", "^conf_\\d{4}-\\d{2}-\\d{2}\\.html$", today_et - 1))))
    feed_up <- as.Date(substr(tagvals(slurp(file.path(site, "feed.xml")), "updated")[1], 1, 10))
    if (is.finite(newest) && !is.na(feed_up) && newest > feed_up) {
      fail("feed keeps up with the site",
           sprintf("feed.xml <updated> is %s but the site has a page dated %s -- the feed step is failing (look for 'Feeds skipped' in the daily's log)",
                   feed_up, newest))
    } else {
      ok("feed keeps up with the site", sprintf("feed.xml current to %s", feed_up))
    }
  }

  # Every entry links somewhere that exists.
  ent <- unlist(lapply(feeds, function(f) {
    txt <- slurp(file.path(site, f))
    m <- regmatches(txt, gregexpr("<link href=\"[^\"]+\"", txt))[[1]]
    unbase(sub("\"$", "", sub("^<link href=\"", "", m)))
  }))
  dead <- unique(ent[!vapply(ent, resolve, logical(1))])
  if (length(dead)) {
    fail("feed entry links resolve", paste("404:", paste(utils::head(dead, 5),
                                                         collapse = ", ")))
  } else {
    ok("feed entry links resolve", sprintf("%d entry link(s)", length(ent)))
  }
}

if (!file.exists(file.path(site, "sitemap.xml"))) {
  fail("sitemap index present", "sitemap.xml absent")
} else {
  kids <- unbase(tagvals(slurp(file.path(site, "sitemap.xml")), "loc"))
  gone <- kids[!vapply(kids, function(k) file.exists(file.path(site, sub("^/", "", k))),
                       logical(1))]
  if (length(gone)) {
    fail("sitemap children exist", paste("absent:", paste(gone, collapse = ", ")))
  } else {
    # 50,000 URLs per file is the spec limit, and a file over it is rejected
    # whole rather than truncated. cases/ passed 55k in 2026, which is why the
    # index-plus-children shape exists at all.
    counts <- vapply(kids, function(k)
      length(tagvals(slurp(file.path(site, sub("^/", "", k))), "loc")), integer(1))
    over <- names(counts)[counts > 50000L]
    if (length(over)) {
      fail("sitemap under the 50k cap",
           sprintf("%s holds %s URLs", over[1], format(max(counts), big.mark = ",")))
    } else {
      ok("sitemap coverage",
         sprintf("%d child sitemap(s), %s URLs, largest %s",
                 length(kids), format(sum(counts), big.mark = ","),
                 format(max(counts), big.mark = ",")))
    }
  }
}

if (!file.exists(file.path(site, "robots.txt"))) {
  fail("robots.txt", "absent -- nothing points a crawler at the sitemap")
} else if (!grepl("Sitemap:", slurp(file.path(site, "robots.txt")), fixed = TRUE)) {
  fail("robots.txt", "present but carries no Sitemap: line")
} else {
  ok("robots.txt", "present, points at sitemap.xml")
}

# Every generated index page must advertise every feed that exists.
#
# The conditional-link design was itself the fix for advertising a feed that did
# not exist. Then site_feeds_present() lived in feeds.R, which three of the four
# renderers do not source before writing their pages -- so /conferences/,
# /arguments/ and /funnel/ advertised NOTHING, and nothing noticed for a day. A
# missing link is quieter than a dangling one, which is exactly why it needs a
# check rather than a convention.
#
# methods.html is excluded on purpose: it is a hand-authored document copied from
# docs/ with only the masthead injected, so it has no generated <head>.
n_feeds <- length(feeds)
if (n_feeds) {
  # Index pages AND a sample of leaves. Checking only the indexes is how the
  # third hand-built <head> (interactive_theme.R, which writes every conference,
  # dashboard, argument and relist LEAF) went unnoticed while the seven indexes
  # read green. Leaves matter more here, not less: a search result lands a reader
  # on a conference report, not on /conferences/.
  leaf <- function(dir, pat) {
    f <- sort(list.files(file.path(site, dir), pattern = pat, full.names = TRUE))
    if (length(f)) f[unique(round(seq(1, length(f), length.out = min(3L, length(f)))))]
    else character()
  }
  idx <- Filter(file.exists, file.path(site, c(
    "index.html", "about.html", "cases/index.html", "dashboards/index.html",
    "conferences/index.html", "arguments/index.html", "funnel/index.html",
    "relists/index.html", "counsel/index.html", "counsel/amicus.html",
    "applications/index.html",
    "justices/opinion-watch.html")))
  lvs <- Filter(file.exists, c(
    leaf("conferences", "^conf_\\d{4}-\\d{2}-\\d{2}\\.html$"),
    leaf("dashboards", "^dash_\\d{4}-\\d{2}-\\d{2}\\.html$"),
    leaf("arguments", "^arg_\\d{4}\\.html$")))

  # Count only the HEAD links. The first version counted every
  # "application/atom+xml" on the page, which was right until the visible
  # "Follow by feed" line landed: those <a> tags carry the same type attribute,
  # so the landing page and About went from 2 matches to 4 and the check called
  # them broken while they were correct. rel="alternate" appears on the <link>
  # tags and nowhere else.
  nlinks <- function(p) {
    m <- gregexpr('rel="alternate" type="application/atom\\+xml"', slurp(p))[[1]]
    length(m[m > 0])
  }
  short_idx <- Filter(function(p) nlinks(p) != n_feeds, idx)
  short_lvs <- Filter(function(p) nlinks(p) != n_feeds, lvs)
  rel <- function(v) paste(sub(paste0("^", site, "/"), "", utils::head(v, 4)),
                           collapse = ", ")

  if (length(short_idx)) {
    fail("feed autodiscovery (indexes)",
         sprintf("%d of %d index page(s) do not advertise %d feed(s): %s",
                 length(short_idx), length(idx), n_feeds, rel(short_idx)))
  } else {
    ok("feed autodiscovery (indexes)",
       sprintf("all %d index page(s) advertise all %d feed(s)", length(idx), n_feeds))
  }

  # Leaves are a WARN, not a FAIL, and for the same reason the template-version
  # check is: a leaf rendered before autodiscovery existed has nothing to patch,
  # and normal runs never rewrite it -- conferences renders only on/after
  # min_conf, so conf_2017-09-25.html will sit at zero until a back-catalogue
  # re-render. That is a coverage number worth reporting, not a broken
  # invariant, and a permanently red audit is an ignored audit.
  if (length(short_lvs)) {
    warn("feed autodiscovery (leaves)",
         sprintf("%d of %d sampled leaf/leaves predate it and need a re-render: %s",
                 length(short_lvs), length(lvs), rel(short_lvs)))
  } else if (length(lvs)) {
    ok("feed autodiscovery (leaves)",
       sprintf("all %d sampled leaf/leaves advertise all %d feed(s)", length(lvs), n_feeds))
  }
}

# ---- shared leaf assets -------------------------------------------------------
#
# Interactive leaves (conference reports, dashboards, argument navigators, the
# relist tracker) link the widget libraries from /lib/ and their theme from
# /leaf.css instead of inlining ~600 KB of both into every page. That trades
# one failure mode for another: a page that inlined everything could not
# reference a file that was not there, and a page that links CAN -- and a
# missing /lib/ script is a table that renders blank, silently, on every page
# at once. So this reads every leaf's <head> and FAILS on a dangling reference.
#
# Coverage (how many leaves still carry the inline form) is a WARN, like the
# feed-link check and for the same reason: patch-leaf-chrome.yml clears it,
# and a leaf embedding a library version /lib/ does not hold stays inline by
# design rather than break.
cat("\nShared leaf assets\n")
leaf_pages <- c(
  list.files(file.path(site, "conferences"), pattern = "^conf_\\d{4}-\\d{2}-\\d{2}\\.html$", full.names = TRUE),
  list.files(file.path(site, "dashboards"), pattern = "^dash_\\d{4}-\\d{2}-\\d{2}\\.html$", full.names = TRUE),
  Filter(file.exists, file.path(site, c("relists", "applications"), "index.html")))
if (length(leaf_pages)) {
  # The <head> ends well inside 32 KB on a shared page (the social block and the
  # seven asset tags), and an inlined page's first base64 script begins before
  # that too, so one bounded read classifies either form.
  heads <- vapply(leaf_pages, function(p) head_bytes(p, 32768L), character(1))
  shared <- grepl("src=\"/lib/", heads, fixed = TRUE)
  inline <- grepl("data:application/javascript;base64,", heads, fixed = TRUE)
  refs <- unique(unlist(regmatches(heads, gregexpr("(?<=src=\"|href=\")/lib/[^\"?]+", heads, perl = TRUE))))
  css_refs <- unique(unlist(regmatches(heads, gregexpr("(?<=href=')/leaf\\.css", heads, perl = TRUE))))
  missing <- Filter(function(r) !file.exists(file.path(site, sub("^/", "", r))), c(refs, css_refs))
  if (length(missing)) {
    fail("shared assets resolve",
         sprintf("%d referenced file(s) are not on the site: %s", length(missing),
                 paste(utils::head(missing, 4), collapse = ", ")))
  } else if (sum(shared)) {
    ok("shared assets resolve",
       sprintf("all %d /lib/ and stylesheet reference(s) across %d shared leaf/leaves exist",
               length(c(refs, css_refs)), sum(shared)))
  }
  rel <- function(v) paste(sub(paste0("^", site, "/"), "", utils::head(v, 4)), collapse = ", ")
  if (sum(inline)) {
    warn("shared assets coverage",
         sprintf("%d of %d leaf/leaves still inline their widget libraries (patch-leaf-chrome.yml migrates them): %s",
                 sum(inline), length(leaf_pages), rel(leaf_pages[inline])))
  } else {
    ok("shared assets coverage", sprintf("all %d leaf/leaves link /lib/", length(leaf_pages)))
  }
  neither <- !shared & !inline
  if (sum(neither))
    warn("shared assets coverage",
         sprintf("%d leaf/leaves carry neither form in their first 32 KB: %s", sum(neither), rel(leaf_pages[neither])))
}

# ---- the counsel table --------------------------------------------------------
# Two things, and neither is "does the page exist".
#
# FRESHNESS is the one that matters. data/counsel_stats.json is a committed
# summary of a classifier's output, which is exactly the shape of file that went
# stale on this site before: funnel_baselines.json was generated 2026-07-10,
# invalidated two weeks later by a change inside classify_petition_events(), and
# the funnel published a relist count 2.5x too high until a reader noticed.
# render_counsel.R recomputes on a mismatch so the PAGE is never wrong, but a
# silent 4-minute recompute on every weekly run is a cost nobody sees. This is
# what makes it visible.
#
# The second is that the published page carries its boards at all. A rendering
# path that quietly produced an empty table would still emit a valid, styled,
# feed-advertising page -- every other check here would pass it.
cat("\nCounsel table\n")
cstats <- "data/counsel_stats.json"
cpage <- file.path(site, "counsel/index.html")
if (!file.exists(cstats) && !file.exists(cpage)) {
  cat("  (no counsel table published yet -- skipped)\n")
} else {
  # The input list is counsel_table.R's own (counsel_archive_paths()), read once
  # the module loads below; a glob here would drift from it.
  arch <- character()
  # Loaded HERE and defensively, not at the top with palette.R. Computing the
  # fingerprint means deparsing the classifier, so the whole module chain
  # (cert_funnel, cert_model, page_style) has to load -- a much larger surface
  # than anything else this script touches. An audit that cannot start reports
  # nothing about the site, so a missing package degrades this one check to a
  # WARN instead of taking the other thirty with it.
  cenv <- tryCatch({ e <- new.env(parent = globalenv())
                     sys.source("R/counsel_table.R", envir = e); e },
                   error = function(err) NULL)
  if (!is.null(cenv)) arch <- cenv$counsel_archive_paths()
  if (file.exists(cstats) && length(arch) && !is.null(cenv)) {
    have <- tryCatch(jsonlite::fromJSON(cstats)$fingerprint, error = function(e) NA)
    want <- tryCatch(cenv$counsel_stats_fingerprint(arch),
                     error = function(e) NA_character_)
    if (is.na(want)) {
      warn("counsel stats fresh", "could not compute the fingerprint")
    } else if (identical(as.character(have), want)) {
      ok("counsel stats fresh",
         sprintf("committed stats match the classifier (%s)", substr(want, 1, 12)))
    } else {
      fail("counsel stats fresh",
           sprintf(paste("data/counsel_stats.json is STALE (committed %s, code",
                         "produces %s) -- every render recomputes it. Refresh:",
                         "Rscript .github/scripts/make_counsel_stats.R"),
                   if (length(have) && !is.na(have)) substr(have, 1, 12) else "none",
                   substr(want, 1, 12)))
    }
  } else if (file.exists(cstats) && is.null(cenv)) {
    warn("counsel stats fresh",
         "R/counsel_table.R would not load here -- freshness unverified")
  }
  if (file.exists(cpage)) {
    ch <- slurp(cpage)
    nrows <- length(gregexpr("<tr><td class='rk'>", ch, fixed = TRUE)[[1]])
    ntab <- length(gregexpr("<table class='ctab'>", ch, fixed = TRUE)[[1]])
    # A stray NA/NaN in a cell is what a division by an empty pool looks like
    # after it has been through format(): the page renders, the number is
    # nonsense. Bounded to cell contents so the word cannot match in prose.
    bad <- length(gregexpr(">(NA|NaN|Inf|-Inf)%?<", ch, perl = TRUE)[[1]][
      gregexpr(">(NA|NaN|Inf|-Inf)%?<", ch, perl = TRUE)[[1]] > 0])
    # Eight boards: five over petitions, three over oral argument. The argument
    # half reads a DIFFERENT file (data-raw/arg_refresh.rds), and the
    # against-expectation board another (data/counsel_expected.json), so either
    # can go missing on its own while the rest stay perfect -- and the page would
    # still render, styled and valid, simply a table or four shorter.
    if (ntab < 8 || nrows < 20) {
      fail("counsel boards populated",
           sprintf("%d table(s), %d ranked row(s) -- expected 8 tables", ntab, nrows))
    } else if (bad) {
      fail("counsel boards populated", sprintf("%d cell(s) render NA/NaN/Inf", bad))
    } else {
      ok("counsel boards populated",
         sprintf("%d tables, %d ranked rows, no NA cells", ntab, nrows))
    }
  }
}

# ---- the amicus page ------------------------------------------------------------
# The counsel table's two checks, for the same two reasons: a committed summary
# can go stale behind the classifier (here the case pages' brief_cover(), which
# the fingerprint digests), and a page can render styled and empty.
cat("\nAmicus page\n")
astats <- "data/amicus_stats.json"
apage <- file.path(site, "counsel/amicus.html")
if (!file.exists(astats) && !file.exists(apage)) {
  cat("  (no amicus page published yet -- skipped)\n")
} else {
  aenv <- tryCatch({ e <- new.env(parent = globalenv())
                     sys.source("R/amicus.R", envir = e); e },
                   error = function(err) NULL)
  if (file.exists(astats) && !is.null(aenv)) {
    have <- tryCatch(jsonlite::fromJSON(astats)$fingerprint, error = function(e) NA)
    want <- tryCatch(aenv$amicus_stats_fingerprint(aenv$amicus_input_paths()),
                     error = function(e) NA_character_)
    if (is.na(want)) {
      warn("amicus stats fresh", "could not compute the fingerprint")
    } else if (identical(as.character(have), want)) {
      ok("amicus stats fresh",
         sprintf("committed stats match the classifier (%s)", substr(want, 1, 12)))
    } else {
      fail("amicus stats fresh",
           sprintf(paste("data/amicus_stats.json is STALE (committed %s, code",
                         "produces %s) -- every render recomputes it. Refresh:",
                         "Rscript .github/scripts/make_amicus_stats.R"),
                   if (length(have) && !is.na(have)) substr(have, 1, 12) else "none",
                   substr(want, 1, 12)))
    }
  } else if (file.exists(astats)) {
    warn("amicus stats fresh", "R/amicus.R would not load here -- freshness unverified")
  }
  if (file.exists(apage)) {
    ah <- slurp(apage)
    nrows <- length(gregexpr("<tr><td class='rk'>", ah, fixed = TRUE)[[1]])
    ntab <- length(gregexpr("<table class='ctab'>", ah, fixed = TRUE)[[1]])
    bad <- length(gregexpr(">(NA|NaN|Inf|-Inf)%?<", ah, perl = TRUE)[[1]][
      gregexpr(">(NA|NaN|Inf|-Inf)%?<", ah, perl = TRUE)[[1]] > 0])
    # Seven boards from the archives alone (volume, by year, front door, merits,
    # allies, opponents, States), nine once data-raw/amici_refresh.rds adds the
    # two counsel boards. Seven is the floor: the refresh is optional.
    if (ntab < 7 || nrows < 20) {
      fail("amicus boards populated",
           sprintf("%d table(s), %d ranked row(s) -- expected at least 7 tables", ntab, nrows))
    } else if (bad) {
      fail("amicus boards populated", sprintf("%d cell(s) render NA/NaN/Inf", bad))
    } else {
      ok("amicus boards populated",
         sprintf("%d tables, %d ranked rows, no NA cells", ntab, nrows))
    }
  }
}

# ---- 10. the prospective forecast log ----------------------------------------
# The log is only worth anything if every entry was written BEFORE the conference
# it forecasts. That is checkable from the file itself -- scored_on must precede
# conf_date -- so it does not depend on trusting the code that wrote it, and it
# would catch a backfill, a re-score of a past conference, or a clock problem.
#
# Absent is fine and expected until the first conferences run after it ships;
# empty is fine during a recess with no conference scheduled.
flog <- file.path(site, "cases/forecasts.json")
if (file.exists(flog)) {
  cat("\nForecast log\n")
  fj <- tryCatch(fromJSON(flog, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(fj)) {
    fail("forecast log parses", "cases/forecasts.json is unreadable")
  } else if (!length(fj)) {
    ok("forecast log", "present, empty (no future conference scored yet)")
  } else {
    sd <- as.Date(vapply(fj, function(e) e$scored_on %||% NA_character_, character(1)))
    cd <- as.Date(vapply(fj, function(e) e$conf_date %||% NA_character_, character(1)))
    late <- which(!is.na(sd) & !is.na(cd) & sd >= cd)
    if (length(late)) {
      fail("forecasts logged in advance",
           sprintf("%d of %d entr(y/ies) scored on or after the conference: %s",
                   length(late), length(fj),
                   paste(utils::head(names(fj)[late], 4), collapse = ", ")))
    } else {
      ok("forecasts logged in advance",
         sprintf("all %d entries scored before their conference (median %d day(s) ahead)",
                 length(fj), as.integer(stats::median(as.numeric(cd - sd), na.rm = TRUE))))
    }
    # The `final` block is rewritten nightly until noon UTC on conference day
    # (R/forecast_log.R, FORECAST_FINAL_CUTOFF_UTC). Its own clock, checked
    # the same way: a final stamped at or after the cutoff was made while or
    # after the Justices met.
    fin <- Filter(function(e) !is.null(e$final), fj)
    if (length(fin)) {
      fat <- as.POSIXct(vapply(fin, function(e) e$final$scored_at %||% NA_character_, character(1)),
                        format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      fcut <- as.POSIXct(paste(vapply(fin, function(e) e$conf_date, character(1)), "12:00:00"), tz = "UTC")
      flate <- which(is.na(fat) | fat >= fcut)
      if (length(flate)) {
        fail("final forecasts made before the conference",
             sprintf("%d of %d final(s) stamped at or after noon UTC on conference day, or unstamped: %s",
                     length(flate), length(fin), paste(utils::head(names(fin)[flate], 4), collapse = ", ")))
      } else {
        ok("final forecasts made before the conference",
           sprintf("%d final(s), all stamped before noon UTC on conference day", length(fin)))
      }
    }
    # Named fp, not p: this is a long script of top-level assignments and a bare
    # `p` is exactly the kind of name that collides with something three hundred
    # lines away.
    fp <- vapply(fj, function(e) e$p_grant_now %||% NA_real_, numeric(1))
    bad_p <- sum(is.na(fp) | fp < 0 | fp > 1)
    nm <- sum(vapply(fj, function(e) !nzchar(e$model_id %||% ""), logical(1)))
    if (bad_p || nm) {
      fail("forecast entries well-formed",
           sprintf("%d bad probabilit(y/ies), %d missing model_id", bad_p, nm))
    } else {
      ok("forecast entries well-formed",
         sprintf("%d entries, %d distinct model_id(s)", length(fj),
                 length(unique(vapply(fj, function(e) e$model_id, character(1))))))
    }
  }
}

# The day model's shadow log (R/cert_daily.R): keyed "<docket>@<as_of>", every
# probability in [0, 1], and no entry dated after the audit. Its worth is that
# it was written before the outcomes; a key that disagrees with its own fields
# or a future date would mean that has slipped.
hlog <- file.path(site, "cases/headline_shadow.json")
if (file.exists(hlog)) {
  cat("\nHeadline shadow log\n")
  hj <- tryCatch(fromJSON(hlog, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(hj)) {
    fail("headline shadow log parses", "cases/headline_shadow.json is unreadable")
  } else {
    hk <- vapply(hj, function(e) paste0(e$dkt %||% "", "@", e$as_of %||% ""), character(1))
    hp <- unlist(lapply(hj, function(e) c(e$head, e$hyb, e$day, e$day_raw)))
    hd <- as.Date(vapply(hj, function(e) e$as_of %||% NA_character_, character(1)))
    bad <- sum(hk != names(hj)) + sum(is.na(hp) | hp < 0 | hp > 1) + sum(is.na(hd) | hd > Sys.Date())
    if (bad) fail("headline shadow entries well-formed",
                  sprintf("%d bad key(s), probabilit(y/ies) or date(s)", bad))
    else ok("headline shadow entries well-formed",
            sprintf("%d entries across %d petitions", length(hj), length(unique(sub("@.*", "", hk)))))
  }
}

# ---- 11. the Forecast Scorecard -----------------------------------------------
# scorecard/scorecard.json is the ledger above joined to the order lists. The
# page computes every score from it in the browser, so its rows are what a
# reader is being shown. Two things would make that dishonest without
# breaking anything visible: a row that was not logged before its conference,
# which the ledger check above catches at the source and this catches in the
# copy the page actually reads; and an outcome on a conference that has not been
# decided, which would mean the outcome window or the status rule has slipped.
scj <- file.path(site, "scorecard", "scorecard.json")
if (file.exists(scj)) {
  cat("\nForecast Scorecard\n")
  sc <- tryCatch(fromJSON(scj, simplifyVector = TRUE), error = function(e) NULL)
  if (is.null(sc) || is.null(sc$cases) || !NROW(sc$cases)) {
    fail("scorecard parses", "scorecard/scorecard.json is unreadable or has no rows")
  } else {
    scc <- sc$cases
    late <- which(as.Date(scc$scored_on) >= as.Date(scc$conf))
    st <- setNames(sc$conferences$status, sc$conferences$date)
    early <- which(!is.na(scc$outcome) & st[scc$conf] != "decided")
    if (length(late) || length(early)) {
      fail("scorecard rows honest",
           sprintf("%d row(s) logged on/after their conference, %d outcome(s) on an undecided conference",
                   length(late), length(early)))
    } else {
      ok("scorecard rows honest",
         sprintf("%d rows, %d conference(s) scored, all logged in advance",
                 nrow(scc), sum(st == "decided")))
    }
    if (is.data.frame(sc$filing) && nrow(sc$filing)) {
      scf <- sc$filing
      dec_f <- !is.na(scf$decided) & nzchar(scf$decided)
      late_f <- which(dec_f & as.Date(scf$decided) <= as.Date(scf$scored_on))
      if (length(late_f)) {
        fail("scorecard filing rows honest",
             sprintf("%d at-filing row(s) logged on/after their disposition", length(late_f)))
      } else {
        ok("scorecard filing rows honest",
           sprintf("%d pre-distribution rows (%d resolved), all logged before disposition",
                   nrow(scf), sum(dec_f)))
      }
    }
    if (!file.exists(file.path(site, "scorecard", "scorecard.js")))
      fail("scorecard page", "scorecard/scorecard.js is missing; the page draws nothing without it")
  }
}

# ---- freshness ---------------------------------------------------------------
# When did the site last publish?
#
# This is the one failure nothing else here can see, because it is not a broken
# invariant -- it is a site where every invariant still holds and nothing has
# moved. Two ways to get there, both of which report success the whole time:
#
#   * A throttle-degraded fetch. build_dashboards.R deliberately quits with
#     status 0 rather than publish a half-fetched day, which is the right call
#     and is invisible: a green check on every run and a site that stops
#     updating. Five such runs happened in four days in July 2026.
#   * The crons being switched off. GitHub disables scheduled workflows after 60
#     days without repo activity, and a workflow that never runs fails nothing
#     and emails nobody.
#
# The signal is the gh-pages HEAD commit date, because that IS the publish. File
# mtimes cannot be used: a fresh checkout stamps them with the checkout time.
#
# 36 hours is measured, not guessed. Over the 40 commits to 2026-08-19 the gaps
# ran median 3.6h and worst 19.1h, so the threshold sits at ~1.9x the worst
# healthy gap -- comfortably clear of a quiet weekend, and still inside two days
# of a genuine freeze. FAIL rather than WARN on purpose: a WARN exits 0, and a
# check that emails nobody is exactly the gap this was added to close.
local({
  age_h <- tryCatch({
    d <- suppressWarnings(system2("git", c("-C", site, "log", "-1", "--format=%ct"),
                                  stdout = TRUE, stderr = FALSE))
    # NOT return(NA_real_) here. return() inside a tryCatch expression returns
    # from the ENCLOSING function -- local() -- not from the tryCatch, so the
    # early exit skipped the whole check and this reported nothing at all on a
    # non-git SITE_DIR. A check that silently does nothing is the failure this
    # file exists to prevent, so it is an if/else that yields a value instead.
    if (length(d) != 1 || !nzchar(d[1])) NA_real_ else
      as.numeric(difftime(Sys.time(), as.POSIXct(as.numeric(d[1]), origin = "1970-01-01",
                                                 tz = "UTC"), units = "hours"))
  }, error = function(e) NA_real_)

  if (is.na(age_h)) {
    # Not a git checkout -- a local run against a plain directory. Say so rather
    # than passing quietly, which would let the check rot unnoticed in CI too.
    warn("site freshness", "no git metadata in SITE_DIR; cannot read publish time")
  } else if (age_h > 36) {
    fail("site freshness",
         sprintf("last publish %.1f h ago (>36h) -- the site has stopped updating while runs report success", age_h))
  } else {
    ok("site freshness", sprintf("last publish %.1f h ago", age_h))
  }
})

# ---- the decisions below ------------------------------------------------------
# .github/scripts/decision_below.py writes cases/below.json (its cache) and
# cases/below/ (what a case page loads through /below.js). A file must sit where
# the page will look for it, and the two must agree. docs/decision-below.md.
cat("\nDecisions below\n")
local({
  cp <- file.path(cases_dir, "below.json")
  if (!file.exists(cp)) {
    # Before the first decision-below.yml run, and on a partial site.
    warn("decisions below", "cases/below.json not built -- no case page links to the decision under review")
    return(invisible())
  }
  cache <- tryCatch(fromJSON(cp, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(cache)) { fail("decisions below", "cases/below.json is unreadable"); return(invisible()) }
  if (!file.exists(file.path(site, "below.js")))
    fail("below.js", "missing at the site root -- no case page can show its link")
  hits <- names(cache)[vapply(cache, function(e) !is.null(e$id), logical(1))]
  bad <- character(); served <- character()
  for (f in list.files(file.path(cases_dir, "below"), pattern = "\\.json$")) {
    j <- tryCatch(fromJSON(file.path(cases_dir, "below", f), simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(j)) { bad <- c(bad, paste(f, "unreadable")); next }
    want <- paste0(substr(names(j), 1, 2), "-", as.integer(sub("^\\d{2}-", "", names(j))) %/% 100L, ".json")
    if (any(want != f)) bad <- c(bad, paste(f, "holds a docket from another bucket"))
    served <- c(served, names(j))
  }
  if (!setequal(served, hits))
    bad <- c(bad, sprintf("the cache has %d match(es), cases/below/ serves %d", length(hits), length(served)))
  if (length(bad)) fail("decisions below", paste(utils::head(bad, 3), collapse = "; "))
  else ok("decisions below", sprintf("%s of %s petitions looked up link to the decision under review",
                                     format(length(hits), big.mark = ","), format(length(cache), big.mark = ",")))
})

# ---- questions presented: the search index and "similar questions" -----------
# R/qp_index.R writes /questions/ and /qp.js; docs/qp-search.md. Every result
# and every neighbour is a link to a case page, so the invariant is the one the
# case index already has -- nothing listed may be a 404 -- plus the pieces
# agreeing with each other, since a reader loads them separately.
cat("\nQuestions presented\n")
local({
  qd <- file.path(site, "questions")
  page <- file.path(qd, "index.html"); mp <- file.path(qd, "meta.json")
  if (!file.exists(page) && !file.exists(mp)) {
    # Before the first daily after the feature merged, and on a partial site.
    warn("questions index", "questions/ not built -- no Question Presented search on this site")
    return(invisible())
  }
  meta <- tryCatch(fromJSON(mp, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(meta) || !length(meta$terms)) {
    fail("questions index", "questions/meta.json missing or unreadable -- the search page cannot load a single Term")
    return(invisible())
  }
  if (!file.exists(page)) fail("questions page", "questions/index.html missing")
  else if (!grepl("/qp.js", slurp(page), fixed = TRUE)) fail("questions page", "does not load /qp.js")
  else ok("questions page", "present and loads /qp.js")
  if (!file.exists(file.path(site, "qp.js")))
    fail("qp.js", "missing at the site root -- the search and every case page's Similar questions are dead")

  rd <- function(...) tryCatch(fromJSON(file.path(qd, ...), simplifyVector = FALSE), error = function(e) NULL)
  first <- function(rows) vapply(rows, function(r) as.character(r[[1]]), character(1))
  indexed <- character(); bad <- character()
  for (t in meta$terms) {
    tt <- sprintf("%02d", as.integer(t$t))
    rows <- rd("text", paste0(tt, ".json"))
    if (is.null(rows)) { bad <- c(bad, paste0("text/", tt, ".json unreadable")); next }
    if (length(rows) != as.integer(t$n))
      bad <- c(bad, sprintf("text/%s.json holds %d, meta says %d", tt, length(rows), as.integer(t$n)))
    indexed <- c(indexed, first(rows))
  }
  if (length(bad)) fail("questions shards", paste(utils::head(bad, 3), collapse = "; "))
  else ok("questions shards", sprintf("%s questions in %d Term file(s), as meta.json counts them",
                                      format(length(indexed), big.mark = ","), length(meta$terms)))
  ghost <- setdiff(indexed, sub("\\.html$", "", docket_files))
  if (length(ghost))
    fail("questions resolve", sprintf("%d indexed question(s) have no case page -- a result would 404, e.g. %s",
                                      length(ghost), paste(utils::head(ghost, 5), collapse = ", ")))
  else ok("questions resolve", "every indexed question has a case page")

  # Neighbours: each one must itself be indexed (so it has a page and a row to
  # show), and a near/ file must sit where a case page will look for it.
  stray <- character(); n_like <- 0L
  for (t in meta$terms) {
    l <- rd("like", sprintf("%02d.json", as.integer(t$t)))
    if (is.null(l)) { stray <- c(stray, sprintf("like/%02d.json unreadable", as.integer(t$t))); next }
    n_like <- n_like + length(l)
    nb <- unique(unlist(lapply(l, first)))
    stray <- c(stray, setdiff(c(names(l), nb), indexed))
  }
  bucket <- if (is.null(meta$bucket)) 100L else as.integer(meta$bucket)
  near_files <- list.files(file.path(qd, "near"), pattern = "\\.json$")
  n_near <- 0L
  for (f in near_files) {
    j <- rd("near", f)
    if (is.null(j)) { stray <- c(stray, paste0("near/", f, " unreadable")); next }
    n_near <- n_near + length(j)
    want <- paste0(substr(names(j), 1, 2), "-", as.integer(sub("^\\d{2}-", "", names(j))) %/% bucket, ".json")
    if (any(want != f)) stray <- c(stray, paste0("near/", f, " holds a docket from another bucket"))
    stray <- c(stray, setdiff(c(names(j), unlist(lapply(j, function(e) first(e$top)))), indexed))
  }
  if (length(stray))
    fail("similar questions", sprintf("%d problem(s), e.g. %s", length(stray),
                                      paste(utils::head(unique(stray), 4), collapse = "; ")))
  else if (n_like != n_near)
    fail("similar questions", sprintf("like/ lists %d petitions with neighbours, near/ %d -- a case page and the search page would disagree", n_like, n_near))
  else ok("similar questions", sprintf("%s petitions have neighbours; every neighbour is indexed; %d near/ file(s) in place",
                                       format(n_near, big.mark = ","), length(near_files)))
})

# ---- opinions: the reader pages and their downloads ----------------------------
# R/opinion_page.R; docs/opinions.md. Each opinion is four files that link to
# each other, built in one step, so the check is that the index lists nothing
# that is missing a piece -- and that no page went out empty. (Not "short": a
# dismissal as improvidently granted is one sentence.)
cat("\nOpinions\n")
local({
  od <- file.path(site, "opinions")
  ip <- file.path(od, "index.json")
  if (!file.exists(ip)) {
    warn("opinions index", "opinions/ not built -- no opinion pages on this site")
    return(invisible())
  }
  idx <- tryCatch(fromJSON(ip, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(idx)) { fail("opinions index", "opinions/index.json unreadable"); return(invisible()) }
  lead <- idx[vapply(idx, function(e) isTRUE(e$lead), logical(1))]
  if (!length(lead)) { warn("opinions index", "opinions/index.json lists no opinion"); return(invisible()) }
  miss <- character(); thin <- character()
  for (d in names(lead)) {
    stem <- file.path(site, sub("^/", "", sub("\\.html$", "", lead[[d]]$href)))
    for (ext in c("html", "md", "epub", "json")) if (!file.exists(paste0(stem, ".", ext))) miss <- c(miss, paste0(d, ".", ext))
    if (is.null(lead[[d]]$words) || lead[[d]]$words < 5) thin <- c(thin, d)
  }
  ghosts <- setdiff(vapply(idx, function(e) e$href, character(1)), vapply(lead, function(e) e$href, character(1)))
  if (length(miss)) fail("opinion files", sprintf("%d missing, e.g. %s", length(miss), paste(utils::head(miss, 5), collapse = ", ")))
  else if (length(ghosts)) fail("opinion files", sprintf("%d companion docket(s) point at a page that is not in the index", length(ghosts)))
  else ok("opinion files", sprintf("%d opinions, each with its page, Markdown, EPUB and JSON", length(lead)))
  if (length(thin)) fail("opinion text", sprintf("%d page(s) with no text -- the PDF was not read, e.g. %s", length(thin), paste(utils::head(thin, 5), collapse = ", ")))
  else ok("opinion text", "every opinion has text")
  # A file in a Term's folder that no index entry names: a second, unlinked
  # copy of an opinion (prune_opinion_files() removes them at each build).
  have <- list.files(od, pattern = "[.](html|md|epub|json)$", recursive = TRUE)
  have <- have[grepl("^[0-9]{4}/[^/]+$", have)]
  named <- sub("^/[^/]+/", "", sub("[.]html$", "", vapply(lead, function(e) e$href, character(1))))
  stray <- have[!sub("[.](html|md|epub|json)$", "", have) %in% named]
  if (length(stray)) warn("opinion orphans", sprintf("%d file(s) under opinions/ that the index does not name, e.g. %s",
                                                    length(stray), paste(utils::head(stray, 4), collapse = ", ")))
  else ok("opinion orphans", "every file under a Term belongs to an indexed opinion")
  loose <- names(lead)[vapply(lead, function(e) isTRUE(e$unmatched > 0), logical(1))]
  if (length(loose)) warn("opinion footnotes", sprintf("%d opinion(s) have a note reference without its note, or the reverse: %s",
                                                      length(loose), paste(utils::head(loose, 8), collapse = ", ")))
  else ok("opinion footnotes", "every reference has its note")
  if (!file.exists(file.path(od, "index.html"))) fail("opinions page", "opinions/index.html missing")
  # The authors' portraits are the Justices section's files: a page that names
  # one that is not published shows an empty circle.
  pts <- unique(unlist(lapply(names(lead), function(d) {
    f <- file.path(site, sub("^/", "", lead[[d]]$href))
    if (!file.exists(f)) return(character())
    x <- slurp(f)
    regmatches(x, gregexpr("/justices/portraits/[a-z]+[.]jpg", x))[[1]]
  })))
  gone <- pts[!file.exists(file.path(site, sub("^/", "", pts)))]
  if (length(gone)) fail("opinion portraits", sprintf("%d portrait(s) the opinion pages show are not published: %s", length(gone), paste(gone, collapse = ", ")))
  else if (!length(pts)) warn("opinion portraits", "no opinion page shows an author's portrait")
  else ok("opinion portraits", sprintf("%d portrait(s) in use, each published", length(pts)))
  # The OPDS catalogue (write_opinion_opds()): an e-reader follows these links
  # unattended, so every download it offers must exist and every feed it
  # names must be there.
  root <- file.path(od, "opds.xml")
  if (!file.exists(root)) { fail("opinions OPDS", "opinions/opds.xml missing -- e-reader subscriptions are dead"); return(invisible()) }
  feeds <- c(root, list.files(file.path(od, "opds"), pattern = "\\.xml$", full.names = TRUE))
  hrefs <- unlist(lapply(feeds, function(f) {
    x <- slurp(f)
    regmatches(x, gregexpr("href=\"https://supremecourt\\.report/[^\"]+\"", x))[[1]]
  }))
  paths <- unique(sub("\"$", "", sub("^href=\"https://supremecourt\\.report/", "", hrefs)))
  paths <- paths[nzchar(paths)]
  dead <- paths[!file.exists(file.path(site, paths))]
  n_epub <- sum(grepl("\\.epub$", paths))
  if (length(dead)) fail("opinions OPDS", sprintf("%d link(s) in the catalogue resolve to nothing, e.g. %s",
                                                  length(dead), paste(utils::head(dead, 4), collapse = ", ")))
  else if (n_epub < length(lead)) fail("opinions OPDS", sprintf("the catalogue offers %d EPUB(s) but the index lists %d opinions", n_epub, length(lead)))
  else ok("opinions OPDS", sprintf("%d feed(s), %d EPUBs, every link resolves", length(feeds), n_epub))
})

# ---- verdict -----------------------------------------------------------------
lv <- vapply(results, function(r) r$level, character(1))
cat(sprintf("\n%d checks: %d ok, %d WARN, %d FAIL\n",
            length(lv), sum(lv == "ok"), sum(lv == "WARN"), sum(lv == "FAIL")))
if (any(lv == "FAIL")) {
  cat("\nFAILED:\n")
  for (r in results[lv == "FAIL"]) cat("  -", r$check, "--", r$detail, "\n")
  quit(status = 1)
}
cat("No broken invariants.\n")
