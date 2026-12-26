# cert_model.R -----------------------------------------------------------------
# A calibrated model of the probability that a paid petition for certiorari is
# GRANTED plenary review. Phase 0 assembles a labeled corpus and computes
# leakage-safe features; Phase 1 fits an interpretable logistic model, evaluates
# it out-of-time, calibrates it, and explains each prediction as a set of cues.
#
# Design decisions (see the feature-notes README for the rationale):
#   * Target      : outcome == "granted" (plenary merits grant). Every other
#                   resolved petition -- denied, GVR'd, dismissed under Rule
#                   46 -- is a negative; only a still-pending petition is left
#                   out (see set_target() for why excluding GVRs and dismissals
#                   was wrong). At inference it scores any petition.
#   * Segment     : PAID petitions only. IFP grant rates are ~0.1%, a different
#                   regime; pooling lets the easy IFP negatives wash out the
#                   paid signal. IFP is modeled separately (or not surfaced).
#   * Leakage     : every process feature (relists, cert-stage amicus, CVSG,
#                   response events) is snapshotted STRICTLY BEFORE the decision
#                   date. This is essential: merits-stage amicus briefs are
#                   filed AFTER a grant, so counting them over the whole docket
#                   would let the model "learn" that grants cause amicus briefs.
#   * Two tiers   : the BASELINE model (daily dashboards) uses only structural
#                   features known at the petition stage; the ENHANCED model
#                   (conference reports, Phase 2) adds the process features.
#
# Labels and the relist/amicus/CFR machinery come from classify_petitions() in
# cert_funnel.R, which must be sourced before this file is used.

suppressPackageStartupMessages({
  library(tidyverse)
})

# The SG-recommendation layer (score_conference(), load_cert_models()). Sourced
# here rather than assumed: every entry point that relied on transitive sourcing
# in this repo has eventually lost a feature to it silently.
if (!exists("find_sg_brief")) local({
  f <- if (file.exists("R/sg_views.R")) "R/sg_views.R" else "sg_views.R"
  if (file.exists(f)) sys.source(f, envir = globalenv())
})

# ---- A. party / entity typing -------------------------------------------------

# The petitioner and respondent captions carry most of the entity signal. We
# split the caption on " v. " and classify each side into a coarse type; raw
# party names are far too high-cardinality to use directly.
US_FED_RX <- str_c(
  "\\bUnited States\\b",
  # NOTE: the bare "Secretary|Commissioner|Administrator|..." alternative that
  # used to live here has moved to BARE_FED_TITLE_RX, which classify_entity()
  # applies only AFTER the state patterns. Tested first, it typed state officers
  # and private estate administrators as the federal government.
  "|\\bAttorney General of the United States\\b",
  "|\\b(National Labor Relations Board|NLRB|Securities and Exchange Commission|SEC",
  "|Environmental Protection Agency|EPA|Federal (Trade|Communications|Energy|Election|Maritime|Deposit) ",
  "|FTC|FCC|FDIC|Internal Revenue Service|Commissioner of Internal Revenue",
  "|Food and Drug Administration|Immigration and Naturalization|Citizenship and Immigration",
  "|Federal Bureau|Department of (Justice|Labor|State|Defense|Homeland Security|Health",
  "|Education|Agriculture|Commerce|Treasury|the Interior|Transportation|Veterans|Energy|Housing))\\b"
)
STATE_RX <- str_c(
  "\\b(State|Commonwealth) of [A-Z]",
  "|\\bPeople of the State\\b",
  "|^(State|Commonwealth|People) (of|ex rel)\\b",
  "|^(City|County|Town|Village|Borough|Township|Parish|Board of Education) of\\b",
  "|\\bGovernor of\\b|\\bAttorney General of [A-Z]",
  "|\\bDepartment of Corrections\\b|\\bWarden\\b|\\bSheriff\\b",
  "|\\b(School District|Board of Education|Housing Authority|Transit Authority)\\b"
)
BUSINESS_RX <- str_c(
  "\\b(Inc|L\\.?L\\.?C|Corp|Corporation|Co|Company|Ltd|L\\.?P|LLP|N\\.A|PLLC",
  "|Bank|Bancorp|Group|Holdings|Industries|Systems|Technologies|Pharmaceuticals",
  "|Laboratories|Airlines|Insurance|Mutual|Partners|Associates|Enterprises",
  "|Motors|Financial|Capital|Services|Communications|Networks|Solutions)\\b\\.?"
)

# A caption side that is nothing but a State's name ("Texas", "New York") -- the
# single largest source of mistyping. 901 paid petitions had a respondent that is
# a bare state name and were typed `individual`.
STATE_NAMES <- c("Alabama","Alaska","Arizona","Arkansas","California","Colorado",
  "Connecticut","Delaware","Florida","Georgia","Hawaii","Idaho","Illinois",
  "Indiana","Iowa","Kansas","Kentucky","Louisiana","Maine","Maryland",
  "Massachusetts","Michigan","Minnesota","Mississippi","Missouri","Montana",
  "Nebraska","Nevada","New Hampshire","New Jersey","New Mexico","New York",
  "North Carolina","North Dakota","Ohio","Oklahoma","Oregon","Pennsylvania",
  "Rhode Island","South Carolina","South Dakota","Tennessee","Texas","Utah",
  "Vermont","Virginia","Washington","West Virginia","Wisconsin","Wyoming",
  "District of Columbia","Puerto Rico","Guam")
BARE_STATE_RX <- str_c("^(", str_c(STATE_NAMES, collapse = "|"), ")$")

# A state officer or agency: an office title carrying a State's name, either way
# round ("Arkansas Secretary of State", "Connecticut Commissioner of Revenue
# Services", "Tennessee Commissioner of Transportation", "Attorney General of
# Texas"). Without this the bare-title branch below claims them for the federal
# government, which is a +2.89 log-odds error on the petitioner side.
.states_alt <- str_c(STATE_NAMES, collapse = "|")
.offices <- str_c("Secretary|Commissioner|Attorney General|Administrator|Director",
                  "|Treasurer|Auditor|Comptroller|Superintendent|Board|Department",
                  "|Division|Bureau|Agency|Authority|Council|Commission")
STATE_OFFICER_RX <- str_c(
  "\\b(", .states_alt, ")\\b[^,]{0,40}\\b(", .offices, ")\\b",
  "|\\b(", .offices, ")\\b[^,]{0,30} of (the )?\\b(", .states_alt, ")\\b")

# Federal office titles that are NOT self-identifying: "Attorney General",
# "Secretary", "Commissioner" name state officers as often as federal ones
# ("Arkansas Secretary of State", "Connecticut Commissioner of Revenue
# Services"). They are therefore tested AFTER the state patterns, not before --
# the old single-pass order sent 126 of the 412 sides it typed on a bare title
# to the wrong government (30.6%), including 48 private estate administrators.
BARE_FED_TITLE_RX <- str_c(
  "\\b(Attorney General|Secretary|Commissioner|Administrator|Comptroller",
  "|Postmaster General|Director|Acting Secretary|Acting Attorney General)\\b")
# ...and these are never a government office at all.
NOT_AN_OFFICER_RX <- str_c(
  "(?i)\\bAdministrat(or|rix) (of|for) the Estate\\b|(?i)\\bAdministrator Ad Litem\\b",
  "|(?i)\\bPersonal Representative\\b|(?i)\\bSpecial Administrator\\b")

classify_entity <- function(name) {
  name <- name %||% ""
  name[is.na(name)] <- ""
  nm <- str_squish(name)
  # Order is load-bearing. Unambiguous federal first ("United States", named
  # agencies); then state/local, which claims the ambiguous titles when they
  # carry a state marker; then bare federal titles; then business; then people.
  dplyr::case_when(
    str_detect(nm, US_FED_RX)                          ~ "us_fed",
    str_detect(nm, STATE_RX) | str_detect(nm, BARE_STATE_RX) |
      str_detect(nm, STATE_OFFICER_RX)                 ~ "state_local",
    str_detect(nm, NOT_AN_OFFICER_RX)                  ~ "individual",
    str_detect(nm, BARE_FED_TITLE_RX)                  ~ "us_fed",
    str_detect(nm, BUSINESS_RX)                        ~ "business",
    nzchar(nm)                                         ~ "individual",
    TRUE                                               ~ "other"
  )
}

# petitioner / respondent name strings from a caption ("A, B v. C").
caption_sides <- function(caption) {
  caption <- caption %||% ""
  parts <- str_split_fixed(caption, "\\s+v\\.?\\s+", 2)
  list(pet = str_squish(parts[, 1]), resp = str_squish(parts[, 2]))
}

# ---- B. court below -----------------------------------------------------------

CIRCUIT_WORDS <- c(First="CA1", Second="CA2", Third="CA3", Fourth="CA4",
                   Fifth="CA5", Sixth="CA6", Seventh="CA7", Eighth="CA8",
                   Ninth="CA9", Tenth="CA10", Eleventh="CA11")

# Bucket the LowerCourt string into a modest set of levels: the 13 federal
# courts of appeals, a pooled STATE bucket, other federal courts, and OTHER.
# `caption` is required, not optional: it is the only thing that separates a
# 28 U.S.C. 1253 direct appeal from a three-judge district court (captioned
# "Appellants") from a true petition for certiorari before judgment (captioned
# "Petitioners"). Defaulting it would make the split depend on the call site,
# which is precisely the train/serve asymmetry that killed elite_counsel.
# The courts whose label was corrected on 2026-12-26 (see the notes inside
# court_bucket()). The page key reads this, so exactly those pages re-render.
COURT_RELABELLED_RX <- str_c(
  "^District of Columbia Court of Appeals$|^Arizona Court of Appeals$|^Appeals Court of Massachusetts",
  "|^Court of Civil Appeals of |^Court of Appeal of Louisiana, |^(9th )?Circuit Court of ")

court_bucket <- function(lower, caption) {
  lower <- lower %||% ""
  lower[is.na(lower)] <- ""
  out <- rep("OTHER", length(lower))
  for (w in names(CIRCUIT_WORDS)) {
    # Louisiana numbers its own appeals courts by circuit: "Court of Appeal of
    # Louisiana, Fifth Circuit" was read as the federal Fifth (until 2026-12-26).
    hit <- str_detect(lower, str_c("\\b", w, " Circuit\\b")) & !str_detect(lower, "Court of Appeals? of (?!the\\b)")
    out[hit] <- CIRCUIT_WORDS[[w]]
  }
  out[str_detect(lower, "District of Columbia Circuit")] <- "CADC"
  out[str_detect(lower, "Federal Circuit")]              <- "CAFED"
  # state courts: "Supreme Court of X", "Court of Appeals of X", "X Court of
  # Appeal(s)", "Superior Court", "Court of Criminal Appeals", etc. Anything not
  # a federal court of appeals but clearly a state tribunal.
  is_state <- str_detect(lower, str_c(
    "Supreme (Court|Judicial Court) of |Court of Appeals? of |Court of Criminal Appeals",
    "|Superior Court|Appellate (Court|Division)|Supreme Court, Appellate",
    "|Court of Special Appeals|Commonwealth Court|District Court of Appeal",
    # These four fell through to OTHER, the "no court below" level, until
    # 2026-12-26: Massachusetts; Alabama and Oklahoma; courts named state-first,
    # chiefly the District of Columbia Court of Appeals (a state's highest court
    # for certiorari, 28 U.S.C. 1257(b)); and state trial courts.
    "|Appeals Court of |Court of Civil Appeals",
    "|^(?!United States).*\\bCourt of Appeals?$|Circuit Court of (?!Appeals?\\b)"))
  out[out == "OTHER" & is_state] <- "STATE"
  # De-pooled from the old single FED_OTHER level, which pooled three populations
  # that behave nothing alike. A split refit: CAAF +0.97 (SE 0.79 -- statistically
  # indistinguishable from a state court) against US district courts +6.57, whose
  # rows are cert-before-judgment cases the Court takes at extraordinary rates.
  # Pooled, they shared a +3.22 coefficient -- the largest court term in the model
  # -- so every military-justice petition published ~9.6% where ~1.6-2.2% is honest.
  out[out == "OTHER" & str_detect(lower, "Court of Appeals for the Armed Forces")] <- "CAAF"
  # Anchored to the federal name on purpose: a bare "District Court" test routed
  # state trial courts ("District Court of Colorado, Denver County", "38th
  # Judicial District Court of Louisiana, Cameron Parish") into the federal
  # bucket and handed them the direct-appeal coefficient.
  #
  # AND captioned as an appeal. The old rule took every federal-district-court
  # row, and the comment above it asserted those rows "are cert-before-judgment
  # cases the Court takes at extraordinary rates". The corpus says the opposite:
  # of 33 labelled USDC rows, 31 are "Appellants" -- 28 U.S.C. 1253 direct
  # appeals from three-judge district courts, granted 12/31 (38.7%) -- and the
  # only 2 true cert-before-judgment petitions were BOTH DENIED. So the +6.57
  # coefficient was never about certiorari before judgment at all. It measures
  # mandatory appellate jurisdiction: on a 1253 appeal the Court must dispose of
  # the case, and noting probable jurisdiction is the ordinary outcome.
  #
  # Pooling them handed a genuine cert-before-judgment petition a 38.7% signal
  # it has no claim to. Two observations cannot support a level of their own
  # (0 grants in 2 is perfect separation, which fit_cert_model() correctly
  # refuses to fit), so a CBJ petition now simply falls through to OTHER -- a
  # 0-grants-in-1,653 cell, which is the honest reading of 0-for-2 rather than
  # an invented estimate. Revisit if the corpus ever accumulates enough of them.
  is_direct_appeal <- str_detect(caption %||% "", "\\bAppellants?\\b")
  out[out == "OTHER" & is_direct_appeal &
      str_detect(lower, "(?i)\\b(United States|U\\.? ?S\\.?) District Court")] <- "USDC_APPEAL"
  out[out == "OTHER" & str_detect(lower, "Court of Federal Claims|Tax Court|Court of International Trade")] <- "FED_SPEC"
  # Whatever still looks like a county/parish trial court is a state court.
  out[out == "OTHER" & str_detect(lower, "(?i)\\b(County|Parish)\\b")] <- "STATE"
  # Anything left is genuinely OTHER -- overwhelmingly "In re __" original writs
  # with no court below. That level is now kept (not lumped into STATE); see
  # model_frame().
  out
}

# ---- C. counsel (elite Supreme Court bar) -------------------------------------

# A curated set of firms and named advocates with well-above-baseline cert
# success. Matched against the petitioner's counsel-of-record firm and attorney
# name. Not exhaustive; extend as the data warrants.
# Firms with well-above-baseline cert success. NOT CURRENTLY REACHED: the term
# archives carry no firm column, so petitioner_counsel() returns an attorney
# name only, and matching firms at serve time but never in training is precisely
# the train/serve asymmetry that killed this feature once already. Kept for the
# day the archives are re-fetched with the live parties schema.
ELITE_FIRM_RX <- str_c(
  "Clement & Murphy|Gibson,? Dunn|Jones Day|Williams & Connolly|Mayer Brown",
  "|Hogan Lovells|Kirkland & Ellis|Latham & Watkins|Sidley Austin|Munger,? Tolles",
  "|WilmerHale|Wilmer Cutler|O'Melveny|Arnold & Porter|MoloLamken|Paul,? Weiss",
  "|Sullivan & Cromwell|Cravath|Covington|Susman Godfrey|Orrick|Morrison & Foerster",
  "|Vinson & Elkins|King & Spalding|Quinn Emanuel|Skadden|Dechert|Gupta Wessler",
  "|Consovoy|Cooper & Kirk|Boies Schiller|Bancroft")

# Named advocates, who move between firms. Common surnames MUST carry a given
# name: matching bare "Goldstein|Clement|Phillips|Fisher|Gupta" collided with
# unrelated counsel on 34 of 346 archive hits (9.8%), none of which won a grant
# -- e.g. a Philadelphia criminal-defense "Zak Taylor Goldstein" scoring as Tom
# Goldstein. Distinctive surnames stay bare.
ELITE_ADVOCATE_RX <- str_c(
  "\\b(Thomas C\\.?|Tom) Goldstein\\b",
  "|\\bPaul (D\\.? )?Clement\\b",
  "|\\bCarter (G\\.? )?Phillips\\b",
  "|\\b(Jeffrey L\\.?|Jeffrey|Thomas M\\.?|Thomas) Fisher\\b",
  "|\\bDeepak Gupta\\b",
  "|\\bKatyal\\b|\\bWaxman\\b|\\bShanmugam\\b|\\bGornstein\\b|\\bDreeben\\b")

ELITE_COUNSEL_RX <- ELITE_ADVOCATE_RX

# Pull the petitioner's counsel-of-record firm + attorney from the parties
# tibble (may be empty). Returns "" when unknown.
# Petitioner's counsel-of-record NAME. Two parties shapes exist in this pipeline
# and both must work:
#   live JSON (build_party_side, scotus_dash_new.R): type, names, attys, firm,
#       counsel_of_record  -- one row per attorney, CoR flagged by a logical
#   archives (data-raw/ot_*.rds):  party, names, attys  -- one row per side, no
#       firm, and the CoR marker is embedded in the attorney string:
#       "Lauren M. Burke    Counsel of Record, Second Attorney"
# Reading only the live shape returned "" for all 48,985 archive dockets, which
# made elite_counsel constant FALSE across the whole training corpus, aliased its
# coefficient to NA, and silently zeroed the feature at serve time.
#
# Deliberately NAME-ONLY, not firm + name. The archives carry no firm column, so
# a firm-matching cue could fire at serve time on a pattern the model had never
# seen in training -- exactly the train/serve asymmetry that caused the original
# bug. Firm matching can return once the archives carry firms.
# The petitioner's row(s), the counsel-of-record name, and the party's own name,
# resolved from either parties shape. Shared by petitioner_counsel() and
# petitioner_pro_se() so the two can never disagree about which row is which.
petitioner_side <- function(parties) {
  none <- list(counsel = "", party = "")
  if (!is.data.frame(parties) || nrow(parties) == 0) return(none)
  role <- if ("type" %in% names(parties)) parties$type
          else if ("party" %in% names(parties)) parties$party else NULL
  if (is.null(role)) return(none)
  role <- as.character(role); role[is.na(role)] <- ""
  p <- parties[str_detect(role, regex("petition|appellant|applicant",
                                      ignore_case = TRUE)), , drop = FALSE]
  if (nrow(p) == 0 || !("attys" %in% names(p))) return(none)
  atts <- vapply(seq_len(nrow(p)), function(k) {
    a <- p$attys[[k]]
    if (is.null(a) || length(a) == 0) "" else
      paste(unlist(a, use.names = FALSE), collapse = ", ")
  }, character(1))
  atts[is.na(atts)] <- ""
  i <- if ("counsel_of_record" %in% names(p)) which(p$counsel_of_record %in% TRUE)
       else which(str_detect(atts, regex("counsel of record", ignore_case = TRUE)))
  i <- if (length(i)) i[[1]] else 1L
  pn <- if ("names" %in% names(p)) {
    v <- p$names[[i]]
    if (is.null(v) || length(v) == 0) "" else paste(unlist(v, use.names = FALSE), collapse = ", ")
  } else ""
  list(counsel = str_squish(str_remove(atts[i],
         regex("\\s*Counsel of Record.*$", ignore_case = TRUE))),
       party = str_squish(pn %||% ""))
}

# Self-represented petitioner: the counsel of record is (essentially) the party.
# Mirrors is_pro_se() in scotus_dash_new.R, reimplemented here because the term
# archives carry no `pro_se` column and cert_model.R does not source the fetcher.
# 0 grants in 3,068 paid pro se petitions across all eight terms, so the fitted
# effect needs the Firth penalty to stay finite.
.name_tokens <- function(x) {
  t <- str_split(str_squish(str_replace_all(str_to_lower(x %||% ""), "[^a-z ]", " ")), " ")[[1]]
  t[nchar(t) > 1]
}
petitioner_pro_se <- function(parties) {
  s <- petitioner_side(parties)
  pn <- .name_tokens(s$party); at <- .name_tokens(s$counsel)
  if (length(pn) == 0 || length(at) == 0) return(FALSE)
  all(pn %in% at) || all(at %in% pn)
}

petitioner_counsel <- function(parties) {
  petitioner_side(parties)$counsel
}

# ---- C2. counsel track record -------------------------------------------------

# A matching key for an advocate: first and last name tokens only. Middle names
# and initials are inconsistent across dockets for the same person ("Neal K.
# Katyal" and "Neal Kumar Katyal" both appear in the archives), and a full-string
# key would treat them as two advocates.
# Generational and honorific suffixes, which are NOT surnames. Taking the last
# token blindly made "Robert L. Sirianni Jr." key as "robert jr" -- and so did
# "Robert Douglas Kreb Jr.", and every other Robert with a suffix. That single key
# pooled 69 petitions across 30 different lower courts with 0 grants, and
# counsel_tier() therefore read every one of those advocates as a 69-filing
# veteran who had never won. 178 keys were built this way (86 jr, 54 iii, 24 ii,
# 14 iv), covering 6.7% of named petitions in OT22.
#
# The list is what the corpus actually contains, not a guess: jr 3.35% of counsel
# strings, iii 1.02%, sr 0.51%, ii 0.41%, iv 0.09%, esq 4 occurrences. Single
# letters never reach here -- .name_tokens() drops tokens of one character, which
# is why a bare "V" suffix was never a problem.
COUNSEL_SUFFIXES <- c("jr", "sr", "ii", "iii", "iv", "vi", "esq")

# A matching key for an advocate: first and last name tokens only. Middle names
# and initials are inconsistent across dockets for the same person ("Neal K.
# Katyal" and "Neal Kumar Katyal" both appear in the archives), and a full-string
# key would treat them as two advocates.
#
# NOT vectorised -- .name_tokens() takes str_split(...)[[1]]. Call it per element
# (map_chr) rather than on a column, or every row silently gets the first row's
# key.
counsel_key <- function(name) {
  t <- .name_tokens(name)
  if (length(t) == 0) return("")
  # Strip trailing suffixes, down to a single token if that is all that is
  # left. This used to stop at two tokens so that a name that is only "Robert
  # Jr" would not pool every Robert -- but the two-token case that actually
  # occurs is "Carney Jr" (an initial-only first name, dropped by
  # .name_tokens()), and "carney jr" pools every Carney Jr while failing the
  # suffix guard in train_cert_model.R (2026-09-11). A bare surname is the same
  # key a mononymous entry gets, and the lesser evil.
  while (length(t) > 1 && t[[length(t)]] %in% COUNSEL_SUFFIXES) t <- t[-length(t)]
  if (length(t) == 1) return(t[[1]])
  paste(t[[1]], t[[length(t)]])
}

# An expanding-window record of what each advocate had done BEFORE a given date.
# This replaces the fixed list of ~13 famous names that elite_counsel matched:
# "counsel who has filed here before, and won" is the signal that list was a poor
# proxy for. Grant rate by tier: new 1.8% / some 3.8% / vet 6.3% / won 21.4%.
#
# Leakage discipline is the whole game here. `dates` are docketing dates, so a
# petition only ever counts advocates' EARLIER filings; `grant_dates` are
# disposition dates, so a grant only counts once it has actually happened. The
# difference is not academic -- scoring against the full sample instead lifts
# forward AUC from 0.882 to 0.963, which is the signature of leakage, not skill.
build_counsel_index <- function(corpus) {
  corpus |>
    filter(type == "paid", !is.na(counsel_key), nzchar(counsel_key)) |>
    group_by(counsel_key) |>
    summarise(
      dates = list(sort(as.Date(date[!is.na(date)]))),
      grant_dates = list(sort(as.Date(
        outcome_date[outcome == "granted" & !is.na(outcome_date)]))),
      .groups = "drop")
}

# Tier for one (advocate, as-of date) pair, counting strictly before as_of.
counsel_tier <- function(keys, as_of, index) {
  if (is.null(index) || nrow(index) == 0)
    stop("counsel_tier(): no counsel index supplied. Scoring without it would ",
         "silently rate every advocate as first-time and quietly revert the ",
         "model to its pre-2026-07 performance.", call. = FALSE)
  keys <- as.character(keys)
  keys[is.na(keys) | !nzchar(keys)] <- NA_character_
  j <- match(keys, index$counsel_key)      # NA for unknown; `[[` would error
  as_of <- as.Date(as_of)
  if (length(as_of) == 1L) as_of <- rep(as_of, length(keys))
  vapply(seq_along(keys), function(i) {
    if (is.na(j[i]) || is.na(as_of[i])) return("new")
    n_prior <- sum(index$dates[[j[i]]] < as_of[i])
    n_won   <- sum(index$grant_dates[[j[i]]] < as_of[i])
    if (n_won > 0) "won" else if (n_prior >= 5) "vet" else if (n_prior >= 1) "some" else "new"
  }, character(1))
}


# ---- D. feature extraction ----------------------------------------------------

# Structural features known at the petition stage (no docket-development
# signal). One row of predictors from one case record.
petition_features <- function(caption, lower, parties, date, lower_date, related) {
  sides <- caption_sides(caption)
  counsel <- petitioner_counsel(parties)
  # NA-safe: missing/blank counsel makes str_detect() return NA, which drops the
  # whole row in model.matrix (score_case then fails with "subscript out of
  # bounds"). Absence of counsel data means "not elite", not unknown.
  elite <- str_detect(counsel, ELITE_COUNSEL_RX); elite <- !is.na(elite) & elite
  pet_type <- classify_entity(sides$pet)
  resp_type <- classify_entity(sides$resp)
  d_gap <- suppressWarnings(as.integer(as.Date(date) - as.Date(lower_date)))
  g <- if (length(d_gap) == 0 || is.na(d_gap)) NA_integer_ else d_gap
  # Days from the judgment below to docketing. Rule 13 gives 90 days, so filing
  # fast is a deliberate choice and a strong cue: petitions docketed within 60
  # days are granted at 22.0% against ~3% past 90 days, and that 2.8% of rows
  # holds 13.9% of all grants. Entered as a HINGE rather than a linear term or a
  # spline -- the effect is a cliff at ~120 days, a linear term would extrapolate
  # the 2,400-day tail, and a spline reads 42% at gap 0. Winsorised at 400 days;
  # a missing date is imputed to 160 (i.e. no boost) and flagged, because
  # model_frame() ends in drop_na() and would otherwise silently delete the row.
  gap_c <- if (is.na(g)) 160 else pmin(pmax(g, 0), 400)
  tibble(
    pet_type       = pet_type,
    resp_type      = fold_resp_other(resp_type),   # see model_frame()
    us_petitioner  = pet_type == "us_fed",
    us_respondent  = resp_type == "us_fed",
    business_pet   = pet_type == "business",
    court_below    = court_bucket(lower, caption),
    elite_counsel  = elite,
    # Not a model feature itself -- the key the counsel index is looked up by.
    # counsel_tier is attached afterwards, once the index exists.
    counsel_key    = counsel_key(counsel),
    pro_se         = petitioner_pro_se(parties),
    days_lower_gap = g,
    gap_fast       = pmax(0, 120 - gap_c) / 30,
    # A lower court and no judgment date. A mandamus petition has neither, and
    # court_below OTHER says so; without this exclusion the two dummies
    # described one fact (see model_frame()).
    gap_na         = is.na(g) & court_below != "OTHER",
    # NA-safe: nzchar(NA) is TRUE, which silently made this a constant on the
    # historical archives (they carry no `related` column).
    related_present = !is.na(related) && nzchar(str_squish(related %||% ""))
  )
}

# Process features, snapshotted STRICTLY BEFORE `as_of` (the decision date in
# training; a conference date at inference). Counts are leakage-safe by date.
CVSG_RX  <- "Solicitor General is invited"
AMICUS_RX <- "^Brief (amicus|amici) curiae"

# The three filings below are docketed twice in a case's life. While the Clerk
# has a filing under review the entry reads "... submitted." and often drops the
# party's role: "Reply of Michael Madigan submitted.", "Waiver of City of San
# Diego, CA, et al. of right to respond submitted.", "Brief of respondent X in
# opposition submitted." Once accepted it is rewritten in place as "Reply of
# petitioner Michael Madigan filed." The training corpus is decided cases, so it
# almost only sees the second form; a page scored inside that window saw the
# first, and until 2026-11-18 lost the reply entirely -- 26-137 published 2.0%
# at conference where the reply put it at 10.0%. Match both forms.
#
# A reply is the petitioner's unless it names another role: the only other
# authors in the archive are "respondent" (33 of ~7,300) and "appellee".
REPLY_RX  <- "^Reply of (?!respondents?\\b|appellees?\\b)"
BIO_RX    <- "in opposition (filed|submitted)"
WAIVER_RX <- "^Waiver of (right of respondents?\\b|(?!right of|the 14-day).+ of right to respond)"
process_features <- function(events, as_of) {
  empty <- tibble(n_amicus_cert = 0L, cvsg = FALSE,
                  response_requested = FALSE, response_filed = FALSE,
                  resp_waiver = FALSE, reply_filed = FALSE)
  if (!is.data.frame(events) || !("Proceedings and Orders" %in% names(events)) ||
      nrow(events) == 0) return(empty)
  txt <- events[["Proceedings and Orders"]]; txt[is.na(txt)] <- ""
  edate <- suppressWarnings(lubridate::mdy(events$Date))
  keep <- !is.na(edate) & edate < as_of              # strictly before the decision
  txt <- txt[keep]
  tibble(
    n_amicus_cert      = sum(str_detect(txt, AMICUS_RX)),
    cvsg               = any(str_detect(txt, CVSG_RX)),
    response_requested = any(str_detect(txt, "^Response Requested")),
    response_filed     = any(str_detect(txt, BIO_RX)),
    # The respondent declining to respond at all. `response_filed == FALSE` was
    # conflating two completely different postures: a waived response is granted
    # at 0.05% (3 of 5,455), a silent docket with no waiver at 4.4% (73 of 1,655).
    resp_waiver        = any(str_detect(txt, WAIVER_RX)),
    # The petitioner's reply brief -- the single strongest process signal found
    # anywhere in this review, and stable in all eight terms: P(grant | reply)
    # 11.9% vs 0.62% without. Counsel who expect to be relisted write a reply.
    reply_filed        = any(str_detect(txt, REPLY_RX))
  )
}

# Relists enter the model as a BUCKET, not a linear count: the grant rate is
# non-monotonic in relists, and a linear term would extrapolate a 20-relist hold
# to ~99%. Bucketing gives each level its own effect and caps the ambiguous tail.
#
# Rates on the current basis (OT2017-24, paid, resolved):
#     0: 1.3%   1: 42.2%   2: 30.8%   3-4: 26.4%   5+: 15.4%
#
# Three separate corrections had to land before those numbers meant anything, and
# every one of them moves this table -- so do NOT quote it without checking which
# basis you are on. train_cert_model.R reprints it at every retrain; trust that
# over this comment.
#   * relists counted strictly before the disposition (assemble_term()), not over
#     the whole docket -- ~6% of petitions, almost all denials, pick up a
#     post-denial rehearing redistribution that used to count as a relist;
#   * the full resolved denominator (set_target()), not granted-or-denied only;
#   * a CVSG redistribution is mechanical, not a relist (classify_petition_events()).
# For reference, the figures published before 2026-07 -- none of the three
# applied -- were 1.3/20.0/43.8/36.2/18.6%.
relist_bucket <- function(n) {
  as.character(cut(n, breaks = c(-1, 0, 1, 2, 4, Inf),
                   labels = c("0", "1", "2", "3-4", "5+")))
}

# Cert-stage amicus gets the same treatment, and for the same reason. The raw
# count entered the logit linearly at +0.205 per brief on a distribution that is
# 82% zeros and concave in the log-odds, so a 25-amicus petition collected
# +5.13 log-odds from this term alone and saturated the forecast. The effect is
# really a step at "any amicus at all" and then a slow rise: observed grant rate
# 1.9% at 0 briefs, 11.4% at 1, 17.0% at 2, 17.1% at 3-4, 22.7% at 5-9. Bucketing
# beats the linear form decisively (AIC 2335 vs 2374; LR 44.95, p=9.5e-10) and,
# unlike log1p or sqrt, each level is nameable in the cue explainer.
amicus_bucket <- function(n) {
  as.character(cut(n, breaks = c(-1, 0, 1, 2, 4, Inf),
                   labels = c("0", "1", "2", "3-4", "5+")))
}

# "Hold" detector. A petition deferred conference after conference -- far beyond
# the 1-3 relists of a case under active grant consideration -- is being HELD,
# typically pending a lead case on the same question. Empirically (OT2017-24,
# paid, >=6 relists) a held petition resolves ~15% granted, ~20% GVR'd, ~65%
# denied: a hold predicts DEFERRAL, most often toward a GVR, not a plenary grant.
# So `held` is exposed as a status flag and a GVR-risk signal, NOT as something
# that raises the grant probability. Leakage-safe: pass relists counted < as_of.
#
# Two tiers: (1) serial relisting >= threshold; (2) the definitional signal --
# the petition is expressly linked (docket "Vide, NN-NNN" companion references)
# to a case already GRANTED as of the conference. Tier 2 is the sharper signal
# for companion grants; it needs the `related` field (live JSON pipeline only --
# the training archives lack it) and the set of dockets granted so far, which a
# conference renderer has on hand.
hold_signal <- function(n_relists, related = NULL, granted_dockets = character(),
                        threshold = 6L) {
  linked <- related_companions(related)
  linked_grant <- length(intersect(linked, granted_dockets)) > 0
  (n_relists >= threshold) | linked_grant
}

# Companion docket numbers referenced in a petition's `related` field (e.g.
# "Vide, 25-566" -> "25-566"). The Court uses "Vide" (Latin: see) to cross-link
# companion petitions processed together.
related_companions <- function(related) {
  if (is.null(related) || length(related) == 0 || is.na(related[1]) ||
      !nzchar(related[1])) return(character())
  unique(str_extract_all(related[1], "\\b\\d{2}-\\d{1,5}\\b")[[1]])
}

# ---- E. corpus assembly -------------------------------------------------------

# Read one term's case tibble, classify every petition, recover the party/court
# columns the classifier drops, and attach structural + process features. The
# process features are snapshotted as of each petition's decision date so the
# same corpus serves both the baseline (structural) and enhanced (all) models.
assemble_term <- function(path) {
  cases <- readRDS(path)
  cls <- classify_petitions(cases)                    # dkt,type,date,caption,outcome,...
  # recover parties / lower / lower_date / related / events by docket
  extra <- cases |>
    transmute(dkt,
              lower = if ("lower" %in% names(cases)) lower else NA_character_,
              lower_date = if ("lower_date" %in% names(cases)) lower_date else as.Date(NA),
              related = if ("related" %in% names(cases)) related else NA_character_,
              parties = if ("parties" %in% names(cases)) parties else vector("list", n()),
              events = events)
  df <- cls |> left_join(extra, by = "dkt")

  # Distribution counts must be snapshotted on the SAME clock as inference.
  # classify_petitions() returns WHOLE-DOCKET counts, which include
  # redistributions entered AFTER the disposition: a denied petition whose
  # counsel files for rehearing picks up a fresh "DISTRIBUTED for Conference"
  # weeks later. That entry is a consequence of the denial, so it can never
  # exist on a live petition -- but score_case() counts relists strictly before
  # its as-of date, so training and serving were reading different quantities.
  # Measured over OT2017-24: 695 of 11,368 paid decided petitions (6.1%) were
  # affected, 685 of them denials, which pushed 671 zero-relist denials into the
  # one-relist training cell and halved its apparent grant rate (45.1% -> 20.0%).
  # Count strictly before the disposition, mirroring score_case()'s `< as_of`.
  snap <- function(dates, as_of) {
    if (length(dates) == 0) return(0L)
    if (is.na(as_of)) return(sum(!is.na(dates)))   # still pending: everything so far
    sum(!is.na(dates) & dates < as_of)
  }
  df$n_relists <- purrr::map2_int(df$relist_dates, df$outcome_date, snap)
  df$n_dist    <- purrr::map2_int(df$dist_dates,   df$outcome_date, snap)

  feats <- purrr::pmap_dfr(
    list(df$caption, df$lower, df$parties, df$date, df$lower_date, df$related),
    petition_features)
  proc <- purrr::map2_dfr(
    df$events, df$outcome_date,
    function(ev, od) process_features(ev, if (is.na(od)) as.Date("2999-01-01") else od))

  bind_cols(
    df |> select(dkt, type, term, caption, date, outcome, outcome_date,
                 n_dist, n_relists, has_cfr, has_resp, has_amicus),
    feats, proc)
}

# ---- E2. the at-risk (petition x conference) panel ----------------------------

# One row per (paid petition, conference it was distributed for), with the
# process features snapshotted as of THAT conference and the label set to the
# petition's EVENTUAL outcome.
#
# This is the frame the conference-stage models must be fitted on. The
# disposition frame assemble_corpus() builds answers "given the Court acts on
# this petition at this conference, is it a grant?" -- which is not the question
# a conference reader is asking, and whose answer is ~2.6x too low at a
# petition's first conference (published 1.6% against 4.1% eventually granted).
# The serving code already produces exactly these rows: conference_dash.R scores
# every distributed petition as-of the conference date. So this aligns the
# training unit with the serving unit and nothing downstream changes --
# score_case(), score_disposition() and both renderers are untouched.
#
# Rows dated after the petition's own disposition are dropped (they are rehearing
# redistributions), as are still-pending petitions, which have no eventual label.
assemble_at_risk_term <- function(path) {
  cases <- readRDS(path) |> mutate(type = funnel_case_type(dkt)) |> filter(type == "paid")
  if (nrow(cases) == 0) return(NULL)
  col <- function(nm, def) if (nm %in% names(cases)) cases[[nm]] else rep(def, nrow(cases))
  lower <- col("lower", NA_character_); lower_date <- col("lower_date", as.Date(NA))
  related <- col("related", NA_character_)
  parties <- if ("parties" %in% names(cases)) cases$parties else vector("list", nrow(cases))
  term <- str_extract(cases$dkt, "^\\d{2}")

  purrr::map_dfr(seq_len(nrow(cases)), function(i) {
    ev <- cases$events[[i]]
    cl <- classify_petition_events(ev)
    if (cl$outcome[1] == "pending") return(NULL)
    od <- cl$outcome_date[1]
    cd <- conference_dates_from_events(ev)
    if (!is.na(od)) cd <- cd[cd <= od]
    if (length(cd) == 0) return(NULL)
    rd <- cl$relist_dates[[1]]
    # Structural features are fixed for the petition; parse them once.
    f <- petition_features(cases$caption[i], lower[i], parties[[i]],
                           cases$date[i], lower_date[i], related[i])
    n_cd <- length(cd)
    purrr::map_dfr(seq_along(cd), function(k) {
      d <- cd[k]
      bind_cols(
        # `conf_outcome` is what happened AT this conference -- the competing-risks
        # response. `cd` is already truncated at the disposition, so every
        # conference but the last one ended in a relist by construction.
        tibble(conf_outcome = if (k < n_cd) "relisted" else cl$outcome[1]),
        tibble(dkt = cases$dkt[i], type = "paid", term = term[i],
               # `date` is the petition's DOCKETING date, carried so downstream
               # as-of features (counsel_tier) resolve against the right clock;
               # `conf_date` is this row's conference.
               date = as.Date(cases$date[i]),
               conf_date = d, conf_idx = k,
               outcome = cl$outcome[1], outcome_date = od,
               n_relists = sum(!is.na(rd) & rd < d)),
        f, process_features(ev, d))
    })
  })
}

# Assemble the panel across terms and label it. Same shape as assemble_corpus(),
# so model_frame() / fit_cert_model() / loto_predict() all work unchanged.
assemble_at_risk <- function(paths) {
  message("Assembling at-risk panel from ", length(paths), " term file(s)...")
  panel <- purrr::map_dfr(paths, function(p) { message("  ", basename(p)); assemble_at_risk_term(p) })
  panel |>
    left_join(load_petition_signals(), by = "dkt") |>
    left_join(load_word_counts(), by = "dkt") |>
    mutate(across(c(dissent_below, dissent_argued, enbanc_dissent, split_argued,
                    dissent_below2, split_argued2),
                  ~ coalesce(.x, FALSE)),
           # Absent reads as FALSE, the serve-time default -- but model_frame()
           # refuses to fit gvr_ask unless it was actually measured for the frame.
           gvr_ask_measured = !is.na(gvr_ask), gvr_ask = coalesce(gvr_ask, FALSE),
           term_year = 2000L + as.integer(term), granted = outcome == "granted") |>
    set_target("grant")
}

# The petition-derived Rule 10 signals (data-raw/petition_signals.json), keyed by
# docket, produced by the enrich-petitions workflow. Returns an empty (but typed)
# tibble when the layer is absent, so a join still creates the columns.
PETITION_SIGNALS_PATH <- "data-raw/petition_signals.json"
load_petition_signals <- function(path = PETITION_SIGNALS_PATH) {
  empty <- tibble(dkt = character(), dissent_below = logical(),
                  dissent_argued = logical(), enbanc_dissent = logical(),
                  split_argued = logical(), n_dissent = integer(),
                  pet_chars = integer(), gvr_ask = logical(),
                  dissent_below2 = logical(), split_argued2 = logical(),
                  n_dissent_cite = integer(), sig_v = integer())
  if (!file.exists(path)) return(empty)
  j <- jsonlite::fromJSON(path, simplifyDataFrame = FALSE)
  if (length(j) == 0) return(empty)
  # n_dissent / pet_chars have been in every cache entry since the extractor
  # shipped; they were carried as diagnostics until 2026-09-11, when the
  # derived cues (dissent_bucket / short_petition) became features.
  # gvr_ask arrived with v3 of the extractor (2026-09-21): NA from an older
  # entry, so the trainer can tell "not measured" from "absent" and refuse to
  # fit on a corpus that was not re-enriched.
  purrr::imap_dfr(j, function(s, dk) tibble(
    dkt = dk, dissent_below = isTRUE(s$dissent_below),
    dissent_argued = isTRUE(s$dissent_argued),
    enbanc_dissent = isTRUE(s$enbanc_dissent),
    split_argued = isTRUE(s$split_argued),
    n_dissent = as.integer(s$n_dissent %||% NA),
    pet_chars = as.integer(s$pet_chars %||% NA),
    gvr_ask = if (isTRUE((s$sig_v %||% 1L) >= 3L)) isTRUE(s$gvr_ask) else NA,
    # The v2 cues the models read since 2026-10-15 (see PETITION_SIGNAL_FEATURES).
    # NA from an entry older than v2, so a frame built on one fails by name.
    dissent_below2 = if (isTRUE((s$sig_v %||% 1L) >= 2L)) isTRUE(s$dissent_below2) else NA,
    split_argued2  = if (isTRUE((s$sig_v %||% 1L) >= 2L)) isTRUE(s$split_argued2) else NA,
    n_dissent_cite = as.integer(s$n_dissent_cite %||% NA),
    sig_v = as.integer(s$sig_v %||% 1L)))
}
PETITION_SIGNAL_COLS <- c("dissent_below", "dissent_argued", "enbanc_dissent",
                          "split_argued", "n_dissent", "pet_chars", "gvr_ask",
                          "dissent_below2", "split_argued2", "n_dissent_cite", "sig_v")
# The extractor version the models are trained and served on: v4 is the first
# whose split cue ignores a split the petition denies and whose gvr_ask ignores
# "vacatur" (R/petition_signals.R). model_frame() refuses a frame below it.
MODEL_SIGNALS_VERSION <- 4L

# The certified word counts (data-raw/word_counts.json, keyed by docket ->
# {words, chars}; built by .github/scripts/enrich_word_counts.R from the
# Rule 33.1(h) certificate, see R/word_count.R). JSON only: no pdftools here.
WORD_COUNTS_PATH <- "data-raw/word_counts.json"
load_word_counts <- function(path = WORD_COUNTS_PATH) {
  if (!file.exists(path)) return(tibble(dkt = character(), words = integer()))
  j <- jsonlite::fromJSON(path, simplifyDataFrame = FALSE)
  if (!length(j)) return(tibble(dkt = character(), words = integer()))
  tibble(dkt = names(j),
         words = vapply(j, function(s) { w <- s$words
           if (is.null(w) || length(w) == 0) NA_integer_ else as.integer(w) },
           integer(1), USE.NAMES = FALSE))
}

# The counts in a site cache ({dashboards,conferences}/word_counts_cache.json).
# A count is one integer or nothing: an empty download was once written as
# {"words": {}}, and as.integer() on that is length 0, which cost a daily its
# docket pages (2026-09-14) and a conference report its cues (2026-09-16).
#
# An entry under 1,000 words with no `v` was read by the parser that dropped the
# thousands digit ("8, 796 words" as 796; word_count_suspect() in word_count.R),
# so it is not used: the committed file holds the corrected number, and the
# caches are laid over that file. Nor is one below v3 at a number that is usually
# something else on the page (the 9,000 limit, 28 U.S.C. 1746, "Word 2007").
site_word_counts <- function(path) {
  none <- tibble(dkt = character(), words = integer())
  if (!file.exists(path)) return(none)
  j <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) NULL)
  if (!length(j)) return(none)
  tibble(dkt = names(j), words = vapply(j, function(s) {
    v <- if (is.list(s)) s$words else NULL
    v <- if (is.list(v) || length(v) != 1L) NA_integer_ else suppressWarnings(as.integer(v))
    ver <- as.integer(s$v %||% 1L)
    if (!is.na(v) && ((ver < 2L && v < 1000L) || (ver < 3L && v %in% c(9000L, 1746L, 2000:2030)))) NA_integer_ else v
  }, integer(1), USE.NAMES = FALSE))
}

# Merge resolved counts into a petition-signals map (docket -> named list), as
# `words`, so score_case(signals = ) sees one entry per docket. Dockets not in
# the map get a fresh entry holding only the count.
#
# Here, beside score_case(), rather than in word_count.R where it began. Every
# caller guarded it with exists(), and render_dockets_backfill.R -- the script
# behind rerender-dockets.yml and fill-throttled-dockets.yml -- never sourced
# word_count.R. So every page those workflows wrote was scored in the "unknown"
# word band, silently: on 2026-10-30, after the v49 back-catalog re-render,
# 26-568's case page read 65% while the home page and the dashboard read 21%
# (2,577 words), and 26-558's 13% against 10%. Anything that can score a case
# has this file loaded, so the guard is gone.
attach_word_counts <- function(signals_map, counts) {
  counts <- counts[!is.na(counts$words), , drop = FALSE]
  for (i in seq_len(nrow(counts))) {
    dk <- counts$dkt[i]
    e <- signals_map[[dk]]; if (is.null(e)) e <- list()
    e$words <- counts$words[i]
    signals_map[[dk]] <- e
  }
  signals_map
}

# Assemble the full labeled corpus across term files. Adds the binary label,
# term-year, and the petition-derived Rule 10 signals (missing/unresolved ->
# FALSE, so no rows drop at fit time). Keeps every decided-or-pending row; model
# fitting does the grant/deny filtering so callers can inspect the distribution.
assemble_corpus <- function(paths) {
  message("Assembling corpus from ", length(paths), " term file(s)...")
  corpus <- purrr::map_dfr(paths, function(p) {
    message("  ", basename(p)); assemble_term(p)
  })
  corpus |>
    left_join(load_petition_signals(), by = "dkt") |>
    left_join(load_word_counts(), by = "dkt") |>
    mutate(across(c(dissent_below, dissent_argued, enbanc_dissent, split_argued,
                    dissent_below2, split_argued2),
                  ~ coalesce(.x, FALSE)),
           # Absent reads as FALSE, the serve-time default -- but model_frame()
           # refuses to fit gvr_ask unless it was actually measured for the frame.
           gvr_ask_measured = !is.na(gvr_ask), gvr_ask = coalesce(gvr_ask, FALSE),
           term_year = 2000L + as.integer(term), granted = outcome == "granted") |>
    set_target("grant")
}

# The baseline model's corpus: `corpus` with newer outcomes from `paths` (files
# of whole dockets). A docket the archive held as pending takes the newer row; one
# it already decided keeps its own; a docket it lacks is added. The conference
# models are NOT fitted on this: docs/recent-terms-test.md on the test/recent-terms
# branch found it helps the baseline and not them (2026-12-24).
extend_corpus <- function(corpus, paths) {
  if (!length(paths)) return(corpus)
  miss <- paths[!file.exists(paths)]
  if (length(miss)) stop("extend_corpus(): no such file: ", paste(miss, collapse = ", "), call. = FALSE)
  # A later file wins over an earlier one.
  new <- assemble_corpus(paths) |> dplyr::filter(!is.na(dkt))
  new <- new[!duplicated(new$dkt, fromLast = TRUE), ]
  decided <- corpus$dkt[corpus$outcome != "pending"]
  new <- dplyr::filter(new, !dkt %in% decided)
  dplyr::bind_rows(dplyr::filter(corpus, !dkt %in% new$dkt), new)
}

# Set the binary `label` for a modeling target, leaving all other rows NA so
# model fitting drops them:
#   "grant" -> granted (1) vs denied|gvr|dismissed (0)     [the cert model]
#   "gvr"   -> GVR (1) vs granted|denied|dismissed (0)     [the companion GVR-risk model]
set_target <- function(corpus, target = c("grant", "gvr")) {
  target <- match.arg(target)
  # Every resolved petition is a valid negative. Dropping GVRs and Rule 46
  # dismissals made the published number P(grant | grant or deny) while the page
  # presented it as P(grant), and the distortion was profile-dependent: GVRs
  # concentrate in the relisted buckets, so the exclusion multiplier ran 1.02 at
  # zero relists but 1.28 at 3-4 -- inflating the forecast most precisely where
  # the conference report tells readers to look. Only a petition the Court has
  # not yet acted on is genuinely unlabelled.
  resolved <- c("granted", "denied", "gvr", "dismissed")
  corpus$label <- if (target == "grant")
    dplyr::case_when(corpus$outcome == "granted" ~ 1L,
                     corpus$outcome %in% resolved ~ 0L, TRUE ~ NA_integer_)
  else
    dplyr::case_when(corpus$outcome == "gvr" ~ 1L,
                     corpus$outcome %in% resolved ~ 0L, TRUE ~ NA_integer_)
  corpus
}

# ---- F. metrics (no external deps) --------------------------------------------

# Rank-based ROC-AUC (Mann-Whitney). NA if a class is empty.
auc_roc <- function(y, p) {
  pos <- p[y == 1]; neg <- p[y == 0]
  if (length(pos) == 0 || length(neg) == 0) return(NA_real_)
  r <- rank(c(pos, neg))
  (sum(r[seq_along(pos)]) - length(pos) * (length(pos) + 1) / 2) /
    (length(pos) * length(neg))
}

# Average precision (area under precision-recall), the imbalance-aware metric.
average_precision <- function(y, p) {
  if (sum(y == 1) == 0) return(NA_real_)
  o <- order(p, decreasing = TRUE); y <- y[o]
  tp <- cumsum(y == 1); fp <- cumsum(y == 0)
  prec <- tp / (tp + fp); rec <- tp / sum(y == 1)
  drec <- diff(c(0, rec))
  sum(prec * drec)
}

binary_metrics <- function(y, p) {
  ok <- !is.na(y) & !is.na(p)
  y <- y[ok]; p <- p[ok]
  list(n = length(y), n_pos = sum(y == 1), base_rate = mean(y == 1),
       auc = auc_roc(y, p), ap = average_precision(y, p),
       brier = mean((p - y)^2))
}

# Calibration table: bin predictions and compare mean predicted vs observed.
calibration_table <- function(y, p, bins = 10) {
  ok <- !is.na(y) & !is.na(p); y <- y[ok]; p <- p[ok]
  br <- unique(quantile(p, probs = seq(0, 1, length.out = bins + 1), na.rm = TRUE))
  g <- cut(p, breaks = br, include.lowest = TRUE)
  tibble(y, p, g) |> group_by(g) |>
    summarise(n = n(), pred = mean(p), obs = mean(y), .groups = "drop")
}

# ---- G. model fit, out-of-time evaluation, calibration ------------------------

# Feature groups. Structural = known from case identity (entity type is carried
# by the pet_type/resp_type factors, which include a "us_fed" level, so the
# standalone us_petitioner/business_pet logicals are omitted -- they duplicate a
# level and would alias a coefficient to NA; related_present is omitted until the
# archives carry a `related` column). Petition-signal = the Rule 10 cues parsed
# from the petition PDF (petition_signals.R). Process = the leakage-safe docket-
# development signals (relists bucketed, not linear).
# `elite_counsel` is deliberately NOT here. It shipped dead for months (constant
# FALSE in training, NA coefficient, zero contribution at serve time), and once
# petitioner_counsel() was repaired a joint test showed it is worth -0.0006 AUC
# against a counsel track-record feature that subsumes it: matching a fixed list
# of ~13 famous names recovers a fraction of "counsel who has done this before".
# petitioner_counsel() stays -- counsel_tier is built on it -- and so does the
# aliased-coefficient guard in fit_cert_model(), which is the durable lesson.
STRUCTURAL_FEATURES <- c("pet_type", "resp_type", "court_below",
                         "pro_se", "gap_fast", "gap_na")

# Counsel track record is a PETITION-STAGE feature only. Measured on the at-risk
# panel it helps the baseline (AUC 0.8512 -> 0.8630, AP 0.2739 -> 0.3127) and
# very slightly HURTS the conference model (0.8748 -> 0.8723, AP 0.3617 ->
# 0.3584): by the time a petition has been relisted and drawn a reply brief, the
# docket has already revealed what counsel experience was proxying for. Same
# reasoning the Rule 10 signals are baseline-only. Keeping it out of the
# conference tier also means the conference renderer needs no counsel index.
COUNSEL_FEATURES <- c("counsel_tier")
# The v2 cues since 2026-10-15 (R/petition_signals.R): a dissent below that the
# petition reproduces or argues, with citations to other courts' dissents
# blanked first, and a split argued in the body that the petition does not
# deny. The v1 cues they replace were what the case page printed as "Rule 10:
# dissent below, circuit split argued" for 26-491, which has neither -- v1's
# dissent was three "(Alito, J., dissenting)" parentheticals, its split "in
# conflict with the Act". Measured on the disposition corpus (11,814 petitions,
# 498 grants): v1 dissent flags 62% of grants and 29% of denials, v2 35% / 10%;
# v1 split 66% / 38%, v2 68% / 35%. The move is for truth, not accuracy: on
# the v4 file the baseline gains +0.0035 AUC / +0.011 AP under rolling origin
# (intervals spanning zero) and the at-risk model is flat -- docs/cert_model.md,
# "The models read the v2 cues".
PETITION_SIGNAL_FEATURES <- c("dissent_below2", "split_argued2")
# Two more cues from the same cache, added 2026-09-11. Both were carried in every
# signals entry since the extractor shipped, as diagnostics. `n_dissent` counts
# every "dissent" in the petition -- which, it turned out, is mostly citations to
# this Court's own dissents rather than a dissent below, yet it separates grants
# from denials monotonically (2.0% at zero mentions to 16.2% above ten across the
# enriched corpus). `word_band` is the petition's length as the filer CERTIFIED
# it under Rule 33.1(h) (R/word_count.R), in bands against the 9,000-word
# limit. A text-length flag was tried first (under 40k characters of PDF text:
# 0.4% granted) and it worked, but it measured two things at once -- a short
# body, and no appendix bound into the same PDF, which is itself a grant-
# correlated house style -- so it was replaced by the certified count, which
# is the body alone by the Rule's own exclusions. Both cues are proxies for how
# well-resourced the petition is; both are bucketed (never linear -- see the
# amicus note) and sit beside counsel_tier, which they partly overlap.
# Measured 2026-09-11, leave-one-term-out on the disposition corpus with the
# GVR'd/dismissed negatives enriched: the shipped set read AUC 0.858 / AP
# 0.266; with both cues AUC 0.871 / AP 0.283 (forward OT24 AUC 0.881 -> 0.895).
# The text-length flag it replaced read 0.868 / 0.271 in the same seat.
#
# 2026-09-16: `dissent_bucket` and `dissent_below` were two readings of one
# thing (Cramer's V 0.84; the bucket's 1-2 level fitted +0.46 alone and -0.18
# beside the flag, and the page said "weights this down for a petition citing
# one or two dissents"). Measured on the frame: with no dissent below, the
# mention count does not separate (2.3% to 3.3% across every bucket); with one,
# it does (4.4% / 7.7% / 14.9%). So one ordered cue, `dissent_level`, nests the
# count under the flag -- see dissent_level() -- and the baseline carries it in
# place of both.
#
# 2026-10-15: with the v2 flag, nesting the count under it no longer pays. The
# count was carrying what v1's flag mostly measured -- how many dissents the
# petition cites -- and that stands on its own beside a TRUE dissent below:
# `cite_bucket` (citation parentheticals to a dissent, n_dissent_cite) next to
# `dissent_below2` edged the nested `dissent_level` built on the v2 flag
# (+0.0023 AUC / +0.0039 AP under rolling origin, measured on the v3 file's v2
# columns) and was the best of the variants tried there. Its levels also say
# what they measure, where "a dissent below, cited three to ten times" did
# not. dissent_level() stays for the measurement scripts; no shipped model
# reads it.
PETITION_SIZE_FEATURES <- c("cite_bucket", "word_band")
PROCESS_FEATURES <- c("relist_bucket", "amicus_bucket", "cvsg",
                      "response_requested", "response_filed",
                      "resp_waiver", "reply_filed")

# The BASELINE (daily / petition-stage) model adds the Rule 10 signals to the
# structural set -- both are knowable the day a petition is docketed, and the
# dissent/split cues are the biggest lever a structural model has. The ENHANCED
# (conference-stage) model instead adds the process signals. The two feature sets
# are NOT nested, and the two omissions from ENHANCED have different reasons:
#
#  * counsel_tier is redundant here, not unavailable. The panel carries it and
#    the conference renderer already receives counsel_index, but adding it costs
#    -0.0025 AUC / -0.0033 AP out-of-fold, and its coefficients collapse
#    (counsel_tierwon +1.41 in BASELINE -> +0.41 beside the process features). An
#    elite advocate's effect IS the docket behaviour -- responses requested,
#    amicus support, relists -- so conditioning on those absorbs it.
#
#  * The petition signals are held out for SERVING, not for lack of signal. An
#    earlier version of this comment said they add "~no lift once relists/amicus
#    exist"; that was measured before the conference tier was re-targeted from
#    the disposition corpus to the at-risk panel, and is no longer true. On the
#    panel they are worth +0.012 AUC / +0.043 AP, with split_argued carrying
#    +1.07 log-odds alongside every process feature. They stay out because the
#    conference renderer does not parse petition PDFs and does not read
#    petition_signals_cache.json -- training on a cue that arrives as a default
#    at serve time is exactly how elite_counsel shipped dead. Recovering the lift
#    means fixing serve-time coverage first: see issue #15.
# The Rule 10 pair, then the citation density and the certified length.
BASELINE_FEATURES <- c(STRUCTURAL_FEATURES, COUNSEL_FEATURES,
                       PETITION_SIGNAL_FEATURES, PETITION_SIZE_FEATURES)
ENHANCED_FEATURES <- c(STRUCTURAL_FEATURES, PROCESS_FEATURES)
# The at-risk GRANT model (cert_model_enhanced.rds) now carries the Rule 10 cues
# as well (issue #15: +0.012 AUC / +0.043 AP on the panel, measured 2026-07,
# and held out only until the conference renderer could resolve them). It can,
# as of 2026-09-11: render_conferences.R resolves the cues for every docket it
# resolves a QP for, through the same kind of on-site cache, and reports the
# coverage. The GVR model kept ENHANCED_FEATURES while
# data-raw/petition_signals.json covered granted-or-denied dockets only: in a
# model whose positive class is GVR an absent cue would read as the outcome.
# The enrichment has covered every resolved petition since 2026-09-11, and as
# of 2026-09-21 the GVR model carries one petition cue of its own -- gvr_ask,
# whether the petition asks to be held or vacated in light of another case
# (R/petition_signals.R, v3). It is the one thing a GVR petition says that a
# merits petition does not; the docket cues the model had could only see the
# Court's response to it. Measured at the retrain: see docs/cert_model.md.
ATRISK_FEATURES <- c(ENHANCED_FEATURES, PETITION_SIGNAL_FEATURES)
GVR_FEATURES    <- c(ENHANCED_FEATURES, "gvr_ask")

# Reference levels for the categorical predictors, chosen so a cue's log-odds
# reads against an intuitive baseline: a private individual party, a state
# court below, a petition not yet relisted.
FACTOR_REFERENCES <- list(pet_type = "individual", resp_type = "individual",
                          court_below = "STATE", relist_bucket = "0",
                          amicus_bucket = "0", counsel_tier = "new",
                          dissent_level = "none", cite_bucket = "0", word_band = "6k+")

# How many dissents the petition cites in a parenthetical -- "(Stevens, J.,
# dissenting)" -- overwhelmingly this Court's (n_dissent_cite). A proxy for how
# well-researched the petition is, not a fact about the court below; the page
# says "cites". Unresolved is "0", as at training.
CITE_LEVELS <- c("0", "1-2", "3-10", "11+")
cite_bucket <- function(n) {
  n <- suppressWarnings(as.integer(n)); n[is.na(n)] <- 0L
  ifelse(n == 0L, "0", ifelse(n <= 2L, "1-2", ifelse(n <= 10L, "3-10", "11+")))
}

# The petition-size cues. An unresolved petition (no entry in the signals cache,
# or a PDF that yielded no text; no certificate docketed, or one that did not
# parse) is "0" dissents and an "unknown" word band -- the same defaults at
# training and at serve time, which is the property that matters (see the
# elite_counsel note above).
# The dissent read, one ordered cue: no dissent below (whatever the petition
# says about other courts' dissents -- the mention count does not separate
# there), else a dissent below with the count nested under it. "none" is the
# reference. Absence (no cue resolved) is "none", the same default as training.
DISSENT_LEVELS <- c("none", "below", "below3-10", "below11+")
dissent_level <- function(dissent_below, n_dissent) {
  n <- suppressWarnings(as.integer(n_dissent)); n[is.na(n)] <- 0L
  below <- !is.na(dissent_below) & as.logical(dissent_below)
  out <- ifelse(!below, "none",
         ifelse(n <= 2L, "below", ifelse(n <= 10L, "below3-10", "below11+")))
  as.character(out)
}

# The entity typer's "other" respondent -- an empty caption, almost always an
# "In re" mandamus petition that court_below OTHER already describes -- folds
# into the reference at BOTH training and serve time (see model_frame()).
fold_resp_other <- function(x) ifelse(!is.na(x) & x == "other", "individual", x)
# Bands against the 9,000-word limit of Rule 33.1(g): a petition well under it,
# one at half, and the full-length petition (the reference: the ordinary one).
#
# Until 2026-09-16 there was a fourth band, "9k+", cut LEFT-closed at 9,000 --
# so a petition certified at exactly 9,000 words, the limit, which the Rule
# allows, read "over the limit", and 108 of the band's 129 training petitions
# were exactly that: the band measured "filled the limit to the word", the
# ordinary well-resourced petition, not the 21 that actually exceeded it (a
# motion to exceed granted, or a count that includes the excluded parts).
# Cut right-closed instead, those 21 stood alone: +1.30 on the logit, SE 0.98,
# p = 0.19 -- a 3.7x odds ratio the page would have announced as "weights this
# up for a petition over the limit" on the strength of 21 rows spanning odds
# of 0.5x to 26x. So the top band is open: full length and over-length are
# one level, and an over-length petition carries no separate weight. (An
# over-length flag is a thing to measure again when there are a few hundred
# of them, not before.)
WORD_BREAKS <- c(0, 3000, 6000, Inf)
WORD_LABELS <- c("<3k", "3-6k", "6k+")
# Right-closed, so 3,000 and 6,000 belong to the band they close.
word_band <- function(words) {
  w <- suppressWarnings(as.numeric(words))
  out <- as.character(cut(w, WORD_BREAKS, labels = WORD_LABELS, right = TRUE,
                          include.lowest = TRUE))
  out[is.na(w)] <- "unknown"
  out
}

# Training frame: paid, resolved (any outcome but pending), complete predictors. Residual
# levels that would separate the likelihood (the "OTHER" court bucket has zero
# grants; the empty-caption entity "other" is a handful of cases) are lumped
# into a neighboring low-rate level so glm coefficients stay finite. The raw
# extractors keep the granular levels; only model fitting lumps.
# REMOVED: lump_model_levels(). It folded `court_below == "OTHER"` into STATE and
# the entity "other" levels into "individual", ostensibly to keep glm coefficients
# finite. It did real damage instead. STATE is the *reference* level, so an
# "OTHER" court contributed exactly 0 log-odds -- an "In re __" mandamus petition
# (0 grants in 312) was scored as an ordinary state-court case and published at
# ~10.4% where ~3.5% is honest, across 1,721 live-served rows. Likewise
# resp_type "other" (1 grant in 221, the same "In re" petitions with no named
# respondent) was scored as "individual", the highest-rate respondent class.
# Aggregate AUC cannot see any of this -- 300-odd rows carrying one grant have no
# leverage -- which is why it survived. Separation is now handled where it
# belongs, in the estimator: see firth_fit().
model_frame <- function(corpus, features) {
  df <- corpus |>
    filter(type == "paid", !is.na(label)) |>
    mutate(relist_bucket = relist_bucket(n_relists),   # bucketed from the raw counts
           amicus_bucket = amicus_bucket(n_amicus_cert))
  # The size buckets need the raw signal columns, which a corpus cache built
  # before 2026-09-11 does not carry. Fail here rather than fit on a frame that
  # silently lacks the feature (drop_na() would empty it, and the aliasing guard
  # would report the wrong cause).
  if (any(c(PETITION_SIZE_FEATURES, "dissent_level") %in% features)) {
    miss <- setdiff(c("n_dissent", "n_dissent_cite", "words"), names(df))
    if (length(miss))
      stop("training frame lacks ", paste(miss, collapse = ", "),
           " -- the corpus/panel cache predates the size features; delete ",
           "data-raw/cert_corpus.rds and data-raw/cert_panel.rds and rebuild.")
    df <- df |> mutate(dissent_level = dissent_level(dissent_below, n_dissent),
                       cite_bucket = cite_bucket(n_dissent_cite),
                       word_band = word_band(words))
  }
  # The v2 cues and the v4 fixes (MODEL_SIGNALS_VERSION) live in the signals
  # file, not the code: a corpus/panel cache assembled before the file was
  # re-enriched still holds the old readings, under the same names, and would
  # fit on them without a murmur. So every petition-text feature requires the
  # frame's resolved petitions to be at that version.
  if (any(c(PETITION_SIGNAL_FEATURES, "cite_bucket", "gvr_ask") %in% features)) {
    if (!"sig_v" %in% names(df))
      stop("training frame lacks sig_v -- the corpus/panel cache predates the v2 ",
           "cues; delete data-raw/cert_corpus.rds and data-raw/cert_panel.rds and rebuild.")
    v <- df$sig_v[!is.na(df$sig_v)]
    cur <- if (length(v)) mean(v >= MODEL_SIGNALS_VERSION) else 0
    if (cur < 0.99)
      stop(sprintf("only %.0f%% of the frame's resolved petitions are at signals v%d; ",
                   100 * cur, MODEL_SIGNALS_VERSION),
           "re-run enrich-petitions.yml (it re-extracts entries below ",
           "PETITION_SIGNALS_VERSION), then delete the corpus/panel caches and rebuild.")
  }
  # gvr_ask is a v3 signal. A corpus/panel cache from before it has no column;
  # one assembled from a signals file that was not re-enriched has the column
  # but NA where the extractor never ran, and the assembler's coalesce() would
  # fit that as "asks for nothing" -- the absent-cue-reads-as-outcome trap the
  # GVR model's feature note describes. Both fail here, by name.
  if ("gvr_ask" %in% features) {
    if (!"gvr_ask" %in% names(df))
      stop("training frame lacks gvr_ask -- the corpus/panel cache predates ",
           "petition signals v3; delete data-raw/cert_corpus.rds and ",
           "data-raw/cert_panel.rds and rebuild.")
    if (!"gvr_ask_measured" %in% names(df) || mean(df$gvr_ask_measured) < 0.85)
      stop("gvr_ask is measured for ",
           if ("gvr_ask_measured" %in% names(df)) sprintf("%.0f%%", 100 * mean(df$gvr_ask_measured)) else "none",
           " of the frame; re-run enrich-petitions.yml (it re-extracts entries ",
           "below PETITION_SIGNALS_VERSION) and rebuild the caches.")
  }
  # The "In re" triplet (2026-09-16). A mandamus petition with no lower court
  # was three dummies at once -- court_below OTHER, resp_type "other" (no named
  # respondent) and gap_na (no judgment date) -- correlated 0.60 to 0.82, each
  # with a standard error of 1.4 to 1.7. It is one fact. court_below OTHER
  # carries it alone: gap_na means "a lower court, and no judgment date", which
  # is its own signal (199 rows, 12.6% granted -- the cert-before-judgment
  # shape), and the 228 "other" respondents fold into the reference, 220 of
  # them being those same mandamus petitions. Recomputed here rather than read
  # from the cache, which predates the change; petition_features() and
  # score_case() do the same at serve time.
  df <- df |> mutate(gap_na = is.na(days_lower_gap) & court_below != "OTHER",
                     resp_type = fold_resp_other(resp_type))
  for (v in names(FACTOR_REFERENCES)) if (v %in% features)
    df[[v]] <- relevel(factor(df[[v]]), ref = FACTOR_REFERENCES[[v]])
  df |>
    select(dkt, term_year, label, all_of(features)) |>
    tidyr::drop_na()
}

# Firth-penalised logistic (Jeffreys prior), hand-rolled in base R: the CI runner
# has no logistf/brglm2, and the deployed artifact must stay a plain glm so
# strip_glm() / model.matrix() / score_features() keep working untouched.
#
# This exists because lump_model_levels() is gone (see model_frame()). Once
# `court_below == "OTHER"` is a real level it is a genuine 0-grants-in-312 cell
# -- "In re __" mandamus petitions with no lower court -- and an unpenalised glm
# drives its coefficient to -19 with an SE of ~4,000. Firth gives a finite
# -3.5 (SE 1.7). Un-lumping WITHOUT Firth is measurably worse than the status quo
# (LOTO calibration slope 0.927 vs 0.947); with it, aggregate metrics are
# unchanged (LOTO AUC 0.9305 vs 0.9301) and the separated cell becomes honest.
#
# Score equation: U_j = sum_i [y_i - p_i + h_i(1/2 - p_i)] x_ij, where h is the
# diagonal of the weighted hat matrix. Validated against logistf to ~2e-8.
firth_fit <- function(X, y, maxit = 100L, tol = 1e-10, weights = NULL) {
  # Prior weights (the day model, R/cert_daily.R: each petition weighs 1 across
  # its pending-day rows) enter the information matrix and the score alike, as
  # in logistf. NULL is the unweighted fit, unchanged.
  pw <- if (is.null(weights)) rep(1, length(y)) else weights
  b <- rep(0, ncol(X))
  for (it in seq_len(maxit)) {
    eta <- as.vector(X %*% b)
    p <- plogis(eta)
    w <- pmax(pw * p * (1 - p), .Machine$double.eps)
    R <- tryCatch(chol(crossprod(X * w, X)), error = function(e) NULL)
    if (is.null(R)) stop("firth_fit: information matrix is not positive definite")
    Q <- backsolve(R, t(X * sqrt(w)), transpose = TRUE)
    h <- colSums(Q^2)                                  # hat diagonal
    U <- crossprod(X, pw * (y - p) + h * (0.5 - p))
    step <- as.vector(backsolve(R, backsolve(R, U, transpose = TRUE)))
    # Step-halve if the update overshoots -- separated cells can take huge first
    # steps before the penalty bites.
    if (max(abs(step)) > 10) step <- step * (10 / max(abs(step)))
    b <- b + step
    if (max(abs(step)) < tol) break
  }
  list(coefficients = b, vcov = chol2inv(R), iter = it)
}

# `weights` names a column of `train` holding prior weights; NULL fits unweighted.
fit_logit <- function(train, features, firth = TRUE, weights = NULL) {
  form <- reformulate(features, response = "label")
  train$.pw <- if (is.null(weights)) 1 else train[[weights]]
  m <- suppressWarnings(glm(form, data = train, family = binomial(), weights = .pw))
  if (!firth) return(m)
  keep <- !is.na(coef(m))        # aliased columns: fit_cert_model errors on these
  X <- model.matrix(m)[, keep, drop = FALSE]
  ff <- firth_fit(X, m$y, weights = if (is.null(weights)) NULL else m$prior.weights)
  cf <- coef(m); cf[keep] <- ff$coefficients
  m$coefficients <- cf
  # Keep the Firth information matrix: it is the right basis for a published
  # interval, and it is p-by-p (a few KB) rather than n-by-p.
  m$firth_vcov <- ff$vcov
  m$firth <- TRUE
  m
}

# Drop the n-sized components (model frame, residuals, fitted values) and the
# captured environments a glm carries, so a saved model stays small and doesn't
# serialize the training data. Point prediction + model.matrix (for the cue
# explainer) still work from coefficients / terms / xlevels.
strip_glm <- function(m) {
  m$model <- NULL; m$residuals <- NULL; m$fitted.values <- NULL
  m$effects <- NULL; m$weights <- NULL; m$prior.weights <- NULL
  m$y <- NULL; m$linear.predictors <- NULL; m$na.action <- NULL; m$data <- NULL
  # The deployed scoring path computes the linear predictor from the design
  # matrix and coefficients directly (see score_features), never predict.glm,
  # so the n-by-p qr factorization is dead weight -- drop it. This is the bulk
  # of a fitted glm's size.
  m$qr <- NULL
  # Re-root (not empty) the formula/terms environments: model.frame() evaluates
  # in them and needs base functions, but we don't want to retain the original
  # (data-carrying) calling environment. baseenv() gives both.
  attr(m$terms, ".Environment") <- baseenv()
  if (!is.null(m$formula)) attr(m$formula, ".Environment") <- baseenv()
  m
}

# Leave-one-term-out predictions: each term is scored by a model trained on the
# OTHER terms, giving an out-of-time prediction for every petition. Used both to
# report honest performance and to fit the calibrator.
loto_predict <- function(mf, features) {
  terms <- sort(unique(mf$term_year))
  preds <- rep(NA_real_, nrow(mf))
  for (t in terms) {
    tr <- mf[mf$term_year != t, ]; te <- which(mf$term_year == t)
    m <- fit_logit(tr, features)
    preds[te] <- predict(m, newdata = mf[te, ], type = "response")
  }
  preds
}

# Platt scaling: recalibrate raw probabilities via a 1-D logistic on the logit.
# The logit is precomputed into a plain column `z` so the fitted formula is
# `y ~ z` (no namespaced function), which keeps it safe to strip_glm().
fit_platt <- function(y, p) {
  z <- qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6))
  glm(y ~ z, family = binomial(), data = data.frame(y = y, z = z))
}
# Out-of-fold calibrated predictions, for REPORTING only. fit_cert_model used to
# fit the Platt map on the out-of-term predictions and then score the very same
# rows, which pins the reported calibration slope to 1.000 and the intercept to
# 0.000 by construction -- the table could not detect miscalibration even in
# principle. Here each term is calibrated by a map fitted on the other terms.
# The DEPLOYED calibrator is still fitted on all terms; only the honesty of the
# published diagnostics changes.
loto_platt <- function(label, raw, term_year) {
  out <- rep(NA_real_, length(raw))
  for (t in unique(term_year)) {
    te <- term_year == t
    if (sum(label[!te] == 1, na.rm = TRUE) < 2) next   # need both classes to fit
    out[te] <- apply_platt(fit_platt(label[!te], raw[!te]), raw[te])
  }
  out
}

apply_platt <- function(cal, p) {
  z <- qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6))
  co <- coef(cal)                       # intercept + slope on z; computed
  as.numeric(plogis(co[[1]] + co[[2]] * z))   # directly, so no qr needed
}

# Fit the deployable model: refit on ALL terms, and fit a Platt calibrator on
# out-of-term predictions so the stored probabilities are honest. Returns the
# glm, the calibrator, the feature set, the training base rate, and the
# out-of-time metrics.
# Terms complete enough to contribute an honest base rate. A term still resolving
# supplies mostly fast denials and few slow grants (median days to disposition:
# denied 70, granted 128, GVR 193), so it drags the pooled rate down. OT2024 was
# 23.8% pending at its snapshot against 0.0-1.7% for every closed term. This
# matters beyond training because describe_forecast() prints the base rate to
# readers and every published `lift` divides by it. Same 1.5% rule the funnel
# baselines already use.
complete_terms <- function(corpus, max_pending = 0.015) {
  paid <- corpus |> filter(type == "paid")
  # A frame with no pending rows AT ALL cannot answer this question -- the
  # at-risk panel drops pending petitions by construction, so every term would
  # look complete and the censoring guard would silently pass. Say so rather
  # than return a confidently wrong answer.
  if (nrow(paid) == 0 || !any(paid$outcome == "pending")) {
    warning("complete_terms(): this frame contains no pending petitions, so term ",
            "completeness cannot be assessed from it. Pass `complete =` explicitly ",
            "(e.g. complete_terms(<the disposition corpus>)).", call. = FALSE)
    return(character(0))
  }
  paid |>
    group_by(term_year) |>
    summarise(pending = mean(outcome == "pending"), .groups = "drop") |>
    filter(pending <= max_pending) |>
    pull(term_year)
}

# How much the cues overlap, measured on the training frame at every fit and
# printed by the trainer, so a drift shows up at retrain time and not on a case
# page. Two readings:
#   * the generalised VIF per feature (Fox & Monette), scaled to a per-coefficient
#     figure comparable to sqrt(VIF): above 2 is notable, above 3 high. Measured
#     2026-09-16 the design was mild -- every feature under 2, condition number
#     4.7 -- so the coefficients ARE estimable;
#   * each feature's coefficients fitted ALONE against JOINTLY. This is where the
#     overlap actually lives: counsel_tier won read 2.58 alone and 1.38 jointly,
#     and dissent_bucket 1-2 read +0.46 alone and -0.18 jointly, a sign flip the
#     page then published as a reason. A term whose joint sign disagrees with its
#     sign alone (and whose alone effect is not negligible) is UNSTABLE: its
#     partial effect is an artefact of what sits beside it, and describe_forecast()
#     leaves it out of the reasons it names. The model still uses it -- the
#     prediction is the sum, and that is protected -- only the attribution is.
# Returns list(gvif = data.frame, terms = data.frame, unstable = character).
collinearity_report <- function(mf, features, joint = NULL, flip_min = 0.2) {
  form <- reformulate(features, response = "label")
  X <- model.matrix(form, mf)
  asg <- attr(X, "assign")[-1]; X <- X[, -1, drop = FALSE]
  labs <- attr(terms(form), "term.labels")
  gvif <- data.frame(feature = labs, df = NA_integer_, gvif = NA_real_, scaled = NA_real_)
  R <- suppressWarnings(cor(X))
  if (all(is.finite(R))) {
    ld <- function(M) if (!length(M)) 0 else determinant(M, logarithm = TRUE)$modulus[1]
    for (j in seq_along(labs)) {
      i <- which(asg == j); o <- setdiff(seq_len(ncol(X)), i)
      g <- exp(ld(R[i, i, drop = FALSE]) + ld(R[o, o, drop = FALSE]) - ld(R))
      gvif$df[j] <- length(i); gvif$gvif[j] <- g; gvif$scaled[j] <- g^(1 / (2 * length(i)))
    }
  }
  if (is.null(joint)) joint <- fit_logit(mf, features)
  cj <- coef(joint)
  rows <- lapply(features, function(f) {
    nm <- grep(paste0("^", f), names(cj), value = TRUE)
    if (!length(nm)) return(NULL)
    ca <- coef(fit_logit(mf, f))[nm]
    data.frame(feature = f, term = nm, alone = unname(ca), joint = unname(cj[nm]))
  })
  tm <- do.call(rbind, rows)
  tm$flip <- is.finite(tm$alone) & is.finite(tm$joint) &
    sign(tm$alone) != sign(tm$joint) & abs(tm$alone) >= flip_min
  list(gvif = gvif[order(-gvif$scaled), ], terms = tm, unstable = tm$term[tm$flip])
}

print_collinearity <- function(rep, target = "") {
  message("Collinearity [", target, "]: scaled GVIF, highest first")
  g <- rep$gvif
  message(paste(sprintf("  %-16s df=%-2d GVIF=%6.2f  scaled=%.2f", g$feature, g$df, g$gvif, g$scaled),
                collapse = "\n"))
  message("Coefficients alone vs joint (flip = sign disagrees, |alone| >= 0.2):")
  t <- rep$terms
  message(paste(sprintf("  %-26s alone=%6.2f  joint=%6.2f%s", t$term, t$alone, t$joint,
                        ifelse(t$flip, "  FLIP", "")), collapse = "\n"))
  if (length(rep$unstable))
    message("  UNSTABLE (kept in the model, left out of the page's reasons): ",
            paste(rep$unstable, collapse = ", "))
  else message("  no unstable terms")
}

fit_cert_model <- function(corpus, features = BASELINE_FEATURES, target = "grant",
                           complete = NULL) {
  mf <- model_frame(corpus, features)
  # Fit on every term; measure the base rate only on the complete ones. `complete`
  # must be supplied when `corpus` is the at-risk panel, which has no pending rows
  # to infer completeness from.
  ct <- if (!is.null(complete)) complete else suppressWarnings(complete_terms(corpus))
  br <- if (length(ct)) mf$term_year %in% ct else rep(TRUE, nrow(mf))
  if (!any(br)) br <- rep(TRUE, nrow(mf))
  base_rate <- mean(mf$label[br])
  message("Base rate: ", sprintf("%.3f%%", 100 * base_rate), " over ",
          length(ct), " complete term(s); ", sum(!br), " row(s) from incomplete ",
          "terms excluded from the rate (but kept in the fit)")
  message("Model frame [", target, "]: ", nrow(mf), " paid petitions, ",
          sum(mf$label), " positives (", round(100 * mean(mf$label), 2), "%)")
  raw <- loto_predict(mf, features)
  cal <- fit_platt(mf$label, raw)                 # the deployed calibrator
  cal_oof <- loto_platt(mf$label, raw, mf$term_year)   # honest, for reporting
  metrics_raw <- binary_metrics(mf$label, raw)
  metrics_cal <- binary_metrics(mf$label, cal_oof)
  final <- fit_logit(mf, features)
  # A feature that is constant in the training frame aliases to an NA coefficient
  # and then contributes exactly zero at serve time, silently -- which is how
  # `elite_counsel` shipped dead in all three models for months while being
  # documented as a driver. Fail the build instead.
  # Mean design row, stored so score_features() can centre its cue attribution on
  # the population rather than on the reference level. p numbers, a few hundred
  # bytes.
  xbar <- colMeans(model.matrix(final))
  aliased <- names(which(is.na(coef(final))))
  if (length(aliased))
    stop("aliased (NA) coefficient(s) -- feature is constant or collinear in the ",
         "training frame, and would contribute nothing at serve time: ",
         paste(aliased, collapse = ", "))
  col <- collinearity_report(mf, features, joint = final)
  print_collinearity(col, target)
  structure(list(
    glm = strip_glm(final), calibrator = strip_glm(cal), features = features,
    target = target, xlevels = final$xlevels, base_rate = base_rate, xbar = xbar,
    # Terms whose partial-effect sign is an artefact of the cues beside them:
    # scored, never named as a reason (see collinearity_report).
    unstable = col$unstable, collinearity = col[c("gvif", "terms")],
    metrics = metrics_raw, metrics_calibrated = metrics_cal,
    calibration = calibration_table(mf$label, cal_oof),
    loto = tibble(dkt = mf$dkt, term_year = mf$term_year,
                  label = mf$label, pred = cal_oof)
  ), class = "cert_model")
}

# A strictly forward-looking check: train on all terms before the last, test on
# the last term (the closest thing to real deployment).
forward_eval <- function(corpus, features = BASELINE_FEATURES) {
  mf <- model_frame(corpus, features)
  last <- max(mf$term_year)
  tr <- mf[mf$term_year < last, ]; te <- mf[mf$term_year == last, ]
  m <- fit_logit(tr, features)
  p <- predict(m, newdata = te, type = "response")
  c(list(test_term = last), binary_metrics(te$label, p))
}

# Rolling origin: score Term t with a model that saw only Terms before t, for
# every t with at least `min_train` Terms behind it. LOTO is out-of-FOLD -- it
# lets later Terms inform earlier predictions -- and this is the out-of-TIME
# check it is measured against.
#
# The deployment recipe is replayed inside each origin: the logit is fitted on
# the earlier Terms, the Platt map on leave-one-term-out predictions WITHIN
# those Terms, and Term t is scored through both. Calibrating on anything that
# had seen Term t would not be rolling origin.
#
# Both schemes are reported on the SAME rows (the Terms rolling origin can
# score), because the first Terms have no out-of-time prediction and a gap
# between two different row sets measures the rows.
#
# This lived only in a hand-run script until 2026-11, and the doc quoted its
# result: "within 0.003 AUC" for months with no harness behind it, then a
# figure measured two days before a retrain. The trainer runs it now and the
# gap is a fact in data/model_facts.json. It is NOT stored in the model
# artifacts: every case page's manifest key hashes those.
#
# `mf` is a model_frame(); `loto` its calibrated leave-one-term-out predictions
# if the caller already has them (fit_cert_model()'s $loto$pred), else they are
# recomputed. Costs about as much again as the LOTO it is compared with.
rolling_origin_eval <- function(mf, features, loto = NULL, min_train = 2L) {
  terms <- sort(unique(mf$term_year))
  if (length(terms) <= min_train)
    stop("rolling_origin_eval(): ", length(terms), " Term(s) is not enough to hold any out")
  origins <- terms[-seq_len(min_train)]
  if (is.null(loto))
    loto <- loto_platt(mf$label, loto_predict(mf, features), mf$term_year)
  stopifnot(length(loto) == nrow(mf))
  ro <- rep(NA_real_, nrow(mf))
  for (t in origins) {
    tr <- mf[mf$term_year < t, ]; te <- which(mf$term_year == t)
    # Early origins train on two or three Terms, where a rare level can be
    # empty: the warnings are about those fits, not the deployed one.
    m  <- suppressWarnings(fit_logit(tr, features))
    pl <- fit_platt(tr$label, suppressWarnings(loto_predict(tr, features)))
    ro[te] <- apply_platt(pl, suppressWarnings(predict(m, newdata = mf[te, ], type = "response")))
  }
  on <- mf$term_year %in% origins
  stopifnot(!anyNA(ro[on]))
  list(origins = origins,
       loto_all = binary_metrics(mf$label, loto),        # every row: what the artifact stores
       loto = binary_metrics(mf$label[on], loto[on]),    # the rows both schemes score
       ro   = binary_metrics(mf$label[on], ro[on]))
}

# ---- G2. discrete-time competing risks (the conference model) ------------------

# What happens to a petition AT a given conference is a four-way choice, not two
# independent binaries: {granted, gvr, denied, relisted}. Modelling it that way
# fixes two things the enhanced+gvr pair cannot.
#
#   1. Coherence. p_grant and p_gvr came from separately-fitted, separately-
#      Platt-scaled binaries with different denominators, and summed above 1 on
#      real published rows (140 of 16,333 before the at-risk retarget, 49 after,
#      max 1.36 -- i.e. an implied negative P(denied)). A softmax cannot do that.
#   2. It gives BOTH published quantities from one fit: the per-conference hazard
#      ("what happens on Friday") and, by forward recursion over future
#      conferences, the cumulative ("will this ever be granted").
#
# `denied` is the reference level. nnet is a base-recommended package, so it is
# already on the CI runner -- no new dependency.
# NOTE the conditioning, because this is the same move that made the old grant
# model publish P(grant | grant or deny) under a label that said P(grant):
# `dismissed` is NOT one of the four risks, so these probabilities are
# conditional on the petition not being dismissed. That is 84 of 16,333 panel
# rows (0.5%), and a Rule 46 dismissal is a settlement rather than a judgment on
# certiorari, so excluding it is defensible -- but it is a choice, not a fact,
# and it belongs in the methods note.
CONF_LEVELS <- c("denied", "relisted", "granted", "gvr")
# gvr_ask (2026-09-22): the docket page's "GVR risk" and the reports' GVR
# column are THIS model's per-conference hazard, not cert_model_gvr.rds --
# which conference_forecast() alone consumed, and nothing calls it. So the cue
# that fixed the binary model (#188) had to come here to reach a page.
# Leave-one-term-out on the panel, one-vs-rest at conference: GVR AUC 0.874 ->
# 0.893, AP 0.154 -> 0.168; grant 0.918 -> 0.919 / 0.276 -> 0.282. Fitted
# +1.57 on the GVR hazard and +0.54 on relisted (a petition asking to be held
# is, often, held), -0.19 on granted.
CONF_FEATURES <- c("conf_f", "phase", STRUCTURAL_FEATURES, PROCESS_FEATURES, "gvr_ask")

# Where in the Term a conference falls. The September "long conference" clears a
# summer's backlog and the late-June conferences clean up before recess; both
# behave nothing like an ordinary sitting. This matters for the HAZARD (when the
# Court acts) even though it was measured null for the terminal outcome, which is
# why it appears here and not in ENHANCED_FEATURES.
conference_phase <- function(d) {
  m <- as.integer(format(as.Date(d), "%m"))
  dplyr::case_when(is.na(m) ~ "fall", m == 9 ~ "long", m %in% c(10, 11) ~ "fall",
                   m %in% c(12, 1, 2) ~ "winter", m %in% c(3, 4, 5) ~ "spring",
                   m == 6 ~ "june", TRUE ~ "summer")
}

conf_model_frame <- function(panel) {
  # The same refusal as model_frame(): gvr_ask fitted on a panel where it was
  # not measured would learn that "nobody looked" means "not a GVR".
  if (!"gvr_ask_measured" %in% names(panel) || mean(panel$gvr_ask_measured) < 0.85)
    stop("conf_model_frame(): gvr_ask is measured for ",
         if ("gvr_ask_measured" %in% names(panel)) sprintf("%.0f%%", 100 * mean(panel$gvr_ask_measured)) else "none",
         " of the panel; re-run enrich-petitions.yml and rebuild data-raw/cert_panel.rds.")
  panel |>
    filter(type == "paid", conf_outcome %in% CONF_LEVELS) |>
    mutate(relist_bucket = relist_bucket(n_relists),
           amicus_bucket = amicus_bucket(n_amicus_cert),
           # The same structural read as model_frame() and petition_features():
           # the panel cache predates the "In re" fold (2026-09-16), and a
           # frame that kept the cached flag would train on one definition of
           # gap_na and be served another.
           gap_na = is.na(days_lower_gap) & court_below != "OTHER",
           resp_type = fold_resp_other(resp_type),
           conf_f = factor(pmin(conf_idx, 5L)),
           phase  = relevel(factor(conference_phase(conf_date)), ref = "fall"),
           y = factor(conf_outcome, levels = CONF_LEVELS)) |>
    { \(d) { for (v in names(FACTOR_REFERENCES)) if (v %in% names(d))
               d[[v]] <- relevel(factor(d[[v]]), ref = FACTOR_REFERENCES[[v]]); d } }() |>
    # n_relists is not a model term, but conference_cumulative() needs it to
    # advance relist_bucket as it rolls forward, so it is carried alongside.
    select(dkt, term_year, y, conf_idx, n_relists, all_of(CONF_FEATURES)) |>
    tidyr::drop_na()
}

# Drop the n-sized components a multinom carries, mirroring strip_glm(). Verified
# to leave predictions bit-identical.
strip_multinom <- function(m) {
  for (s in c("fitted.values", "residuals", "weights", "model", "Hessian", "data"))
    m[[s]] <- NULL
  attr(m$terms, ".Environment") <- baseenv()
  m
}

# The ridge penalty on the conference model's weights (nnet's `decay`).
#
# Until 2026-11 the model was unpenalised, and it was the one forecast surface
# with no calibration step. Out of time its hazards were over-dispersed --
# calibration slope 0.87 for granted-here and 0.72 for GVR-here on rolling
# origin, OT2019-24 -- and six of its cells were separated, sitting at
# coefficients of |9| to |17| that were wherever the optimiser stopped (pro se x
# granted -16.5; all three USDC_APPEAL contrasts). The logits get Firth for
# exactly this; the multinomial got nothing.
#
# Measured on rolling origin over the same 11,716 rows, against the shipped fit
# (paired petition-clustered bootstrap of the four-way log loss):
#
#   decay   log loss vs shipped          slope granted / GVR   GVR-here AP
#   0       --                            0.87 / 0.72           0.140
#   0.1     -0.0091 [-0.0140, -0.0049]    0.93 / 0.83           0.147
#   0.5     -0.0106 [-0.0166, -0.0056]    0.99 / 1.00           0.161
#   1       -0.0091 [-0.0157, -0.0037]    1.04 / 1.11           0.167
#   2       -0.0048 [-0.0120, +0.0012]    1.10 / 1.24           0.169
#   5       +0.0076 [-0.0006, +0.0144]    1.21 / 1.46           0.166
#
# So the over-dispersion WAS the overfit, and the penalty is the whole fix. A
# calibration map on top was measured and rejected: temperature, temperature
# plus offsets and a per-outcome map, each fitted on inner leave-one-term-out
# predictions, all land within 0.001 log loss of no map at decay 0.5 -- and on
# the unpenalised model the best of them (temperature, -0.0024 [-0.0054,
# +0.0001]) does a quarter of what the penalty does and leaves GVR at 0.85.
#
# The cost, and it is real: a section 1253 appeal is never "denied", which the
# unpenalised fit knew exactly and the penalty treats as an estimate. Those 41
# panel rows now carry ~14% P(denied here) against 0 observed, and their mean
# granted-here falls from 26.8% to 20.5%. They do not face a cert petition's
# outcome set; the honest fix is to take them out of this model, not to tune
# the penalty around them.
#
# Every model term is a 0/1 dummy, so one decay shrinks them on one scale. It
# shrinks the intercepts too, harmlessly at this size: mean granted-here 2.90%
# against 2.95% observed out of time.
CONF_DECAY <- 0.5

# The one place the conference multinomial is fitted: the deployed model and
# every out-of-sample refit go through it, so an evaluation cannot be of a
# different estimator than the one serving. Fails on non-convergence -- a
# stopped optimiser is how the separated cells got their old values.
fit_conference_multinom <- function(mf, decay = CONF_DECAY) {
  fit <- nnet::multinom(reformulate(CONF_FEATURES, response = "y"), data = mf,
                        trace = FALSE, maxit = 1000, decay = decay)
  if (!identical(fit$convergence, 0L))
    stop("fit_conference_multinom(): the optimiser did not converge in 1000 iterations")
  fit
}

fit_conference_model <- function(panel) {
  mf <- conf_model_frame(panel)
  fit <- fit_conference_multinom(mf)
  # -2 log likelihood at the fitted weights. NOT fit$deviance: under decay that
  # is twice the PENALISED criterion, and fit$AIC adds 2 x the parameter count
  # to it as though none were shrunk. Neither describes this model.
  p <- fit$fitted.values
  dev <- -2 * sum(log(p[cbind(seq_len(nrow(mf)), as.integer(mf$y))]))
  structure(list(model = strip_multinom(fit), features = CONF_FEATURES,
                 levels = CONF_LEVELS, xlevels = fit$xlevels, decay = CONF_DECAY,
                 n = nrow(mf), deviance = dev, rates = prop.table(table(mf$y))),
            class = "conf_model")
}

# Slope of a logistic recalibration of the forecast's logit (1 is calibrated;
# below 1 the high forecasts are too high and the low ones too low), and the
# calibration-in-the-large intercept with the slope held at 1.
calibration_slope <- function(y, p) {
  z <- qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6))
  c(slope = unname(coef(suppressWarnings(glm(y ~ z, family = binomial())))[2]),
    intercept = unname(coef(suppressWarnings(glm(y ~ 1 + offset(z), family = binomial())))[1]))
}

# Out-of-sample record of the conference hazards, granted-here and GVR-here:
# rolling origin (train on Terms < t, score t) and leave-one-term-out on the
# same rows. The trainer runs it and the results are facts in
# data/model_facts.json -- the scorecard's backtest yardstick reads them, so it
# cannot go on quoting the previous model's slope. `mf` is a conf_model_frame().
#
# The AUC interval is a petition-clustered bootstrap over the fixed predictions
# (a petition's conferences are resampled together), seeded so a rebuild of the
# facts for the same model is byte-identical.
conference_oos_eval <- function(mf, min_train = 2L, B = 500L, seed = 20261109L) {
  terms <- sort(unique(mf$term_year))
  if (length(terms) <= min_train)
    stop("conference_oos_eval(): ", length(terms), " Term(s) is not enough to hold any out")
  origins <- terms[-seq_len(min_train)]
  pred <- function(fit, te) {
    p <- predict(fit, newdata = te, type = "probs")
    if (is.null(dim(p))) p <- matrix(p, nrow = 1)
    stopifnot(identical(fit$lev, CONF_LEVELS)); colnames(p) <- CONF_LEVELS
    p
  }
  on <- which(mf$term_year %in% origins)
  ro <- lo <- matrix(NA_real_, nrow(mf), length(CONF_LEVELS), dimnames = list(NULL, CONF_LEVELS))
  for (t in origins) {
    te <- which(mf$term_year == t)
    # Early origins train on two or three Terms, where a rare level can be
    # empty: the warnings are about those fits, not the deployed one.
    ro[te, ] <- suppressWarnings(pred(fit_conference_multinom(mf[mf$term_year < t, ]), mf[te, ]))
    lo[te, ] <- suppressWarnings(pred(fit_conference_multinom(mf[mf$term_year != t, ]), mf[te, ]))
  }
  stopifnot(!anyNA(ro[on, ]), !anyNA(lo[on, ]))
  d <- mf[on, ]; pet <- split(seq_along(on), d$dkt)
  one <- function(level, P) {
    y <- as.integer(d$y == level); p <- P[on, level]
    m <- binary_metrics(y, p); cs <- calibration_slope(y, p)
    top <- order(p, decreasing = TRUE)[seq_len(max(1L, round(0.10 * length(p))))]
    pc <- pmin(pmax(p, 1e-6), 1 - 1e-6)
    c(m, list(mean = mean(p), slope = cs[["slope"]], intercept = cs[["intercept"]],
              brier_skill = 1 - m$brier / (m$base_rate * (1 - m$base_rate)),
              logloss = -mean(y * log(pc) + (1 - y) * log(1 - pc)),
              top10_recall = sum(y[top]) / sum(y)))
  }
  out <- list(origins = origins, n_frame = nrow(mf))
  set.seed(seed)
  draws <- replicate(B, unlist(pet[sample.int(length(pet), length(pet), replace = TRUE)], use.names = FALSE),
                     simplify = FALSE)
  for (level in c("granted", "gvr")) {
    r <- one(level, ro); y <- as.integer(d$y == level); p <- ro[on, level]
    ci <- stats::quantile(vapply(draws, function(i) auc_roc(y[i], p[i]), numeric(1)), c(0.025, 0.975), na.rm = TRUE)
    r$auc_lo <- ci[[1]]; r$auc_hi <- ci[[2]]
    out[[level]] <- list(ro = r, loto = one(level, lo))
  }
  out
}

# Per-conference hazards for a frame of conference rows: an n-by-4 matrix.
conference_hazards <- function(model, newdata) {
  # nnet must be LOADED, not merely installed: predict() on a multinom object
  # dispatches to predict.multinom, which is only registered once the namespace
  # is loaded. Fitting calls nnet::multinom and loads it as a side effect, so
  # this never fails in a training session -- but a render session only readRDS()s
  # the artifact, and there predict() found no method, every hazard call failed
  # through the caller's tryCatch, and the whole Grant column silently became NA.
  # requireNamespace() loads it; stop() rather than degrade, because a missing
  # column is exactly the failure mode that is hard to notice.
  if (!requireNamespace("nnet", quietly = TRUE))
    stop("conference_hazards(): package 'nnet' is required to score the ",
         "conference model (predict.multinom).", call. = FALSE)
  for (v in intersect(names(model$xlevels), names(newdata)))
    newdata[[v]] <- factor(newdata[[v]], levels = model$xlevels[[v]])
  p <- predict(model$model, newdata = newdata, type = "probs")
  if (is.null(dim(p))) p <- matrix(p, nrow = 1)
  # predict.multinom takes its column names from $fitted.values, which
  # strip_multinom() drops -- so the matrix comes back unnamed. The column order
  # is the fitted level order, which is CONF_LEVELS; assert that rather than
  # trust it silently, because a mislabelled column would swap "granted" for
  # "denied" on a public page without erroring anywhere.
  stopifnot(ncol(p) == length(model$levels),
            identical(model$model$lev, model$levels))
  colnames(p) <- model$levels
  stopifnot(max(abs(rowSums(p) - 1)) < 1e-6)
  p
}

# Cumulative P(eventual grant / GVR) by rolling the hazards forward over future
# conferences: at each step the petition either resolves or is relisted, and if
# relisted it comes back one conference later with one more relist. Covariates
# other than the conference counters are held fixed -- we cannot know a future
# amicus brief, and assuming none is the conservative choice.
conference_cumulative <- function(model, newdata, horizon = 20L) {
  if (!all(c("conf_idx", "n_relists") %in% names(newdata)))
    stop("conference_cumulative(): newdata needs conf_idx and n_relists to roll ",
         "the conference counters forward.", call. = FALSE)
  n <- nrow(newdata)
  alive <- rep(1, n); cum_g <- rep(0, n); cum_v <- rep(0, n)
  nd <- newdata
  for (step in seq_len(horizon)) {
    h <- conference_hazards(model, nd)
    cum_g <- cum_g + alive * h[, "granted"]
    cum_v <- cum_v + alive * h[, "gvr"]
    alive <- alive * h[, "relisted"]
    if (max(alive) < 1e-4) break
    nd$conf_idx <- nd$conf_idx + 1L
    nd$conf_f <- factor(pmin(nd$conf_idx, 5L), levels = levels(factor(1:5)))
    nd$n_relists <- nd$n_relists + 1L
    nd$relist_bucket <- relist_bucket(nd$n_relists)
  }
  list(p_grant = cum_g, p_gvr = cum_v, p_unresolved = alive)
}

# ---- H. scoring + cue-breakdown explainer -------------------------------------

# Score a feature row with a fitted cert_model, returning the calibrated
# probability and the raw log-odds contribution of each predictor (relative to
# the model's reference level), sorted by magnitude -- the "which cues fired"
# explanation shown to the reader.
score_features <- function(model, newrow) {
  beta <- coef(model$glm)
  beta[is.na(beta)] <- 0            # aliased terms contribute nothing (as predict.glm)
  # Build the one-row design matrix once; the linear predictor and the per-cue
  # contributions both come from it, so we never call predict.glm (and the
  # stored model needs no qr).
  mm <- model.matrix(delete.response(terms(model$glm)), data = newrow,
                     xlev = model$xlevels, contrasts.arg = model$glm$contrasts)
  x <- mm[1, names(beta), drop = TRUE]
  eta <- sum(x * beta)
  raw <- plogis(eta)                                 # logit link inverse
  prob <- apply_platt(model$calibrator, raw)

  # Wald interval on the linear predictor, pushed through the link and the same
  # calibrator as the point estimate. This costs nothing: a Firth fit stores its
  # penalised information matrix, and a plain glm keeps $R (p-by-p, a few KB)
  # through strip_glm() -- so no retrain and no larger artifact. It matters
  # because the pages publish a bare integer percent: the measured two-level
  # bootstrap interval around a 46% estimate runs roughly [22%, 70%], and around
  # 0.7% it is under a point wide. One number cannot convey both.
  V <- model$glm$firth_vcov
  if (is.null(V) && !is.null(model$glm$R))
    V <- tryCatch(chol2inv(model$glm$R), error = function(e) NULL)
  se_eta <- NA_real_; ci <- c(NA_real_, NA_real_)
  if (!is.null(V) && is.matrix(V) && nrow(V) == length(x)) {
    se_eta <- sqrt(max(0, as.numeric(crossprod(x, V %*% x))))
    ci <- apply_platt(model$calibrator, plogis(eta + c(-1.96, 1.96) * se_eta))
  }
  # Cue contributions are centred on the POPULATION MEAN design row, not on the
  # reference level. Against the reference (a private individual, a state court
  # below) every federal case showed a large positive cue for its own circuit
  # merely for not being a state case -- 68.9% of the explanations that were
  # shown led with a circuit dummy, and describe_forecast() had to suppress the
  # driver list entirely below 0.85x lift to stop it reading as a grant signal on
  # unremarkable cases. Centred, a contribution is positive only when the factor
  # is genuinely above average, and the contributions sum to logit(p) minus the
  # mean linear predictor, so they net to ~0 for an average petition.
  nonint <- names(beta) != "(Intercept)"
  xb <- model$xbar
  ctr <- if (!is.null(xb) && all(names(beta) %in% names(xb))) xb[names(beta)] else 0 * beta
  contrib <- (x[nonint] - ctr[nonint]) * beta[nonint]
  # Report only factors this petition ACTUALLY HAS. Centring makes every term
  # nonzero, including absent ones -- a petition that is not self-represented
  # picks up (0 - 0.255) * -4.67 = +1.19, which is true ("not being pro se
  # helps") but renders as "the model weights this up for a self-represented
  # petitioner", the exact opposite of the case's facts. FORECAST_CUE_PHRASES
  # names the factor and takes direction from the sign, so a cue may only be
  # shown when the factor is present. Magnitudes stay centred, so a cue now fires
  # only when the factor is genuinely above or below the population average
  # rather than merely different from the reference level.
  present <- x[nonint] != 0
  contrib <- contrib[present]
  contrib <- contrib[is.finite(contrib) & contrib != 0]
  cues <- tibble(term = names(contrib), log_odds = as.numeric(contrib)) |>
    arrange(desc(abs(log_odds)))
  list(prob = as.numeric(prob), raw = as.numeric(raw),
       base_rate = model$base_rate, lift = as.numeric(prob) / model$base_rate,
       se_eta = se_eta, ci_low = ci[[1]], ci_high = ci[[2]],
       cues = cues,
       # Carried so describe_forecast() can leave them out of the reasons.
       unstable = model$unstable %||% character())
}

# ---- forecast description (plain-English cue read) ----------------------------
# Human phrase for each model cue term. model.matrix names a factor level as
# "<var><level>" (reference level omitted), a logical as "<var>TRUE", a numeric
# as "<var>". Each phrase names ONLY the factor; the direction (raises vs lowers
# the forecast) comes from the sign of the cue's log-odds, so one phrase serves
# both. Covers the BASELINE cues (structural + petition signals) and the ENHANCED
# process cues, so the describer works for either model.
FORECAST_CUE_PHRASES <- c(
  "pet_typeus_fed"       = "a federal-government petitioner",
  "pet_typestate_local"  = "a state or local-government petitioner",
  "pet_typebusiness"     = "a business petitioner",
  "resp_typeus_fed"      = "a federal-government respondent",
  "resp_typestate_local" = "a state or local-government respondent",
  "resp_typebusiness"    = "a business respondent",
  "court_belowCA1"  = "a First Circuit decision below",
  "court_belowCA2"  = "a Second Circuit decision below",
  "court_belowCA3"  = "a Third Circuit decision below",
  "court_belowCA4"  = "a Fourth Circuit decision below",
  "court_belowCA5"  = "a Fifth Circuit decision below",
  "court_belowCA6"  = "a Sixth Circuit decision below",
  "court_belowCA7"  = "a Seventh Circuit decision below",
  "court_belowCA8"  = "an Eighth Circuit decision below",
  "court_belowCA9"  = "a Ninth Circuit decision below",
  "court_belowCA10" = "a Tenth Circuit decision below",
  "court_belowCA11" = "an Eleventh Circuit decision below",
  "court_belowCADC"  = "a D.C. Circuit decision below",
  "court_belowCAFED" = "a Federal Circuit decision below",
  "court_belowCAAF"  = "the Court of Appeals for the Armed Forces below",
  # NOT "certiorari before judgment" -- see court_bucket(). These are 28 U.S.C.
  # 1253 direct appeals from three-judge district courts, where the Court's
  # appellate jurisdiction is mandatory. Naming the mechanism correctly matters
  # on the page: a practitioner reading "cert before judgment" next to a 47%
  # estimate would rightly conclude the model did not know what it was looking at.
  "court_belowUSDC_APPEAL" = "a direct appeal from a three-judge district court (mandatory jurisdiction)",
  "court_belowFED_SPEC" = "a specialised federal court below",
  "court_belowOTHER" = "no court below (an original writ)",
  "counsel_tiersome"  = "counsel who has filed here before",
  "counsel_tiervet"   = "counsel with five or more prior petitions here",
  "counsel_tierwon"   = "counsel who has won certiorari before",
  "pro_seTRUE"        = "a self-represented petitioner",
  "gap_fast"          = "a petition filed soon after the judgment below",
  "dissent_belowTRUE" = "a dissent in the court below (flagged in the petition)",
  "split_arguedTRUE"  = "a circuit split argued in the petition",
  # The dissent count is mostly citations to this Court's own dissents, so the
  # phrase says "cites", not "has": it reads the petition's argument, not the
  # court below.
  # The baseline's one dissent cue (dissent_level); the at-risk model's
  # dissent_belowTRUE phrase stays above for that model.
  "dissent_levelbelow"      = "a dissent below",
  "dissent_levelbelow3-10"  = "a dissent below, cited three to ten times",
  "dissent_levelbelow11+"   = "a dissent below, cited more than ten times",
  # The v2 cues (2026-10-15). The dissent is one the petition reproduces or
  # argues; the citation count is its own cue, phrased as what it is.
  "dissent_below2TRUE" = "a dissent in the court below",
  "split_argued2TRUE"  = "a circuit split argued in the petition",
  "cite_bucket1-2"     = "a petition citing one or two dissents",
  "cite_bucket3-10"    = "a petition citing three to ten dissents",
  "cite_bucket11+"     = "a petition citing more than ten dissents",
  # From the Rule 33.1(h) certificate, against the 9,000-word limit.
  "word_band<3k"     = "a petition under 3,000 words",
  "word_band3-6k"    = "a petition of 3,000 to 6,000 words",
  "word_bandunknown" = "a petition with no word-count certificate on the docket",
  "relist_bucket1"   = "one relist",
  "relist_bucket2"   = "two relists",
  "relist_bucket3-4" = "three or four relists",
  "relist_bucket5+"  = "five or more relists",
  "amicus_bucket1"   = "one cert-stage amicus brief",
  "amicus_bucket2"   = "two cert-stage amicus briefs",
  "amicus_bucket3-4" = "three or four cert-stage amicus briefs",
  "amicus_bucket5+"  = "five or more cert-stage amicus briefs",
  "cvsgTRUE"               = "a call for the Solicitor General's views (CVSG)",
  "response_requestedTRUE" = "a requested response",
  # Phrased neutrally on purpose. Once reply_filed is in the model these two cues
  # change sign -- conditional on a reply having been filed, a bare opposition
  # brief is the weaker posture -- and describe_forecast() renders direction from
  # the coefficient's sign, so the wording has to read sensibly either way.
  "response_filedTRUE"     = "an opposition brief on the docket",
  "resp_waiverTRUE"        = "the respondent waiving its right to respond",
  "reply_filedTRUE"        = "a reply brief from the petitioner",
  "gvr_askTRUE"            = "a petition asking to be held, or vacated and remanded in light of another case"
)

# Turn a score_features() result into one model-faithful sentence: the forecast's
# lift over the base rate, then the factors the model weights up and down (biggest
# |log-odds| first, up to `top` each; cues below `eps` are dropped as negligible).
# Deterministic -- no model call, no network. Guardrails baked into the wording:
# probability + lift, never yes/no; "the model weights this up/down" (the cues are
# correlational weights, not causes); a lean, not a verdict. `include_prob` adds a
# leading "an N% forecast" for standalone use (off by default, since on the docket
# page the number is shown right above it).
#
# `base_of` names the population the base rate belongs to ("for a petition at
# conference"). A page that shows two models' numbers must say which base rate
# it means: the conference-stage headline's 7.8% sat beneath the at-filing 60%
# on 26-210 and read as that number's 4.9x, against the homepage's 4.1%.
describe_forecast <- function(score, top = 3L, eps = 0.05, include_prob = FALSE,
                              retrospective = FALSE, base_of = NULL) {
  if (is.null(score) || is.null(score$cues) || is.na(score$prob %||% NA_real_)) return("")
  pctd <- function(p) sprintf("%.1f%%", 100 * p)        # base rate (1 dp)
  pcti <- function(p) sprintf("%d%%", round(100 * p))   # forecast (integer)
  mult <- function(l) { r <- round(l, 1)
    if (abs(r - round(r)) < .05) sprintf("%d", round(r)) else sprintf("%.1f", r) }
  join <- function(x) { n <- length(x)
    if (n == 0) "" else if (n == 1) x[1]
    else if (n == 2) paste(x, collapse = " and ")
    else paste0(paste(x[-n], collapse = ", "), ", and ", x[n]) }
  cap1 <- function(s) if (nzchar(s)) paste0(toupper(substring(s, 1, 1)), substring(s, 2)) else s
  # On a decided case the note is a retrospective: past tense + "before the
  # decision" frame. On a pending case it's a live read (present tense).
  wv  <- if (retrospective) "weighted" else "weights"
  pre <- if (retrospective) "before the decision, " else ""

  lift <- score$lift; base <- pctd(score$base_rate)
  of <- if (length(base_of) && nzchar(base_of)) paste0(" ", base_of) else ""

  # Below the base rate, DON'T list the drivers. The per-cue log-odds are
  # measured against a very-low-grant reference profile (a private party, a
  # state court below), so almost any federal case shows a large positive "up"
  # cue for its circuit of origin -- which reads as a grant signal on a case the
  # model actually rates as unremarkable. Say that plainly instead.
  #
  # Two exceptions, both for the reader who knows the case. When one cue is
  # doing the pushing down (a 760-word GVR petition, a pro se filer), name it:
  # "well below" with no reason reads as a verdict on the merits. And when a
  # cue outside the court-of-origin set is strongly up, say it counts the other
  # way: Monsanto v. Dennis (26-139) was filed by counsel with 24 prior grants,
  # and the page said "no standout signals" while the model was weighting that
  # +1.2 -- true of the sum, false of the cues, and the reader could see the
  # name on the same page (2026-09-21).
  if (!is.na(lift) && lift <= 0.85) {
    lead <- paste0(pre, "well below the ", base, " base rate", of)
    if (include_prob) lead <- paste0(pre, pcti(score$prob), " — well below the ", base, " base rate", of)
    cu <- score$cues
    cu <- cu[is.finite(cu$log_odds) & !cu$term %in% (score$unstable %||% character()), , drop = FALSE]
    ph1 <- function(term) { v <- unname(FORECAST_CUE_PHRASES[term]); if (length(v) && !is.na(v)) v else NULL }
    dn <- cu[cu$log_odds <= -1, , drop = FALSE]
    dn <- if (nrow(dn)) ph1(dn$term[which.min(dn$log_odds)]) else NULL
    up <- cu[cu$log_odds >= 1.2 & !grepl("^court_below", cu$term), , drop = FALSE]
    up <- if (nrow(up)) ph1(up$term[which.max(up$log_odds)]) else NULL
    body <- if (!is.null(dn)) sprintf(": the model %s this down for %s", wv, dn)
            else ", with no standout signals pointing toward a grant"
    tail <- if (!is.null(up)) sprintf(", though %s %s the other way", up,
                                      if (retrospective) "counted" else "counts") else ""
    return(paste0(cap1(lead), body, tail, "."))
  }

  # At or above the base rate, name the real drivers (biggest |log-odds| first).
  lift_ph <- if (is.na(lift)) "" else
    if (lift >= 1.5)       sprintf("about %s× the %s base rate%s", mult(lift), base, of)
    else if (lift >= 1.15) sprintf("modestly above the %s base rate%s", base, of)
    else                   sprintf("roughly the %s base rate%s", base, of)   # 0.85 < lift < 1.15
  lead <- paste0(pre, if (include_prob && nzchar(lift_ph))
                        paste0(pcti(score$prob), " — ", lift_ph) else lift_ph)
  if (nzchar(lead)) lead <- paste0(cap1(lead), ".")

  cu <- score$cues
  cu <- cu[is.finite(cu$log_odds) & abs(cu$log_odds) >= eps, , drop = FALSE]
  # A term the trainer marked unstable -- its joint sign disagrees with its
  # sign alone -- is a partial effect the reader would misread as a fact about
  # the case. It stays in the sum; it is not named. See collinearity_report().
  if (length(score$unstable)) cu <- cu[!cu$term %in% score$unstable, , drop = FALSE]
  ph <- function(terms) { v <- unname(FORECAST_CUE_PHRASES[terms]); v[!is.na(v)] }
  up <- ph(head(dplyr::arrange(dplyr::filter(cu, log_odds > 0), dplyr::desc(log_odds))$term, top))
  dn <- ph(head(dplyr::arrange(dplyr::filter(cu, log_odds < 0), log_odds)$term, top))

  drv <- if (length(up) && length(dn))
      sprintf(" The model %s this up for %s, and down for %s.", wv, join(up), join(dn))
    else if (length(up)) sprintf(" The model %s this up for %s.", wv, join(up))
    else if (length(dn)) sprintf(" The model %s this down for %s.", wv, join(dn))
    else if (retrospective) " No single factor stood out." else " No single factor stands out."
  paste0(lead, drv)
}

# Convenience: score a raw case record (caption/lower/parties/...) at a given
# as-of date. Structural features always apply; process features are included
# only if the model uses them.
# The petition-derived cues as a one-row tibble, from a signals-cache entry (a
# named list: dissent_below, split_argued, n_dissent, pet_chars, and `words`
# when attach_word_counts() has merged the certified count in) or from nothing.
# Absence defaults exactly as training does -- FALSE, "0" dissents, "unknown"
# word band -- so a petition the cache has not resolved is scored as an
# unresolved petition was in training, not as a petition with no dissent.
signal_features <- function(signals = NULL) {
  g <- function(nm) if (!is.null(signals) && !is.null(signals[[nm]])) signals[[nm]] else NULL
  tibble(
    dissent_below  = isTRUE(g("dissent_below")),
    dissent_argued = isTRUE(g("dissent_argued")),
    enbanc_dissent = isTRUE(g("enbanc_dissent")),
    split_argued   = isTRUE(g("split_argued")),
    n_dissent      = as.integer(g("n_dissent") %||% NA),
    pet_chars      = as.numeric(g("pet_chars") %||% NA),
    # NULL must become a scalar NA here, or the bucket is length 0 and the
    # tibble has no rows.
    words          = as.integer(g("words") %||% NA),
    # v3 (2026-09-21): the petition asks to be held or GVR'd. NA from a v2
    # cache entry is FALSE here, the same default as an unresolved petition;
    # the serve-time caches refresh below-version entries so it is brief.
    gvr_ask        = isTRUE(g("gvr_ask")),
    dissent_level  = dissent_level(isTRUE(g("dissent_below")), g("n_dissent") %||% NA),
    # The v2 cues the models read (2026-10-15). An entry older than v4 reads
    # here as it was extracted; the serve-time caches re-extract below-version
    # entries on their next run (refresh_v1_entries), so that is brief.
    dissent_below2 = isTRUE(g("dissent_below2")),
    split_argued2  = isTRUE(g("split_argued2")),
    cite_bucket    = cite_bucket(g("n_dissent_cite") %||% NA),
    word_band      = word_band(g("words") %||% NA))
}

score_case <- function(model, caption, lower, parties, date, lower_date,
                       related, events = NULL, as_of = Sys.Date(), signals = NULL,
                       counsel_index = NULL) {
  f <- petition_features(caption, lower, parties, date, lower_date, related)
  # Counsel track record, as of this petition's docketing date. counsel_tier()
  # errors rather than defaulting when the index is missing -- see the note there.
  if ("counsel_tier" %in% model$features)
    f$counsel_tier <- counsel_tier(f$counsel_key, date, counsel_index)
  # Petition-derived Rule 10 signals: supplied by the caller (which fetched/parsed
  # the petition PDF) or defaulted to FALSE (absence) when unavailable at inference.
  f <- bind_cols(f, signal_features(signals))
  if (any(PROCESS_FEATURES %in% model$features)) {
    f <- bind_cols(f, process_features(events, as.Date(as_of)))
    # Relists strictly before the as-of date, via the audited relist grammar in
    # classify_petition_events() (cert_funnel.R must be sourced). A grant at this
    # conference would be its final relist, so counting < as_of is correct.
    nrel <- 0L
    cl <- tryCatch(classify_petition_events(events), error = function(e) NULL)
    if (!is.null(cl)) {
      rd <- cl$relist_dates[[1]]
      nrel <- sum(!is.na(rd) & rd < as.Date(as_of))
    }
    f$n_relists <- nrel
    f$relist_bucket <- relist_bucket(nrel)
    f$amicus_bucket <- amicus_bucket(f$n_amicus_cert)
  }
  # Coerce factor columns to the model's known levels. No lumping here any more:
  # training keeps "OTHER"/"other" as real levels, so serving must too, or the
  # two paths disagree on what an "In re" petition is.
  for (v in intersect(names(model$xlevels), names(f)))
    f[[v]] <- factor(f[[v]], levels = model$xlevels[[v]])
  score_features(model, f)
}

# Combined disposition read for a petition at a conference: calibrated P(grant)
# and P(GVR) from the two models plus the hold flag. `granted_dockets` is the set
# of dockets already granted as of the conference (enables the companion
# "Vide"-linkage hold tier); a conference renderer has this set on hand. This is
# the interface the dashboards call.
score_disposition <- function(grant_model, gvr_model, caption, lower, parties,
                              date, lower_date, related, events, as_of,
                              granted_dockets = character(), counsel_index = NULL,
                              signals = NULL) {
  g <- score_case(grant_model, caption, lower, parties, date, lower_date,
                  related, events = events, as_of = as_of, signals = signals,
                  counsel_index = counsel_index)
  v <- score_case(gvr_model, caption, lower, parties, date, lower_date,
                  related, events = events, as_of = as_of,
                  counsel_index = counsel_index)
  cl <- tryCatch(classify_petition_events(events), error = function(e) NULL)
  nrel <- if (is.null(cl)) 0L else {
    rd <- cl$relist_dates[[1]]; sum(!is.na(rd) & rd < as.Date(as_of))
  }
  list(p_grant = g$prob, p_gvr = v$prob, n_relists = nrel,
       held = hold_signal(nrel, related, granted_dockets),
       lift = g$lift, grant_cues = g$cues)
}

# The two numbers a conference report publishes, each from the model that
# actually wins that target on a like-for-like rolling-origin comparison:
#
#   p_grant_now   -- "what happens to this petition on Friday". Competing-risks
#                    hazard: AUC 0.914 / AP 0.267 / Brier 0.0247, mean 2.84%
#                    against 2.95% observed, when the comparison was run on the
#                    unpenalised model; with CONF_DECAY it is 0.919 / 0.272 /
#                    0.0245 (the conference.* facts in data/model_facts.json are
#                    the current figures). The binary reads 8.06% here, i.e.
#                    2.7x too high, because it is not a per-conference quantity.
#   p_grant_ever  -- "will this petition ever be granted". At-risk binary:
#                    AUC 0.870 / AP 0.390 / Brier 0.0581, mean 8.06% against
#                    7.83%. Fitting that target directly beats rolling the
#                    hazards forward (AP 0.390 vs 0.354), so the forward
#                    recursion is NOT used in production.
#   Rolling origin, OT2019-2024, 11,716 rows (verified 2026-10-13; see
#   docs/cert_model.md).
#
# Deliberately not a single model doing both: measured, each is worse at the
# other's job, and in opposite directions.
score_conference <- function(models, caption, lower, parties, date, lower_date,
                             related, events, as_of, conf_idx = NULL,
                             granted_dockets = character(), signals = NULL) {
  as_of <- as.Date(as_of)
  f <- petition_features(caption, lower, parties, date, lower_date, related)
  f <- bind_cols(f, process_features(events, as_of), signal_features(signals))
  cl <- tryCatch(classify_petition_events(events), error = function(e) NULL)
  rd <- if (is.null(cl)) as.Date(character()) else cl$relist_dates[[1]]
  nrel <- sum(!is.na(rd) & rd < as_of)
  if (is.null(conf_idx)) {
    cd <- conference_dates_from_events(events)
    conf_idx <- max(1L, sum(cd <= as_of))
  }
  f$n_relists    <- nrel
  f$relist_bucket <- relist_bucket(nrel)
  f$amicus_bucket <- amicus_bucket(f$n_amicus_cert)
  f$conf_idx <- as.integer(conf_idx)
  f$conf_f   <- as.character(pmin(f$conf_idx, 5L))
  f$phase    <- conference_phase(as_of)

  out <- list(p_grant_now = NA_real_, p_gvr_now = NA_real_, p_denied_now = NA_real_,
              p_relist_now = NA_real_, p_grant_ever = NA_real_, n_relists = nrel,
              conf_idx = f$conf_idx, held = hold_signal(nrel, related, granted_dockets))
  if (!is.null(models$conference)) {
    h <- tryCatch(conference_hazards(models$conference, f), error = function(e) NULL)
    if (!is.null(h)) {
      out$p_grant_now  <- h[1, "granted"];  out$p_gvr_now    <- h[1, "gvr"]
      out$p_denied_now <- h[1, "denied"];   out$p_relist_now <- h[1, "relisted"]
    }
  }
  if (!is.null(models$enhanced)) {
    g <- tryCatch(score_features(models$enhanced,
           { d <- f; for (v in intersect(names(models$enhanced$xlevels), names(d)))
               d[[v]] <- factor(as.character(d[[v]]), levels = models$enhanced$xlevels[[v]]); d }),
           error = function(e) NULL)
    # The whole score too, so a case page that leads with this number can explain
    # it with describe_forecast() rather than explaining a different one.
    if (!is.null(g)) { out$p_grant_ever <- g$prob; out$cues <- g$cues; out$lift <- g$lift
                       out$score_ever <- g }
  }
  # Once the Solicitor General has answered a CVSG, P(granted ever) is the
  # historical rate for what the SG recommended, not the model's number: on those
  # petitions the model ranks below chance (AUC 0.41 out of time) and adds nothing
  # beside the recommendation (docs/sg-recommendation-spec.md). Only a brief filed
  # before `as_of` counts, and only a labelled one -- a brief not yet read keeps
  # the model's number. The per-conference split is replaced too, by what the
  # Court has done at the first and at later conferences after such a brief
  # (sg_hazard()): the conference model's hazards had 25-828, SG recommending a
  # grant, at 78% denied on Friday while the layer said 78% granted ever.
  # Read the view back with [["sg_view"]], never $sg: `$` partial-matches, and on
  # a petition with no brief `s$sg` silently returned sg_layer (FALSE).
  out$sg_layer <- FALSE
  if (!is.null(models$sg) && length(models$sg_views) && exists("sg_view_for")) {
    v <- tryCatch(sg_view_for(events, models$sg_views, as_of), error = function(e) NULL)
    if (!is.null(v)) {
      out$sg_view <- v
      if (!is.na(v$group) && v$group %in% names(models$sg$rates)) {
        out$p_grant_ever <- unname(models$sg$rates[[v$group]])
        out$cues <- NULL; out$lift <- NULL; out$score_ever <- NULL
        out$sg_layer <- TRUE
        hz <- if (exists("sg_hazard")) tryCatch(sg_hazard(models$sg, v, events, as_of),
                                                error = function(e) NULL) else NULL
        if (!is.null(hz)) {
          out$p_grant_now  <- unname(hz[["granted"]]); out$p_gvr_now    <- unname(hz[["gvr"]])
          out$p_denied_now <- unname(hz[["denied"]]);  out$p_relist_now <- unname(hz[["relisted"]])
        }
      }
    }
  }
  # P(granted at this conference) <= P(granted at some conference) is an identity,
  # not a preference -- but the two numbers come from two independently fitted
  # models, so they can cross. Measured on a real long-conference render: 3 of
  # 232 paid rows (1.3%), always by a hair. A crossing is definitionally a model
  # error, so clamp to the constraint rather than publish a row that contradicts
  # itself. Recorded on the result so a caller can count how often it fires.
  if (!is.na(out$p_grant_now) && !is.na(out$p_grant_ever) &&
      out$p_grant_now > out$p_grant_ever) {
    out$clamped <- TRUE
    out$p_grant_now <- out$p_grant_ever
  } else out$clamped <- FALSE
  out
}

# Load the trained models from `dir`; returns a named list with whichever exist
# (baseline / enhanced / gvr). Never errors -- a render pipeline can call this and
# simply omit the forecast column when the artifacts are absent or unreadable.
load_cert_models <- function(dir = "data", site_dir = NULL) {
  want <- c(baseline   = "cert_model_baseline.rds",
            enhanced   = "cert_model_enhanced.rds",
            gvr        = "cert_model_gvr.rds",
            conference = "cert_model_conference.rds")
  out <- list()
  for (nm in names(want)) {
    f <- file.path(dir, want[[nm]])
    if (file.exists(f)) {
      m <- tryCatch(readRDS(f), error = function(e) NULL)
      if (!is.null(m)) out[[nm]] <- m
    }
  }
  # Validate each artifact against what the code expects. A stale .rds whose
  # feature set has drifted does not error -- it scores with the wrong design
  # matrix, or aliases a term to zero, and the only symptom is that the numbers
  # are quietly wrong. Drop it loudly instead; the renderers already omit the
  # column when a model is absent, which makes the failure visible.
  expect <- list(baseline = list(f = BASELINE_FEATURES, t = "grant"),
                 enhanced = list(f = ATRISK_FEATURES, t = "grant"),
                 gvr      = list(f = GVR_FEATURES, t = "gvr"))
  for (nm in names(expect)) {
    m <- out[[nm]]
    if (is.null(m)) next
    bad <- character()
    if (!inherits(m, "cert_model")) bad <- c(bad, "not a cert_model")
    if (!setequal(m$features %||% character(), expect[[nm]]$f))
      bad <- c(bad, sprintf("feature set drifted (artifact has %s)",
                            paste(setdiff(m$features, expect[[nm]]$f), collapse = "/")))
    if (!identical(m$target %||% "", expect[[nm]]$t)) bad <- c(bad, "wrong target")
    if (!is.null(m$glm) && any(is.na(coef(m$glm)))) bad <- c(bad, "aliased coefficient")
    if (length(bad)) {
      warning("load_cert_models(): dropping ", want[[nm]], " -- ",
              paste(bad, collapse = "; "), ". Retrain with train_cert_model.R.",
              call. = FALSE)
      out[[nm]] <- NULL
    }
  }

  # An unpenalised conference artifact from before CONF_DECAY, or one fitted at
  # another value, scores without complaint -- with the over-dispersed hazards
  # the penalty was added to fix, under documents that describe the new model.
  if (!is.null(out$conference) && !isTRUE(all.equal(out$conference$decay, CONF_DECAY))) {
    warning("load_cert_models(): dropping ", want[["conference"]], " -- fitted with decay ",
            out$conference$decay %||% "none", ", but CONF_DECAY is ", CONF_DECAY,
            ". Retrain with train_cert_model.R.", call. = FALSE)
    out$conference <- NULL
  }

  # The conference model is unusable without nnet's S3 methods. Drop it loudly
  # rather than let every hazard call fail through a caller's tryCatch and leave
  # a silently empty column.
  if (!is.null(out$conference) && !requireNamespace("nnet", quietly = TRUE)) {
    warning("load_cert_models(): 'nnet' is not available, so the conference ",
            "model cannot be scored; dropping it.", call. = FALSE)
    out$conference <- NULL
  }

  # The counsel index is a separate artifact, and a model that needs it is worse
  # than useless without it: counsel_tier would read "new" for every advocate,
  # quietly reverting the model to its pre-2026-07 performance with no error
  # anywhere. Drop such a model loudly instead -- the renderers already omit the
  # forecast column when a model is absent, so the failure becomes visible.
  ci <- file.path(dir, "counsel_index.rds")
  out$counsel_index <- if (file.exists(ci)) tryCatch(readRDS(ci), error = function(e) NULL) else NULL
  if (is.null(out$counsel_index)) {
    needs <- names(which(vapply(out[names(want)], function(m)
      !is.null(m) && "counsel_tier" %in% (m$features %||% character()), logical(1))))
    for (nm in needs) {
      warning("load_cert_models(): ", want[[nm]], " uses counsel_tier but ",
              ci, " is missing; dropping the model rather than scoring every ",
              "advocate as first-time.", call. = FALSE)
      out[[nm]] <- NULL
    }
  }

  # The SG-recommendation layer and the labels it reads. Optional: without it a
  # petition the SG has answered keeps the model's number, which is what it showed
  # before the layer existed. `site_dir` adds the conferences run's cache of
  # briefs read since the committed file was last updated.
  sgf <- file.path(dir, "cert_model_sg.rds")
  if (file.exists(sgf)) {
    sg <- tryCatch(readRDS(sgf), error = function(e) NULL)
    if (inherits(sg, "sg_layer") && all(c("grant", "deny") %in% names(sg$rates))) {
      out$sg <- sg
      out$sg_views <- if (exists("load_sg_views")) load_sg_views(site_dir) else list()
    } else warning("load_cert_models(): ", sgf, " is not an sg_layer; dropping it.",
                   call. = FALSE)
  }
  out
}

# A calibrated P(grant) percentage cell for a gt table, e.g. 0.42 -> "42%".
# NA (non-paid / unmodeled) renders as an em dash.
fmt_prob_cell <- function(p) ifelse(is.na(p), "—", paste0(round(100 * p), "%"))
