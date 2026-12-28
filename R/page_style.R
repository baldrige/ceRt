# page_style.R ----------------------------------------------------------------
# Shared presentation layer for the static site: an editorial "law-review
# broadsheet" look (warm parchment, deep ink, single accent accent, Fraunces +
# Newsreader serifs) matching the Cert Funnel page, plus small helpers that fix
# two things gtsave() omits from every dashboard page: a <title> and a mobile
# viewport meta (without the latter, phones render at ~980px and links become
# hard to tap). Sourced by scotus_dash_new.R and conference_dash.R.

suppressPackageStartupMessages({
  library(htmltools)
})

# palette.R (the colour source) and then the sitewide nav components (NAV_CSS,
# site_masthead, site_breadcrumb, ...). Loaded unconditionally rather than behind
# an exists() guard: a missing NAV_CSS would render every masthead unstyled but
# still *present*, which is exactly the silent degradation this codebase has been
# bitten by three times. Fail loudly instead.
#
# Order matters. NAV_CSS is built by fill_palette(), so palette.R has to be in
# scope before site_nav.R is sourced, not merely by the time a page is written.
local({
  here <- tryCatch(dirname(sys.frame(1)$ofile), error = function(e) NA)
  find <- function(f) {
    if (!is.na(here) && file.exists(file.path(here, f))) file.path(here, f)
    else if (file.exists(file.path("R", f))) file.path("R", f) else f
  }
  sys.source(find("palette.R"),  envir = globalenv())
  sys.source(find("site_nav.R"), envir = globalenv())
  sys.source(find("site_meta.R"), envir = globalenv())   # social_meta()
})

# Google Fonts used across the site (kept identical to the Cert Funnel page).
PAGE_FONTS_URL <- paste0(
  "https://fonts.googleapis.com/css2?",
  "family=Fraunces:ital,opsz,wght@0,9..144,500;0,9..144,600;1,9..144,500&",
  "family=Newsreader:ital,opsz,wght@0,6..72,400;0,6..72,500;0,6..72,600;1,6..72,400&",
  "display=swap")

# Base editorial styles for the index / landing pages. Colours come from
# palette.R; 40rem is the measure both .wrap and the masthead centre on.
INDEX_CSS <- paste0("\n  ", palette_root(), "
  *{box-sizing:border-box}
  html{-webkit-text-size-adjust:100%}
  body{font-family:'Newsreader',Georgia,serif;font-size:19px;line-height:1.6;
    color:var(--ink);background:var(--paper);margin:0;font-feature-settings:'onum' 1}
  body::before{content:'';position:fixed;inset:0;z-index:-1;pointer-events:none;
    opacity:.5;mix-blend-mode:multiply;
    background-image:url(\"data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='140' height='140'%3E%3Cfilter id='n'%3E%3CfeTurbulence type='fractalNoise' baseFrequency='0.9' numOctaves='2' stitchTiles='stitch'/%3E%3C/filter%3E%3Crect width='100%25' height='100%25' filter='url(%23n)' opacity='0.045'/%3E%3C/svg%3E\");}
  .wrap{max-width:40rem;margin:0 auto;padding:3rem 1.4rem 4rem}
  .kicker{font:600 .78rem/1 'Newsreader';letter-spacing:.22em;text-transform:uppercase;
    color:var(--accent);margin:0 0 1rem}
  h1{font-family:'Fraunces',Georgia,serif;font-weight:600;
    font-size:clamp(2.4rem,7vw,3.6rem);line-height:1;letter-spacing:-.015em;
    margin:0 0 1rem;color:var(--ink)}
  h1 em{font-style:italic;font-weight:500;color:var(--accent)}
  .dek{font-size:1.15rem;line-height:1.5;color:var(--ink-soft);font-style:italic;
    margin:0 0 1.4rem}
  .brule{border:0;height:0;border-top:2px solid var(--ink);margin:1.4rem 0 .3rem;
    position:relative}
  .brule::after{content:'';position:absolute;left:0;top:4px;width:100%;
    border-top:1px solid var(--rule)}
  ul.idx{list-style:none;padding:0;margin:1.6rem 0}
  ul.idx li{border-bottom:1px solid var(--rule)}
  /* Whole row is one block-level link: a large, reliable tap target on mobile. */
  ul.idx a.row{display:flex;justify-content:space-between;align-items:baseline;
    gap:1rem;padding:.9rem .4rem;text-decoration:none;border:0;color:inherit}
  ul.idx a.row:hover{background:rgba(@accent:rgb@,.05)}
  ul.idx .d{font-family:'Fraunces',Georgia,serif;font-weight:600;font-size:1.16rem;
    color:var(--accent);line-height:1.25}
  ul.idx a.row:hover .d{text-decoration:underline;text-underline-offset:3px}
  ul.idx .count{color:var(--faint);font-size:.9rem;font-style:italic;white-space:nowrap;
    font-variant-numeric:tabular-nums}
  /* A long note (an order list's \"3 GVRs / 230 denied / 4 habeas denied /
     ...\", items separated by middots) cannot sit on one line: nowrap made it
     claim the row and
     squeezed the title into a column three words wide, and on a phone it ran off
     the screen. Such a row opts in (meta_wrap): the note wraps, only between its
     items, and takes at most ~45% of the row, so the title always has the
     larger share. Under 34rem it drops beneath the title at full width. */
  /* (\"long\", not \"wrap\": .wrap is the page container and its padding.) */
  ul.idx .count.long{white-space:normal;text-align:right;max-width:45%;line-height:1.45}
  ul.idx .count.long .seg{white-space:nowrap}
  @media(max-width:34rem){
    ul.idx a.row.longmeta{flex-wrap:wrap;row-gap:.2rem}
    ul.idx .count.long{max-width:none;flex-basis:100%;text-align:left}
  }
  /* Compact horizontal strip of the most recent pages beneath a category row. */
  ul.idx .recent{display:flex;flex-wrap:wrap;align-items:baseline;
    gap:.3rem .85rem;padding:0 .4rem 1rem;margin-top:-.35rem}
  ul.idx .recent .rlabel{font:600 .68rem/1 'Newsreader';letter-spacing:.18em;
    text-transform:uppercase;color:var(--faint)}
  ul.idx .recent a{font-family:'Newsreader',Georgia,serif;font-size:.92rem;
    color:var(--ink-soft);text-decoration:none;font-variant-numeric:tabular-nums;
    border-bottom:1px solid var(--rule);padding-bottom:1px}
  ul.idx .recent a:hover{color:var(--accent);border-color:var(--accent)}
  /* Optional panel beneath the section index (home page: most-read cases). */
  .panel{margin:2.4rem 0 0}
  .panel h2{font:600 .78rem/1 'Newsreader';letter-spacing:.22em;text-transform:uppercase;
    color:var(--accent);margin:0 0 .25rem}
  .panel .pnote{color:var(--faint);font-size:.85rem;font-style:italic;margin:0 0 .5rem}
  /* \"Live now\" (live_argument_panel, /live.js): hidden unless the Court is
     streaming an argument. One red dot, the same --accent as the headings, so
     the live state is a mark and not a new colour. */
  .live h2 .ldot{display:inline-block;width:.5rem;height:.5rem;border-radius:50%;
    background:var(--accent);margin-right:.5rem;vertical-align:.08rem;
    animation:lpulse 2s ease-in-out infinite}
  @keyframes lpulse{50%{opacity:.25}}
  @media (prefers-reduced-motion:reduce){.live h2 .ldot{animation:none}}
  .lplay{display:flex;flex-wrap:wrap;gap:.6rem .9rem;align-items:center;margin:.8rem 0 .3rem}
  .lplay button{font:600 .9rem/1 'Newsreader',Georgia,serif;letter-spacing:.04em;
    color:var(--paper);background:var(--accent);border:0;border-radius:2px;
    padding:.6rem 1.05rem;cursor:pointer}
  .lplay button:disabled{opacity:.6;cursor:progress}
  .lplay button:focus-visible{outline:2px solid var(--accent);outline-offset:2px}
  /* The player takes a row of its own and may never outgrow the column. A flex
     item's min-width is auto, which for a replaced element is the browser's own
     controls' width -- wider than the column on a phone, where mobile Safari
     and Chrome draw larger controls than the desktop. */
  .lplay audio{display:block;flex:1 1 100%;width:100%;min-width:0;max-width:100%;
    box-sizing:border-box;margin:0}
  /* ...and stays out of sight until Listen live is pressed. The rule above
     sets display, which beats the browser's own [hidden]{display:none}, so
     without this the empty player showed beside the button from the start. */
  .lplay audio[hidden]{display:none}
  .lplay .lstat{font-size:.85rem;color:var(--faint)}
  /* --- Likeliest grants -----------------------------------------------------
     Its own rows rather than ol.mostread's: this panel carries a question under
     the caption, which that list has no room for, and a percentage that has to
     read as the row's subject rather than as a trailing note.
     The window toggle is two real radio inputs plus :has() -- no JavaScript.
     Both windows are rendered at build time and one is hidden, which is the only
     way a static site can offer the choice: there is no server to ask for the
     other one. Real radios, not styled buttons, so the control is reachable by
     keyboard and announced as a choice. */
  .lead{margin:0 0 1.9rem}
  .lead h2{margin-bottom:.35rem}
  .lead .pnote{margin:0 0 .7rem}
  .wr{position:absolute;width:1px;height:1px;opacity:0;pointer-events:none}
  .win{display:inline-flex;gap:.25rem;margin:0 0 .55rem;
    border:1px solid var(--rule);border-radius:2px;padding:2px}
  .win label{font-family:'Newsreader',Georgia,serif;font-size:.82rem;line-height:1;
    padding:.34rem .62rem;color:var(--faint);cursor:pointer;border-radius:1px}
  .win label:hover{color:var(--ink)}
  .lead:has(#w7:checked) label[for=w7],
  .lead:has(#w28:checked) label[for=w28],
  .lead:has(#wall:checked) label[for=wall]{background:var(--accent);color:var(--paper)}
  .wr:focus-visible+label{outline:2px solid var(--accent);outline-offset:2px}
  /* Three windows, one shown: the checked radio hides the other two. */
  .lead:has(#w7:checked) :is(.g28,.n28,.gall,.nall),
  .lead:has(#w28:checked) :is(.g7,.n7,.gall,.nall),
  .lead:has(#wall:checked) :is(.g7,.n7,.g28,.n28){display:none}
  /* The show/hide controls for a panel's secondary line -- the question under
     a forecast row, the holding under a decision. Same box as the window
     toggle, a checkbox instead of radios, and no script: the sibling rule does
     the work and the lines simply show where :has() is unsupported. The
     questions are on by default (they are what a forecast row asks); the
     holdings are off (the caption, kind and disposition already say what
     happened, and the holding is the more). */
  .opts{display:inline-flex;gap:.25rem;margin:0 .45rem .55rem 0;vertical-align:top;
    border:1px solid var(--rule);border-radius:2px;padding:2px}
  .opts label{font-family:'Newsreader',Georgia,serif;font-size:.82rem;line-height:1;
    padding:.34rem .62rem;color:var(--faint);cursor:pointer;border-radius:1px}
  .opts label:hover{color:var(--ink)}
  .lead:has(#qon:checked) label[for=qon],
  .panel:has(#hon:checked) label[for=hon]{background:var(--accent);color:var(--paper)}
  .lead:has(#qon:not(:checked)) .gq{display:none}
  .panel:has(#hon:not(:checked)) .chold{display:none}
  /* --- Upcoming at the Court ------------------------------------------------
     A date gutter and a two-line body, the same shape as the grant rows above
     it, so the two panels read as one page rather than two widgets. */
  .cal{margin:0 0 1.9rem}
  ol.cal{list-style:none;margin:0;padding:0}
  ol.cal li{border-top:1px solid var(--rule)}
  ol.cal li:last-child{border-bottom:1px solid var(--rule)}
  /* The row is a container, not an anchor: an argument day carries one link per
     case it hears and anchors cannot nest. Hover lives on the row so it still
     reads as one unit, and each link colours on its own hover. */
  ol.cal .crow{display:flex;gap:.95rem;align-items:baseline;padding:.55rem .1rem}
  ol.cal .crow:hover{background:rgba(@accent:rgb@,.05)}
  ol.cal a{text-decoration:none;color:inherit}
  ol.cal a:hover,ol.cal a:focus-visible{color:var(--accent)}
  ol.cal .cdet a{border-bottom:1px solid rgba(@link:rgb@,.35)}
  ol.cal .cdet a:hover{border-bottom-color:var(--accent)}
  ol.cal .cwhen{flex:none;width:4.6rem;font-family:'Fraunces',Georgia,serif;
    font-weight:600;font-size:.96rem;color:var(--ink);white-space:nowrap;
    font-variant-numeric:tabular-nums}
  ol.cal .cdow{display:block;font-family:'Newsreader',Georgia,serif;font-weight:400;
    font-size:.7rem;color:var(--faint);text-transform:uppercase;letter-spacing:.08em}
  ol.cal .ctx{flex:1;min-width:0}
  ol.cal .ckind{display:block;font-family:'Fraunces',Georgia,serif;font-weight:600;
    font-size:.98rem;line-height:1.25}
  ol.cal .cdet{display:block;font-size:.9rem;line-height:1.4;color:var(--ink-soft);
    margin-top:.12rem}
  /* Recent decisions reuses the calendar rows and adds exactly two things: the
     kind word that opens the detail line, and the one outbound link (the slip
     opinion), which takes the link colour the rest of the row deliberately
     does not. */
  ol.cal .dk{font-weight:600;color:var(--ink)}
  ol.cal .cdet a.pdf{color:var(--link)}
  /* The holding, from the Court's slip-opinion feed: one sentence, set
     smaller and in the soft ink so the caption stays the row's headline. */
  ol.cal .chold{display:block;font-size:.86rem;line-height:1.4;color:var(--ink-soft);
    font-style:italic;margin-top:.15rem}
  ol.cal .cdet a.pdf:hover,ol.cal .cdet a.pdf:focus-visible{color:var(--accent);
    border-bottom-color:var(--accent)}
  ol.grants{list-style:none;margin:0;padding:0}
  ol.grants li{border-top:1px solid var(--rule)}
  ol.grants li:last-child{border-bottom:1px solid var(--rule)}
  ol.grants a{display:flex;gap:.95rem;align-items:baseline;text-decoration:none;
    color:inherit;padding:.62rem .1rem}
  ol.grants a:hover{background:rgba(@accent:rgb@,.05)}
  ol.grants a:hover .gc{color:var(--accent)}
  ol.grants .gv{flex:none;width:3.5rem;text-align:right;
    font-family:'Fraunces',Georgia,serif;font-weight:600;font-size:1.22rem;
    line-height:1.1;color:var(--accent);font-variant-numeric:tabular-nums}
  ol.grants .gx{font-family:'Newsreader',Georgia,serif;font-weight:400;
    font-size:.7rem;color:var(--faint);margin-left:.3rem}
  ol.grants .gtx{flex:1;min-width:0}
  /* Subject-area line under the caption, in the section-label idiom (h2.sec):
     small tracked caps in the faint ink, so it classifies without competing. */
  ol.grants .gs,ol.mostread .ms{display:block;font-size:.68rem;letter-spacing:.08em;
    text-transform:uppercase;color:var(--faint);line-height:1.3;margin-top:.12rem}
  ol.grants .gc{display:block;font-family:'Fraunces',Georgia,serif;font-weight:600;
    font-size:1rem;line-height:1.25}
  ol.grants .gq{display:block;font-size:.9rem;line-height:1.4;color:var(--ink-soft);
    margin-top:.16rem}
  ol.grants .gd{flex:none;font-size:.76rem;color:var(--faint);white-space:nowrap;
    font-variant-numeric:tabular-nums}
  .more{margin:.75rem 0 0;font-size:.92rem}
  .more a{color:var(--link);text-decoration:none;
    border-bottom:1px solid rgba(@link:rgb@,.35)}
  .more a:hover{border-bottom-color:var(--link)}
  h2.sec{font-family:'Fraunces',Georgia,serif;font-weight:600;font-size:.88rem;
    letter-spacing:.09em;color:var(--faint);text-transform:uppercase;
    margin:2.1rem 0 .6rem;padding-bottom:.28rem;border-bottom:1px solid var(--rule)}
  @media(max-width:40rem){
    ol.grants a{flex-wrap:wrap}
    ol.grants .gd{width:100%;padding-left:4.45rem;margin-top:-.1rem}
  }
  ol.mostread{list-style:none;counter-reset:mr;padding:0;margin:0}
  ol.mostread li{counter-increment:mr;border-bottom:1px solid var(--rule)}
  ol.mostread a{display:flex;align-items:baseline;gap:.7rem;padding:.6rem .4rem;
    text-decoration:none;color:inherit}
  ol.mostread a:hover{background:rgba(@accent:rgb@,.05)}
  ol.mostread a::before{content:counter(mr);font-family:'Fraunces',Georgia,serif;
    font-weight:600;font-size:.95rem;color:var(--faint);min-width:1.1rem;
    font-variant-numeric:tabular-nums}
  ol.mostread .mc{flex:1;font-size:1rem;line-height:1.3}
  ol.mostread .mct{display:block}
  ol.mostread a:hover .mct{color:var(--accent);text-decoration:underline;
    text-underline-offset:3px}
  ol.mostread .mdk{color:var(--accent);font-weight:600;font-size:.82rem;
    font-variant-numeric:tabular-nums;white-space:nowrap}
  ol.mostread .mv{color:var(--faint);font-size:.85rem;font-style:italic;
    white-space:nowrap;font-variant-numeric:tabular-nums}
  /* Forecast percentages carry weight the most-read counts do not: the number is
     the claim, not a footnote to the ranking. Upright, accent, tabular. */
  ol.mostread .mv.fc{color:var(--accent);font-style:normal;font-weight:600;
    font-size:.95rem;min-width:2.6rem;text-align:right}
  /* Feed follow line. Deliberately quiet -- a footnote under the section list,
     styled like .recent rather than like a call to action. */
  .feeds{display:flex;flex-wrap:wrap;align-items:baseline;gap:.3rem .85rem;
    margin:2.2rem 0 0;padding-top:1.1rem;border-top:1px solid var(--rule)}
  .feeds .flabel{font:600 .68rem/1 'Newsreader';letter-spacing:.18em;
    text-transform:uppercase;color:var(--faint)}
  .feeds a{font-family:'Newsreader',Georgia,serif;font-size:.92rem;
    color:var(--link);text-decoration:none;
    border-bottom:1px solid rgba(@link:rgb@,.4)}
  .feeds a:hover{border-color:var(--link)}
  .back{margin-top:2rem;font-size:.95rem}
  .back a{color:var(--link);text-decoration:none;
    border-bottom:1px solid rgba(@link:rgb@,.4)}
  .back a:hover{border-color:var(--link)}
  /* --- The landing page (main.home) ---------------------------------------
     Testers found the single 40rem column daunting: seven panels of equal
     weight, five screens long, the forecast first and the map of the site last.
     From 62rem the panels stand in two columns as wide as the masthead (60rem),
     split by shape, not topic: prose (the forecast's questions, decisions,
     arguments) in the wide column, date lists in the narrow one. A forecast
     row in the narrow column wrapped its question every 25 characters.
     Below 62rem the columns are display:contents and the slots fall into one
     flex column in their phone order (styled_index_page(columns=)). Flex
     margins do not collapse, so the panels' own margins are replaced here. */
  /* The page opens on the panels: no visible title block (title_block = FALSE)
     and the search box in the masthead (search_masthead = TRUE), so the
     masthead's own double rule is the only rule above the columns. */
  .wrap.home{max-width:60rem;padding-top:2rem}
  /* A heading for screen readers and search engines that is not drawn: the
     landing page's title, when title_block = FALSE (the masthead's wordmark
     already names the site). */
  .vh{position:absolute;width:1px;height:1px;overflow:hidden;clip:rect(0 0 0 0);
    white-space:nowrap;margin:0}
  /* The newcomer's line, a slot of its own at the head of the narrow column
     (first on a phone). */
  .cols .slot>.start{margin:0 0 1.6rem;font-size:.98rem;font-style:italic;
    color:var(--ink-soft);line-height:1.5}
  .start a{color:var(--link);text-decoration:none;border-bottom:1px solid rgba(@link:rgb@,.4)}
  .start a:hover{border-color:var(--link)}
  .cols{display:flex;flex-direction:column}
  .cols .col{display:contents}
  .cols .slot>.panel{margin:0 0 2.3rem}
  @media(min-width:62rem){
    .cols{display:grid;grid-template-columns:minmax(0,3fr) minmax(0,2fr);
      gap:0 3rem;align-items:start}
    .cols .col{display:block}
  }
  /* The section list, grouped. Each row's note drops under its name: in a
     third of 60rem a name and a right-aligned note do not fit on one line. */
  .explore{margin-top:.6rem;padding-top:.8rem;border-top:2px solid var(--ink)}
  .explore h2{font:600 .78rem/1 'Newsreader';letter-spacing:.22em;
    text-transform:uppercase;color:var(--faint);margin:0 0 .6rem}
  .explore .groups{display:grid;gap:0 2.2rem}
  @media(min-width:48rem){.explore .groups{grid-template-columns:repeat(3,minmax(0,1fr))}}
  .explore h3{font-family:'Fraunces',Georgia,serif;font-weight:600;font-size:.98rem;
    color:var(--ink);margin:.9rem 0 .1rem}
  .explore ul.idx{margin:0}
  .explore ul.idx a.row{display:block;padding:.7rem .4rem}
  .explore ul.idx .count{display:block;white-space:normal;margin-top:.1rem}
  .explore ul.idx .recent{padding-bottom:.75rem}
  /* Home-page case search. */
  .csearch{position:relative;margin:0 0 1.4rem}
  #cq{width:100%;font-family:'Newsreader',Georgia,serif;font-size:1.05rem;color:var(--ink);
    background:var(--panel);border:1px solid var(--rule);border-radius:3px;padding:.7rem .9rem}
  #cq:focus{outline:none;border-color:var(--accent);box-shadow:0 0 0 3px rgba(@accent:rgb@,.1)}
  #cq::placeholder{color:var(--faint)}
  #cq.loading{background-image:linear-gradient(90deg,transparent,rgba(@accent:rgb@,.06),transparent);
    background-size:40% 100%;background-repeat:no-repeat;animation:csl 1s infinite}
  @keyframes csl{0%{background-position:-40% 0}100%{background-position:140% 0}}
  .cres{list-style:none;margin:.35rem 0 0;padding:0;max-height:24rem;overflow-y:auto;
    border:1px solid var(--rule);border-radius:3px;background:var(--panel)}
  .cres:empty{display:none}
  .cres li{border-bottom:1px solid var(--rule)}
  .cres li:last-child{border-bottom:0}
  .cres a{display:block;padding:.55rem .7rem;text-decoration:none;color:var(--ink);
    font-size:.98rem;line-height:1.3}
  .cres a:hover,.cres li.act a{background:rgba(@accent:rgb@,.06)}
  .cres mark{background:rgba(@accent:rgb@,.14);color:inherit;padding:0 .05em;border-radius:2px}
  .cres .cd{color:var(--accent);font-variant-numeric:tabular-nums;font-weight:600;
    margin-right:.5rem;white-space:nowrap}
  .cnone{padding:.55rem .7rem;color:var(--faint);font-style:italic}
  .cnone a,.cqp a{color:var(--link);font-style:normal;text-decoration:none;
    border-bottom:1px solid rgba(@link:rgb@,.4)}
  .cqp{margin:.45rem 0 0;font-size:.88rem;color:var(--faint)}
  /* The same box in the masthead's first row, beside the wordmark (the
     landing page: styled_index_page(search_masthead = TRUE)). The section
     links are pushed to a row of their own beneath, and the results drop over
     the page rather than pushing it down. Here, not in NAV_CSS: NAV_CSS is in
     every case page, and this concerns one page. */
  .smast-in.smast-has-search{align-items:center}
  .smast-has-search nav{flex-basis:100%}
  .csearch.smast-search{flex:1 1 9rem;min-width:0;max-width:24rem;margin:0 0 0 auto}
  .smast-search #cq{font-size:.92rem;padding:.42rem .7rem}
  .smast-search .cres{position:absolute;left:0;right:0;top:100%;z-index:20;
    box-shadow:0 6px 18px rgba(@ink:rgb@,.12)}
  /* On a phone the box shares its row with the wordmark and is ~170px wide, too
     narrow for a caption: the results hang from the masthead row instead and
     take its full width (top:auto keeps them just below the box). */
  @media(max-width:640px){
    .smast-in.smast-has-search{position:relative;column-gap:.8rem}
    .csearch.smast-search{position:static}
    .smast-search .cres{left:1.1rem;right:1.1rem;top:auto;margin-top:.35rem}
  }
  /* /cases/ browse index: grouped sections with per-bucket counts. */
  .csec{font-family:'Fraunces',Georgia,serif;font-weight:600;font-size:1.02rem;
    text-transform:uppercase;letter-spacing:.12em;color:var(--accent);
    margin:2.2rem 0 .3rem;padding-bottom:.35rem;border-bottom:1px solid var(--rule);
    display:flex;justify-content:space-between;align-items:baseline;gap:1rem}
  .csec .cn{font-family:'Newsreader',Georgia,serif;font-weight:400;font-size:.85rem;
    letter-spacing:0;text-transform:none;color:var(--faint);
    font-variant-numeric:tabular-nums}
  .cnote{color:var(--faint);font-size:.85rem;font-style:italic;margin:.5rem 0 0}
  .cnote a{color:var(--accent)}
  ul.terms{list-style:none;padding:0;margin:1rem 0 0;display:flex;flex-wrap:wrap;
    gap:.5rem 1.6rem}
  ul.terms li{display:inline-flex;align-items:baseline;gap:.4rem}
  ul.terms a{font-family:'Fraunces',Georgia,serif;font-weight:600;font-size:1.05rem;
    color:var(--accent);text-decoration:none;border-bottom:1px solid var(--rule)}
  ul.terms a:hover{border-bottom-color:var(--accent)}
  ul.terms .cn{color:var(--faint);font-size:.85rem;font-variant-numeric:tabular-nums}
  /* About page: running prose rather than an index, so it takes a measure and a
     little more leading than the section rows above it. */
  .about{margin:1.6rem 0 0;font-size:1.05rem;line-height:1.65;max-width:34rem}
  .about p{margin:0 0 1rem}
  .about a{color:var(--accent);text-decoration:none;
    border-bottom:1px solid var(--rule)}
  .about a:hover{border-bottom-color:var(--accent)}
  .about .contact{margin:2rem 0 0;background:var(--panel);border:1px solid var(--rule);
    border-left:4px solid var(--accent);padding:1.1rem 1.3rem}
  .about .contact h2{font:600 .78rem/1 'Newsreader',Georgia,serif;letter-spacing:.2em;
    text-transform:uppercase;color:var(--accent);margin:0 0 .5rem}
  .about .contact p{margin:0;font-size:1rem}
  /* Hidden-until-nonempty Saved Cases panel on index.html (populated by /watch.js). */
  .wpanel{background:var(--panel);border:1px solid var(--rule);border-left:4px solid var(--accent);
    padding:.95rem 1.15rem;margin:0 0 1.4rem}
  .wpanel-head{display:flex;align-items:baseline;justify-content:space-between;gap:.2rem .55rem;flex-wrap:wrap;
    padding-bottom:.45rem;border-bottom:1px solid var(--rule)}
  .wpanel-head h2{font-family:'Fraunces',Georgia,serif;font-weight:600;font-size:.92rem;
    text-transform:uppercase;letter-spacing:.12em;color:var(--accent);margin:0;border:0;padding:0}
  .wpanel-meta{order:3;flex:1 0 100%;font-size:.82rem;color:var(--faint);font-variant-numeric:tabular-nums;font-style:italic}
  .wpanel-all{order:2;margin-left:auto;font:600 .7rem/1 'Newsreader',Georgia,serif;letter-spacing:.12em;
    text-transform:uppercase;color:var(--accent);text-decoration:none;
    border-bottom:1px solid rgba(@accent:rgb@,.35)}
  .wpanel-all:hover{border-bottom-color:var(--accent)}
  .wpanel-list{list-style:none;margin:0;padding:0}
  .wpanel-list li{border-bottom:1px solid var(--rule)}
  .wpanel-list li:last-child{border-bottom:0}
  .wpanel-list a{display:block;padding:.48rem 0;text-decoration:none;color:var(--ink)}
  .wpanel-list a:hover .wpanel-cap{color:var(--accent)}
  .wpanel-cap{display:block;font-weight:600;font-size:.95rem;line-height:1.3}
  .wpanel-sub{display:block;font-size:.8rem;color:var(--faint);font-variant-numeric:tabular-nums;margin-top:.12rem}
  .wpanel-upd{font:600 .62rem/1 'Newsreader',Georgia,serif;letter-spacing:.12em;text-transform:uppercase;
    background:var(--accent);color:var(--panel);padding:.14rem .36rem;vertical-align:.1em}
") |> fill_palette()

# Home-page case search: a lazy-loaded client-side index (docket -> caption).
SEARCH_HTML <- paste0(
  "<div class='csearch'><input type='search' id='cq' autocomplete='off' spellcheck='false' ",
  "role='combobox' aria-autocomplete='list' aria-controls='cres' aria-expanded='false' ",
  "placeholder='Search all cases by name or docket number…' aria-label='Search cases'>",
  "<ul id='cres' class='cres' role='listbox'></ul>",
  # Root-absolute: this block is written into the landing page, /cases/ and
  # the 404, which GitHub Pages serves at whatever path was asked for.
  "<p class='cqp'>Looking for an issue rather than a case? ",
  "<a href='/questions/'>Search the questions presented</a>.</p></div>")

# `json` and `href_prefix` are relative to the PAGE being written: the landing
# page reaches the index at cases/search.json, the /cases/ index at search.json.
# Getting this wrong yields /cases/cases/search.json and a search box that
# silently never returns a result, so it is a parameter rather than a constant.
#
# The matcher itself is /search.js at the site root -- a static file the daily
# copies beside analytics.js -- not a string in this file. It used to be: forty
# lines of escaped JavaScript inside paste0(), doing a substring test in file
# order (oldest docket first). The matcher now normalises, prefix-matches
# tokens in any order, tolerates a typo, reads docket forms, and ranks with
# the newest Term first; docs/search.md has the probes. Living in its own file
# it is cached across pages and testable in Node (.github/scripts/
# search_probe.js). This emits only the page's two parameters and the tag.
search_script <- function(json = "cases/search.json", href_prefix = "cases/")
  paste0("<script>window.SCR_SEARCH={json:'", json, "',prefix:'", href_prefix, "'};</script>",
         "<script src='/search.js' defer></script>")

# Strip the party-role tail the Court appends to a docket caption, for DISPLAY
# only. "United States v. E. Jean Carroll, et al." is how the docket reads; on a
# ranked panel five rows deep it is four words of boilerplate in the widest
# column, repeated.
#
# One pattern, because there were four and they had already drifted: the daily
# stripped Applicants but not Respondents, conferences and arguments stripped
# Respondents but not Applicants, and the landing-page forecast panel stripped
# neither "et al." nor anything else it did not share with the other three.
# Appellants/Appellees are here because the paid docket carries 28 U.S.C. 1253
# direct appeals -- the first cases this panel ever published were captioned
# "Appellants" (see R/site_forecast.R).
#
# DISPLAY ONLY. court_bucket() keys USDC_APPEAL off "\\bAppellants?\\b" in the
# raw caption and score_case() is handed that raw caption, so this must never be
# fed back into scoring -- every caller cleans a copy on its way into a cell.
CAPTION_ROLE_TAIL <- paste0(
  ", Petitioners?|, Respondents?|, Applicants?|, Appellants?|, Appellees?",
  "|, et al\\.")

# The Clerk sometimes writes the role with no comma at all: "National Republican
# Congressional Committee, et al. Applicants v. Sherrod Brown" (26A274), where
# stripping ", et al." alone left "Committee Applicants" on the landing page.
# Measured over the 55,799 captions in cases/search.json: 24 carry a role word
# without a comma, and 11 of those are "Sealed Appellant v. United States", a
# PARTY NAME the Court uses for a sealed case -- so the word goes only where it
# ends a party name (right before " v." or the end) and is not "Sealed ___".
# "Appellant 1 and Appellant 2 v. United States" (22-7096) is untouched, and so
# is "Michael T. Willan v. Petitioner", where the word IS the whole party.
CAPTION_ROLE_BARE <- paste0(
  "(?<!Sealed)(?<!\\bv\\.)\\s+(Petitioners?|Respondents?|Applicants?|Appellants?|Appellees?)",
  "(?=\\s+v\\.|\\s*$)")

strip_caption_roles <- function(x) {
  if (is.null(x)) return(x)
  x <- gsub(CAPTION_ROLE_TAIL, "", x)
  x <- gsub(CAPTION_ROLE_BARE, "", x, perl = TRUE)
  trimws(gsub("\\s+", " ", x))
}

# Convert straight quotes/apostrophes in DISPLAY text to typographic ("smart")
# ones. HTML tags (<...>) are passed through untouched so attribute quotes and
# markup survive; existing entities (&rsquo;, &mdash;) are already curly and are
# left alone. Vectorised. Apply only to human-readable prose -- never to a JSON
# widget payload or a URL, where a " is structural.
#
# Three things the first version got wrong, found when the case pages were put
# through it (2026-11-10):
#  - an ESCAPED mark is still a straight mark. htmlEscape() writes a question
#    presented's quotation as &quot;undue burden&quot;, which the reader sees
#    as straight; in a text node the entity is only a spelling of the character.
#  - an apostrophe that opens a word is not an opening quote: "the '60s",
#    "Park 'N Fly", "plaintiff 's".
#  - a mark straight after an inline closing tag closes: <i>Casey</i>'s.
#    (.smarten_text()'s `cont`; smarten_html() knows what came before.)
# And it ran four regexes per text node in an R loop, which is nothing for one
# index page and an hour for 55,000 case pages: the text nodes go through as
# one vector now.
.SM_APOS_WORD <- "(?=(?:s|d|t|m|ll|re|ve|em|n|N|til|tis|twas|cause)\\b|[0-9])"
.smarten_text <- function(p, cont = rep(FALSE, length(p))) {
  if (!length(p)) return(p)
  os <- "‘"; cs <- "’"; od <- "“"; cd <- "”"
  na <- is.na(p); p[na] <- ""
  p <- gsub("&quot;|&#34;", '"', p, perl = TRUE)
  p <- gsub("&#39;|&apos;", "'", p, perl = TRUE)
  # A mark at the very start of a node that continues an inline element closes.
  p[cont] <- sub('^"', cd, p[cont]); p[cont] <- sub("^'", cs, p[cont])
  before <- paste0("(^|[[:space:](\\[—–", od, os, "])")
  p <- gsub(paste0(before, '"'), paste0("\\1", od), p, perl = TRUE)       # opening "
  p <- gsub('"', cd, p, fixed = TRUE)                                      # closing "
  p <- gsub(paste0(before, "'", .SM_APOS_WORD), paste0("\\1", cs), p, perl = TRUE)  # 's, '60s
  p <- gsub(paste0(before, "'"), paste0("\\1", os), p, perl = TRUE)       # opening '
  p <- gsub("'", cs, p, fixed = TRUE)                                      # apostrophe / closing '
  p[na] <- NA_character_
  p
}
.SM_INLINE_END <- "^</(?:i|em|b|strong|a|span|cite|sup|sub|u|abbr|q|small|mark)>$"
smarten <- function(x) {
  if (is.null(x)) return(x)
  x <- as.character(x)
  tagged <- !is.na(x) & grepl("<", x, fixed = TRUE)
  x[!tagged] <- .smarten_text(x[!tagged])
  x[tagged] <- vapply(x[tagged], function(s) {
    segs <- stringi::stri_extract_all_regex(s, "<[^>]*>|[^<]+")[[1]]
    txt <- !startsWith(segs, "<")
    cont <- grepl(.SM_INLINE_END, c("", segs[-length(segs)]), perl = TRUE, ignore.case = TRUE)
    segs[txt] <- .smarten_text(segs[txt], cont[txt])
    paste0(segs, collapse = "")
  }, character(1), USE.NAMES = FALSE)
  x
}

# Smarten quotes across a whole HTML string: skip <style>/<script> blocks and all
# tag internals (attributes), smartening only the visible text nodes. Safe for a
# STATIC page (no client-side JSON). Do NOT use on a page carrying a reactable /
# htmlwidget JSON payload -- there a straight " is structural (use smarten() on
# the prose fields instead, as scr_write_page() does).
# <pre>, <code> and <textarea> are left as typed too.
smarten_html <- function(html) {
  # stringi (which stringr brings), not regmatches(gregexpr()): the same
  # pieces, forty times faster on a long page (0.95s -> 0.03s on No.
  # 19-1392's), the difference between minutes and hours over the case pages.
  segs <- stringi::stri_extract_all_regex(html, paste0(
    "(?is)<style\\b[^>]*>.*?</style>|<script\\b[^>]*>.*?</script>|<pre\\b[^>]*>.*?</pre>|",
    "<code\\b[^>]*>.*?</code>|<textarea\\b[^>]*>.*?</textarea>|<[^>]*>|[^<]+"))[[1]]
  txt <- !startsWith(segs, "<")
  cont <- grepl(.SM_INLINE_END, c("", segs[-length(segs)]), perl = TRUE, ignore.case = TRUE)
  segs[txt] <- .smarten_text(segs[txt], cont[txt])
  paste0(segs, collapse = "")
}

# Which feeds the published site actually has, as root-absolute paths.
#
# page_head() advertises only these. Advertising both unconditionally put a
# <link rel="alternate"> to a 404 on every index page for one release, because
# grants.xml turned out never to be written.
#
# Resolved from the gh-pages checkout, so it reflects what the PREVIOUS run
# published: a feed first written at the end of run N is advertised from run N+1.
# That one-run lag is the price of never emitting a dangling link, and it is the
# right way round -- a link to a feed that exists is always correct, a link to one
# that might exist is not.
#
# This lives HERE, beside its only consumer, rather than in feeds.R. It was in
# feeds.R and read through a SITE_FEEDS global that only build_dashboards.R set --
# so /conferences/, /arguments/ and /funnel/, whose renderers never set it and do
# not source feeds.R before writing their pages, advertised nothing at all.
# Making the link conditional fixed a wrong link and introduced a missing one on
# half the site, which is quieter and therefore worse.
#
# The default reads SITE_DIR, the environment convention every render entry point
# already uses, so a new caller gets the right answer without having to know any
# of this exists. Resolving on each call rather than pinning a global is safe:
# a page can only ever advertise a feed that is on disk when the page is written,
# which is the invariant that matters regardless of when the feeds get written.
site_feeds_present <- function(site_dir = Sys.getenv("SITE_DIR", unset = "site")) {
  f <- c("/feed.xml", "/grants.xml")
  f[file.exists(file.path(site_dir, sub("^/", "", f)))]
}

FEED_TITLES <- c("/feed.xml" = "Supreme Court Report",
                 "/grants.xml" = "Certiorari grants")

# A visible "follow by feed" line, or NULL when there are no feeds to offer.
#
# The feeds shipped with autodiscovery only -- a <link rel="alternate"> in the
# head and nothing a reader can see or copy. That makes them discoverable by
# software and invisible to people, which for a feature whose whole purpose was
# reach is most of the value left on the table.
#
# Labels are reader-facing, not file names: someone deciding whether to subscribe
# cares about "everything" versus "grants only", not about feed.xml.
FEED_LABELS <- c("/feed.xml" = "All updates", "/grants.xml" = "Certiorari grants")

feed_follow_line <- function(label = "Follow by feed",
                             site_dir = Sys.getenv("SITE_DIR", unset = "site")) {
  f <- site_feeds_present(site_dir)
  has_pod <- file.exists(file.path(site_dir, "arguments", "podcast.xml"))
  if (!length(f) && !has_pod) return(NULL)
  links <- lapply(f, function(x) tags$a(href = x, type = "application/atom+xml",
                                        FEED_LABELS[[x]]))
  if (has_pod) {
    links <- c(links, list(tags$a(href = "/arguments/podcast.xml",
                                  type = "application/rss+xml",
                                  "Oral arguments podcast")))
  }
  tags$p(class = "feeds", tags$span(class = "flabel", label), links)
}

# The <link rel="alternate"> tags themselves, as one raw string.
#
# Factored out because there are TWO hand-built heads on this site, not one: the
# funnel page carries its own fonts and stylesheet and so does not go through
# page_head(). Putting the loop only in page_head() left /funnel/ advertising
# nothing while the other six pages were fixed -- the audit caught it, but a
# shared helper is what stops it happening to a third head.
feed_autodiscovery_links <- function() {
  paste0(vapply(site_feeds_present(), function(f) sprintf(
    '<link rel="alternate" type="application/atom+xml" title="%s" href="%s">',
    FEED_TITLES[[f]], f), character(1)), collapse = "")
}

# Raw <head> for an index page (built as a string because htmltools drops the
# <head> singleton from as.character()).
#
# `extra_css` is appended AFTER INDEX_CSS and NAV_CSS, inside the same <style>,
# for a page that needs rules the shared sheet has no business carrying (the
# counsel leaderboards). It exists so such a page can still come through here:
# the alternative is a hand-built <head>, and this site has four of those, each
# of which has silently missed a sitewide head change at least once.
# `description` and `path` feed social_meta(): the one-or-two sentences a shared
# link shows, and the canonical URL. Both default to NULL so a caller that has
# nothing sensible to say says nothing, rather than shipping a card captioned
# with boilerplate.
# `extra_head` is raw markup appended last, for the rare page that needs a tag
# the shared head has no business carrying sitewide -- currently only the 404's
# robots noindex.
page_head <- function(title, jsonld = NULL, extra_css = NULL,
                      description = NULL, path = NULL,
                      og_type = c("website", "article"), extra_head = NULL) {
  og_type <- match.arg(og_type)
  paste0(
    "<head>",
    "<script async src='/analytics.js'></script>",
    '<meta charset="utf-8">',
    '<meta name="viewport" content="width=device-width, initial-scale=1">',
    '<link rel="icon" href="/favicon.svg" type="image/svg+xml"><link rel="alternate icon" href="/favicon.ico" sizes="any">',
    # Feed autodiscovery, on every index page rather than only the landing page:
    # a reader's "subscribe" button looks at whatever page they are standing on,
    # and the section indexes are where a returning reader lands.
    #
    # Resolved from disk on every call. There is deliberately no global to set and
    # therefore none to forget: the previous design had build_dashboards.R assign
    # a SITE_FEEDS global, which meant the three renderers that never assigned it
    # advertised nothing at all.
    feed_autodiscovery_links(),
    "<title>", htmlEscape(title), "</title>",
    social_meta(title, description, path, og_type),
    '<link rel="preconnect" href="https://fonts.googleapis.com">',
    '<link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>',
    '<link rel="stylesheet" href="', PAGE_FONTS_URL, '">',
    "<style>", INDEX_CSS, NAV_CSS, if (!is.null(extra_css)) extra_css else "",
    "</style>",
    if (!is.null(jsonld)) jsonld else "",
    if (!is.null(extra_head)) extra_head else "",
    "</head>")
}

# A ranked "most-read" panel from a data frame of docket / caption / views /
# href (see top_viewed_cases() in R/site_analytics.R). Returns NULL for zero
# rows so the caller can pass the result straight through: no data, no block.
#
# `note` should say plainly what window the ranking covers. The counts are real
# page views, not a smoothed or modelled figure, and are labelled as such.
most_read_panel <- function(df, heading = "Most-Read Cases", note = NULL,
                            show_counts = TRUE, subjects = character()) {
  if (is.null(df) || !nrow(df)) return(NULL)
  rows <- lapply(seq_len(nrow(df)), function(i) {
    dkt <- df$docket[i]
    sj  <- if (length(subjects) && dkt %in% names(subjects)) unname(subjects[[dkt]]) else NA_character_
    tags$li(tags$a(
      href = df$href[i],
      # The caption in its own span so the hover underline stays on it and off
      # the subject line under it (under, as in forecast_panel(), so the rank
      # and docket stay level with the case name).
      tags$span(class = "mc",
                tags$span(class = "mct", smarten(df$caption[i])),
                if (!is.na(sj)) tags$span(class = "ms", sj)),
      tags$span(class = "mdk", paste0("No. ", df$docket[i])),
      # One text node, not two: htmltools joins sibling children with a newline,
      # which HTML would collapse to "55 views" anyway but leaves the markup
      # reading as though the number and its unit were separate fields.
      if (isTRUE(show_counts))
        tags$span(class = "mv", paste0(format(df$views[i], big.mark = ","),
                                       if (df$views[i] == 1) " view" else " views"))
    ))
  })
  tags$section(
    class = "panel",
    tags$h2(heading),
    if (!is.null(note)) tags$p(class = "pnote", smarten(note)),
    tags$ol(class = "mostread", rows)
  )
}

# The About page: who makes this, where the code is, and how to report a problem.
#
# The contact line is the point of the page, not a footnote to it. This site
# publishes ~55,000 machine-generated pages about real litigation, and the people
# best placed to catch an error -- a wrong caption, a misread docket entry, a
# forecast cue that names the wrong mechanism -- are the lawyers who arrive from
# a search result. Giving them somewhere to send it is the whole job, which is
# why "About" is in SITE_SECTIONS rather than tucked into the landing page: it
# has to be reachable from a case page, since that is where readers actually are.
# The 404. GitHub Pages serves this file for ANY path it cannot resolve, and
# that one fact drives the whole design:
#
#   * Every href and fetch is root-absolute. The browser's URL stays at the
#     path the reader asked for, so a relative "cases/search.json" resolves to
#     /cases/cases/search.json from a case URL and the search silently returns
#     nothing -- the exact failure search_script()'s own comment warns about.
#   * The page cannot know what was requested at build time, so the one thing
#     it can usefully do about it is read location.pathname in the browser.
#
# Case pages are 99.5% of the site, so a mistyped or stale docket number is by
# far the likeliest way to land here. That is worth answering specifically
# rather than with a generic apology: the script below recognises a docket-
# shaped path, names the number that is not on file, and pre-runs the search
# for it.
write_404_page <- function(out_path) {
  # Root-absolute, because this page is served from paths it cannot predict.
  search_html <- search_script("/cases/search.json", "/cases/")

  # Docket-aware opener. Kept to one small script rather than a framework:
  #   /cases/24-1234.html -> "No. 24-1234 is not on file here."
  # and the search box is seeded with the number so the reader sees near
  # matches (a renumbered docket, the same case at a different stage) without
  # retyping it.
  #
  # dispatchEvent rather than focus(): the search loads its index on focus, and
  # calling focus() would yank the caret and the screen-reader cursor away from
  # the top of the page. Dispatching the event runs the same listener without
  # moving anything.
  dkt_script <- paste0("<script>(function(){",
    "var m=location.pathname.match(/\\/cases\\/([0-9]{2}[A-Za-z]?-?[0-9]+)\\.html$/);",
    "if(!m)return;var d=m[1];",
    "var h=document.getElementById('nf-dkt');",
    "if(h){h.textContent='No. '+d+' is not on file here.';h.hidden=false;}",
    "var q=document.getElementById('cq');",
    "if(q){q.value=d;q.dispatchEvent(new Event('focus'));",
    "q.dispatchEvent(new Event('input'));}",
    "})();</script>")

  body <- tags$body(
    HTML(site_masthead()),
    tags$main(
      id = "main", class = "wrap",
      tags$p(class = "kicker", "Not found"),
      tags$h1("No page at that address"),
      tags$hr(class = "brule"),
      # Filled in by the script when the path names a docket; hidden otherwise,
      # so a reader who lands here from a non-case URL is not told about a
      # docket number that was never in play.
      tags$p(id = "nf-dkt", class = "dek", hidden = NA, ""),
      tags$p(class = "dek", smarten(paste(
        "The link may be mistyped or out of date. Every docket the Court has",
        "opened since October Term 2017 has a page here — search for a case",
        "by name or number below, or start from one of the sections."))),
      HTML(SEARCH_HTML),
      tags$ul(class = "idx", lapply(SITE_SECTIONS, function(sec)
        tags$li(tags$a(
          class = "row", href = sec$href,
          tags$span(class = "d", HTML(sec$label)),
          tags$span(class = "count", HTML(sec$long)))))),
      # HTML(), not a bare string: htmltools escapes the text children of a tag,
      # so smarten("&larr; ...") shipped a literal "&amp;larr;" and the page
      # showed the entity instead of the arrow. The section labels two lines up
      # already use HTML() for the same reason. The leaf pages get away with the
      # bare entity because scr_write_page() pastes its back link as a string
      # rather than building it with tags.
      tags$p(class = "back", tags$a(href = "/", HTML("&larr; Supreme Court Report")))
    ),
    # No footer block: about.html does not carry one either, and case_footer()
    # is specific to a docket page (it links out to that case on
    # supremecourt.gov). The masthead is the navigation here.
    HTML(search_html),
    HTML(dkt_script)
  )
  html <- paste0("<!DOCTYPE html>\n<html lang=\"en\">\n",
    page_head("Page not found — Supreme Court Report",
              description = paste(
                "That address does not match a page on Supreme Court Report.",
                "Search the full docket by case name or number."),
              # No canonical: this file answers for every unresolved path, and
              # naming one URL as its canonical would be a lie on all the others.
              path = NULL,
              # A 404 is served with a 404 status, which crawlers already
              # respect -- but /404.html itself returns 200 if visited directly,
              # and that copy should not be indexed.
              extra_head = "<meta name=\"robots\" content=\"noindex\">"),
    "\n", as.character(body), "\n</html>\n")
  writeLines(enc2utf8(smarten_html(html)), out_path, useBytes = TRUE)
  invisible(out_path)
}

write_about_page <- function(out_path) {
  a <- function(href, ...) tags$a(href = href, target = "_blank", rel = "noopener", ...)
  body <- tags$body(
    HTML(site_masthead(active = "/about.html")),
    tags$main(
      id = "main", class = "wrap",
      tags$p(class = "kicker", "About"),
      tags$h1("Supreme Court Report"),
      tags$hr(class = "brule"),
      tags$p(class = "dek", smarten(paste(
        "Quantifying the U.S. Supreme Court's behavior and making it legible",
        "for the public."))),
      tags$div(
        class = "about",
        tags$p(HTML(paste0(
          "Supreme Court Report is built and maintained by ",
          as.character(a("https://tommybennett.com", "Tommy Bennett")), "."))),
        tags$p(smarten(paste(
          "Every page here is generated from the Court's own public docket data.",
          "The daily dashboards, the conference reports, the argument navigator",
          "and a page for each of the roughly 55,000 dockets on file are all",
          "pre-rendered as static HTML — there is no server, no tracking beyond",
          "aggregate page views, and no paywall."))),
        tags$p(HTML(paste0(
          "The cert-grant forecasts are estimates from a statistical model, not ",
          "predictions about any particular case. How the model is built, what it ",
          "gets right and where it is weakest are set out in ",
          as.character(tags$a(href = "/methods.html", "the methods note")), "."))),
        tags$p(HTML(paste0(
          "The code that fetches the data, fits the models and writes these pages ",
          "is open source: ",
          as.character(a("https://github.com/baldrige/ceRt", "github.com/baldrige/ceRt")),
          "."))),
        # Written as prose rather than as the .feeds strip used on the landing
        # page: About is where someone goes to find out what exists, so the
        # sentence explaining the difference between the two feeds is the useful
        # part.
        #
        # Built from site_feeds_present(), not hardcoded. Naming both feeds in
        # fixed prose and merely CHECKING that some feed exists is precisely the
        # bug the autodiscovery links shipped with once already: a link to a
        # grants.xml that was never written. Each clause is emitted only if its
        # own file is there.
        local({
          have <- site_feeds_present()
          has_pod <- file.exists(file.path(Sys.getenv("SITE_DIR", unset = "site"),
                                           "arguments", "podcast.xml"))
          clause <- c(
            "/feed.xml" = paste0(
              as.character(tags$a(href = "/feed.xml", type = "application/atom+xml",
                                  "all updates")),
              " carries new grants, the Court's order lists and decisions, conference reports and the daily docket"),
            "/grants.xml" = paste0(
              as.character(tags$a(href = "/grants.xml", type = "application/atom+xml",
                                  "certiorari grants")),
              " carries grants alone, which is a handful a month"))
          parts <- unname(clause[have])
          if (has_pod) {
            parts <- c(parts, paste0(
              as.character(tags$a(href = "/arguments/podcast.xml", type = "application/rss+xml",
                                  "oral arguments podcast")),
              " packages the Court's recordings with side-by-side chapters and synchronized transcripts for any podcast app"))
          }
          if (!length(parts)) return(NULL)
          tags$p(HTML(paste0(
            "Updates are published as feeds, which any feed or podcast app can ",
            "follow: ", paste(parts, collapse = "; "), ".")))
        }),
        # Case pages and the daily docket link here from their "Subject area"
        # label, so this is where the label has to explain itself: what the
        # categories are, what made it, and how often it is wrong.
        tags$section(
          id = "subject-areas",
          tags$h2("Subject areas"),
          tags$p(HTML(paste0(
            "Case pages and the daily docket label each petition with a subject area: one of the 14 ",
            "issue areas of the ",
            as.character(a("https://scdb.la.psu.edu/", "Supreme Court Database")),
            " (Criminal Procedure, Civil Rights, First Amendment, Economic Activity, Judicial Power and ",
            "so on), which scholars have used to classify the Court&rsquo;s decisions for decades. The ",
            "label is an estimate. A classification model reads the caption and the questions presented ",
            "and picks the area; it is not the Court&rsquo;s own description of the case, and the ",
            "Database itself codes only the cases the Court decides."))),
          tags$p(smarten(paste(
            "Checked against the Database's coding of 573 cases decided since 2017, the model",
            "agrees about 78% of the time, and about 81% on a hand-labelled sample of denied",
            "and pending petitions. Most of the disagreements are close calls, or cases the",
            "Database codes by how the Court disposed of them (as a question of standing, say)",
            "rather than by what the petition asked. A label is shown only when the model is",
            "reasonably sure of it — around 84% of cases — and not at all when the questions",
            "presented could not be read from the petition, as with many handwritten filings.")))),
        tags$section(
          class = "contact",
          tags$h2("Found a problem?"),
          tags$p(HTML(paste0(
            "Corrections and questions are welcome — email ",
            as.character(tags$a(href = "mailto:tbbennett@smu.edu", "tbbennett@smu.edu")),
            ". These pages are generated automatically, so an error in one is ",
            "usually an error in many; reports are genuinely useful."))))
      )
    ))
  html <- paste0("<!DOCTYPE html>\n<html lang=\"en\">\n",
                 page_head("About — Supreme Court Report",
                   description = paste(
                     "Who publishes Supreme Court Report, where the docket data comes from,",
                     "and what the forecasts do and do not claim."),
                   path = "/about.html"), "\n",
                 as.character(body), "\n</html>\n")
  writeLines(enc2utf8(html), out_path, useBytes = TRUE)
  invisible(out_path)
}

# A "likeliest grants" panel from a data frame of dkt / caption / prob / lift /
# href (see top_forecast_petitions() in R/site_forecast.R). Returns NULL for zero
# rows, like most_read_panel(), so the caller passes the result straight through.
#
# The probability is ALWAYS printed. The most-read panel deliberately withholds
# its counts -- there the ordering is the story and the raw numbers would leak
# the site's traffic volume -- but here the number *is* the claim, and a rank
# without it would assert a distinction the reader cannot check. `note` must
# carry the base rate: 14% reads as "unlikely" until you know the floor is 4.1%.
# "Upcoming at the Court": the next conferences and argument days, chronological.
#
# Dates carry a weekday. The Court's calendar is a weekly rhythm -- conferences
# on Fridays, arguments Monday through Wednesday -- and "Mon Oct 5" tells a
# reader something "Oct 5" does not.
#
# Returns NULL on no events, which is the correct state for most of the summer:
# an empty "Upcoming" heading is worse than no heading, because it reads as a
# thing that broke rather than a Court that is in recess.
# Put `sep` between every pair of `xs`, so a list of links renders as one run of
# text rather than needing a separator baked into each item.
.interleave <- function(xs, sep) {
  if (!length(xs)) return(list())
  out <- vector("list", 2L * length(xs) - 1L)
  out[seq(1, length(out), by = 2L)] <- xs
  if (length(xs) > 1L) out[seq(2, length(out), by = 2L)] <- list(sep)
  out
}

calendar_panel <- function(events, heading = "Upcoming at the Court",
                           note = NULL) {
  if (is.null(events) || !nrow(events)) return(NULL)
  # The row is no longer one big anchor. An argument day names every case it
  # hears and each one links to its own page, and anchors cannot nest -- so the
  # row is a plain container, the label links to the day's page (the argument
  # session, or that conference's report), and each case links to itself.
  has_items <- "items" %in% names(events)
  rows <- lapply(seq_len(nrow(events)), function(i) {
    d <- events$date[i]
    it <- if (has_items) events$items[[i]] else NULL
    detail <- if (is.data.frame(it) && nrow(it)) {
      # Separated by a middot, not a comma: captions contain commas of their own
      # ("Trump, President of the United States v. ..."), and a comma list of
      # them cannot be read apart.
      linked <- lapply(seq_len(nrow(it)), function(k)
        tags$a(href = paste0("cases/", it$dkt[k], ".html"), smarten(it$cap[k])))
      tags$span(class = "cdet",
                do.call(tagList, .interleave(linked, HTML(" &middot; "))))
    } else tags$span(class = "cdet", smarten(events$detail[i]))
    tags$li(tags$div(
      class = "crow",
      tags$span(class = "cwhen",
                tags$span(class = "cdow", format(d, "%a")),
                format(d, "%b %e")),
      tags$span(class = "ctx",
                tags$a(class = "ckind", href = events$href[i], events$label[i]),
                detail)))
  })
  tags$section(
    class = "panel cal",
    tags$h2(heading),
    if (!is.null(note)) tags$p(class = "pnote", smarten(note)),
    tags$ol(class = "cal", rows))
}

# "Recent decisions": the cases most recently decided by written opinion, from
# read_decided() in R/site_decisions.R. The calendar's rows, reused: a date
# gutter and a two-line body, so the two panels read as one page.
#
# The detail line is kind · author · disposition · Opinion. The kind word is
# plain bold text, not a chip -- TYPE_CHIPS belong to the dashboards' data
# tables, and a chip on a prose row would be the one element on the page styled
# that way. The opinion link is the row's one outbound link and the only one
# that takes the link colour; it opens in a new tab like the docket pages' own
# "Decided" link, because it is a PDF on another site.
#
# Rows sharing a `group` (one opinion, several dockets) render as one row that
# names every case and links each to its own page -- the same choice the
# calendar made when it stopped printing "and 1 other".
#
# Returns NULL on no rows, and the caller drops the panel entirely.
DECISION_KIND_LABELS <- c(argued = "Argued", application = "Emergency application",
                          summary = "Summary reversal")

# One line of a holding: the first sentence when it is a reasonable length,
# else the first `max` characters cut at a word break with an ellipsis. The
# Reporter's summaries are one to three sentences; the first carries the
# disposition.
.holding_line <- function(x, max = 240L) {
  x <- trimws(gsub("\\s+", " ", x))
  first <- regmatches(x, regexpr("^.*?[.!?](?=\\s|$)", x, perl = TRUE))
  s <- if (length(first) && nchar(first) <= max) first else x
  if (nchar(s) > max) s <- paste0(sub("\\s+\\S*$", "", substr(s, 1, max)), "…")
  s
}

# The writings line as a node: plain text, except that each writer named in
# `urls` ("Kavanaugh <url>" per line, from R/site_decisions.R) becomes a link
# to that writing's PDF -- the same class, colour and new-tab behaviour as the
# row's "Opinion" link, since it is the same kind of thing. A surname is
# linked at its first occurrence only; "Roberts, C.J." links on "Roberts".
.writings_node <- function(w, urls = NA_character_) {
  if (is.na(urls) || !nzchar(urls)) return(w)
  pairs <- strsplit(strsplit(urls, "\n", fixed = TRUE)[[1]], " ", fixed = TRUE)
  pairs <- pairs[vapply(pairs, length, integer(1)) == 2L]
  if (!length(pairs)) return(w)
  rest <- w; out <- ""
  esc <- htmltools::htmlEscape
  # Walk the line left to right, splitting at the earliest linked surname.
  # Built as one HTML string rather than a tagList: htmltools puts each child
  # on its own line, and the newline before ", joined by" would render as
  # "Alito , joined by".
  repeat {
    hits <- lapply(pairs, function(p) regexpr(sub(",.*$", "", p[1]), rest, fixed = TRUE))
    pos <- vapply(hits, function(h) as.integer(h), integer(1))
    if (!any(pos > 0)) break
    k <- which(pos > 0)[which.min(pos[pos > 0])]
    at <- pos[k]; len <- attr(hits[[k]], "match.length")
    out <- paste0(out, esc(substr(rest, 1, at - 1)),
                  "<a class=\"pdf\" href=\"", esc(pairs[[k]][2], attribute = TRUE),
                  "\" target=\"_blank\" rel=\"noopener\">", esc(substr(rest, at, at + len - 1)), "</a>")
    rest <- substr(rest, at + len, nchar(rest))
    pairs <- pairs[-k]
    if (!length(pairs)) break
  }
  HTML(paste0(out, esc(rest)))
}

# "Recent arguments": every argument whose transcript the Court posted in the
# last three weeks, newest first, from arguments/recent.json (written by
# R/argument_reader.R, the daily's run included, so an argument is here the
# afternoon it is heard). The same row layout as "Recent decisions": the day,
# the case (its argument page), who argued, and the bench's lean beside the
# usual rate. NULL -- no block -- when nothing was argued in the window.
arguments_panel <- function(site_dir, heading = "Recent arguments", n = 6L,
                            lean_path = "data/argument_lean.json") {
  p <- file.path(site_dir, "arguments", "recent.json")
  if (!file.exists(p)) return(NULL)
  rows <- tryCatch(jsonlite::fromJSON(p, simplifyVector = FALSE), error = function(e) list())
  # The window and the order are applied here: the file can carry a stale entry
  # after a merged publish, and is keyed rather than ordered.
  rows <- Filter(function(r) !is.null(r$date) && as.Date(r$date) >= Sys.Date() - 21, unname(rows))
  if (!length(rows)) return(NULL)
  rows <- utils::head(rows[order(vapply(rows, function(r) r$date, ""), decreasing = TRUE)], n)
  lis <- lapply(rows, function(r) {
    d <- as.Date(r$date)
    adv <- unlist(r$advocates)
    bits <- list()
    if (length(adv)) bits <- c(bits, list(paste("Argued by", paste(adv, collapse = ", "))))
    if (!is.null(r$p)) bits <- c(bits, list(tags$span(class = "dk",
      sprintf("Lean %d%% petitioner", as.integer(round(100 * as.numeric(r$p)))))))
    bits <- c(bits, list(tags$a(href = r$href, "Listen and read")))
    tags$li(tags$div(
      class = "crow",
      tags$span(class = "cwhen", tags$span(class = "cdow", format(d, "%a")), format(d, "%b %e")),
      tags$span(class = "ctx",
                tags$span(class = "ckind", tags$a(href = r$href, smarten(r$caption %||% r$dkt))),
                tags$span(class = "cdet", do.call(tagList, .interleave(bits, HTML(" &middot; ")))))))
  })
  note <- paste0("Most recent oral arguments, with recorded audio and official transcripts, ",
                 "plus an estimate of the Court's eventual ruling.")
  tags$section(
    class = "panel cal",
    tags$h2(heading),
    tags$p(class = "pnote", smarten(note)),
    tags$ol(class = "cal", lis),
    tags$p(class = "more", HTML("<a href='arguments/'>All arguments &rarr;</a>")))
}

# "Kannon K. Shanmugam (pet.) · Sarah M. Harris (amicus) · Kevin K. Russell
# (resp.)": a case's arguing counsel on `date`, in the Day Call's order, which
# is the order they rise. NA when the Day Call has no row for it. `dkt` may be
# several dockets heard as one.
.live_counsel <- function(daycalls, date, dkt) {
  if (is.null(daycalls) || !is.data.frame(daycalls) || !nrow(daycalls)) return(NA_character_)
  r <- daycalls[as.Date(daycalls$date) == as.Date(date) & daycalls$dkt %in% dkt & !is.na(daycalls$name), , drop = FALSE]
  if (!nrow(r)) return(NA_character_)
  tag <- ifelse(is.na(r$side), "",
         ifelse(r$side == "petitioner", " (pet.)",
         ifelse(r$side == "respondent", " (resp.)", " (amicus)")))
  paste0(r$name, tag, collapse = " · ")
}

# "Live now": the Court's live audio of an oral argument, on the landing page
# only while the Court is streaming one. The page cannot know that when it is
# built -- it is rebuilt three times a day -- so this writes the panel HIDDEN,
# with one list per argument day in the next `days` days (arguments/
# calendar.json, the cases in the order the Court hears them), and /live.js
# decides: it shows today's list and the panel while the stream's playlist is
# moving, and nothing at all on any other day. NULL -- no block, no script --
# when no argument day falls in the window. See docs/live-argument.md.
#
# Each row: the docket in the small label, the caption, and the counsel who
# will argue it, from the Court's Day Call (`daycalls`: read_day_calls()'s
# frame, R/argument_calendar.R). The Court posts a Day Call the afternoon of
# the business day before (Monday's went up Friday at 1 p.m.), so the counsel
# line is simply absent until it has.
live_argument_panel <- function(site_dir, as_of = Sys.Date(), days = 21L, daycalls = NULL) {
  p <- file.path(site_dir, "arguments", "calendar.json")
  if (!file.exists(p)) return(NULL)
  cal <- tryCatch(jsonlite::fromJSON(p), error = function(e) NULL)
  if (!is.data.frame(cal) || !nrow(cal) || !all(c("date", "dkt") %in% names(cal))) return(NULL)
  cal$date <- as.Date(cal$date)
  cal <- cal[!is.na(cal$date) & cal$date >= as_of & cal$date <= as_of + days, , drop = FALSE]
  if (!nrow(cal)) return(NULL)
  cal <- cal[order(cal$date, cal$slot %||% seq_len(nrow(cal))), , drop = FALSE]
  # The calendar's captions are the Court's capitals; the case pages' own are
  # cased (and role-stripped, as on every other panel).
  caps <- if (exists(".ord_captions")) get(".ord_captions")(site_dir) else list()
  ords <- c("First", "Second", "Third", "Fourth")
  lists <- lapply(split(cal, cal$date), function(g) {
    # Cases heard as one share a slot: one ordinal between them, and their
    # counsel together on the first row, since a Day Call files the petitioners'
    # lawyers under one docket and the respondents' under the other.
    slot <- if (is.null(g$slot)) rep(NA, nrow(g)) else g$slot
    slot <- ifelse(is.na(slot), paste0("row", seq_len(nrow(g))), as.character(slot))
    nth  <- match(slot, unique(slot))
    tags$ol(class = "cal", `data-day` = format(g$date[1]), hidden = NA,
      lapply(seq_len(nrow(g)), function(i) {
        dkt <- g$dkt[i]
        cap <- caps[[dkt]] %||% stringr::str_to_title(g$caption[i] %||% dkt)
        counsel <- if (duplicated(slot)[i]) NA_character_ else .live_counsel(daycalls, g$date[1], g$dkt[slot == slot[i]])
        tags$li(tags$div(class = "crow",
          tags$span(class = "cwhen", tags$span(class = "cdow", dkt), if (nth[i] <= length(ords)) ords[nth[i]] else as.character(nth[i])),
          tags$span(class = "ctx",
            tags$span(class = "ckind", tags$a(href = paste0("cases/", dkt, ".html"), smarten(cap))),
            if (!is.na(counsel)) tags$span(class = "cdet", counsel))))
      }))
  })
  tagList(
    tags$section(
      id = "live-arg", class = "panel cal live", hidden = NA,
      `aria-live` = "polite",
      tags$h2(tags$span(class = "ldot", `aria-hidden` = "true"), "Live now"),
      tags$p(class = "pnote", smarten(
        "The Court is hearing oral argument. Listen to the official audio stream here.")),
      unname(lists),
      tags$div(class = "lplay",
        tags$button(type = "button", id = "live-go", "Listen live"),
        tags$audio(id = "live-audio", controls = NA, preload = "none", hidden = NA),
        tags$span(class = "lstat", id = "live-stat")),
      tags$p(class = "more", HTML(paste0(
        "<a href='https://www.supremecourt.gov/oral_arguments/live.aspx' rel='noopener'>",
        "On the Court’s site &rarr;</a>")))),
    tags$script(src = "/live.js", defer = NA))
}

# `opinions`: docket -> the site's own page for that decision's opinion
# (opinions/index.json, R/opinion_page.R), as a named list or character vector.
# Where a row's docket has one, "Opinion" opens it and the Court's PDF sits
# beside it as "PDF"; where it has none -- a decision of this morning, built
# overnight; an order's opinion under the length the site sets -- the link is
# the Court's PDF, as it always was.
decisions_panel <- function(rows, heading = "Recent decisions", note = NULL, more = NULL, opinions = NULL) {
  if (is.null(rows) || !is.data.frame(rows) || !nrow(rows)) return(NULL)
  if (!("group" %in% names(rows))) rows$group <- rows$dkt
  groups <- unique(rows$group)
  lis <- lapply(groups, function(g) {
    r <- rows[rows$group == g, , drop = FALSE]
    d <- r$date[1]
    caps <- lapply(seq_len(nrow(r)), function(k)
      tags$a(href = paste0("cases/", r$dkt[k], ".html"), smarten(r$caption[k])))
    kind <- DECISION_KIND_LABELS[[r$kind[1]]] %||% r$kind[1]
    author <- r$author[1]
    if (!is.na(author) && identical(tolower(author), "per curiam")) author <- "Per curiam"
    bits <- list(tags$span(class = "dk", kind))
    if (!is.na(author) && nzchar(author)) bits <- c(bits, list(author))
    disp <- r$disposition[1]
    if (!is.na(disp) && nzchar(disp)) bits <- c(bits, list(disp))
    # The separate writings, from the Granted & Noted List (argued cases) or
    # the docket entry itself (applications), after the disposition:
    # "Reversed · Thomas and Alito dissenting". Where the Court's listing
    # supplied each writing's PDF (`writing_urls`, "Kavanaugh <url>" per
    # line), the writer's name is the link -- an application decided by an
    # order with a concurrence and a dissent (26A305) has no opinion of the
    # Court to hang an "Opinion" link on, and its writings ARE the opinions.
    w <- if ("writings" %in% names(r)) r$writings[1] else NA_character_
    wu <- if ("writing_urls" %in% names(r)) r$writing_urls[1] else NA_character_
    if (!is.na(w) && nzchar(w)) bits <- c(bits, list(.writings_node(w, wu)))
    url <- r$opinion_url[1]
    has_url <- !is.na(url) && nzchar(url)
    # Any docket of the group: consolidated cases share one opinion page.
    own <- NULL
    for (k in r$dkt) { h <- opinions[[k]]; if (!is.null(h) && !is.na(h) && nzchar(h)) { own <- h; break } }
    if (!is.null(own)) {
      bits <- c(bits, list(tags$a(class = "pdf", href = own, "Opinion")))
      if (has_url) bits <- c(bits, list(tags$a(class = "pdf", href = url, target = "_blank", rel = "noopener", "PDF")))
    } else if (has_url)
      bits <- c(bits, list(tags$a(class = "pdf", href = url, target = "_blank",
                                  rel = "noopener", "Opinion")))
    # The holding, where the slip-opinion feed supplied one: its first sentence,
    # or the first ~240 characters at a word break if that sentence runs long.
    hold <- if ("holding" %in% names(r)) r$holding[1] else NA_character_
    hold_node <- if (!is.na(hold) && nzchar(hold)) tags$span(class = "chold", smarten(.holding_line(hold))) else NULL
    tags$li(tags$div(
      class = "crow",
      tags$span(class = "cwhen",
                tags$span(class = "cdow", format(d, "%a")),
                format(d, "%b %e")),
      tags$span(class = "ctx",
                # Middots, not commas: captions carry commas of their own.
                tags$span(class = "ckind", do.call(tagList, .interleave(caps, HTML(" &middot; ")))),
                tags$span(class = "cdet", do.call(tagList, .interleave(bits, HTML(" &middot; ")))),
                hold_node)))
  })
  # "Holdings": off by default. Only offered when at least one row has one.
  any_hold <- "holding" %in% names(rows) && any(!is.na(rows$holding) & nzchar(rows$holding))
  hopt <- if (any_hold) tagList(
    tags$input(class = "wr", type = "checkbox", id = "hon",
               `aria-label` = "Show each decision's holding"),
    tags$div(class = "opts", tags$label(`for` = "hon", "Holdings"))) else NULL
  tags$section(
    class = "panel cal",
    tags$h2(heading),
    if (!is.null(note)) tags$p(class = "pnote", smarten(note)),
    hopt,
    tags$ol(class = "cal", lis),
    if (!is.null(more)) tags$p(class = "more", HTML(more)))
}

# The Likeliest-Grants panel: the site's front-page answer to "what should I
# look at". Each row is a case, its forecast, and -- where one could be reduced
# to a single readable line -- the question it asks.
#
# `short` and `long` are top_forecast_cases() frames for the two windows; either
# may be zero rows, because the panel suppresses itself when too few cases clear
# the lift floor. All three combinations are handled:
#   both        -> the toggle
#   one only    -> that window, rendered plain, with no control to click
#   neither     -> NULL, and the caller drops the panel entirely
# A toggle with one working side would be worse than no toggle: it invites a
# click that silently does nothing.
#
# `qp` is a named dkt -> one-line question vector (qp_lines_from_cache()). A
# missing entry is normal and shows the caption alone -- see qp_line() for why
# roughly a quarter of cases have no usable line.
forecast_panel <- function(short, long = NULL, qp = character(),
                           base_rate = NULL, heading = "Likeliest grants",
                           note_short = NULL, note_long = NULL,
                           links = NULL,
                           # A third window: every pending paid-docket case the
                           # site holds, from the weekly run's manifest
                           # (R/site_forecast.R), re-checked by the daily.
                           all = NULL, note_all = NULL,
                           # docket -> subject area, as load_subjects() returns.
                           subjects = character()) {
  has <- function(d) !is.null(d) && is.data.frame(d) && nrow(d) > 0
  if (!has(short) && !has(long)) return(NULL)

  rows <- function(df, cls) {
    if (!has(df)) return(NULL)
    lis <- lapply(seq_len(nrow(df)), function(i) {
      dkt <- df$dkt[i]
      q   <- if (!is.null(qp) && dkt %in% names(qp)) unname(qp[[dkt]]) else NA_character_
      # lift comes off the frame rather than being recomputed here: it is the
      # model's own number, and dividing by a base rate this function was handed
      # separately is how the two quietly disagree.
      mult <- if (!is.null(df$lift) && is.finite(df$lift[i]))
        sprintf("%.0f×", df$lift[i]) else NULL
      sj  <- if (length(subjects) && dkt %in% names(subjects)) unname(subjects[[dkt]]) else NA_character_
      tags$li(tags$a(
        href = df$href[i],
        tags$span(class = "gv", sprintf("%d%%", round(100 * df$prob[i])),
                  if (!is.null(mult)) tags$span(class = "gx", mult)),
        tags$span(class = "gtx",
                  tags$span(class = "gc", smarten(df$caption[i])),
                  # The subject area (R/subject_area.R), UNDER the caption, not
                  # over it: the row aligns on its first line's baseline, and a
                  # kicker there set the percentage and docket beside the label
                  # instead of the case -- and a labelled row out of step with an
                  # unlabelled one.
                  if (!is.na(sj)) tags$span(class = "gs", sj),
                  if (!is.na(q)) tags$span(class = "gq", smarten(q))),
        tags$span(class = "gd", paste0("No. ", dkt))))
    })
    tags$ol(class = paste("grants", cls), lis)
  }

  # The windows that survived, in display order. Each is a radio, a label, a
  # note and a list; the CSS hides every window but the checked one.
  wins <- list(
    list(id = "w7",   cls = "7",   label = "7 days",      aria = "Last 7 days",      df = short, note = note_short),
    list(id = "w28",  cls = "28",  label = "28 days",     aria = "Last 28 days",     df = long,  note = note_long),
    list(id = "wall", cls = "all", label = "All pending", aria = "Every pending case", df = all,  note = note_all))
  wins <- Filter(function(w) has(w$df), wins)
  multi <- length(wins) > 1L
  # "Questions": shows or hides the one-line question under each row. Checked
  # by default; see the .opts rules for why.
  qopt <- if (length(qp)) tagList(
    tags$input(class = "wr", type = "checkbox", id = "qon", checked = NA,
               `aria-label` = "Show the question each case asks"),
    tags$div(class = "opts", tags$label(`for` = "qon", "Questions"))) else NULL
  toggle <- if (multi) tagList(
    # Checked state lives on the FIRST window (the seven days), so a reader who
    # never touches the control sees what the panel has always shown.
    lapply(seq_along(wins), function(k) do.call(tags$input, c(
      list(class = "wr", type = "radio", name = "win", id = wins[[k]]$id),
      if (k == 1L) list(checked = NA),
      list(`aria-label` = wins[[k]]$aria)))),
    tags$div(class = "win", lapply(wins, function(w) tags$label(`for` = w$id, w$label)))) else NULL

  note <- function(txt, cls) if (!is.null(txt))
    tags$p(class = paste("pnote", cls), smarten(txt)) else NULL

  tags$section(
    class = "panel lead",
    tags$h2(heading),
    qopt, toggle,
    # When only one window survived, its note carries no toggle class -- there is
    # nothing to hide it against.
    lapply(wins, function(w) note(w$note, if (multi) paste0("n", w$cls) else "")),
    lapply(wins, function(w) rows(w$df, paste0("g", w$cls))),
    if (!is.null(links)) tags$p(class = "more", HTML(links)))
}

# Render a styled index/landing page. `items` is a list of lists with $href,
# $label and optional $meta (a muted right-aligned note). `new_tab` opens the
# row links in a new tab (matches the prior dashboard-index behavior).
# `panel` is an optional extra block (e.g. most_read_panel()) placed after the
# section index -- the sections are the site's navigation and stay on top.
# `active` is a SITE_SECTIONS href to mark in the masthead, or NULL. `crumb` is
# list(label=, section=) for a breadcrumb beneath the masthead. `wordmark_only`
# suppresses the section links (the landing page, which IS the section list).
styled_index_page <- function(out_path, title, heading, items,
                              kicker = NULL, dek = NULL, back = NULL,
                              new_tab = TRUE, search = FALSE, panel = NULL,
                              # A block that belongs ABOVE the search box and the
                              # section list. `panel` sits below both, which was
                              # right while that list was the page's navigation --
                              # the landing page's masthead carries that now, so the
                              # forecast leads and the list is a reference under it.
                              panel_top = NULL,
                              # search_top puts the box directly under the dek,
                              # ABOVE panel_top. The landing page asks for it:
                              # the search is the door to 56,000 pages and a
                              # returning reader wants a case before a forecast.
                              search_top = FALSE,
                              active = NULL, crumb = NULL, wordmark_only = FALSE,
                              search_json = "cases/search.json",
                              search_prefix = "cases/", feeds = FALSE,
                              # Shared-link card. `dek` is the page's own one-line
                              # summary and is exactly what a card wants, so it is
                              # the default rather than a second thing to write.
                              description = NULL, path = NULL,
                              # The landing page's layout (2026-11-11; see "The
                              # landing page" in docs/navigation.md). Each is NULL
                              # on every other index page, which renders as before.
                              #  columns: list(main = list(name = panel, ...),
                              #           side = list(...), phone = c(names)).
                              #           Two columns from 62rem; below that one
                              #           column in `phone` order. Replaces
                              #           panel_top's panels and `panel`.
                              #  groups:  c(key = "Heading", ...): the section list
                              #           as "Explore the site", one list per key,
                              #           from each item's $group. An item with no
                              #           group is left out (About: the masthead
                              #           carries it). An item's $recent strip
                              #           shows only if $recent_grouped is TRUE.
                              #  title_block: FALSE drops the kicker, the title,
                              #           the rule, the dek and the search box's
                              #           questions-presented line from view. The
                              #           title stays as a visually hidden <h1>,
                              #           and the dek still writes the page's
                              #           description.
                              #  search_masthead: TRUE puts the search box in the
                              #           masthead's first row, beside the
                              #           wordmark, instead of in the page (no
                              #           questions-presented line there).
                              columns = NULL, groups = NULL,
                              title_block = TRUE, search_masthead = FALSE) {
  # The masthead's search box: the page's own, minus the questions-presented
  # line, with a placeholder short enough for the row it shares on a phone.
  mast_search <- if (isTRUE(search) && isTRUE(search_masthead)) {
    s <- sub("<p class='cqp'>.*?</p>", "", SEARCH_HTML, perl = TRUE)
    s <- sub("<div class='csearch'>", "<div class='csearch smast-search' role='search'>", s, fixed = TRUE)
    sub("placeholder='[^']*'", "placeholder='Case name or docket no.'", s)
  }
  # Grouped, a row keeps its strip of latest pages only where the item asks for
  # it (`recent_grouped`): the dated sections, where the newest page is what a
  # returning reader came for. The rest stay one line in a third of the width.
  if (!is.null(groups)) items <- lapply(items, function(it) {
    if (!isTRUE(it$recent_grouped)) it$recent <- NULL
    it
  })
  rows <- lapply(items, function(it) {
    has_meta <- !is.null(it$meta) && nzchar(it$meta)
    # `meta_wrap`: a note long enough to need more than one line (see the
    # .count.long rule). Its " \u00B7 "-separated items are kept whole, so a
    # line breaks between "230 denied" and "4 habeas denied", never inside one.
    # The separator rides at the END of the item before it ("230 denied \u00B7"),
    # so a line can end on a dot but never start with one.
    wrap <- has_meta && isTRUE(it$meta_wrap)
    a_args <- list(class = if (wrap) "row longmeta" else "row", href = it$href)
    if (isTRUE(new_tab)) { a_args$target <- "_blank"; a_args$rel <- "noopener" }
    meta_node <- if (wrap) {
      segs <- strsplit(smarten(it$meta), " \u00B7 ", fixed = TRUE)[[1]]
      n_seg <- length(segs)
      segs[-n_seg] <- paste0(segs[-n_seg], " \u00B7")
      tags$span(class = "count long", lapply(segs, function(s) tags$span(class = "seg", s)))
    } else if (has_meta) tags$span(class = "count", smarten(it$meta))
    a_args <- c(a_args, list(tags$span(class = "d", smarten(it$label)), meta_node))
    # Optional strip of the category's most recent pages, listed horizontally in
    # a smaller, muted style beneath the main link. Each is its own <a>, so it
    # sits outside the block-level row link (anchors can't nest).
    recent_strip <- NULL
    if (!is.null(it$recent) && length(it$recent) > 0) {
      rlinks <- lapply(it$recent, function(rc) {
        ra <- list(href = rc$href, rc$label)
        if (isTRUE(new_tab)) { ra$target <- "_blank"; ra$rel <- "noopener" }
        do.call(tags$a, ra)
      })
      recent_strip <- tags$div(
        class = "recent",
        tags$span(class = "rlabel", it$recent_label %||% "Latest"),
        rlinks
      )
    }
    tags$li(do.call(tags$a, a_args), recent_strip)
  })
  heading_node <- if (grepl("<em>", heading, fixed = TRUE))
    tags$h1(HTML(smarten(heading))) else tags$h1(smarten(heading))
  # The section list: flat, or grouped under "Explore the site".
  index_node <- if (is.null(groups)) tags$ul(class = "idx", rows) else {
    key <- vapply(items, function(it) it$group %||% NA_character_, character(1))
    blocks <- lapply(names(groups), function(g) {
      if (!any(key %in% g)) return(NULL)
      tags$div(tags$h3(smarten(groups[[g]])), tags$ul(class = "idx", rows[key %in% g]))
    })
    tags$section(class = "explore", tags$h2("Explore the site"),
                 tags$div(class = "groups", blocks))
  }
  # Each panel sits in a .slot carrying its phone position as a flex `order`:
  # under 62rem the columns are display:contents, so every slot is an item of
  # one flex column and the order applies; above it they are grid columns and
  # the order is inert. One copy of each panel in the page, not one per layout.
  cols_node <- if (!is.null(columns)) {
    ph <- columns$phone %||% character()
    col <- function(lst, cls) {
      lst <- Filter(Negate(is.null), lst)
      tags$div(class = paste("col", cls), unname(Map(function(nm, p) {
        k <- match(nm, ph)
        tags$div(class = "slot", style = if (!is.na(k)) sprintf("order:%d", k), p)
      }, names(lst), lst)))
    }
    tags$div(class = "cols", col(columns$main, "cmain"), col(columns$side, "cside"))
  }
  body <- tags$body(
    HTML(site_masthead(active = active, wordmark_only = wordmark_only, search = mast_search)),
    tags$main(
    id = "main",
    class = if (is.null(columns)) "wrap" else "wrap home",
    if (!is.null(crumb)) HTML(site_breadcrumb(crumb$label, crumb$section)),
    if (!is.null(kicker) && title_block) tags$p(class = "kicker", smarten(kicker)),
    if (title_block) heading_node else tags$h1(class = "vh", smarten(heading)),
    if (title_block) tags$hr(class = "brule"),
    if (!is.null(dek) && title_block) tags$p(class = "dek", smarten(dek)),
    if (isTRUE(search) && isTRUE(search_top) && is.null(mast_search)) HTML(SEARCH_HTML),
    panel_top,
    cols_node,
    if (isTRUE(search) && !isTRUE(search_top) && is.null(mast_search)) HTML(SEARCH_HTML),
    index_node,
    panel,
    # Below the panels, above the back link: a reader who has scrolled the whole
    # section list is the one who might want telling when it changes.
    if (isTRUE(feeds)) feed_follow_line(),
    if (!is.null(back)) tags$p(class = "back", tags$a(href = back$href, smarten(back$label))),
    if (isTRUE(search)) HTML(search_script(search_json, search_prefix))
  ))
  jsonld <- if (!is.null(crumb))
    site_breadcrumb_jsonld(crumb$label, crumb$section) else NULL
  html <- paste0("<!DOCTYPE html>\n<html lang=\"en\">\n",
                 page_head(title, jsonld, description = description %||% dek,
                           path = path), "\n", as.character(body), "\n</html>\n")
  writeLines(enc2utf8(html), out_path, useBytes = TRUE)
  invisible(out_path)
}

# Return the `n` most recent child pages of `dir` as a list of {href, label},
# newest first, for the compact "recent" strip beneath a landing-page category.
# `pattern` selects the files; `sort_key` maps the filename vector to a sortable
# vector (Date or integer, newest = largest); `label` maps the filename vector
# to display strings. `prefix` is prepended to each href so links resolve from
# the landing page (e.g. "dashboards/"). Empty list if the dir or matches are
# absent, so callers can attach it unconditionally.
recent_children <- function(dir, pattern, sort_key, label, prefix, n = 3L) {
  if (!dir.exists(dir)) return(list())
  files <- list.files(dir, pattern = pattern)
  if (length(files) == 0) return(list())
  files <- utils::head(files[order(sort_key(files), decreasing = TRUE)], n)
  labs <- label(files)
  lapply(seq_along(files), function(i)
    list(href = paste0(prefix, files[i]), label = labs[i]))
}

# gtsave() with a browser <title> and a mobile viewport meta injected into the
# generated <head> (gt emits neither). Keeps the gt table's own styling intact.
gtsave_titled <- function(tbl, filename, path, title) {
  gt::gtsave(tbl, filename, path = path)
  fp <- file.path(path, filename)
  txt <- paste(readLines(fp, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  inject <- paste0(
    '<meta name="viewport" content="width=device-width, initial-scale=1"/>',
    '<link rel="icon" href="/favicon.svg" type="image/svg+xml"><link rel="alternate icon" href="/favicon.ico" sizes="any">',
    "<title>", htmlEscape(title), "</title>")
  if (grepl("</head>", txt, fixed = TRUE)) {
    txt <- sub("</head>", paste0(inject, "</head>"), txt, fixed = TRUE)
  }
  writeLines(enc2utf8(txt), fp, useBytes = TRUE)
  invisible(fp)
}

# ---- the Justices' portraits ---------------------------------------------------
# data/portraits/<surname>.jpg with the face geometry OpenCV found
# (data/portraits/crops.json; docs/justices.md), published at
# /justices/portraits/ by render_justices(). Official Court photographs, U.S.
# government works in the public domain. Used by the Justices pages and the
# opinion pages, so the crop is written once.
PORTRAITS_SRC <- "data/portraits"
PORTRAIT_CREDIT <- paste0("Portraits: the Justices&rsquo; official photographs, Collection of the Supreme Court of the ",
                          "United States, public domain as works of the U.S. government, via Wikimedia Commons.")
portrait_crops <- function() {
  cj <- file.path(PORTRAITS_SRC, "crops.json")
  if (file.exists(cj)) jsonlite::fromJSON(cj, simplifyVector = FALSE) else list()
}
# The inline style that shows one portrait's face in a square of `px` CSS
# pixels: a window a little over two face-widths wide, centred a little above
# the face centre so the hair is in and the collar is not, clamped to the
# image, and expressed as a CSS background so no image is re-encoded. `p` is
# one entry of crops.json (iw, ih, fw, nx, ny); `url` where the file is served.
portrait_crop_style <- function(p, px, url) {
  side <- min(max(p$fw * 2.1, 70), p$iw, p$ih)
  x0 <- min(max(p$nx - side / 2, 0), p$iw - side)
  y0 <- min(max(p$ny - side * 0.5, 0), p$ih - side)
  k <- px / side
  sprintf("background-image:url(%s);background-size:%.1fpx %.1fpx;background-position:%.1fpx %.1fpx",
          url, p$iw * k, p$ih * k, -x0 * k, -y0 * k)
}
