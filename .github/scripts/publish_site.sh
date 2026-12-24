#!/usr/bin/env bash
# publish_site.sh --------------------------------------------------------------
# Commit a gh-pages checkout and push it, surviving a concurrent push from
# another workflow. Run from INSIDE the checkout:
#
#   working-directory: site
#   run: ../.github/scripts/publish_site.sh "Daily dashboard refresh $(date -u +%F)"
#
# Four workflows publish to gh-pages -- daily, conferences, rerender-dockets and
# fill-throttled-dockets -- and each carried its own copy of this loop, with its
# own comment explaining why a rebase could never conflict. All three of those
# explanations were wrong:
#
#   daily.yml            "conferences touch conferences/ + funnel/"
#   conferences.yml      "daily touches dashboards/ + the landing index"
#   rerender-dockets.yml "this job only touches cases/"
#
# They were true once. render_conferences.R has since gained a
# render_dockets_for() call, so conferences writes cases/ as well, and every one
# of these jobs now touches cases/.manifest.json and cases/search.json. On
# 2026-07-31 a daily and a conference run overlapped, the rebase conflicted on
# the manifest, and because a `run:` step is `bash -e` the failed `git pull
# --rebase` killed the job outright -- a five-attempt retry loop that got one
# attempt, and lost a clean 153/153 fetch at the last step.
#
# So: one copy, and it resolves the conflict it will actually meet.

set -euo pipefail

# With no paths, this is a full site publish: stage everything and re-assert the
# domain and favicon. With paths, stage only those -- the QP backfills touch one
# cache file and should not sweep up whatever else is in the tree, nor claim to
# be republishing the site.
MSG="${1:?usage: publish_site.sh <commit message> [path ...]}"
shift
PATHS=("$@")

# Every derived cache published to gh-pages. All are JSON objects keyed by
# docket, and each is written by more than one workflow, so a conflict has a
# well-defined resolution -- the union -- rather than a side to pick. Anything
# ELSE conflicting is a real disagreement about page content, and this script
# refuses to guess at those.
#
#   cases/.manifest.json                 render hashes; daily, conferences,
#                                        rerender, fill-throttled
#   cases/search.json                    docket -> caption, same four
#   cases/forecasts.json                 "<docket>@<conf_date>" -> what the site
#                                        forecast BEFORE that conference.
#                                        Append-only per key by construction (see
#                                        R/forecast_log.R), so a union is exactly
#                                        right -- and a union can never resurrect
#                                        a retired key here, because nothing ever
#                                        retires one.
#   cases/grants.json                    docket -> grant date/caption/order, for
#                                        the Atom feeds. Written by conferences
#                                        (full-term data, where grants are
#                                        visible) and by the daily (which can
#                                        only see one inside its trailing fetch
#                                        window). Append-only per key, so a union
#                                        is exactly right.
#
# cases/pending.json is deliberately NOT in this list, and that is a semantic
# distinction rather than an oversight. Every cache above is append-only per key,
# which is what makes `*` the right resolution. pending.json is the opposite: a
# docket disposed of since the last run has to DISAPPEAR from it, or the fetch
# list only ever grows. Unioning it would resurrect exactly the keys the render
# step just retired. Only conferences.yml writes it, and that workflow does not
# run concurrently with itself (concurrency: conference-reports), so a conflict
# on it means something genuinely unexpected -- which the fall-through below
# already refuses to guess at.
#   conferences/qp_cache.json            render_conferences.R AND both QP
#                                        backfills -- 16 MB, the most expensive
#                                        thing here to lose
#   conferences/qp_tried.json            docket -> the petition URL a QP
#                                        backfill read and found no question in
#                                        (enrich_qp.R). Only backfill-qp-all.yml
#                                        writes it; the union is right.
#   dashboards/qp_cache.json             the daily
#   dashboards/petition_signals_cache.json  Rule 10 signals, the daily
#   arguments/qp_cache.json              render_arguments.R
#   conferences/sg_views_cache.json      the SG's recommendation per answered
#                                        CVSG (R/sg_views.R); an entry is a pure
#                                        function of its brief, so union is right
#   cases/headline_shadow.json           "<docket>@<date>" -> the day model in
#                                        shadow beside the published headline
#                                        (R/cert_daily.R). Append-only per key,
#                                        like forecasts.json, so union is right.
#   applications/applications.json      docket -> the nightly's classified
#                                        application, re-read for the undecided
#                                        ones by the daily (applications_daily()).
#                                        This run's row wins per key; a key the
#                                        other side dropped is still a valid row.
#   cases/subjects.json                 docket -> subject-area label; the daily
#                                        and subject-areas.yml. Each entry is a
#                                        pure function of its own input hash, so
#                                        the union (this run's entry winning) is
#                                        right; "_meta" is one more key.
#   cases/watch_status.json             docket -> compact status summary for the
#                                        client-side Saved Cases watchlist; daily
#                                        and conferences both update it, and this
#                                        run's entry wins per docket key.
DERIVED='cases/.manifest.json cases/search.json cases/grants.json cases/forecasts.json
         cases/headline_shadow.json cases/watch_status.json
         conferences/qp_cache.json conferences/qp_tried.json dashboards/qp_cache.json
         dashboards/petition_signals_cache.json arguments/qp_cache.json
         conferences/sg_views_cache.json applications/applications.json
         cases/subjects.json arguments/transcripts.json arguments/readers.json arguments/recent.json
         arguments/leans.json arguments/podcast_enclosures.json arguments/lean_scores.json'

git config user.name  "github-actions[bot]"
git config user.email "github-actions[bot]@users.noreply.github.com"

if [ ${#PATHS[@]} -eq 0 ]; then
  # GitHub Pages serves supremecourt.report only while this CNAME exists at the
  # gh-pages root; the favicon is re-asserted for the same reason. Both are
  # rewritten on every full publish so no rebuild can silently drop them.
  echo "supremecourt.report" > CNAME
  cp ../favicon.svg ../favicon.ico . 2>/dev/null || true
  git add -A
else
  git add -- "${PATHS[@]}"
fi
if git diff --cached --quiet; then
  echo "No changes to publish."
  exit 0
fi
git commit -m "$MSG"

# Resolve a conflict in the derived caches by unioning them. Returns non-zero if
# anything is still unmerged afterwards, which means the conflict was somewhere
# this script has no business deciding.
#
# On a key both sides hold, this run's entry wins ONLY IF THIS RUN CHANGED IT.
# Each job starts from a checkout of gh-pages and carries every key it did not
# touch along unchanged, so "ours wins" on its own also puts back the old value
# of every key the other job has just updated. On 2026-12-24 a conferences run
# landed 80 seconds after a re-render of OT2017-24 and reverted 49,567 of its
# hashes in cases/.manifest.json that way. The pages were right, but the record
# of them was not: they would all have been rendered again, and going back to the
# earlier inputs would have matched the old hash and skipped them. So compare
# with :1, the gh-pages this run started from.
resolve_derived() {
  local f base ours theirs ok=1
  for f in $DERIVED; do
    git ls-files -u -- "$f" | grep -q . || continue
    base=$(mktemp); ours=$(mktemp); theirs=$(mktemp)
    # During a rebase the stages invert relative to intuition: :2 is the
    # upstream tip already on gh-pages, :3 is the commit being replayed (ours).
    # :1 is their common base, absent when both sides added the file: then every
    # entry of ours counts as changed.
    git show ":1:$f" > "$base"   2>/dev/null || echo '{}' > "$base"
    git show ":3:$f" > "$ours"   2>/dev/null || echo '{}' > "$ours"
    git show ":2:$f" > "$theirs" 2>/dev/null || echo '{}' > "$theirs"
    # `*` merges right into left, so the entries we keep from ours win per key.
    # We keep the ones this run changed, and any that upstream does not hold.
    if jq -s '.[0] as $base | .[1] as $theirs | .[2] as $ours
              | $theirs * ($ours | with_entries(select(.key as $k
                  | ($theirs | has($k) | not) or $base[$k] != .value)))' \
         "$base" "$theirs" "$ours" > "$f"; then
      git add "$f"
      echo "  resolved $f by union ($(jq 'length' "$f") keys)"
    else
      echo "  jq failed on $f" >&2; ok=0
    fi
    rm -f "$base" "$ours" "$theirs"
  done

  # ---- the shared leaf stylesheet --------------------------------------------
  #
  # /leaf.css is written by every workflow that renders an interactive leaf
  # (daily, conferences), from the SCR_CSS/NAV_CSS in the main checkout each
  # was dispatched with. Two runs on the same main write identical bytes and
  # never conflict; two runs straddling a stylesheet change on main do, and
  # either side is acceptable -- the next full publish rewrites the file from
  # whatever main is by then. Keep the copy being replayed (:3), which is the
  # later checkout. The ?v= hashes in the other side's pages point at the
  # sheet's fixed name and still resolve; they only miss Pages' cache, once.
  #
  # /lib/ needs no rule: every file there is named by package version and is
  # only ever added, and git resolves two identical adds without conflict.
  if git ls-files -u -- leaf.css | grep -q .; then
    git show ":3:leaf.css" > leaf.css && git add leaf.css &&
      echo "  resolved leaf.css by keeping this run's render" || ok=0
  fi

  # ---- the Forecast Scorecard (R/scorecard.R) ---------------------------------
  #
  # Rewritten whole by the daily (the day an order list lands) and by the
  # nightly conferences run (new ledger entries, case details). Every file is a
  # pure function of the ledger and the order lists, both of which are merged
  # above or never conflict, so either side is a correct scorecard and the next
  # run of either workflow rebuilds it from the merged inputs. Keep the copy
  # being replayed, as for leaf.css.
  #
  # The Interim page, likewise: rewritten by the nightly and by the daily
  # (applications_daily()) from the snapshot merged above, so either side is a
  # correct page and the next run of either rebuilds it.
  local sc
  for sc in scorecard/scorecard.json scorecard/index.html scorecard/scorecard.js \
            applications/index.html justices/opinion-watch.html; do
    if git ls-files -u -- "$sc" | grep -q .; then
      git show ":3:$sc" > "$sc" && git add "$sc" &&
        echo "  resolved $sc by keeping this run's render" || ok=0
    fi
  done

  # ---- the questions index (R/qp_index.R) -------------------------------------
  #
  # /questions/ and /qp.js are rebuilt whole by the daily and by conferences,
  # each from the QP caches merged above. Either side's files are a correct
  # index of the caches that side saw, and the next run of either rebuilds from
  # the union, so keep the copy being replayed -- as for the scorecard. A file
  # this run deleted (a bucket that lost its last neighbour) stays deleted.
  local qf
  for qf in $(git ls-files -u -- questions qp.js 2>/dev/null | sed 's/.*\t//' | sort -u); do
    if git cat-file -e ":3:$qf" 2>/dev/null; then
      git show ":3:$qf" > "$qf" && git add "$qf" || ok=0
    else
      git rm -q --cached "$qf" 2>/dev/null; rm -f "$qf"
    fi
    echo "  resolved $qf by keeping this run's build"
  done

  # ---- docket pages -----------------------------------------------------------
  #
  # On 2026-08-10 a conferences run and the 18:57 daily overlapped. Both had just
  # fetched the same brand-new dockets and rendered pages for them, so the rebase
  # produced add/add conflicts on cases/26-178.html and cases/26-5266.html
  # alongside the manifest. The manifest unioned fine; the pages fell through to
  # "refusing to resolve blind" and the WHOLE conferences run was discarded --
  # 44 files, including a rename and a QP fix that then had to be re-run.
  #
  # This is not an exotic case. Any two publishers that fetch the same docket
  # minutes apart will render it from slightly different event data, and both
  # daily.yml and conferences.yml call render_dockets_for().
  #
  # THE RESOLUTION, and why it is safe rather than a guess:
  #
  #   * Keep the copy already on gh-pages. It is what readers are being served,
  #     and we have no way to tell from the conflict which fetch was later.
  #   * Then DROP that docket's key from cases/.manifest.json. The manifest is a
  #     render cache keyed by docket; deleting a key means "render this again".
  #     So whichever copy we kept, the next run regenerates the page from fresh
  #     data. The choice above stops being load-bearing.
  #
  # Doing only the first half would be the actual trap: the manifest union lets
  # OUR hash win per key, so keeping THEIR page while recording OUR hash would
  # convince every future run that the published page is current when it is not.
  local pages n_pages man=cases/.manifest.json
  pages=$(git ls-files -u -- 'cases/*.html' 2>/dev/null | sed 's/.*\t//' | sort -u)
  n_pages=$(printf '%s' "$pages" | grep -c . || true)
  if [ "${n_pages:-0}" -gt 0 ]; then
    # A cap, because "thousands of pages conflict" is not this race -- it is
    # something else entirely, and this function should not paper over it.
    if [ "$n_pages" -gt 200 ]; then
      echo "  $n_pages conflicting docket pages -- far past the overlap this handles;" >&2
      echo "  refusing. Investigate rather than resolving." >&2
      ok=0
    else
      local dk keys=""
      for f in $pages; do
        # :2 is the upstream tip already on gh-pages (see the note above).
        git show ":2:$f" > "$f" 2>/dev/null || git show ":3:$f" > "$f"
        git add "$f"
        dk=$(basename "$f" .html)
        keys="$keys $dk"
      done
      echo "  kept the published copy of $n_pages docket page(s):$(printf '%s' "$keys" | cut -c1-120)"
      if [ -f "$man" ] && [ -n "$keys" ]; then
        if printf '%s\n' $keys | jq -R . | jq -s . > /tmp/_drop.json &&
           jq --slurpfile d /tmp/_drop.json 'delpaths([$d[0][] | [.]])' "$man" > "$man.tmp"; then
          mv "$man.tmp" "$man"; git add "$man"
          echo "  dropped $n_pages key(s) from $man so the next run re-renders them"
        else
          echo "  could not drop keys from $man" >&2; ok=0
        fi
        rm -f /tmp/_drop.json
      fi
    fi
  fi

  [ "$ok" = 1 ] && ! git ls-files -u | grep -q .
}

for i in 1 2 3 4 5; do
  if git push origin gh-pages; then exit 0; fi
  echo "push rejected; rebasing onto latest gh-pages (attempt $i)"
  if ! git pull --rebase origin gh-pages; then
    if resolve_derived; then
      GIT_EDITOR=true git rebase --continue
    else
      git rebase --abort || true
      echo "rebase conflict outside the derived caches -- refusing to resolve blind" >&2
      exit 1
    fi
  fi
  sleep $((RANDOM % 5 + 3))
done

echo "still could not publish after 5 attempts" >&2
exit 1
