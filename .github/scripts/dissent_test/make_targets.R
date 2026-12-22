# The petitions the dissent-below test needs data for: every paid petition in the
# training corpus (OT2017-24), with its court below, the judgment, the docketing
# date and any separately filed appendix. Writes data-raw/dissent_test/targets.csv.
# Run from the repo root. See docs/dissent-below-test.md.
suppressPackageStartupMessages(library(tidyverse))
source("R/cert_funnel.R"); source("R/petition_signals.R")
corpus <- readRDS("data-raw/cert_corpus.rds") |> filter(type == "paid", !is.na(label))
raw <- map_dfr(Sys.glob("data-raw/ot_*.rds"), function(f) {
  d <- readRDS(f)
  tibble(dkt = d$dkt, lower = as.character(d$lower), lower_dkt = as.character(d$lower_dkt),
         lower_date = as.character(d$lower_date), docketed = as.character(d$date),
         appx = map_chr(d$events, ~ paste(find_appendix_urls(.x), collapse = " ")))
}) |> distinct(dkt, .keep_all = TRUE)
t <- corpus |> distinct(dkt, term_year) |> inner_join(raw, by = "dkt") |> arrange(dkt)
dir.create("data-raw/dissent_test", showWarnings = FALSE)
write_csv(t, "data-raw/dissent_test/targets.csv", na = "")
cat(nrow(t), "petitions;", sum(str_detect(t$lower, "Court of Appeals for the .* Circuit"), na.rm = TRUE),
    "from the circuits;", sum(nzchar(t$appx)), "with a separate appendix\n")
print(count(t, term_year, circuit = str_detect(lower, "Court of Appeals for the .* Circuit"), sep = nzchar(appx)), n = 60)
