# Generate the podcast cover artwork (podcast-cover.png, 3000x3000) from the
# site palette. Apple Podcasts & Spotify require a square 3000x3000 px PNG/JPG.
#
# Run once and commit the result; build_podcast.py copies it to
# arguments/podcast-cover.png on every build. Same no-CI-rasteriser rationale as
# docs/make_og_image.R.
#
#   Rscript docs/make_podcast_cover.R

suppressPackageStartupMessages({ library(ragg); library(grid) })
source("R/palette.R")

S <- 3000
out <- "podcast-cover.png"

top <- function(px) unit(S - px, "pt")

agg_png(out, width = S, height = S, units = "px", background = pal("paper"), res = 72)
grid.newpage()

# Hairline double frame echoing the broadsheet masthead rule.
grid.rect(x = unit(120, "pt"), y = unit(120, "pt"),
          width = unit(S - 240, "pt"), height = unit(S - 240, "pt"),
          just = c("left", "bottom"),
          gp = gpar(col = pal("rule"), fill = NA, lwd = 4))
grid.rect(x = unit(150, "pt"), y = unit(150, "pt"),
          width = unit(S - 300, "pt"), height = unit(S - 300, "pt"),
          just = c("left", "bottom"),
          gp = gpar(col = pal("rule"), fill = NA, lwd = 2))

# Top editorial kicker
grid.text("SUPREME COURT REPORT", x = unit(270, "pt"), y = top(380),
          just = c("left", "top"),
          gp = gpar(fontfamily = "Georgia", fontface = "bold",
                    fontsize = 68, col = pal("accent")))

# Heavy top broadsheet rule + hairline companion
grid.rect(x = unit(270, "pt"), y = top(510), width = unit(S - 540, "pt"),
          height = unit(10, "pt"), just = c("left", "top"),
          gp = gpar(col = NA, fill = pal("ink")))
grid.rect(x = unit(270, "pt"), y = top(534), width = unit(S - 540, "pt"),
          height = unit(3, "pt"), just = c("left", "top"),
          gp = gpar(col = NA, fill = pal("rule")))

# Main display title
grid.text("Oral", x = unit(270, "pt"), y = top(720),
          just = c("left", "top"),
          gp = gpar(fontfamily = "Georgia", fontface = "bold",
                    fontsize = 370, col = pal("ink")))
grid.text("Arguments", x = unit(270, "pt"), y = top(1130),
          just = c("left", "top"),
          gp = gpar(fontfamily = "Georgia", fontface = "bold",
                    fontsize = 370, col = pal("ink")))

# Cochineal accent bar
grid.rect(x = unit(270, "pt"), y = top(1630), width = unit(360, "pt"),
          height = unit(18, "pt"), just = c("left", "top"),
          gp = gpar(col = NA, fill = pal("accent")))

# Editorial subtitle
grid.text("Supreme Court of the United States",
          x = unit(270, "pt"), y = top(1760), just = c("left", "top"),
          gp = gpar(fontfamily = "Georgia", fontsize = 104, col = pal("ink-soft")))
grid.text("Audio recordings with chaptered",
          x = unit(270, "pt"), y = top(1940), just = c("left", "top"),
          gp = gpar(fontfamily = "Georgia", fontface = "italic",
                    fontsize = 86, col = pal("faint")))
grid.text("sides and official transcripts",
          x = unit(270, "pt"), y = top(2065), just = c("left", "top"),
          gp = gpar(fontfamily = "Georgia", fontface = "italic",
                    fontsize = 86, col = pal("faint")))

# Bottom rule + domain wordmark
grid.rect(x = unit(270, "pt"), y = top(2480), width = unit(S - 540, "pt"),
          height = unit(3, "pt"), just = c("left", "top"),
          gp = gpar(col = NA, fill = pal("rule")))
grid.text("supremecourt.report", x = unit(270, "pt"), y = top(2565),
          just = c("left", "top"),
          gp = gpar(fontfamily = "Georgia", fontface = "italic",
                    fontsize = 82, col = pal("accent")))

invisible(dev.off())
cat(sprintf("wrote %s (%dx%d, %.0f KB)\n", out, S, S, file.size(out) / 1024))
