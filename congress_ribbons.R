#!/usr/bin/env Rscript
# Usage: Rscript congress_ribbons.R Hall_members.csv Sall_members.csv [chart.svg] [start_year]
# Uses only base R. The default start year is 1980.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2L || length(args) > 4L) {
  stop("Usage: Rscript congress_ribbons.R Hall_members.csv Sall_members.csv [chart.svg] [start_year]",
       call. = FALSE)
}
output <- if (length(args) >= 3L) args[3] else "congress-ribbons.svg"
start_year <- if (length(args) == 4L) suppressWarnings(as.integer(args[4])) else 1980L
if (is.na(start_year) || start_year < 1789L) stop("Invalid start year.", call. = FALSE)
start_term <- (start_year - 1787L) %/% 2L

read_roster <- function(path, chamber) {
  data <- read.csv(path, na.strings = c("", "NA"), stringsAsFactors = FALSE)
  required <- c("chamber", "congress", "state_abbrev", "party_code", "nokken_poole_dim1")
  if (!all(required %in% names(data))) stop("Missing Voteview columns in ", path)
  delegates <- c("AS", "DC", "GU", "MP", "PR", "VI")
  keep <- which(data$chamber == chamber &
                  data$congress >= start_term &
                  !(data$state_abbrev %in% delegates))
  data <- data[keep, required]
  data$party <- ifelse(data$party_code %in% 100, "Democrats",
                       ifelse(data$party_code %in% 200, "Republicans", "Other"))
  score <- abs(data$nokken_poole_dim1)
  data$band <- ifelse(is.na(score), 4L, 1L + (score >= .35) + (score >= .55))
  data
}

rosters <- list(House = read_roster(args[1], "House"),
                Senate = read_roster(args[2], "Senate"))
if (any(lengths(lapply(rosters, function(data) unique(data$congress))) == 0L)) {
  stop("Both files must contain chamber records in the requested period.", call. = FALSE)
}
terms <- sort(unique(unlist(lapply(rosters, function(data) data$congress))))
if (length(terms) < 2L) stop("At least two Congresses are needed.", call. = FALSE)

party_names <- c("Democrats", "Republicans", "Other")
palette <- rbind(Democrats = c("#66bfdf", "#326bb0", "#172f67", "#d8d7cf"),
                 Republicans = c("#f49979", "#c74b39", "#762119", "#d8d7cf"))
band_names <- c("Under 0.35", "0.35 to under 0.55", "0.55 and above", "No score")
background <- "#faf8f2"

# Each curve interpolates adjacent roster counts, with no overshoot.
ribbon <- function(term, inner, outer, color) {
  for (i in seq_len(length(term) - 1L)) {
    t <- seq(0, 1, length.out = 25)
    ease <- t^2 * (3 - 2 * t)
    y <- term[i] + (term[i + 1L] - term[i]) * t
    left <- inner[i] + (inner[i + 1L] - inner[i]) * ease
    right <- outer[i] + (outer[i + 1L] - outer[i]) * ease
    polygon(c(left, rev(right)), c(y, rev(y)), col = color, border = NA)
  }
}

draw_chamber <- function(data, chamber) {
  counts <- table(factor(data$congress, levels = terms),
                  factor(data$party, levels = party_names),
                  factor(data$band, levels = seq_along(band_names)))
  totals <- apply(counts, c(1, 2), sum)
  # Keep missing Congresses as gaps rather than showing a zero-member roster.
  present <- terms %in% data$congress
  runs <- split(which(present), cumsum(!present)[present])
  span <- max(totals[, 1:2]) * 1.24
  plot.new()
  plot.window(xlim = c(-span, span), ylim = range(terms) + c(-.5, .7),
              xaxs = "i", yaxs = "i")
  ticks <- pretty(c(-span, span))
  ticks <- ticks[abs(ticks) < span]
  abline(v = ticks, col = "#dedad0")
  axis(3, at = ticks, labels = abs(ticks), tick = FALSE, line = -.4, cex.axis = .8)
  title(main = chamber, line = 2.5)
  mtext("Democrats", side = 3, at = -.45 * span, line = 1.7, col = "#244f91")
  mtext("Republicans", side = 3, at = .45 * span, line = 1.7, col = "#9c3226")
  mtext("Other", side = 3, at = .94 * span, line = 1.7, cex = .7)
  if (chamber == "House") {
    years <- 1787L + 2L * terms
    axis(2, at = terms, labels = sprintf("%dth  %d–%02d", terms, years, (years + 2L) %% 100L),
         las = 1, tick = FALSE, cex.axis = .75)
  }
  for (p in 1:2) {
    side <- c(-1, 1)[p]
    inner <- rep(0, length(terms))
    for (band in seq_along(band_names)) {
      outer <- inner + side * counts[, p, band]
      for (run in runs) {
        if (length(run) > 1L) ribbon(terms[run], inner[run], outer[run], palette[p, band])
        if (length(run) == 1L) segments(inner[run], terms[run], outer[run], terms[run],
                                        col = palette[p, band], lwd = 4)
      }
      inner <- outer
    }
    text(inner[present], terms[present], totals[present, p],
         pos = if (p == 1L) 2 else 4, offset = .35, cex = .75, font = 2)
  }
  abline(h = terms, col = adjustcolor(background, alpha.f = .45), lty = 3)
  segments(0, min(terms), 0, max(terms), col = background, lwd = 1.5)
  text(.94 * span, terms[present], ifelse(totals[present, 3] == 0, "–", totals[present, 3]),
       cex = .7)
}

svg(output, width = 13, height = max(7, 3 + .40 * length(terms)), bg = background)
par(mfrow = c(1, 2), mar = c(1, 6, 4.5, 1), oma = c(5.5, 0, 3, 0), fg = "#292722")
draw_chamber(rosters$House, "House")
par(mar = c(1, 1, 4.5, 1))
draw_chamber(rosters$Senate, "Senate")
mtext("Congress in ribbons", side = 3, outer = TRUE, line = 1, cex = 1.65, font = 2)
mtext(sprintf("%d onward | Voteview roster records", start_year),
      side = 3, outer = TRUE, line = 0, cex = .9)
for (p in 1:2) {
  swatches <- paste(rownames(palette)[p], band_names, sep = ": ")
  mtext(paste(swatches, collapse = "     "), side = 1, outer = TRUE,
        line = p - 1, col = palette[p, 3], cex = .73)
}
mtext("Bands use absolute Nokken–Poole dimension 1. Light to dark denotes increasing distance from zero; gray denotes missing scores.",
      side = 1, outer = TRUE, line = 2.1, cex = .75)
mtext("Counts include replacements and separate party records for switchers. House delegates are excluded.",
      side = 1, outer = TRUE, line = 3.2, cex = .75)
mtext("The first Congress uses its full roster. The latest uses the supplied snapshot. Curves connect Congress-level totals.",
      side = 1, outer = TRUE, line = 4.3, cex = .75)
invisible(dev.off())
message("Wrote ", output)
