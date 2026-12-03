#!/usr/bin/env Rscript
# Usage: Rscript congress_ribbons.R Hall_members.csv Sall_members.csv [chart.svg] [start_year] [member]
# Uses only base R. The default start year is 1980.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2L || length(args) > 5L) {
    stop("Usage: Rscript congress_ribbons.R Hall_members.csv Sall_members.csv [chart.svg] [start_year] [member]",
         call. = FALSE)
}
output <- if (length(args) >= 3L) args[3] else "congress-ribbons.svg"
start_year <- if (length(args) >= 4L) suppressWarnings(as.integer(args[4])) else 1980L
member <- if (length(args) == 5L) trimws(args[5]) else ""
if (is.na(start_year) || start_year < 1789L) stop("Invalid start year.", call. = FALSE)
start_term <- (start_year - 1787L) %/% 2L

read_roster <- function(path, chamber) {
    data <- read.csv(path, na.strings = c("", "NA"), stringsAsFactors = FALSE)
    required <- c("chamber", "congress", "state_abbrev", "party_code", "nokken_poole_dim1")
    if (nzchar(member)) required <- c(required, "bioname", "bioguide_id")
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
if (nzchar(member)) {
    chamber_prefix <- sub(":.*$", "", member)
    selected_chambers <- names(rosters)
    if (tolower(chamber_prefix) %in% c("house", "senate") && grepl(":", member)) {
        selected_chambers <- names(rosters)[tolower(names(rosters)) == tolower(chamber_prefix)]
        member <- trimws(sub("^[^:]+:", "", member))
    }

    name_key <- function(name) {
        words <- strsplit(gsub("[^[:alnum:]]+", " ", tolower(name)), " +")
        vapply(words, function(x) paste(sort(x[nzchar(x)]), collapse = " "), character(1))
    }

    candidates <- do.call(rbind, rosters[selected_chambers])
    matches <- which(toupper(candidates$bioguide_id) == toupper(member) |
                             name_key(candidates$bioname) == name_key(member))
    ids <- unique(na.omit(candidates$bioguide_id[matches]))
    if (length(ids) != 1L) {
        stop("Member lookup needs one match. Try a Bioguide ID or the full Voteview name.", call. = FALSE)
    }
    for (chamber in names(rosters)) {
        rosters[[chamber]]$highlight <- chamber %in% selected_chambers &
                rosters[[chamber]]$bioguide_id %in% ids
    }
    member <- candidates$bioname[matches[1]]
}
presidents <- unique(do.call(rbind, lapply(args[1:2], function(path) {
    data <- read.csv(path, na.strings = c("", "NA"))
    data[which(data$chamber == "President"),
         c("congress", "bioname", "party_code", "nominate_dim1")]
})))
# 117th shows Biden and Trump - this is confusing.
presidents <- presidents[!(presidents$congress == 117L &
        startsWith(presidents$bioname, "TRUMP,")),]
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

draw_member <- function(data, other_x) {
    selected <- data[which(data$highlight),]
    if (!nrow(selected)) return(invisible(NULL))
    selected <- selected[order(selected$congress),]
    x <- vapply(seq_len(nrow(selected)), function(i) {
        row <- selected[i,]
        if (row$party == "Other") return(other_x - abs(other_x) * .06)
        peers <- data[data$congress == row$congress & data$party == row$party,]
        peer_scores <- abs(peers$nokken_poole_dim1[peers$band == row$band])
        rank <- if (row$band == 4L) (length(peer_scores) + 1) / 2 else {
            score <- abs(row$nokken_poole_dim1)
            sum(peer_scores < score) + (sum(peer_scores == score) + 1) / 2
        }
        side <- if (row$party == "Democrats") -1 else 1
        side * (sum(peers$band < row$band) + rank - .5)
    }, numeric(1))
    y <- selected$congress
    for (i in seq_len(length(y) - 1L)) {
        if (y[i + 1L] - y[i] != 1L) next
        t <- seq(0, 1, length.out = 25)
        smooth_x <- x[i] + diff(x[i:(i + 1L)]) * t^2 * (3 - 2 * t)
        lines(smooth_x, y[i] + t, col = "#292722", lwd = 4)
        lines(smooth_x, y[i] + t, col = "#ffe15a", lwd = 2.3)
    }
    points(x, y, pch = 21, bg = "#ffe15a", col = "#292722", cex = .85)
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
    if (nzchar(member)) draw_member(data, .94 * span)
}

draw_presidents <- function() {
    plot.new()
    plot.window(xlim = c(-1.2, 1.2), ylim = range(terms) + c(-.5, .7),
                xaxs = "i", yaxs = "i")
    title(main = "President", line = 2.5)
    axis(3, at = c(-1, 0, 1), labels = c("−1", "0", "+1"),
         tick = FALSE, line = -.4, cex.axis = .8)
    abline(v = 0, col = "#c8c2b8")
    for (term in terms) {
        rows <- presidents[which(presidents$congress == term),]
        for (i in seq_len(nrow(rows))) {
            score <- rows$nominate_dim1[i]
            party <- rows$party_code[i]
            code <- if (party %in% 100) "D" else if (party %in% 200) "R" else "Other"
            name <- tools::toTitleCase(tolower(sub(",.*", "", rows$bioname[i])))
            if (name == "Bush") {
                name <- if (grepl("Herbert", rows$bioname[i])) "G. H. W. Bush" else "G. W. Bush"
            }
            y <- term + ((nrow(rows) + 1) / 2 - i) * .40
            if (is.finite(score)) {
                fill <- if (score < 0) "#326bb0" else "#c74b39"
                rect(min(0, score), y - .13, max(0, score), y - .04, col = fill, border = NA)
            }
            value <- if (is.finite(score)) sprintf("%+.3f", score) else "No score"
            text(0, y + .08, sprintf("%s (%s) %s", name, code, value), cex = .70)
        }
    }
}

svg(output, width = 15, height = max(7, 3 + .48 * length(terms)), bg = background)
layout(matrix(1:3, nrow = 1), widths = c(1.25, .50, 1.05))
par(mar = c(1, 6, 4.5, 1), oma = c(7, 0, 3, 0), fg = "#292722")
draw_chamber(rosters$House, "House")
par(mar = c(1, 1, 4.5, 1))
draw_presidents()
draw_chamber(rosters$Senate, "Senate")
mtext("Congress in ribbons", side = 3, outer = TRUE, line = 1, cex = 1.65, font = 2)
mtext(sprintf("%d onward | Voteview roster records", start_year),
      side = 3, outer = TRUE, line = 0, cex = .9)
footer_top <- par("omi")[1] / par("din")[2]
footer_y <- footer_top - .26 / par("din")[2]
footer_x <- c(.08, .29, .53, .76)
to_x <- function(x) grconvertX(x, from = "ndc", to = "user")
to_y <- function(y) grconvertY(y, from = "ndc", to = "user")
for (i in seq_along(band_names)) {
    for (p in 1:2) {
        left <- footer_x[i] + (p - 1) * .012
        rect(to_x(left), to_y(footer_y - .055 / par("din")[2]),
             to_x(left + .010), to_y(footer_y + .055 / par("din")[2]),
             col = palette[p, i], border = NA, xpd = NA)
    }
    text(to_x(footer_x[i] + .029), to_y(footer_y), band_names[i],
         adj = c(0, .5), cex = .8, xpd = NA)
}
mtext("Shading uses distance from zero on Nokken–Poole dimension 1. Each panel has its own member-count scale.",
      side = 1, outer = TRUE, line = 2.4, cex = .75)
mtext("Counts include replacements and separate party records for switchers. House delegates are excluded.",
      side = 1, outer = TRUE, line = 3.65, cex = .75)
mtext("The first Congress uses its full roster. The latest uses the supplied snapshot. Curves connect Congress-level totals.",
      side = 1, outer = TRUE, line = 4.9, cex = .75)
if (nzchar(member)) {
    mtext(paste("Yellow trace:", member, "  |  Position shows rank within the party ribbon, ordered by distance from zero."),
          side = 1, outer = TRUE, line = 6, cex = .75, font = 2)
}
invisible(dev.off())
message("Wrote ", output)
