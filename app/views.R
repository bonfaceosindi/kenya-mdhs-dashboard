# =============================================================================
# views.R: data and drawing helpers for the "More views" tabs (care cascade, small maps,
# county groups, uncertainty, heatmap) and the county one-page PDF. Sourced by global.R.
# Plots that must also become PDFs use base graphics: pdf() works on the server and in
# the browser-only (webR) build alike, with no Cairo or LaTeX.
# =============================================================================

# ---- Maternal care cascade: six steps, all among births in the 2 years before the survey ----
CASCADE <- tibble::tribble(
  ~key,                                       ~step,
  "9.1C :: ANC from a skilled provider",      "ANC from a skilled provider",
  "9.2C :: 4+ ANC visits",                    "Four or more ANC visits",
  "9.7C :: Delivered in a health facility",   "Born in a health facility",
  "9.9C :: Skilled birth attendance",         "Skilled attendant at birth",
  "9.11C :: Mother had PNC within 2 days",    "Mother checked within 2 days",
  "9.14C :: Newborn had PNC within 2 days",   "Newborn checked within 2 days"
)
stopifnot(all(CASCADE$key %in% indicators$key))
CASCADE_COLS <- c("#8c3530", "#c47f17", "#2F9BBF", "#1f5f7a", "#2E8B3A", "#6b4c9a")

cascade_values <- function(area) {
  if (identical(area, "Kenya")) national$national[match(CASCADE$key, national$key)]
  else vapply(CASCADE$key, function(k) county_wide[[k]][match(area, COUNTY_NAMES)], 1)
}
# Matrix: 47 counties x 6 steps
cascade_matrix <- sapply(CASCADE$key, function(k) county_wide[[k]])
dimnames(cascade_matrix) <- list(COUNTY_NAMES, CASCADE$step)

# ---- Uncertainty: the range of ranks each county could plausibly hold -----------------------
# A county can rank no better than 1 + (counties clearly above it) and no worse than
# n - (counties clearly below it), "clearly" meaning the 95% intervals do not overlap.
rank_ranges <- function(value, lower, upper) {
  n <- length(value)
  best  <- vapply(seq_len(n), function(i) 1L + sum(lower[-i] > upper[i]), 1L)
  worst <- vapply(seq_len(n), function(i) n - sum(upper[-i] < lower[i]), 1L)
  data.frame(rank = rank(-value, ties.method = "min"), best = best, worst = worst)
}
CI_IND <- indicators[indicators$has_ci, ]
ci_choices <- split(setNames(CI_IND$key, paste0(CI_IND$indicator, " \u00b7 Table ", CI_IND$table_id)),
                    factor(CI_IND$topic, levels = TOPICS))
ci_choices <- ci_choices[lengths(ci_choices) > 0]

# ---- County groups (typology) ----------------------------------------------------------------
GROUP_COLS <- c("#8c3530", "#2F9BBF", "#c47f17", "#2E8B3A", "#6b4c9a", "#5d6d7e")
# Indicator sets: headline indicators, or every complete percentage in a topic
group_keys <- function(set) {
  keys <- if (identical(set, HEADLINE)) intersect(key_indicators$key, indicators$key)
          else indicators$key[indicators$topic == set & indicators$unit == "percent"]
  keys[vapply(keys, function(k) all(!is.na(county_wide[[k]])) && sd(county_wide[[k]]) > 0, TRUE)]
}
# Sets with at least 3 complete indicators can be grouped
GROUP_SETS <- Filter(function(s) length(group_keys(s)) >= 3, c(HEADLINE, TOPICS))

avg_silhouette <- function(d, g) {
  d <- as.matrix(d)
  s <- vapply(seq_along(g), function(i) {
    same <- g == g[i]; same[i] <- FALSE
    if (!any(same)) return(0)
    a <- mean(d[i, same])
    b <- min(vapply(setdiff(unique(g), g[i]), function(c) mean(d[i, g == c]), 1))
    (b - a) / max(a, b)
  }, 1)
  mean(s)
}
county_groups <- function(keys, k, method = "kmeans") {
  x <- sapply(keys, function(kk) county_wide[[kk]])
  rownames(x) <- COUNTY_NAMES
  z <- scale(x)
  d <- dist(z)
  cut_k <- function(kk) {
    if (method == "ward") cutree(hclust(d, method = "ward.D2"), kk)
    else { set.seed(2026); kmeans(z, centers = kk, nstart = 25)$cluster }
  }
  g <- cut_k(k)
  pca <- prcomp(z)
  # Number groups by their average position on the first principal component, so colours stay stable
  ord <- order(tapply(pca$x[, 1], g, mean))
  g <- match(g, ord)
  sil <- vapply(2:6, function(kk) avg_silhouette(d, cut_k(kk)), 1)
  list(group = setNames(g, COUNTY_NAMES), x = x, z = z, pca = pca, sil = setNames(sil, 2:6))
}

# ---- Heatmap and small maps: indicator sets ---------------------------------------------------
set_tables <- function(tp) {
  d <- distinct(indicators[indicators$topic == tp, ], table_id, title)
  setNames(d$table_id, paste0(d$table_id, ": ", d$title))
}
HEAT_MAX <- 30

# ---- Text for PDFs (Helvetica, Latin-1): replace characters the device cannot draw ----------------
pdf_safe <- function(x) {
  # Fixed-string replacements with escapes: independent of the session's locale
  x <- as.character(x)
  Encoding(x)[Encoding(x) == "unknown"] <- "UTF-8"   # source files and data are UTF-8
  for (p in list(c("\u2013", "-"), c("\u2014", "-"), c("\u2018", "'"), c("\u2019", "'"), c("\u00b7", "-"),
                 c("\u2265", ">="), c("\u2264", "<=")))
    x <- gsub(p[1], p[2], x, fixed = TRUE)
  iconv(x, "UTF-8", "latin1", sub = "?")
}

# ---- Base-graphics map of Kenya's counties --------------------------------------------------
ramp_cols <- function(v, lim, cols = SEQ_RAMP) {
  r <- grDevices::colorRampPalette(cols)(101)
  if (!is.finite(diff(lim)) || diff(lim) == 0) return(ifelse(is.na(v), NA_FILL, r[60]))
  i <- round(100 * (pmin(pmax(v, lim[1]), lim[2]) - lim[1]) / diff(lim)) + 1
  ifelse(is.na(v), NA_FILL, r[i])
}
draw_kenya <- function(fill, border = "#ffffff", lwd = 0.35, outline = NULL, outline_col = TEAL) {
  plot.new()
  plot.window(xlim = c(33.9, 41.95), ylim = c(-4.75, 5.05), asp = 1)
  for (i in seq_along(COUNTY_NAMES))
    polygon(counties$lng[[i]], counties$lat[[i]], col = fill[i], border = border, lwd = lwd)
  for (cty in outline) {
    i <- match(cty, COUNTY_NAMES)
    polygon(counties$lng[[i]], counties$lat[[i]], col = NA, border = outline_col, lwd = 2.2)
  }
}
# Colour bar in the empty south-west corner of the map frame
colour_bar <- function(lim, unit, text_col, cols = SEQ_RAMP, cex = 0.95) {
  r <- grDevices::colorRampPalette(cols)(50)
  x <- seq(34.0, 36.6, length.out = 51)
  rect(x[-51], -3.75, x[-1], -3.45, col = r, border = NA)
  lab <- function(v) if (unit == "percent") paste0(formatC(v, format = "f", digits = 0), "%") else formatC(v, format = "f", digits = 1)
  text(34.0, -4.1, lab(lim[1]), adj = c(0, 0.5), cex = cex, col = text_col, xpd = NA)
  text(36.6, -4.1, lab(lim[2]), adj = c(1, 0.5), cex = cex, col = text_col, xpd = NA)
}

# One panel per value vector; shared or separate colour scales
draw_small_maps <- function(vals, titles, units, shared = FALSE, text_col = "#2b2222", subs = NULL) {
  n <- length(vals)
  nc <- if (n <= 4) n else if (n <= 9) 3 else 4
  op <- par(mfrow = c(ceiling(n / nc), nc), mar = c(0.2, 0.2, 2.6, 0.2), bg = NA)
  on.exit(par(op))
  all_lim <- range(unlist(vals), na.rm = TRUE)
  for (i in seq_len(n)) {
    lim <- if (shared) all_lim else range(vals[[i]], na.rm = TRUE)
    draw_kenya(ramp_cols(vals[[i]], lim))
    ttl <- paste(strwrap(titles[i], 34), collapse = "\n")
    mtext(ttl, side = 3, line = if (grepl("\n", ttl)) 0.2 else 0.8, cex = 0.82, col = text_col, font = 2)
    if (!is.null(subs)) text(41.9, 4.9, subs[i], adj = c(1, 1), cex = 0.72, col = text_col)
    if (all(is.finite(lim))) colour_bar(lim, units[i], text_col)
  }
}

# ---- Heatmap as PDF (A4 landscape) -------------------------------------------------------------
heat_pdf <- function(file, vals, col_labels, row_labels, units, title, subtitle) {
  pdf(file, width = 11.69, height = 8.27, family = "Helvetica")
  on.exit(dev.off())
  nr <- nrow(vals); nc <- ncol(vals)
  par(mar = c(1.5, 9, 10.5, 1), xpd = NA)
  plot.new(); plot.window(xlim = c(0, nc), ylim = c(0, nr), xaxs = "i", yaxs = "i")
  for (j in seq_len(nc)) {
    v <- vals[, j]
    pr <- (rank(v, na.last = "keep", ties.method = "average") - 1) / max(1, sum(!is.na(v)) - 1)
    fill <- ramp_cols(pr, c(0, 1))
    y <- nr - seq_len(nr)
    rect(j - 1, y, j, y + 1, col = fill, border = "#ffffff", lwd = 0.4)
    txt <- fmt_value(v, units[j])
    text(j - 0.5, y + 0.5, ifelse(is.na(v), "", sub("%$", "", txt)), cex = if (nc > 20) 0.34 else 0.42,
         col = ifelse(!is.na(pr) & pr > 0.6, "#ffffff", "#2b2222"))
  }
  text(-0.15, nr - seq_len(nr) + 0.5, pdf_safe(row_labels), adj = c(1, 0.5), cex = 0.5)
  text(seq_len(nc) - 0.5, nr + 0.3, pdf_safe(substr(col_labels, 1, 48)), srt = 60, adj = c(0, 0.5),
       cex = if (nc > 20) 0.45 else 0.55)
  mtext(pdf_safe(title), side = 3, line = 8.6, adj = 0, cex = 1.15, font = 2, col = MAROON)
  mtext(pdf_safe(subtitle), side = 3, line = 7.6, adj = 0, cex = 0.7)
  mtext(pdf_safe(paste("Darker = higher value within each column (colour is the county's rank in that column).",
                       "Source: KNBS and ICF (2026), 2025-26 Kenya Mini DHS. Kenya DHS Dashboard.")),
        side = 1, line = 0.6, adj = 0, cex = 0.55)
}

# ---- County one-pager as PDF (A4 portrait) ------------------------------------------------------
PROFILE_SHORT <- c(FP_CUSM_W_MOD = "Modern contraceptive use", RH_DELP_C_DHF = "Births in a health facility",
                   RH_ANCN_W_N4P = "Four or more ANC visits", FE_FRTR_W_TFR = "Total fertility rate",
                   FE_TNPG_W_CBR = "Teenagers who began childbearing", ML_NETC_C_ITN = "Children slept under an ITN",
                   CN_NUTS_C_HA2 = "Children stunted", CH_VACC_C_BAS = "Children fully vaccinated (basic)")
stopifnot(all(PROFILE_TRENDS %in% names(PROFILE_SHORT)))
onepager_pdf <- function(file, cty) {
  pdf(file, width = 8.27, height = 11.69, family = "Helvetica")
  on.exit(dev.off())
  i   <- match(cty, COUNTY_NAMES)
  pr  <- county_ranked |> filter(category == cty)
  ink <- "#2b2222"; muted <- "#7a6662"

  layout(matrix(c(1, 1, 2, 3, 4, 4, 5, 6, 7, 7), ncol = 2, byrow = TRUE),
         widths = c(1, 2), heights = c(0.85, 2.7, 2.9, 2.6, 0.45))

  # 1. Header band
  par(mar = c(0, 0, 0, 0))
  plot.new(); plot.window(c(0, 1), c(0, 1))
  rect(0, 0, 1, 1, col = MAROON, border = NA)
  rect(0, 0, 0.3, 0.06, col = "#111111", border = NA); rect(0.3, 0, 0.7, 0.06, col = KE_RED, border = NA)
  rect(0.7, 0, 1, 0.06, col = KE_GREEN, border = NA)
  text(0.03, 0.66, pdf_safe(cty), adj = c(0, 0.5), cex = 2.4, font = 2, col = "#ffffff")
  text(0.03, 0.28, pdf_safe(sprintf("County %03d of 47  -  County health summary, Kenya Mini DHS 2025-26", i)),
       adj = c(0, 0.5), cex = 0.95, col = SAND)

  # 2. Locator map
  par(mar = c(0.5, 0.5, 1.8, 0.5))
  draw_kenya(ifelse(COUNTY_NAMES == cty, MAROON, "#efe4dd"), border = "#ffffff", lwd = 0.4)
  mtext("Location", side = 3, line = 0.3, adj = 0, cex = 0.8, font = 2, col = TEAL)
  women <- pr$value[pr$key == "3.1C :: Share of all women"]
  if (length(women)) text(37.9, -4.6, pdf_safe(sprintf("%s of Kenya's women age 15-49", fmt_value(women, "percent"))),
                          cex = 0.7, col = muted)

  # 3. Headline table
  par(mar = c(0.3, 0.5, 1.8, 0.5))
  plot.new(); plot.window(c(0, 1), c(0, 1))
  mtext("Headline indicators", side = 3, line = 0.3, adj = 0, cex = 0.8, font = 2, col = TEAL)
  hk <- key_indicators |> filter(county_level) |>
    left_join(select(pr, key, value, lower, upper, rank, n_ranked, vs_kenya), by = "key")
  ys <- seq(0.95, 0.09, length.out = nrow(hk) + 1)
  cx <- c(0, 0.5, 0.63, 0.8, 0.9)
  text(cx, ys[1], c("Indicator", "County", "95% CI", "Kenya", "Rank"), adj = c(0, 0.5), cex = 0.66, font = 2, col = muted)
  for (r in seq_len(nrow(hk))) {
    h <- hk[r, ]; y <- ys[r + 1]
    if (r %% 2 == 1) rect(-0.01, y - 0.035, 1, y + 0.035, col = "#f6efeb", border = NA)
    mark <- if (isTRUE(h$vs_kenya == "Above Kenya")) " +" else if (isTRUE(h$vs_kenya == "Below Kenya")) " -" else ""
    text(cx, y, pdf_safe(c(substr(h$label, 1, 44), paste0(fmt_value(h$value, h$unit), mark),
                           if (is.na(h$lower)) "" else fmt_ci(h$lower, h$upper, h$unit),
                           fmt_value(h$national, h$unit), if (is.na(h$rank)) "-" else paste0(h$rank, "/", h$n_ranked))),
         adj = c(0, 0.5), cex = 0.64, col = ink)
  }
  text(0, 0.0, "+ / -: clearly above / below Kenya (95% CI excludes the national value). Rank 1 = highest value.",
       adj = c(0, 0.5), cex = 0.52, col = muted)

  # 4. Dumbbell chart: county vs Kenya, headline percentages
  par(mar = c(3, 16, 2, 1.5))
  d <- hk |> filter(unit == "percent", !is.na(value))
  y <- rev(seq_len(nrow(d)))
  plot(NA, xlim = c(0, 100), ylim = c(0.5, nrow(d) + 0.5), axes = FALSE, xlab = "", ylab = "")
  abline(v = seq(0, 100, 20), col = "#eee4df", lwd = 0.8)
  segments(d$national, y, d$value, y, col = "#d9c9c2", lwd = 4)
  points(d$national, y, pch = 21, bg = muted, col = "#ffffff", cex = 1.4)
  points(d$value, y, pch = 21, bg = MAROON, col = "#ffffff", cex = 1.7)
  axis(1, at = seq(0, 100, 20), labels = paste0(seq(0, 100, 20), "%"), cex.axis = 0.7, col = NA, col.axis = muted, line = -0.6)
  text(-2, y, pdf_safe(d$label), adj = c(1, 0.5), cex = 0.68, xpd = NA, col = ink)
  mtext(pdf_safe(paste0(cty, " (maroon) compared with Kenya (grey)")), side = 3, line = 0.5, adj = 0, cex = 0.8, font = 2,
        col = TEAL, at = grconvertX(0.01, "ndc", "user"))

  # 5. Change since 2014
  par(mar = c(0.3, 0.5, 1.8, 0.5))
  plot.new(); plot.window(c(0, 1), c(0, 1))
  mtext("Change since 2014", side = 3, line = 0.3, adj = 0, cex = 0.8, font = 2, col = TEAL)
  tr <- trends |> filter(indicator_id %in% PROFILE_TRENDS, year >= 2014,
                         (level == "county" & area == cty) | level == "national")
  yrs <- YEAR_ORDER$year_label[YEAR_ORDER$year >= 2014]
  ys <- seq(0.93, 0.08, length.out = length(PROFILE_TRENDS) + 1)
  cx <- c(0, 0.5, 0.64, 0.78, 0.92)
  text(cx, ys[1], pdf_safe(c("Indicator", yrs, "Kenya")), adj = c(0, 0.5), cex = 0.62, font = 2, col = muted)
  for (r in seq_along(PROFILE_TRENDS)) {
    id <- PROFILE_TRENDS[r]; m <- TREND_IND[TREND_IND$indicator_id == id, ]
    cv <- vapply(yrs, function(yy) { v <- tr$value[tr$indicator_id == id & tr$level == "county" & tr$year_label == yy]
                                     if (length(v)) fmt_value(v, m$unit) else "-" }, "")
    kv <- tr$value[tr$indicator_id == id & tr$level == "national" & tr$year_label == yrs[length(yrs)]]
    if (!length(kv)) kv <- tail(tr$value[tr$indicator_id == id & tr$level == "national"], 1)
    if (r %% 2 == 1) rect(-0.01, ys[r + 1] - 0.045, 1, ys[r + 1] + 0.045, col = "#f6efeb", border = NA)
    text(cx, ys[r + 1], pdf_safe(c(PROFILE_SHORT[[id]], cv, if (length(kv)) fmt_value(kv[1], m$unit) else "-")),
         adj = c(0, 0.5), cex = 0.6, col = ink)
  }
  text(0, 0.01, "Stunting and vaccination were not measured in 2025-26; Kenya column shows the latest survey.",
       adj = c(0, 0.5), cex = 0.5, col = muted)

  # 6. Clearly above / below Kenya (indicators with confidence intervals)
  plot.new(); plot.window(c(0, 1), c(0, 1))
  mtext("Where the county clearly differs from Kenya", side = 3, line = 0.3, adj = 0, cex = 0.8, font = 2, col = TEAL)
  dd <- pr |> filter(!is.na(vs_kenya), vs_kenya != "Not clearly different") |>
    mutate(gap = value - national) |> arrange(desc(abs(gap))) |>
    distinct(indicator, value, .keep_all = TRUE)   # the same measure can appear in two report tables
  lines_out <- function(sub, y0, head) {
    text(0, y0, head, adj = c(0, 0.5), cex = 0.66, font = 2, col = ink)
    if (!nrow(sub)) { text(0.02, y0 - 0.07, "None", adj = c(0, 0.5), cex = 0.6, col = muted); return(invisible()) }
    sub <- head(sub, 5)
    for (r in seq_len(nrow(sub)))
      text(0.02, y0 - 0.075 * r, pdf_safe(sprintf("%s: %s (Kenya %s)", substr(sub$indicator[r], 1, 46),
                                                  fmt_value(sub$value[r], sub$unit[r]), fmt_value(sub$national[r], sub$unit[r]))),
           adj = c(0, 0.5), cex = 0.58, col = ink)
  }
  lines_out(dd |> filter(vs_kenya == "Above Kenya"), 0.92, "Clearly above Kenya")
  lines_out(dd |> filter(vs_kenya == "Below Kenya"), 0.45, "Clearly below Kenya")

  # 7. Footer
  par(mar = c(0, 0, 0, 0))
  plot.new(); plot.window(c(0, 1), c(0, 1))
  text(0, 0.6, pdf_safe(paste("Source: KNBS and ICF (2026). 2025-26 Kenya Mini Demographic and Health Survey. CC BY-NC 4.0.",
                              "Trends: DHS Program API (Kenya DHS 2014, 2022).")), adj = c(0, 0.5), cex = 0.55, col = muted)
  text(0, 0.2, pdf_safe(sprintf("Kenya DHS Dashboard - %s - not an official KNBS, MoH or ICF product. Generated %s.",
                                "bonfaceosindi.github.io/kenya-mdhs-dashboard", format(Sys.Date(), "%d %B %Y"))),
       adj = c(0, 0.5), cex = 0.55, col = muted)
}
