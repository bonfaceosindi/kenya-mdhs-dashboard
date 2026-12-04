#!/usr/bin/env Rscript
# =============================================================================
# extract_sampling_errors.R
# Confidence intervals for county estimates, from Appendix B of the 2025–26 KMDHS
# report ("Sampling errors" tables B.2 to B.51: Kenya, urban, rural and each county).
#
# Run from the project root, after extract_tables.R has built app/data/kmdhs.rds:
#   Rscript extract/extract_sampling_errors.R
#
# How it works
#   1. Each table lists selected variables with value (R), standard error (SE),
#      unweighted and weighted cases, design effect, relative error, and the
#      confidence limits R-2SE and R+2SE (about 95%). Rows are parsed from the text layer.
#   2. Variables are matched to dashboard indicators from the data itself: a variable
#      matches an indicator when its value agrees with the county table for at least
#      45 of the 47 counties (proportions are shown x100 in the report tables).
#      This links the two parts of the report and checks the extraction at once.
#   3. Writes extract/ci_crosswalk.csv (the matches, for review) and app/data/ci.rds.
# =============================================================================

suppressPackageStartupMessages({
  library(pdftools)
  library(dplyr)
  library(tidyr)
  library(readr)
})
invisible(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"))

PDF <- "KMDHS_2025-26_Final_Report/KMDHS_2025-26_Final_Report.pdf"

COUNTIES   <- readRDS("app/data/counties.rds")$county
county_key <- function(x) gsub("[^a-z]", "", tolower(x))
LOOKUP <- setNames(COUNTIES, county_key(COUNTIES))
std_area <- function(x) {
  x <- trimws(x)
  ifelse(x == "Total", "Kenya", ifelse(x %in% c("Urban", "Rural"), x, unname(LOOKUP[county_key(x)])))
}

# ---- 1. Parse the tables ---------------------------------------------------------------
message("Reading PDF text ...")
pages <- pdf_text(PDF)

TITLE <- "Table B\\.([0-9]+) Sampling errors: (.+?) sample, Kenya"
NUM   <- "([0-9][0-9,]*\\.?[0-9]*|na)"
ROW   <- paste0("^\\s*(\\S.*?)\\s{2,}", paste(rep(NUM, 8), collapse = "\\s+"), "\\s*$")

rows <- list(); area <- NA_character_; tab <- NA_character_
for (p in seq_along(pages)) {
  lines <- strsplit(pages[p], "\n")[[1]]
  for (ln in lines) {
    m <- regmatches(ln, regexec(TITLE, ln))[[1]]
    if (length(m)) { tab <- paste0("B.", m[2]); area <- std_area(m[3]); next }
    if (grepl("^\\s*Table B\\.[0-9]+", ln) && !grepl("Continued", ln)) { area <- NA; next }
    if (is.na(area)) next
    r <- regmatches(ln, regexec(ROW, ln))[[1]]
    if (length(r)) rows[[length(rows) + 1]] <- c(table = tab, area = area, page = p, r[-1])
  }
}
num <- function(x) suppressWarnings(as.numeric(gsub(",", "", x)))
se <- as_tibble(do.call(rbind, rows), .name_repair = "minimal")
names(se) <- c("table", "area", "page", "variable", "R", "SE", "N", "NW", "DEFT", "RSE", "lower", "upper")
se <- se |>
  mutate(variable = trimws(gsub("[¹²]", "", variable)),
         across(c(page, R, SE, N, NW, DEFT, RSE, lower, upper), num))

# Every county, Kenya, urban and rural must have a table with plenty of rows
per_area <- count(se, area)
missing <- setdiff(c("Kenya", "Urban", "Rural", COUNTIES), per_area$area)
if (length(missing) || any(is.na(se$area))) stop("Sampling-error tables not found for: ", paste(missing, collapse = ", "))
if (min(per_area$n) < 50) stop("Too few rows parsed for: ", paste(per_area$area[per_area$n < 50], collapse = ", "))
message(sprintf("Parsed %d rows from %d tables.", nrow(se), n_distinct(se$table)))

# ---- 2. Match variables to dashboard indicators ----------------------------------------
kmdhs <- readRDS("app/data/kmdhs.rds")
cty <- kmdhs |>
  semi_join(kmdhs |> filter(group == "County") |> distinct(table_id, panel), by = c("table_id", "panel")) |>
  filter(group == "County", !is.na(value)) |>
  mutate(key = paste(table_id, indicator, sep = " :: "), area = category) |>
  group_by(key, area) |> slice(1) |> ungroup() |>
  select(key, unit, area, value)

se_cty <- se |> filter(area %in% COUNTIES)
cands <- se_cty |>
  inner_join(cty, by = "area", relationship = "many-to-many") |>
  mutate(scale = if_else(unit == "percent", 100, 1),
         match = abs(R * scale - value) <= 0.051) |>
  group_by(variable, key, unit, scale) |>
  summarise(compared = n(), matching = sum(match), .groups = "drop") |>
  filter(matching >= 45)

crosswalk <- cands |> arrange(key, desc(matching))
write_csv(crosswalk, "extract/ci_crosswalk.csv")
message(sprintf("Matched %d variables to %d dashboard indicators.", n_distinct(crosswalk$variable), n_distinct(crosswalk$key)))

# ---- 3. Confidence intervals in dashboard units -----------------------------------------
ci <- crosswalk |>
  select(variable, key, scale) |>
  inner_join(se, by = "variable", relationship = "many-to-many") |>
  transmute(key, area, value = R * scale, se = SE * scale,
            lower = pmax(lower * scale, 0), upper = upper * scale,
            n_unweighted = N, source = paste0("Report Appendix B, Table ", table))
saveRDS(ci, "app/data/ci.rds")
message(sprintf("Wrote app/data/ci.rds: %d intervals.", nrow(ci)))
