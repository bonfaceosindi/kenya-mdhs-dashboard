# =============================================================================
# global.R: loaded once per R session, before ui.R and server.R.
# Packages, the prebuilt data (from extract/extract_tables.R), and helpers.
# Everything here works in Shinylive (webR): no 'sf', no compiled spatial code.
# =============================================================================

library(shiny)
library(bslib)
library(bsicons)
library(dplyr)
library(tidyr)
library(leaflet)
library(plotly)
library(DT)

# An explicit app-wide cache for bindCache(); Shinylive (webR) has no default one
shinyOptions(cache = cachem::cache_mem(max_size = 50 * 1024^2))

kmdhs    <- readRDS("data/kmdhs.rds")
catalog  <- read.csv("data/catalog.csv", check.names = FALSE, encoding = "UTF-8")
counties <- readRDS("data/counties.rds")          # county, lng, lat (NA-separated rings)
COUNTY_NAMES <- counties$county                   # KNBS code order

# Coastal counties are several pieces (islands, creeks). Leaflet draws each piece as its
# own shape, and shapes that share a map ID replace each other, so every piece gets its
# own ID: "<county>#<piece>". county_of() turns a clicked ID back into the county name.
COUNTY_PIECES <- vapply(counties$lng, function(l) length(unique(cumsum(is.na(l))[!is.na(l)])), 1L)
MAX_PIECES    <- max(COUNTY_PIECES)
piece_ids     <- function(prefix, i) paste0(prefix, "#", seq_len(COUNTY_PIECES[i]))
all_piece_ids <- function(prefix) paste0(prefix, "#", seq_len(MAX_PIECES))
county_of     <- function(id) sub("#.*$", "", id)

# Map bounds as [[south, west], [north, east]] for zooming
KENYA_BOUNDS <- list(c(-4.7, 33.9), c(5.0, 41.9))
county_bounds <- function(cty) {
  i <- match(cty, COUNTY_NAMES)
  lng <- unlist(counties$lng[i]); lat <- unlist(counties$lat[i])
  list(c(min(lat, na.rm = TRUE), min(lng, na.rm = TRUE)), c(max(lat, na.rm = TRUE), max(lng, na.rm = TRUE)))
}

# ---- Palette, sampled from the report: cover maroon, heading teal-blue, flag colours ----
MAROON    <- "#722525"   # report cover
MAROON_DK <- "#4e1818"
TEAL      <- "#2F9BBF"   # report section headings
KE_RED    <- "#C8202A"   # flag colours on the cover mark (decoration only, never data)
KE_GREEN  <- "#2E8B3A"
SAND      <- "#E8C7B5"   # Kenya map shape on the cover

ACCENT    <- MAROON      # bars and key marks
HIGHLIGHT <- TEAL        # the selected county, a different hue from the ramp
NA_FILL   <- "#d9d4d0"
SEQ_RAMP  <- c("#f7ece5", "#ebc9b8", "#d79b83", "#b9654f", "#8c3530", "#561819")  # sand -> maroon

# ---- Author details for the footer (edit here) ---------------------------------------
AUTHOR <- list(
  name      = "Bonface Osindi",
  title     = "Data Scientist | Data Engineer",
  email     = "bonfaceosindi@gmail.com",
  github    = "https://github.com/bonfaceosindi",
  interests = c("Health Informatics", "Clinical Data Management", "Biostatistics",
                "Public Health Data Science", "One Health Surveillance", "Field Epidemiology",
                "Clinical Trials", "Machine Learning & GenAI for Health", "Data Engineering",
                "Cloud Computing", "Health Dashboards & Data Visualization",
                "Research & Publishing", "Mentoring & Data Science Education")
)

FONT_STACK <-"'Source Sans 3', 'Segoe UI', Roboto, system-ui, sans-serif"

# ---- County-level data: the panel of each table that lists the 47 counties ------
county_panels <- kmdhs |> filter(group == "County") |> distinct(table_id, panel)

county_data <- kmdhs |>
  semi_join(county_panels, by = c("table_id", "panel")) |>
  filter(group %in% c("County", "Total")) |>
  mutate(key = paste(table_id, indicator, sep = " :: "))

national <- county_data |>
  filter(group == "Total") |>
  group_by(key) |> slice(1) |> ungroup() |>
  select(key, national = value)

county_ranked <- county_data |>
  filter(group == "County") |>
  group_by(key) |>
  mutate(rank = rank(-value, ties.method = "min", na.last = "keep"),
         n_ranked = sum(!is.na(value))) |>
  ungroup() |>
  left_join(national, by = "key")

# ---- 95% confidence intervals (report Appendix B, from extract/extract_sampling_errors.R) ----
# Available for 48 indicators. A county is "above" or "below" Kenya when its whole
# interval lies above or below the national value.
ci <- readRDS("data/ci.rds")
county_ranked <- county_ranked |>
  left_join(ci |> filter(area %in% COUNTY_NAMES) |> select(key, category = area, lower, upper),
            by = c("key", "category")) |>
  mutate(vs_kenya = case_when(is.na(lower) | is.na(value) | is.na(national) ~ NA_character_,
                              lower > national ~ "Above Kenya",
                              upper < national ~ "Below Kenya",
                              TRUE ~ "Not clearly different"))
fmt_ci <- function(lower, upper, unit) {
  ifelse(is.na(lower), "", paste0(fmt_value(lower, unit), " to ", fmt_value(upper, unit)))
}

indicators <- county_data |>
  distinct(key, table_id, chapter, topic, title, page, indicator, unit) |>
  left_join(select(catalog, table_id, universe), by = "table_id") |>
  arrange(match(table_id, catalog$table_id)) |>
  mutate(has_ci = key %in% ci$key)

TOPICS <- unique(indicators$topic)

TOPIC_ICONS <- c(
  "Housing & household population" = "house",
  "Respondents & health insurance" = "person-vcard",
  "Marriage & sexual activity"     = "people",
  "Fertility"                      = "flower2",
  "Fertility preferences"          = "chat-heart",
  "Family planning"                = "capsule",
  "Maternal & newborn health"      = "heart-pulse",
  "Child health"                   = "bandaid",
  "Child nutrition & feeding"      = "cup-straw",
  "Malaria"                        = "bug",
  "Water, sanitation & hygiene"    = "droplet",
  "Gender-based violence"          = "shield-exclamation"
)
topic_icon <- function(tp) unname(TOPIC_ICONS[tp]) %||% "folder2"

topic_summary <- indicators |>
  group_by(topic) |>
  summarise(n_ind = n(), n_tab = n_distinct(table_id), .groups = "drop") |>
  arrange(match(topic, TOPICS))

# Indicator choices for one topic, grouped by report table
indicator_choices <- function(tp) {
  d <- indicators[indicators$topic == tp, ]
  grp <- paste0(d$title, " (Table ", d$table_id, ")")
  split(setNames(d$key, d$indicator), factor(grp, levels = unique(grp)))
}

# Every county indicator, grouped by topic (for the quick search on the Overview)
ALL_IND_CHOICES <- split(
  setNames(indicators$key, paste0(indicators$indicator, " · Table ", indicators$table_id)),
  factor(indicators$topic, levels = TOPICS))

# ---- Formatting helpers --------------------------------------------------------
fmt_value <- function(x, unit) {
  unit <- rep_len(unit, length(x))   # one unit for many values must not shorten the result
  out <- ifelse(unit == "per 1,000", formatC(x, format = "f", digits = 0),
                formatC(x, format = "f", digits = 1))
  out <- ifelse(unit == "percent", paste0(out, "%"), out)
  ifelse(is.na(x), "–", out)
}

unit_label <- function(unit) {
  switch(unit,
         "percent"          = "Percent",
         "per 1,000"        = "Deaths per 1,000 live births",
         "births per woman" = "Births per woman",
         "number"           = "Value",
         unit)
}

FLAG_TEXT <- c(
  "25-49 cases"    = "Based on 25–49 unweighted cases: interpret with caution",
  "suppressed"     = "Suppressed: fewer than 25 unweighted cases",
  "not applicable" = "Not applicable",
  "not calculated" = "Not calculated",
  "less than 0.1"  = "Less than 0.1"
)
flag_text <- function(flag) ifelse(is.na(flag), "", unname(FLAG_TEXT[flag]))

# ---- Headline indicators for the Overview and County profile ---------------------
key_indicators <- tibble::tribble(
  ~key,                                             ~label,                                       ~icon,
  "5.2C :: Total fertility rate",                   "Total fertility rate",                       "people",
  "8.2 :: Under-5 mortality",                       "Under-5 mortality",                          "heart-pulse",
  "7.4.2C :: Any modern method",                    "Modern contraceptive use (married women)",   "capsule",
  "7.14.1C :: Demand satisfied by modern methods",  "Demand for FP satisfied by modern methods",  "check2-circle",
  "9.2C :: 4+ ANC visits",                          "Four or more antenatal care visits",         "clipboard2-pulse",
  "9.7C :: Delivered in a health facility",         "Births in a health facility",                "hospital",
  "5.12C :: Teen ever pregnant",                    "Teenage pregnancy (women 15–19)",            "person",
  "2.9C :: Birth registered",                       "Births registered (children under 5)",       "file-earmark-text",
  "2.11C :: Covered by SHA",                        "Population covered by SHA",                  "card-checklist",
  "12.3C :: Population with access to an ITN",      "Population with access to an ITN",           "shield-check",
  "13.2C :: At least basic drinking water service", "At least basic drinking water",              "droplet",
  "3.5C :: Used internet in past 12 months",        "Internet use in past 12 months (women)",     "wifi"
)

u5 <- kmdhs |> filter(table_id == "8.2", group == "Total", indicator == "Under-5 mortality")

key_indicators <- key_indicators |>
  mutate(county_level = key %in% indicators$key) |>
  left_join(national, by = "key") |>
  mutate(national = if_else(key == "8.2 :: Under-5 mortality", u5$value[1], national),
         unit = coalesce(indicators$unit[match(key, indicators$key)], "per 1,000")) |>
  left_join(
    county_ranked |>
      group_by(key) |>
      summarise(min = min(value, na.rm = TRUE), min_county = category[which.min(value)],
                max = max(value, na.rm = TRUE), max_county = category[which.max(value)],
                .groups = "drop"),
    by = "key")

stopifnot(!anyNA(key_indicators$national))

# ---- Trends: Kenya DHS 1989 to 2025–26 (from extract/fetch_trends.R) ----------------------
trends <- readRDS("data/trends.rds")

TREND_IND <- trends |>
  distinct(indicator_id, label, topic, unit, better, note, kmdhs_key) |>
  mutate(county_years = vapply(indicator_id, function(id)
    length(unique(trends$year_label[trends$indicator_id == id & trends$level == "county"])), 1L))
TREND_TOPICS <- unique(TREND_IND$topic)
YEAR_ORDER   <- trends |> distinct(year, year_label) |> arrange(year)

trend_choices <- function(tp) {
  d <- TREND_IND[TREND_IND$topic == tp, ]
  setNames(d$indicator_id, d$label)
}

# Change wording: percentage points for percentages, plain units otherwise
fmt_change <- function(d, unit) {
  u <- switch(unit, "percent" = " points", "births per woman" = " births per woman",
              "per 1,000" = " per 1,000", "")
  dig <- if (unit == "per 1,000") 0 else 1
  paste0(ifelse(d > 0, "+", ifelse(d < 0, "−", "±")), formatC(abs(d), format = "f", digits = dig), u)
}

# Categorical colours for compared counties (fixed order; Kenya is always the ink colour)
COMPARE_COLS <- c("#8c3530", "#2F9BBF", "#c47f17", "#2E8B3A")

# Headline indicator -> matching trend series (same definition in every survey)
KEY_TREND <- c(
  "5.2C :: Total fertility rate"                   = "FE_FRTR_W_TFR",
  "8.2 :: Under-5 mortality"                       = "CM_ECMR_C_U5M",
  "7.4.2C :: Any modern method"                    = "FP_CUSM_W_MOD",
  "7.14.1C :: Demand satisfied by modern methods"  = "FP_NADM_W_PDM",
  "9.2C :: 4+ ANC visits"                          = "RH_ANCN_W_N4P",
  "9.7C :: Delivered in a health facility"         = "RH_DELP_C_DHF",
  "2.9C :: Birth registered"                       = "CP_BREG_C_REG",
  "12.3C :: Population with access to an ITN"      = "ML_ITNA_P_ACC",
  "13.2C :: At least basic drinking water service" = "WS_SRCE_P_BAS",
  "3.5C :: Used internet in past 12 months"        = "CO_INUS_W_U12"
)
nat_2022 <- trends |> filter(level == "national", survey_id == "KE2022DHS") |>
  select(indicator_id, value_2022 = value)
key_indicators <- key_indicators |>
  mutate(trend_id = unname(KEY_TREND[key])) |>
  left_join(nat_2022, by = c("trend_id" = "indicator_id")) |>
  left_join(select(TREND_IND, indicator_id, better), by = c("trend_id" = "indicator_id"))

# Small multiples on the County profile: series with county values in at least two surveys
PROFILE_TRENDS <- c("FP_CUSM_W_MOD", "RH_DELP_C_DHF", "RH_ANCN_W_N4P", "FE_FRTR_W_TFR",
                    "FE_TNPG_W_CBR", "ML_NETC_C_ITN", "CN_NUTS_C_HA2", "CH_VACC_C_BAS")

# ---- Equity: indicators by wealth, education and residence (DHS Program API) ----------------
equity <- readRDS("data/equity.rds")
EQ_IND    <- TREND_IND[TREND_IND$indicator_id %in% equity$indicator_id, ]
EQ_TOPICS <- unique(EQ_IND$topic)
eq_choices <- function(tp) { d <- EQ_IND[EQ_IND$topic == tp, ]; setNames(d$indicator_id, d$label) }
EQ_DIMS <- c("Wealth quintile" = "Wealth", "Education" = "Education", "Urban or rural" = "Residence")
EQ_DIM_TEXT <- c(Wealth = "household wealth", Education = "education", Residence = "urban or rural residence")
eq_group_label <- function(dim, group) {
  if (dim == "Wealth") unname(c(Lowest = "Poorest fifth", Second = "Second fifth", Middle = "Middle fifth",
                                Fourth = "Fourth fifth", Highest = "Richest fifth")[group]) else group
}
# Ordered groups get one hue from light (least advantaged) to dark (most advantaged)
group_colours <- function(n, dark = FALSE) {
  grDevices::colorRampPalette(if (dark) c("#7a3a33", "#f6c7bb") else c("#e0a48f", "#561819"))(n)
}

# Overview sections
SECTIONS <- c("Fertility and family planning", "Mothers and children", "Living conditions and health cover")
key_indicators$section <- SECTIONS[c(1, 2, 1, 1, 2, 2, 1, 2, 3, 3, 3, 3)]

# Tiles at the top of a county profile
PROFILE_TILES <- c("5.2C :: Total fertility rate", "9.7C :: Delivered in a health facility",
                   "2.11C :: Covered by SHA", "13.2C :: At least basic drinking water service")

# ---- Compare: 2 to 4 counties side by side ----------------------------------------------------
HEADLINE <- "Headline indicators"
CMP_TOPICS  <- c(HEADLINE, TOPICS)
CMP_DEFAULT <- c("Nairobi City", "Kisumu", "Turkana")
# Indicators for a topic (and optionally one report table), in report order
compare_keys <- function(tp, tab = "") {
  if (identical(tp, HEADLINE)) return(intersect(key_indicators$key, indicators$key))
  d <- indicators[indicators$topic == tp, ]
  if (nzchar(tab %||% "")) d <- d[d$table_id == tab, ]
  d$key
}
compare_tables <- function(tp) {
  if (identical(tp, HEADLINE)) return(c("All headline indicators" = ""))
  d <- distinct(indicators[indicators$topic == tp, ], table_id, title)
  c("All tables in this topic" = "", setNames(d$table_id, paste0(d$table_id, ": ", d$title)))
}
# Short row label: the indicator, plus its table when the name alone is ambiguous
short_label <- function(keys, headline = FALSE) {
  m <- indicators[match(keys, indicators$key), ]
  lab <- if (headline) coalesce(key_indicators$label[match(keys, key_indicators$key)], m$indicator) else m$indicator
  dup <- lab %in% lab[duplicated(lab)]
  ifelse(dup, paste0(lab, " (", m$table_id, ")"), lab)
}

# Lower-case a leading capital for use mid-sentence, but keep acronyms ("SHA", "ITN") intact
lc_first <- function(x) sub("^([A-Z])(?=[a-z])", "\\L\\1", x, perl = TRUE)

# ---- Research: relationships between county indicators, and study ideas -------------------------
county_wide <- county_ranked |> select(key, category, value) |>
  pivot_wider(names_from = key, values_from = value)
county_wide <- county_wide[match(COUNTY_NAMES, county_wide$category), ]

RESEARCH_IDEAS <- list(
  list(
    title = "Why has contraceptive use stalled while fertility keeps falling?",
    tags = c("Family planning", "Fertility", "MSc / PhD"),
    facts = "Modern contraceptive use among married women rose from 17.9% (1989) to 53.2% (2014), then barely moved: 56.9% in 2022 and 56.1% in 2025–26. Fertility kept falling over the same years, from 3.9 to 3.1 births per woman. Across counties, use ranges from 0.3% in Mandera to 75.6% in Murang'a.",
    questions = c("Which proximate determinants (marriage timing, postpartum insusceptibility, abortion, contraception) explain the fertility decline since 2014?",
                  "Has the method mix moved from injectables to implants, and does that change continuation?",
                  "Is the plateau national, or are some counties still rising while others fall?"),
    methods = "Bongaarts proximate-determinants decomposition; multinomial logistic regression of method choice; county-level trend analysis with the Trends tab data; contraceptive calendar analysis (microdata) for discontinuation.",
    try = c("7.4.2C :: Any modern method", "5.2C :: Total fertility rate"), link = c("trends", "FP_CUSM_W_MOD")),
  list(
    title = "The Social Health Authority in its first year: who is covered, who is left out?",
    tags = c("Health insurance", "Health policy", "MSc / PhD"),
    facts = "The 2025–26 survey is the first national measure of SHA. Coverage of the household population is 39.4%, from 13.7% in Tana River to 65.7% in Nyeri. Among women, 41.8% are registered; 6.8% of registered women who sought care name 'system down' as the main difficulty. Across counties, SHA coverage falls as the share of women with no education rises (Spearman ρ = −0.59).",
    questions = c("What predicts SHA registration: wealth, education, employment, county, or urban residence?",
                  "Is coverage pro-rich? How large is the concentration index, and does it differ by county?",
                  "Do registered women report fewer barriers to care, or more delivery in facilities?"),
    methods = "Multilevel logistic regression (women nested in counties); concentration index and its decomposition; comparison with the reasons for not registering (Table 3.10C) and access challenges (Table 3.13C).",
    try = c("3.2C :: No education", "2.11C :: Covered by SHA"), link = NULL),
  list(
    title = "What explains high fertility in the north-east, and is education the whole story?",
    tags = c("Fertility", "Education", "Methods teaching"),
    facts = "The total fertility rate ranges from 2.2 (Embu) to 6.8 (Mandera). Across the 47 counties, the share of women with no education and fertility have a Pearson r of 0.88 but a rank correlation of only 0.52. The association comes from seven arid counties where 37–62% of women have no schooling (Mandera, Wajir, Garissa, Turkana, Samburu, Marsabit, Tana River); across the 35 counties where fewer than 10% have no schooling, there is almost no relationship (r = 0.18). Wanted fertility tracks actual fertility almost exactly (r = 0.97), so high fertility there is largely desired.",
    questions = c("How much of the county variation in fertility is explained by education, after accounting for desired family size?",
                  "What drives fertility differences among the many counties where almost all women have been to school?",
                  "How do fertility preferences differ by education within the same county?"),
    methods = "Poisson or negative binomial models of children ever born; sensitivity analysis for influential observations (Cook's distance); multilevel models with county random effects.",
    try = c("3.2C :: No education", "5.2C :: Total fertility rate"), link = NULL),
  list(
    title = "Teenage pregnancy: the county pattern that education does not explain",
    tags = c("Adolescent health", "Gender", "MSc"),
    facts = "11.9% of women age 15–19 have ever been pregnant, from 2.0% in Nyeri to 24.5% in West Pokot. At county level this is unrelated to the share of women with no education (r = −0.07), but it is moderately linked to an earlier median age at first sex (r = −0.48).",
    questions = c("Which individual and community factors (child marriage, school attendance, sexual debut, wealth) explain teenage pregnancy?",
                  "Are there counties where teenage pregnancy is high despite high education levels, and why?"),
    methods = "Multilevel logistic regression; geographically weighted regression to let effects vary by county; qualitative follow-up in outlier counties.",
    try = c(grep("^4\\.4C :: Median age at first sex", indicators$key, value = TRUE)[1], "5.12C :: Teen ever pregnant"), link = NULL),
  list(
    title = "Closing the gap in facility births: what worked?",
    tags = c("Maternal health", "Equity", "MSc / PhD"),
    facts = "Births in a health facility are now 91.1% nationally. Between the poorest and richest fifths of households the gap shrank from 55 points in 1993 (18.8% vs 74.0%) to 30 points in 2025–26 (70.3% vs 99.9%). Almost all of the narrowing came between 2014 and 2022, after free maternity care was introduced in public facilities in 2013. Yet only 72.4% of women had four or more antenatal visits.",
    questions = c("Did the 2013 free maternity policy narrow wealth gaps in facility delivery? (difference-in-differences or interrupted time series across surveys)",
                  "Where does the maternal care continuum break: ANC, delivery, or postnatal care?",
                  "Is facility delivery now high everywhere while quality (ANC content, PNC) lags?"),
    methods = "Slope and relative index of inequality across eight surveys; Erreygers concentration index; continuum-of-care cascade analysis; interrupted time series.",
    try = c("9.2C :: 4+ ANC visits", "9.7C :: Delivered in a health facility"), link = c("equity", "RH_DELP_C_DHF")),
  list(
    title = "Technology-facilitated gender-based violence: a first national baseline",
    tags = c("Gender-based violence", "Digital health", "MSc / PhD"),
    facts = "The 2025–26 survey measures technology-facilitated GBV for the first time: 20.9% of women age 15–49 experienced it in the past 12 months. Across counties it rises only weakly with internet use (r = 0.30), so online access alone does not explain where it is common.",
    questions = c("Which women are most exposed: by age, internet use, partner status and education?",
                  "How does TFGBV overlap with other forms of partner violence?",
                  "What do the county patterns mean for where to target digital-safety programmes?"),
    methods = "Multilevel logistic regression; latent class analysis of violence types. Check the report's methodology for how women were selected for the violence questions, and use the matching sample weights.",
    try = c("3.5C :: Used internet in past 12 months", "14.1C :: TFGBV in past 12 months"), link = NULL),
  list(
    title = "Mosquito nets: from ownership to use",
    tags = c("Malaria", "Geospatial", "MSc"),
    facts = "Across counties, household ITN ownership and children sleeping under an ITN move together almost perfectly (r = 0.95), and ownership is very low outside malaria-endemic zones (population access 3.0% in Nyeri, 75.1% in Vihiga). The question is not whether ownership drives use, but how well campaigns reach the endemic areas.",
    questions = c("How well do net campaigns match malaria endemicity zones?",
                  "Among households that own enough nets, who still does not use them?"),
    methods = "Geospatial modelling with displaced DHS cluster GPS points (INLA / model-based geostatistics); logistic regression of use among owners.",
    try = c("12.1C :: Households with an ITN", "12.6C :: Children slept under an ITN"), link = NULL),
  list(
    title = "Better county numbers: small-area estimation",
    tags = c("Biostatistics", "Survey methods", "MSc / PhD"),
    facts = "County estimates rest on small samples. The median 95% confidence interval for county fertility spans 1.25 births per woman, for facility births 13 points (up to 45.5 points), and for basic drinking water 24 points (up to 50.6). Many county differences shown on the maps are within sampling error.",
    questions = c("Can Fay–Herriot or Bayesian spatial models give more precise county (or sub-county) estimates by borrowing strength from neighbours and census covariates?",
                  "How many county rankings change once uncertainty is modelled?"),
    methods = "Area-level Fay–Herriot models; Bayesian spatial smoothing (BYM2) with the SUMMER R package; the Appendix B standard errors in this dashboard are a ready-made input.",
    try = NULL, link = c("explorer", "9.7C :: Delivered in a health facility"))
)

# Helpers for the "More views" tabs and the county one-page PDF
source("views.R", local = TRUE)   # ASCII only, so any locale reads it
