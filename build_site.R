#!/usr/bin/env Rscript
# =============================================================================
# build_site.R
# Builds the static GitHub Pages site into site/ with Shinylive (R in the browser).
#   Rscript build_site.R
# Used by .github/workflows/deploy.yml and for manual publishing, so both match.
# =============================================================================

url   <- "https://bonfaceosindi.github.io/kenya-mdhs-dashboard/"
title <- "Kenya DHS Dashboard: health by county, 1989 to 2025–26"
desc  <- paste("Interactive dashboard of Kenya's Demographic and Health Surveys: 532 county indicators",
               "from the 2025–26 Mini DHS, trends since 1989, equity gaps and confidence intervals",
               "for all 47 counties.")

# Tab icon: the dashboard's mark (three figures) on the report maroon
icon_svg <- paste0(
  "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 32 32'><rect width='32' height='32' rx='6' fill='#722525'/>",
  "<circle cx='9' cy='8' r='3' fill='#fff'/><rect x='6' y='12' width='6' height='14' rx='3' fill='#fff'/>",
  "<circle cx='16' cy='8' r='3' fill='#E8C7B5'/><rect x='13' y='12' width='6' height='14' rx='3' fill='#E8C7B5'/>",
  "<circle cx='23' cy='8' r='3' fill='#7fc98a'/><rect x='20' y='12' width='6' height='14' rx='3' fill='#7fc98a'/></svg>")

head <- paste(
  sprintf('<meta name="description" content="%s">', desc),
  '<meta name="theme-color" content="#722525">',
  sprintf('<link rel="icon" type="image/svg+xml" href="data:image/svg+xml,%s">', utils::URLencode(icon_svg, reserved = TRUE)),
  # Link previews (LinkedIn, WhatsApp, X, Facebook)
  '<meta property="og:type" content="website">',
  sprintf('<meta property="og:url" content="%s">', url),
  sprintf('<meta property="og:title" content="%s">', title),
  sprintf('<meta property="og:description" content="%s">', desc),
  sprintf('<meta property="og:image" content="%ssocial-preview.png">', url),
  '<meta property="og:image:width" content="1920">',
  '<meta property="og:image:height" content="1080">',
  '<meta name="twitter:card" content="summary_large_image">',
  sep = "\n    ")

unlink("site", recursive = TRUE)
shinylive::export("app", "site", wasm_packages = FALSE,
                  template_params = list(title = title, include_in_head = head))
stopifnot(file.copy("screenshots/linkedin-cover.png", "site/social-preview.png"))
message("Built site/ with title: ", title)
