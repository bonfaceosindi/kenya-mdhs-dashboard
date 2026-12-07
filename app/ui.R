# =============================================================================
# ui.R: layout only. All data and helpers come from global.R; logic is in server.R.
# Colours follow the report: cover maroon, teal-blue headings, Kenyan flag stripe.
# =============================================================================

app_theme <- bs_theme(
  version = 5,
  bg = "#fcfaf8", fg = "#2b2222",
  primary = MAROON, info = TEAL, success = KE_GREEN, danger = KE_RED,
  base_font    = font_collection("Source Sans 3", "Segoe UI", "Roboto", "system-ui", "sans-serif"),
  heading_font = font_collection("Archivo", "Segoe UI", "system-ui", "sans-serif"),
  "border-radius" = "0.6rem",
  "font-size-base" = "1rem"
)

# %1$s ... %6$s are colour placeholders (filled below); %% is a literal percent sign
app_css_template <- ("
  :root { --kd-maroon: %1$s; --kd-maroon-dk: %2$s; --kd-teal: %3$s; --kd-sand: %4$s; }
  [data-bs-theme='dark'] { --bs-link-color: #eaa797; --bs-link-hover-color: #f6c7bb;
                           --bs-primary-rgb: 234,167,151; --bs-body-bg: #1d1717; }

  /* Navbar in report maroon with a flag stripe underneath */
  .navbar { background: var(--kd-maroon) !important; }
  .navbar .navbar-brand { font-family: Archivo, system-ui, sans-serif; font-weight: 800; letter-spacing: .01em; }
  .navbar .nav-link { color: rgba(255,255,255,.82) !important; font-weight: 500; }
  .navbar .nav-link.active, .navbar .nav-link:hover { color: #fff !important; }
  .navbar .nav-link.active { box-shadow: inset 0 -3px 0 var(--kd-sand); }
  /* Ten tabs: tighten the navbar so it stays on one line on laptop screens */
  @media (min-width: 992px) and (max-width: 1480px) {
    .navbar .nav-link { padding-left: .4rem !important; padding-right: .4rem !important; font-size: .88rem; }
    .navbar .navbar-nav > .nav-item > .nav-link > svg, .navbar .navbar-nav > .nav-item > .nav-link > .bi { display: none; }
    .navbar .navbar-brand { font-size: 1.1rem; margin-right: .5rem; } }
  .flag-stripe { height: 5px; background: linear-gradient(90deg,
      #111 0 30%%, #fff 30%% 32%%, %5$s 32%% 68%%, #fff 68%% 70%%, %6$s 70%% 100%%); }

  h1, h2, h3, h4, .card-header { font-family: Archivo, system-ui, sans-serif; }
  .section-title { font-size: .8rem; font-weight: 700; letter-spacing: .08em; text-transform: uppercase;
                   color: var(--kd-teal); margin: 1.75rem 0 .75rem; }
  .card { border-color: rgba(114,37,37,.12); box-shadow: 0 1px 2px rgba(60,20,20,.05); }
  .card-header { font-weight: 600; background: transparent; }

  /* Overview hero, styled after the report cover */
  .hero { background: linear-gradient(115deg, var(--kd-maroon-dk) 0%%, var(--kd-maroon) 55%%, #8c3530 100%%);
          color: #fff; border-radius: 1rem; padding: 1.5rem 1.75rem .5rem; position: relative; overflow: hidden; }
  .hero > * { position: relative; z-index: 1; }
  .hero-grid { display: grid; grid-template-columns: 1fr auto; gap: 1rem 2.5rem; align-items: end; }
  .hero-search { display: grid; grid-template-columns: 3fr 2fr; gap: 0 1.5rem; margin-top: 1rem; }
  @media (max-width: 900px) { .hero-grid, .hero-search { grid-template-columns: 1fr; } }

  /* Headline indicators: three themes side by side on wide screens, 2 x 2 cards each */
  .kpi-sections { display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap: 0 1.5rem; }
  @media (max-width: 1200px) { .kpi-sections { grid-template-columns: 1fr; } }
  .kpi-grid { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: .75rem; }
  @media (max-width: 1200px) { .kpi-grid { grid-template-columns: repeat(auto-fit, minmax(220px, 1fr)); } }
  .kpi { background: var(--bs-body-bg); border: 1px solid rgba(114,37,37,.14); border-top: 3px solid var(--kd-maroon);
         border-radius: .6rem; padding: .75rem .9rem; display: flex; flex-direction: column; gap: .15rem;
         box-shadow: 0 1px 2px rgba(60,20,20,.05); }
  .kpi-title { font-weight: 600; font-size: .9rem; line-height: 1.25; display: flex; gap: .45rem; align-items: flex-start; min-height: 2.3em; }
  .kpi-icon { color: var(--kd-maroon); flex: 0 0 auto; }
  [data-bs-theme='dark'] .kpi-icon { color: #eaa797; }
  .kpi-value { font-family: Archivo, sans-serif; font-weight: 700; font-size: 1.85rem; line-height: 1.1;
               font-variant-numeric: tabular-nums; }
  .kpi-note { font-size: .78rem; color: var(--bs-secondary-color); line-height: 1.3; flex: 1; }
  .kpi-link { font-size: .8rem; font-weight: 600; margin-top: .2rem; }
  /* Change since 2022: the arrow carries the colour, the words stay in text colour */
  .kpi-change { font-size: .78rem; color: var(--bs-secondary-color); }
  .kpi-change .bi { font-size: .95rem; }
  .kpi-change.up .bi { color: #1f7f9e; }
  .kpi-change.down .bi { color: %5$s; }
  [data-bs-theme='dark'] .kpi-change.up .bi { color: #5cc3e3; }
  [data-bs-theme='dark'] .kpi-change.down .bi { color: #f08a7e; }
  .trend-key { font-size: .78rem; color: var(--bs-secondary-color); font-weight: 400; }
  .trend-key .sw { display: inline-block; width: 14px; height: 3px; border-radius: 2px; vertical-align: middle; margin: 0 .3rem 0 .6rem; }
  .mini-title { font-size: .85rem; font-weight: 600; line-height: 1.25; min-height: 2.2em; }
  .topic-grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(240px, 1fr)); gap: .75rem; }
  @media (min-width: 1500px) { .topic-grid { grid-template-columns: repeat(6, minmax(0, 1fr)); } }
  .hero::after { content: ''; position: absolute; right: -60px; top: -60px; width: 260px; height: 260px;
                 border-radius: 50%%; background: rgba(232,199,181,.12); }
  .hero h1 { font-weight: 800; font-size: clamp(1.6rem, 3.2vw, 2.4rem); margin-bottom: .35rem; }
  .hero .kicker { color: var(--kd-sand); font-weight: 600; letter-spacing: .06em; text-transform: uppercase; font-size: .8rem; }
  .hero p.lead { color: rgba(255,255,255,.86); max-width: 62ch; font-size: 1.05rem; }
  .hero .form-label { color: rgba(255,255,255,.9); font-weight: 600; }
  .hero .selectize-input { border: 0; }
  .hero-stats { display: grid; grid-template-columns: repeat(5, auto); gap: .5rem 1.75rem; color: rgba(255,255,255,.85); }
  @media (max-width: 600px) { .hero-stats { grid-template-columns: repeat(2, auto); } }
  .hero-stats strong { display: block; color: #fff; font-size: 1.5rem; font-family: Archivo, sans-serif; }

  /* Headline value boxes */
  .bslib-value-box { border-top: 3px solid var(--kd-maroon) !important; }
  .bslib-value-box .value-box-showcase, .bslib-value-box .value-box-showcase .bi { color: var(--kd-maroon) !important; }
  /* bslib paints showcase icons with a blue gradient (!important); use the report maroon instead */
  html body .bslib-value-box.default .value-box-showcase > svg.bi {
    width: 2rem !important; height: 2rem !important; opacity: .85; fill: currentColor !important; }
  [data-bs-theme='dark'] .bslib-value-box .value-box-showcase,
  [data-bs-theme='dark'] .bslib-value-box .value-box-showcase .bi { color: #eaa797 !important; }
  .bslib-value-box .value-box-value { font-variant-numeric: tabular-nums; font-family: Archivo, sans-serif; font-weight: 700; }
  .bslib-value-box .value-box-title { font-weight: 600; }

  /* Topic cards */
  a.topic-link { display: block; text-decoration: none; color: inherit; height: 100%%; }
  .topic-card { display: flex; gap: .85rem; align-items: center; padding: .9rem 1rem; height: 100%%;
                border: 1px solid rgba(114,37,37,.15); border-radius: .75rem; background: var(--bs-body-bg);
                transition: border-color .15s, transform .15s, box-shadow .15s; }
  a.topic-link:hover .topic-card, a.topic-link:focus .topic-card {
                border-color: var(--kd-maroon); transform: translateY(-2px); box-shadow: 0 4px 14px rgba(114,37,37,.12); }
  .topic-icon { flex: 0 0 2.6rem; height: 2.6rem; border-radius: .6rem; display: grid; place-items: center;
                background: rgba(114,37,37,.09); color: var(--kd-maroon); font-size: 1.25rem; }
  [data-bs-theme='dark'] .topic-icon { background: rgba(234,167,151,.14); color: #eaa797; }
  .topic-name { font-weight: 600; line-height: 1.2; }
  .topic-meta { font-size: .82rem; color: var(--bs-secondary-color); }

  /* Explorer and profile */
  .crumbs { font-size: .82rem; color: var(--bs-secondary-color); font-weight: 400; }
  .crumbs .sep { margin: 0 .35rem; opacity: .6; }
  .ind-national { display: flex; flex-direction: column; margin-bottom: .25rem; }
  .ind-national strong { font-size: 2rem; font-family: Archivo, sans-serif; font-variant-numeric: tabular-nums; line-height: 1.1; color: var(--kd-maroon); }
  [data-bs-theme='dark'] .ind-national strong { color: #eaa797; }
  .universe { font-size: .85rem; color: var(--bs-secondary-color); }
  .source-note { font-size: .8rem; color: var(--bs-secondary-color); }
  .stepper { display: flex; gap: .5rem; }
  .stepper .btn { flex: 1; border-color: var(--bs-border-color); color: var(--bs-body-color); }
  .stepper .btn:hover { border-color: var(--kd-maroon); background: rgba(114,37,37,.08); }
  .leaflet-container { background: var(--bs-body-bg); }
  .info.legend { font-family: 'Source Sans 3', sans-serif; }
  .profile-band { border-left: 5px solid var(--kd-maroon); padding: .25rem 0 .25rem 1rem; margin-bottom: 1rem; }
  .profile-band h2 { margin: 0; font-weight: 800; }
  .county-code { font-size: .8rem; letter-spacing: .08em; text-transform: uppercase; color: var(--kd-teal); font-weight: 700; }
  table.dataTable td { font-variant-numeric: tabular-nums; }
  table.dataTable tbody tr { cursor: pointer; }
  /* Compare */
  .cmp-scroll { max-height: 75vh; overflow-y: auto; }
  .cmp-cards { display: grid; grid-template-columns: repeat(auto-fit, minmax(220px, 1fr)); gap: .75rem; margin-bottom: 1rem; }
  .cmp-card { border: 1px solid rgba(114,37,37,.14); border-left: 6px solid var(--cmp-col); border-radius: .6rem;
              padding: .6rem .85rem; background: var(--bs-body-bg); }
  .cmp-card .name { font-family: Archivo, sans-serif; font-weight: 700; font-size: 1.15rem; line-height: 1.2; }
  .cmp-card .meta { font-size: .8rem; color: var(--bs-secondary-color); }
  .cmp-card .tally { font-size: .85rem; margin-top: .2rem; }

  /* For researchers */
  .idea-grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(360px, 1fr)); gap: 1rem; }
  .idea { border: 1px solid rgba(114,37,37,.14); border-top: 3px solid var(--kd-teal); border-radius: .6rem;
          padding: 1rem 1.1rem; background: var(--bs-body-bg); display: flex; flex-direction: column; }
  .idea p, .idea ul { font-size: .9rem; margin-bottom: .6rem; }
  .idea ul { padding-left: 1.1rem; }
  .idea-title { font-size: 1.1rem; font-weight: 700; margin: .4rem 0 .6rem; line-height: 1.25; }
  .idea-label { font-size: .72rem; font-weight: 700; letter-spacing: .07em; text-transform: uppercase; color: var(--kd-teal); }
  .idea-tags { display: flex; flex-wrap: wrap; gap: .3rem; }
  .idea-tag { font-size: .72rem; padding: .1rem .5rem; border-radius: 999px; background: rgba(114,37,37,.08); color: var(--kd-maroon); }
  [data-bs-theme='dark'] .idea-tag { background: rgba(234,167,151,.14); color: #eaa797; }
  .idea-actions { display: flex; flex-wrap: wrap; gap: .5rem; margin-top: auto; padding-top: .3rem; }
  .research-notes { max-width: 90ch; }
  .research-notes h3 { font-size: 1.05rem; font-weight: 700; margin-top: 1.25rem; }
  .rs-stat { font-variant-numeric: tabular-nums; }
  .rs-stat strong { font-family: Archivo, sans-serif; font-size: 1.5rem; color: var(--kd-maroon); }
  [data-bs-theme='dark'] .rs-stat strong { color: #eaa797; }

  /* Author footer */
  .author-footer { margin-top: 2rem; border-radius: 1rem; overflow: hidden; color: #fff;
                   background: linear-gradient(115deg, var(--kd-maroon-dk), var(--kd-maroon)); }
  .author-footer .flag-stripe { height: 4px; }
  .author-main { display: grid; grid-template-columns: minmax(220px, 1fr) 2.2fr; gap: 1.25rem 2.5rem; padding: 1.5rem 1.75rem 1.25rem; }
  @media (max-width: 768px) { .author-main { grid-template-columns: 1fr; } }
  .author-label { font-size: .72rem; font-weight: 700; letter-spacing: .08em; text-transform: uppercase; color: var(--kd-sand); margin-bottom: .4rem; }
  .author-name { font-family: Archivo, sans-serif; font-weight: 800; font-size: 1.35rem; line-height: 1.2; }
  .author-title { color: rgba(255,255,255,.85); margin-bottom: .6rem; }
  .author-footer a { color: #fff; text-decoration: none; border-bottom: 1px solid rgba(232,199,181,.6); }
  .author-footer a:hover { border-bottom-color: #fff; }
  .chips { display: flex; flex-wrap: wrap; gap: .4rem; }
  .chip { font-size: .8rem; padding: .2rem .65rem; border-radius: 999px; background: rgba(255,255,255,.1);
          border: 1px solid rgba(232,199,181,.35); max-width: 100%%; }
  .author-source { font-size: .78rem; color: rgba(255,255,255,.7); padding: .7rem 1.75rem; display: flex; flex-wrap: wrap;
                   gap: .25rem 1.5rem; justify-content: space-between; background: rgba(0,0,0,.18); }
")
app_css <- local({
  css  <- app_css_template
  cols <- c(MAROON, MAROON_DK, TEAL, SAND, KE_RED, KE_GREEN)
  for (i in seq_along(cols)) css <- gsub(paste0("%", i, "$s"), cols[i], css, fixed = TRUE)
  gsub("%%", "%", css, fixed = TRUE)
})

# Small mark for the navbar: three figures in the flag colours, after the cover logo
brand_mark <- HTML(sprintf(
  '<svg width="26" height="24" viewBox="0 0 26 24" aria-hidden="true" style="margin-right:.5rem;vertical-align:-5px">
     <circle cx="5" cy="4" r="3" fill="#fff"/><rect x="2" y="8" width="6" height="15" rx="3" fill="#fff"/>
     <circle cx="13" cy="4" r="3" fill="%s"/><rect x="10" y="8" width="6" height="15" rx="3" fill="%s"/>
     <circle cx="21" cy="4" r="3" fill="%s"/><rect x="18" y="8" width="6" height="15" rx="3" fill="%s"/>
   </svg>', SAND, SAND, "#7fc98a", "#7fc98a"))

# ---- Overview building blocks (static, built once) ----------------------------------
overview_box <- function(i) {
  k <- key_indicators[i, ]
  div(
    class = "kpi",
    div(class = "kpi-title", span(class = "kpi-icon", bs_icon(k$icon)), k$label),
    div(class = "kpi-value", fmt_value(k$national, k$unit)),
    if (k$county_level) {
      div(class = "kpi-note",
          sprintf("Counties: %s (%s) to %s (%s)",
                  fmt_value(k$min, k$unit), k$min_county, fmt_value(k$max, k$unit), k$max_county))
    } else {
      div(class = "kpi-note", "Per 1,000 live births, 5 years before the survey. National only.")
    },
    if (!is.na(k$value_2022)) {
      d <- k$national - k$value_2022
      better <- (k$better == "higher" && d > 0) || (k$better == "lower" && d < 0)
      div(class = paste("kpi-change", if (abs(d) < 0.05) "same" else if (better) "up" else "down"),
          bs_icon(if (d > 0) "arrow-up-right" else if (d < 0) "arrow-down-right" else "arrow-right"),
          sprintf(" %s since 2022 (%s)", fmt_change(d, k$unit), fmt_value(k$value_2022, k$unit)))
    },
    if (k$county_level) actionLink(paste0("go_", i), tagList("Map all counties ", bs_icon("arrow-right")),
                                   class = "kpi-link")
  )
}

overview_section <- function(s) {
  idx <- which(key_indicators$section == s)
  div(class = "kpi-section",
      div(class = "section-title", s),
      div(class = "kpi-grid", lapply(idx, overview_box)))
}

topic_card <- function(i) {
  t <- topic_summary[i, ]
  actionLink(
    paste0("topic_", i), class = "topic-link",
    label = div(class = "topic-card",
                div(class = "topic-icon", bs_icon(topic_icon(t$topic))),
                div(div(class = "topic-name", t$topic),
                    div(class = "topic-meta", sprintf("%d indicators · %d tables", t$n_ind, t$n_tab)))))
}

# One study idea on the For researchers tab (content lives in RESEARCH_IDEAS, global.R)
idea_card <- function(i) {
  x <- RESEARCH_IDEAS[[i]]
  link_label <- if (!is.null(x$link)) switch(x$link[1], trends = "See the trend since 1989",
                                             equity = "See the gaps by wealth", explorer = "See the county intervals")
  div(class = "idea",
      div(class = "idea-tags", lapply(x$tags, function(t) span(class = "idea-tag", t))),
      h4(class = "idea-title", x$title),
      div(class = "idea-label", "What the data shows"),
      p(x$facts),
      div(class = "idea-label", "Questions to ask"),
      tags$ul(lapply(x$questions, tags$li)),
      div(class = "idea-label", "Possible approach"),
      p(x$methods),
      div(class = "idea-actions",
          if (!is.null(x$try)) actionButton(paste0("rs_try_", i), tagList(bs_icon("diagram-3"), "Plot this relationship"),
                                            class = "btn-sm btn-outline-primary"),
          if (!is.null(x$link)) actionButton(paste0("rs_link_", i), tagList(bs_icon("arrow-right"), link_label),
                                             class = "btn-sm btn-outline-secondary")))
}

# Footer with the author's contact and interests (details live in AUTHOR, global.R)
author_footer <- function() {
  tags$footer(
    class = "author-footer",
    div(class = "flag-stripe"),
    div(class = "author-main",
        div(div(class = "author-label", "Built by"),
            div(class = "author-name", AUTHOR$name),
            div(class = "author-title", AUTHOR$title),
            div(class = "mb-1", bs_icon("envelope"), " ",
                tags$a(href = paste0("mailto:", AUTHOR$email), AUTHOR$email)),
            div(bs_icon("github"), " ",
                tags$a(href = AUTHOR$github, target = "_blank", rel = "noopener",
                       sub("^https://", "", AUTHOR$github)))),
        div(div(class = "author-label", "Interests"),
            div(class = "chips", lapply(AUTHOR$interests, function(x) span(class = "chip", x))))),
    div(class = "author-source",
        span("Data: KNBS and ICF (2026). 2025–26 Kenya Mini Demographic and Health Survey. CC BY-NC 4.0."),
        span("Not an official KNBS, MoH or ICF product."))
  )
}

# ---- Page -----------------------------------------------------------------------------
page_navbar(
  id = "nav",
  title = tagList(brand_mark, "Kenya MDHS 2025–26"),
  window_title = "Kenya DHS Dashboard: health by county, 1989 to 2025–26",
  theme = app_theme,
  navbar_options = navbar_options(theme = "dark", bg = MAROON),
  fillable = "County explorer",
  header = tagList(
    tags$head(
      tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
      tags$link(rel = "stylesheet",
                href = "https://fonts.googleapis.com/css2?family=Archivo:wght@500;600;700;800&family=Source+Sans+3:wght@400;500;600;700&display=swap"),
      tags$style(HTML(app_css)),
      # Links to other sites open in a new tab, so the dashboard stays open
      # (inside Shinylive the app runs in a frame, where a plain link would replace it)
      # Map zoom requests from the server. Remembered per map, because a map can be
      # (re)drawn after the request arrives; the map's onRender reads window._kdZoom.
      tags$script(HTML("
        window._kdZoom = {};
        // Safety net for charts: in the browser-only (Shinylive) build the first chart to arrive
        // is sometimes not drawn. If a chart's value has arrived but nothing is drawn, draw it.
        $(document).on('shiny:value', function (e) {
          var el = document.getElementById(e.name);
          if (!el || !el.classList.contains('plotly')) return;
          setTimeout(function () {
            if (el.querySelector('.js-plotly-plot')) return;
            var v = Shiny.shinyapp.$values[e.name];
            var b = window.HTMLWidgets && HTMLWidgets.widgets.find(function (x) { return x.name === 'plotly'; });
            if (!v || !v.x || !b) return;
            b.renderValue(el, v.x, b.initialize(el, el.clientWidth, el.clientHeight));
          }, 1500);
        });
        // A tab opened from a link or button must not leave the More views menu hanging open
        $(document).on('shown.bs.tab', function () {
          $('.navbar .dropdown-menu.show').removeClass('show');
          $('.navbar .dropdown-toggle.show').removeClass('show').attr('aria-expanded', 'false');
        });
        $(document).on('shiny:connected', function () {
          Shiny.addCustomMessageHandler('kd-zoom', function (msg) {
            window._kdZoom[msg.id] = msg.bounds;
            var el = document.getElementById(msg.id);
            if (el && el._kdFit) { el._kdBounds = msg.bounds; el._kdFit(true); }
          });
          Shiny.addCustomMessageHandler('kd-scroll', function (id) {
            var el = document.getElementById(id);
            if (el) el.scrollIntoView({ behavior: 'smooth', block: 'start' });
          });
        });")),
      tags$script(HTML("
        document.addEventListener('click', function (e) {
          var a = e.target.closest && e.target.closest('a[href]');
          if (a && /^https?:/i.test(a.href) && a.host !== location.host) {
            a.target = '_blank'; a.rel = 'noopener noreferrer';
          }
        }, true);"))
    ),
    div(class = "flag-stripe")
  ),

  # ---- Overview -------------------------------------------------------------------------
  nav_panel(
    "Overview", icon = bs_icon("grid-1x2"),
    div(
      class = "container-fluid px-3 px-lg-4 py-3",
      div(class = "hero",
          div(class = "hero-grid",
              div(
                div(class = "kicker", "Kenya Mini Demographic and Health Survey · 2025–26"),
                h1("How is Kenya's health changing, county by county?"),
                p(class = "lead mb-0",
                  "The 600-page final report, as an interactive tool. Explore ",
                  format(nrow(indicators)), " county indicators from ", n_distinct(indicators$table_id),
                  " report tables. Every number links back to its table and page.")),
              div(class = "hero-stats",
                  div(strong("47"), "counties"),
                  div(strong(format(nrow(indicators))), "county indicators"),
                  div(strong(nrow(catalog)), "report tables"),
                  div(strong(format(nrow(kmdhs), big.mark = ",")), "values checked"),
                  div(strong(n_distinct(trends$survey_id)), "surveys since 1989"))),
          div(class = "hero-search",
              selectizeInput("jump_ind", "Find an indicator", choices = c("", ALL_IND_CHOICES), width = "100%",
                             options = list(placeholder = "Type, e.g. 'stunting', 'SHA', 'condom'...")),
              selectizeInput("jump_county", "Open a county profile", choices = c("", COUNTY_NAMES), width = "100%",
                             options = list(placeholder = "Type a county name")))
      ),

      div(class = "kpi-sections", lapply(SECTIONS, overview_section)),

      div(class = "section-title", "Browse by topic"),
      div(class = "topic-grid", lapply(seq_len(nrow(topic_summary)), topic_card)),
      p(class = "source-note mt-3",
        "Contraceptive use and demand satisfied refer to currently married women; ",
        "antenatal care and facility births refer to the most recent live birth in the 2 years before the survey."),
      author_footer()
    )
  ),

  # ---- County explorer --------------------------------------------------------------------
  nav_panel(
    "County explorer", icon = bs_icon("map"),
    layout_sidebar(
      sidebar = sidebar(
        width = 330,
        selectInput("topic", "Topic", choices = TOPICS, selected = "Family planning"),
        selectizeInput("ind", "Indicator", choices = indicator_choices("Family planning"),
                       options = list(placeholder = "Search indicators")),
        div(class = "stepper",
            actionButton("ind_prev", tagList(bs_icon("chevron-left"), "Previous"), class = "btn-sm btn-outline-secondary"),
            actionButton("ind_next", tagList("Next", bs_icon("chevron-right")), class = "btn-sm btn-outline-secondary")),
        hr(class = "my-2"),
        uiOutput("ind_info"),
        actionLink("to_table", tagList(bs_icon("table"), " View the full report table"), class = "small"),
        uiOutput("to_trend_link"),
        hr(class = "my-2"),
        selectizeInput("county", "Highlight a county",
                       choices = c("None" = "", COUNTY_NAMES),
                       options = list(placeholder = "Click the map or pick one")),
        actionButton("to_profile", tagList(bs_icon("geo-alt"), "Open county profile"),
                     class = "btn-primary btn-sm")
      ),
      layout_columns(
        col_widths = c(7, 5),
        card(
          full_screen = TRUE,
          card_header(uiOutput("map_title")),
          card_body(padding = 0, leafletOutput("map", height = "100%")),
          card_footer(uiOutput("source_note"))
        ),
        card(
          full_screen = TRUE,
          card_header("All 47 counties, ranked"),
          card_body(min_height = "560px", plotlyOutput("rank_plot", height = "100%"))
        )
      )
    )
  ),

  # ---- Trends -------------------------------------------------------------------------------------
  nav_panel(
    "Trends", icon = bs_icon("graph-up"),
    layout_sidebar(
      sidebar = sidebar(
        width = 330,
        selectInput("tr_topic", "Topic", choices = TREND_TOPICS, selected = "Family planning"),
        selectInput("tr_ind", "Indicator", choices = trend_choices("Family planning"),
                    selected = "FP_CUSM_W_MOD"),
        uiOutput("tr_info"),
        p(class = "small mb-2", bs_icon("calendar3"),
          " To choose a survey year or compare two years, use the buttons above the county map."),
        selectizeInput("tr_counties", "Compare counties (up to 4)", choices = COUNTY_NAMES,
                       multiple = TRUE,
                       options = list(maxItems = 4, placeholder = "Type, or click the map")),
        p(class = "source-note",
          "Kenya DHS surveys 1989 to 2025–26, from the DHS Program API, which uses the same definitions ",
          "in every survey. Counties exist from 2014; earlier surveys give national figures only.")
      ),
      card(
        card_header(uiOutput("tr_title")),
        plotlyOutput("tr_line", height = "360px")
      ),
      uiOutput("tr_county_section"),
      card(
        card_header("Values by survey"),
        card_body(fillable = FALSE, DTOutput("tr_table")),
        card_footer(
          div(class = "d-flex flex-wrap gap-2 align-items-center justify-content-between",
              span(class = "source-note", "Kenya first, then counties in KNBS code order."),
              downloadButton("tr_download", "Download CSV", class = "btn-sm btn-outline-primary")))
      ),
      author_footer()
    )
  ),

  # ---- Equity -------------------------------------------------------------------------------------
  nav_panel(
    "Equity", icon = bs_icon("people"),
    layout_sidebar(
      sidebar = sidebar(
        width = 330,
        selectInput("eq_topic", "Topic", choices = EQ_TOPICS, selected = "Maternal & newborn health"),
        selectInput("eq_ind", "Indicator", choices = eq_choices("Maternal & newborn health"),
                    selected = "RH_DELP_C_DHF"),
        radioButtons("eq_dim", "Compare by", choices = EQ_DIMS, selected = "Wealth"),
        selectInput("eq_year", "Survey", choices = NULL),
        uiOutput("eq_info"),
        p(class = "source-note",
          "Kenya DHS surveys by household wealth, education (the woman's, or the mother's for births ",
          "and children) and urban or rural residence, from the DHS Program API. Wealth quintiles split ",
          "households into five equal groups, from the poorest fifth to the richest.")
      ),
      layout_columns(
        col_widths = c(5, 7),
        card(card_header(uiOutput("eq_bar_title")), plotlyOutput("eq_bar", height = "380px")),
        card(card_header(uiOutput("eq_line_title")), plotlyOutput("eq_lines", height = "380px"))
      ),
      card(
        fill = FALSE,
        card_header("Values by group and survey"),
        card_body(fillable = FALSE, DTOutput("eq_table")),
        card_footer(
          div(class = "d-flex flex-wrap gap-2 align-items-center justify-content-between",
              span(class = "source-note", "The gap is the most advantaged group minus the least advantaged."),
              downloadButton("eq_download", "Download CSV", class = "btn-sm btn-outline-primary")))
      ),
      author_footer()
    )
  ),

  # ---- County profile -----------------------------------------------------------------------
  nav_panel(
    "County profile", icon = bs_icon("geo-alt"),
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        selectizeInput("profile_county", "County", choices = COUNTY_NAMES, selected = "Nairobi City"),
        div(class = "stepper",
            actionButton("cty_prev", tagList(bs_icon("chevron-left"), "Previous"), class = "btn-sm btn-outline-secondary"),
            actionButton("cty_next", tagList("Next", bs_icon("chevron-right")), class = "btn-sm btn-outline-secondary")),
        p(class = "source-note mt-1", "Counties follow the official KNBS code order (Mombasa 001 to Nairobi City 047)."),
        downloadButton("profile_pdf", "One-page summary (PDF)", class = "btn-sm btn-primary"),
        p(class = "source-note mt-1", "A printable A4 page for this county: headline indicators, change since 2014 and where it differs from Kenya."),
        selectInput("profile_topic", "Topic for the indicator table", choices = c("All topics", TOPICS)),
        p(class = "source-note",
          "Rank 1 means the highest value of the 47 counties. A high rank is not always good: ",
          "for example, teenage pregnancy or open defecation.")
      ),
      uiOutput("profile_header"),
      uiOutput("profile_tiles"),
      card(
        card_header("Headline indicators: county compared with Kenya"),
        plotlyOutput("profile_plot", height = "460px")
      ),
      card(
        card_header(tagList("How the county has changed since 2014",
                            span(class = "trend-key",
                                 span(class = "sw", style = sprintf("background:%s", COMPARE_COLS[1])), "County",
                                 span(class = "sw", style = "background:#7a6662"), "Kenya"))),
        do.call(layout_column_wrap, c(
          list(width = "240px", gap = ".75rem"),
          lapply(seq_along(PROFILE_TRENDS), function(i) {
            m <- TREND_IND[TREND_IND$indicator_id == PROFILE_TRENDS[i], ]
            div(div(class = "mini-title", m$label),
                plotlyOutput(paste0("pt_", i), height = "150px"))
          })
        )),
        p(class = "source-note mb-0 mt-2",
          "Surveys: 2014 and 2022 Kenya DHS, 2025–26 Kenya Mini DHS. Stunting and vaccination were not measured in 2025–26.")
      ),
      card(
        card_header(tagList("All county indicators",
                            span(class = "crumbs ms-2", "Select a row to map that indicator for all counties"))),
        DTOutput("profile_table")
      ),
      author_footer()
    )
  ),

  # ---- Compare ---------------------------------------------------------------------------------
  nav_panel(
    "Compare", icon = bs_icon("layout-split"),
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 330,
        selectizeInput("cmp_counties", "Counties (2 to 4)", choices = COUNTY_NAMES, selected = CMP_DEFAULT,
                       multiple = TRUE, options = list(maxItems = 4, placeholder = "Type, or click the map")),
        selectInput("cmp_topic", "Topic", choices = CMP_TOPICS, selected = HEADLINE),
        selectInput("cmp_table", "Report table", choices = compare_tables(HEADLINE)),
        radioButtons("cmp_sort", "Order rows by",
                     choices = c("Report order" = "report", "Biggest difference between the counties" = "spread")),
        uiOutput("cmp_info"),
        actionLink("cmp_to_trends", tagList(bs_icon("graph-up"), " See these counties over time"), class = "small"),
        p(class = "source-note mt-2",
          "Lines through the dots are 95% confidence intervals, where the report gives them. ",
          "Overlapping intervals mean the counties may not truly differ.")
      ),
      uiOutput("cmp_cards"),
      layout_columns(
        col_widths = c(8, 4),
        card(
          full_screen = TRUE,
          card_header(uiOutput("cmp_plot_title")),
          card_body(class = "cmp-scroll", uiOutput("cmp_plot_ui")),
          card_footer(span(class = "source-note",
                           "Each row is one indicator. The grey bar spans the selected counties; the tick is Kenya. ",
                           "Faded dots are based on 25–49 cases. Click a dot to map that indicator for all counties."))
        ),
        card(
          full_screen = TRUE,
          card_header("Where they are"),
          card_body(padding = 0, leafletOutput("cmp_map", height = "420px")),
          card_footer(span(class = "source-note", "Click a county to add or remove it."))
        )
      ),
      card(
        fill = FALSE,
        card_header("Values side by side"),
        card_body(fillable = FALSE, DTOutput("cmp_table_out")),
        card_footer(
          div(class = "d-flex flex-wrap gap-2 align-items-center justify-content-between",
              span(class = "source-note", "▲ / ▼: clearly above / below Kenya (the 95% confidence interval excludes the national value). ",
                   "Values in brackets are based on 25–49 cases."),
              downloadButton("cmp_download", "Download CSV", class = "btn-sm btn-outline-primary")))
      ),
      author_footer()
    )
  ),

  # ---- Tables ----------------------------------------------------------------------------------
  nav_panel(
    "Tables", icon = bs_icon("table"),
    layout_columns(
      col_widths = c(5, 7),
      card(
        card_header("Report tables"),
        selectInput("tables_topic", NULL, choices = c("All topics", TOPICS), width = "100%"),
        p(class = "source-note mb-2", "Search by title or table number, then select a row."),
        DTOutput("catalog_table")
      ),
      card(
        full_screen = TRUE,
        card_header(uiOutput("table_title")),
        DTOutput("table_view"),
        card_footer(
          div(class = "d-flex flex-wrap gap-2 align-items-center justify-content-between",
              span(class = "source-note", "Values in brackets are based on 25–49 cases; * means suppressed (fewer than 25 cases)."),
              downloadButton("download_table", "Download CSV", class = "btn-sm btn-outline-primary"))
        )
      )
    ),
    author_footer()
  ),

  # ---- More views ---------------------------------------------------------------------------------
  nav_menu(
    "More views", icon = bs_icon("grid-3x3-gap"),

    # Maternal care cascade
    nav_panel(
      "Care cascade", icon = bs_icon("bar-chart-steps"),
      layout_sidebar(
        fillable = FALSE,
        sidebar = sidebar(
          width = 320,
          selectizeInput("cc_area", "County", choices = c("Kenya", COUNTY_NAMES), selected = "Kenya"),
          radioButtons("cc_sort", "Order the county chart by",
                       choices = c("Biggest single drop first" = "drop", "Births in a health facility" = "facility",
                                   "KNBS code order" = "code")),
          uiOutput("cc_info"),
          p(class = "source-note",
            "Six steps of care around a birth, all for births (or women with a birth) in the 2 years before the survey: ",
            "Tables 9.1C, 9.2C, 9.7C, 9.9C, 9.11C and 9.14C. The steps describe the same group of births, ",
            "but each is measured separately, so a 'drop' compares percentages, not individual women followed over time.")
        ),
        layout_columns(
          col_widths = c(7, 5),
          card(card_header(uiOutput("cc_title")), plotlyOutput("cc_steps", height = "400px")),
          card(full_screen = TRUE,
               card_header("Where the biggest drop happens"),
               card_body(padding = 0, leafletOutput("cc_map", height = "400px")),
               card_footer(span(class = "source-note", "Darker = a bigger fall between two consecutive steps. Hover to see which steps. Click a county to see its cascade.")))
        ),
        card(card_header("All counties, step by step"),
             plotlyOutput("cc_heat", height = "1080px"),
             card_footer(span(class = "source-note", "Darker = higher coverage. The outlined cell in each row is the step after the biggest drop."))),
        author_footer()
      )
    ),

    # Small multiple maps
    nav_panel(
      "Small maps", icon = bs_icon("grid"),
      layout_sidebar(
        fillable = FALSE,
        sidebar = sidebar(
          width = 320,
          radioButtons("sm_mode", "Show", choices = c("Related indicators" = "related", "One indicator across surveys" = "years")),
          conditionalPanel(
            "input.sm_mode == 'related'",
            selectInput("sm_topic", "Topic", choices = TOPICS, selected = "Water, sanitation & hygiene"),
            selectInput("sm_table", "Report table", choices = set_tables("Water, sanitation & hygiene"), selected = "13.4C"),
            selectizeInput("sm_inds", "Indicators (up to 12)", choices = NULL, multiple = TRUE,
                           options = list(maxItems = 12, plugins = list("remove_button")))),
          conditionalPanel(
            "input.sm_mode == 'years'",
            selectInput("sm_trend", "Indicator", choices = setNames(TREND_IND$indicator_id[TREND_IND$county_years >= 2],
                                                                    TREND_IND$label[TREND_IND$county_years >= 2]),
                        selected = "RH_DELP_C_DHF")),
          checkboxInput("sm_shared", "Same colour scale for every map", FALSE),
          downloadButton("sm_pdf", "Download PDF", class = "btn-sm btn-outline-primary"),
          p(class = "source-note mt-2",
            "Small maps side by side show which patterns repeat. With separate scales each map shows its own range ",
            "(see the bar under each map); with one scale, maps can be compared directly.")
        ),
        card(card_header(uiOutput("sm_title")), uiOutput("sm_plot_ui")),
        author_footer()
      )
    ),

    # County typology
    nav_panel(
      "County groups", icon = bs_icon("diagram-3"),
      layout_sidebar(
        fillable = FALSE,
        sidebar = sidebar(
          width = 320,
          selectInput("cg_set", "Group counties by", choices = GROUP_SETS, selected = HEADLINE),
          sliderInput("cg_k", "Number of groups", min = 2, max = 6, value = 4, step = 1, ticks = FALSE),
          radioButtons("cg_method", "Method", choices = c("k-means" = "kmeans", "Hierarchical (Ward)" = "ward")),
          uiOutput("cg_info"),
          p(class = "source-note",
            "Each indicator is standardised (mean 0, standard deviation 1) so that no single indicator dominates. ",
            "Groups describe similarity in the published estimates; they ignore sampling error.")
        ),
        layout_columns(
          col_widths = c(5, 7),
          card(full_screen = TRUE, card_header("Counties by group"),
               card_body(padding = 0, leafletOutput("cg_map", height = "430px"))),
          card(full_screen = TRUE, card_header(uiOutput("cg_pca_title")), plotlyOutput("cg_pca", height = "430px"),
               card_footer(span(class = "source-note",
                 "Principal components squeeze all the indicators into two axes. Counties close together have similar profiles.")))
        ),
        layout_columns(
          col_widths = c(8, 4),
          card(full_screen = TRUE, card_header("What sets each group apart"), uiOutput("cg_profile_ui"),
               card_footer(span(class = "source-note",
                 "Colour: the group's average in standard deviations from the county mean (maroon above, blue below). Numbers: the group's average value."))),
          card(card_header("How many groups?"), plotlyOutput("cg_sil", height = "260px"),
               card_footer(span(class = "source-note",
                 "Average silhouette width: higher means counties sit more clearly inside their own group. A common teaching rule: pick the k where it peaks.")))
        ),
        card(card_header("Members of each group"), card_body(fillable = FALSE, DTOutput("cg_members"))),
        author_footer()
      )
    ),

    # Uncertainty in rankings
    nav_panel(
      "Uncertainty", icon = bs_icon("distribute-vertical"),
      layout_sidebar(
        fillable = FALSE,
        sidebar = sidebar(
          width = 320,
          selectizeInput("un_ind", "Indicator (48 with confidence intervals)", choices = ci_choices,
                         selected = "9.7C :: Delivered in a health facility"),
          uiOutput("un_info"),
          p(class = "source-note",
            "A county's plausible rank runs from 1 + the number of counties clearly above it to 47 − the number clearly ",
            "below it, where 'clearly' means the 95% confidence intervals do not overlap. This is a conservative rule ",
            "of thumb, not a formal test.")
        ),
        layout_columns(
          col_widths = c(6, 6),
          card(full_screen = TRUE, card_header(uiOutput("un_title")), plotlyOutput("un_cat", height = "900px")),
          card(full_screen = TRUE, card_header("Plausible rank of each county"), plotlyOutput("un_ranks", height = "900px"),
               card_footer(span(class = "source-note", "Dot: the published rank. Bar: the ranks the county could plausibly hold. Rank 1 = highest value.")))
        ),
        author_footer()
      )
    ),

    # Topic heatmap
    nav_panel(
      "Heatmap", icon = bs_icon("grid-3x3"),
      layout_sidebar(
        fillable = FALSE,
        sidebar = sidebar(
          width = 320,
          selectInput("hm_topic", "Topic", choices = TOPICS, selected = "Maternal & newborn health"),
          selectInput("hm_table", "Report table", choices = NULL),
          radioButtons("hm_order", "Order counties",
                       choices = c("KNBS code order" = "code", "Alphabetical" = "alpha",
                                   "Similar counties together" = "cluster", "By the first column" = "first")),
          uiOutput("hm_info"),
          downloadButton("hm_pdf", "Download PDF (A4 landscape)", class = "btn-sm btn-outline-primary"),
          p(class = "source-note mt-2",
            "Colour shows each county's rank within a column (darker = higher), so columns with different ranges can sit side by side. ",
            "The numbers are the published values.")
        ),
        card(full_screen = TRUE, card_header(uiOutput("hm_title")), uiOutput("hm_plot_ui")),
        author_footer()
      )
    )
  ),

  # ---- For researchers ----------------------------------------------------------------------------
  nav_panel(
    "For researchers", icon = bs_icon("mortarboard"),
    div(
      class = "container-fluid px-3 px-lg-4 py-3",
      div(class = "profile-band",
          div(class = "county-code", "Research and teaching"),
          h2("What could you study with these data?"),
          p(class = "text-body-secondary mb-0", style = "max-width: 80ch;",
            "Plot any two county indicators against each other to look for patterns, then use the study ideas ",
            "below as a starting point for a thesis, a paper or a class exercise. A county-level pattern is ",
            "a question to investigate, not an answer.")),
      div(id = "rs_top", class = "section-title", "Explore relationships between counties"),
      layout_columns(
        col_widths = c(4, 8),
        card(
          selectizeInput("rs_x", "Horizontal axis", choices = ALL_IND_CHOICES, width = "100%",
                         selected = "3.2C :: No education"),
          selectizeInput("rs_y", "Vertical axis", choices = ALL_IND_CHOICES, width = "100%",
                         selected = "5.2C :: Total fertility rate"),
          div(class = "d-flex gap-2 flex-wrap",
              actionButton("rs_swap", tagList(bs_icon("arrow-left-right"), "Swap axes"), class = "btn-sm btn-outline-secondary"),
              checkboxInput("rs_label_all", "Label every county", FALSE)),
          uiOutput("rs_stats")
        ),
        card(
          full_screen = TRUE,
          card_header(uiOutput("rs_title")),
          plotlyOutput("rs_scatter", height = "480px"),
          card_footer(span(class = "source-note",
            "Each dot is a county (2025–26 survey). Dotted lines mark Kenya. The dashed line is a straight-line fit. ",
            "Named dots are the counties that pull the fit most. Click a dot to open its county profile."))
        )
      ),
      div(class = "section-title", "Study ideas from the data"),
      div(class = "idea-grid", lapply(seq_along(RESEARCH_IDEAS), idea_card)),
      div(class = "section-title", "Working with these data"),
      div(class = "research-notes", markdown(readLines("research.md", encoding = "UTF-8", warn = FALSE))),
      author_footer()
    )
  ),

  # ---- About -------------------------------------------------------------------------------------
  nav_panel(
    "About", icon = bs_icon("info-circle"),
    div(class = "container py-4", style = "max-width: 760px;",
        markdown(readLines("about.md", encoding = "UTF-8", warn = FALSE))),
    div(class = "container-xxl pb-3", author_footer())
  ),

  nav_spacer(),
  nav_item(input_dark_mode(id = "dark_mode", mode = "light"))
)
