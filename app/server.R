# =============================================================================
# server.R: reactive logic only. Data and helpers come from global.R.
# =============================================================================

function(input, output, session) {

  # ---- Shared state ---------------------------------------------------------------------
  selected_county <- reactiveVal(NULL)                 # highlighted county (map, ranking)
  pending_ind     <- reactiveVal(NULL)                 # indicator to select after a topic change
  table_sel       <- reactiveVal(catalog$table_id[1])  # table shown in the Tables tab
  pending_tr      <- reactiveVal(NULL)                 # trend indicator to select after a topic change
  pending_eq      <- reactiveVal(NULL)                 # equity indicator to select after a topic change
  pending_cmp_table <- reactiveVal(NULL)               # Compare table to select after a topic change

  ink <- reactive({
    if (identical(input$dark_mode, "dark")) {
      list(text = "#f1e6e2", muted = "#b7a39d", grid = "#3a2e2c", bar = "#e39a88", hi = "#5cc3e3",
           up = "#5cc3e3", down = "#f08a7e", cmp = c("#e39a88", "#5cc3e3", "#e0a64a", "#6cc47a"))
    } else {
      list(text = "#2b2222", muted = "#7a6662", grid = "#eee4df", bar = ACCENT, hi = HIGHLIGHT,
           up = "#1f7f9e", down = MAROON, cmp = COMPARE_COLS)
    }
  })

  # ---- Navigation helpers (every jump between tabs goes through these) ---------------------------
  set_county <- function(cty) {
    if (is.null(cty) || !cty %in% COUNTY_NAMES) cty <- NULL
    selected_county(cty)
    updateSelectizeInput(session, "county", selected = cty %||% "")
  }

  go_indicator <- function(k, county = NULL) {
    tp <- indicators$topic[match(k, indicators$key)]
    if (identical(tp, input$topic)) {
      updateSelectizeInput(session, "ind", selected = k)
    } else {
      pending_ind(k)
      updateSelectInput(session, "topic", selected = tp)
    }
    if (!is.null(county)) set_county(county)
    nav_select("nav", "County explorer")
  }

  go_trend <- function(id) {
    tp <- TREND_IND$topic[TREND_IND$indicator_id == id]
    if (identical(tp, input$tr_topic)) {
      updateSelectInput(session, "tr_ind", selected = id)
    } else {
      pending_tr(id)
      updateSelectInput(session, "tr_topic", selected = tp)
    }
    nav_select("nav", "Trends")
  }

  go_equity <- function(id, dim = NULL) {
    tp <- EQ_IND$topic[EQ_IND$indicator_id == id]
    if (identical(tp, input$eq_topic)) {
      updateSelectInput(session, "eq_ind", selected = id)
    } else {
      pending_eq(id)
      updateSelectInput(session, "eq_topic", selected = tp)
    }
    if (isTRUE(dim %in% EQ_DIMS)) updateRadioButtons(session, "eq_dim", selected = dim)
    nav_select("nav", "Equity")
  }

  go_profile <- function(cty) {
    updateSelectizeInput(session, "profile_county", selected = cty)
    nav_select("nav", "County profile")
  }

  catalog_proxy <- dataTableProxy("catalog_table")
  open_table <- function(id) {
    table_sel(id)
    if (!identical(input$tables_topic, "All topics")) {
      updateSelectInput(session, "tables_topic", selected = "All topics")   # re-render selects it
    } else {
      i <- match(id, catalog$table_id)
      selectRows(catalog_proxy, i)
      selectPage(catalog_proxy, (i - 1) %/% 12 + 1)
    }
    nav_select("nav", "Tables")
  }

  # ---- Shareable links: read the URL once, then keep it in sync ------------------------------
  observeEvent(session$clientData$url_search, {
    q <- parseQueryString(session$clientData$url_search)
    if (identical(q$tab, "explorer") && isTRUE(q$ind %in% indicators$key)) {
      go_indicator(q$ind, q$county)
    } else if (identical(q$tab, "profile") && isTRUE(q$county %in% COUNTY_NAMES)) {
      go_profile(q$county)
    } else if (identical(q$tab, "tables") && isTRUE(q$table %in% catalog$table_id)) {
      open_table(q$table)
    } else if (identical(q$tab, "trends") && isTRUE(q$ind %in% TREND_IND$indicator_id)) {
      go_trend(q$ind)
      cmp <- intersect(strsplit(q$counties %||% "", ",", fixed = TRUE)[[1]], COUNTY_NAMES)
      if (length(cmp)) updateSelectizeInput(session, "tr_counties", selected = head(cmp, 4))
    } else if (identical(q$tab, "equity") && isTRUE(q$ind %in% EQ_IND$indicator_id)) {
      go_equity(q$ind, q$dim)
    } else if (identical(q$tab, "compare")) {
      cmp <- intersect(strsplit(q$counties %||% "", ",", fixed = TRUE)[[1]], COUNTY_NAMES)
      if (length(cmp)) updateSelectizeInput(session, "cmp_counties", selected = head(cmp, 4))
      if (isTRUE(q$topic %in% CMP_TOPICS) && !identical(q$topic, HEADLINE)) {
        if (isTRUE(q$table %in% indicators$table_id)) pending_cmp_table(q$table)
        updateSelectInput(session, "cmp_topic", selected = q$topic)
      }
      nav_select("nav", "Compare")
    } else if (identical(q$tab, "research")) {
      if (isTRUE(q$x %in% indicators$key)) updateSelectizeInput(session, "rs_x", selected = q$x)
      if (isTRUE(q$y %in% indicators$key)) updateSelectizeInput(session, "rs_y", selected = q$y)
      nav_select("nav", "For researchers")
    } else if (identical(q$tab, "cascade")) {
      if (isTRUE(q$county %in% c("Kenya", COUNTY_NAMES))) updateSelectizeInput(session, "cc_area", selected = q$county)
      nav_select("nav", "Care cascade")
    } else if (identical(q$tab, "uncertainty")) {
      if (isTRUE(q$ind %in% CI_IND$key)) updateSelectizeInput(session, "un_ind", selected = q$ind)
      nav_select("nav", "Uncertainty")
    } else if (identical(q$tab, "heatmap")) {
      if (isTRUE(q$topic %in% TOPICS)) updateSelectInput(session, "hm_topic", selected = q$topic)
      nav_select("nav", "Heatmap")
    } else if (isTRUE(q$tab %in% c("maps", "groups"))) {
      nav_select("nav", c(maps = "Small maps", groups = "County groups")[[q$tab]])
    } else if (identical(q$tab, "about")) {
      nav_select("nav", "About")
    }
  }, once = TRUE, priority = 10)

  observe({
    req(input$nav)
    q <- switch(input$nav,
                "County explorer" = c(tab = "explorer", ind = input$ind, county = selected_county()),
                "Trends"          = c(tab = "trends", ind = input$tr_ind,
                                      counties = if (length(input$tr_counties)) paste(input$tr_counties, collapse = ",")),
                "Equity"          = c(tab = "equity", ind = input$eq_ind, dim = input$eq_dim),
                "County profile"  = c(tab = "profile", county = input$profile_county),
                "Compare"         = c(tab = "compare", counties = paste(cmp_sel(), collapse = ","),
                                      topic = input$cmp_topic, table = if (nzchar(input$cmp_table %||% "")) input$cmp_table),
                "For researchers" = c(tab = "research", x = input$rs_x, y = input$rs_y),
                "Care cascade"    = c(tab = "cascade", county = input$cc_area),
                "Small maps"      = c(tab = "maps"),
                "County groups"   = c(tab = "groups"),
                "Uncertainty"     = c(tab = "uncertainty", ind = input$un_ind),
                "Heatmap"         = c(tab = "heatmap", topic = input$hm_topic),
                "Tables"          = c(tab = "tables", table = table_sel()),
                "About"           = c(tab = "about"),
                character())
    qs <- if (length(q)) paste0("?", paste(names(q), vapply(q, URLencode, "", reserved = TRUE), sep = "=", collapse = "&")) else "?"
    updateQueryString(qs, mode = "replace")
  })

  # ---- Overview: cards, topic tiles and quick search -------------------------------------------
  lapply(which(key_indicators$county_level), function(i) {
    observeEvent(input[[paste0("go_", i)]], go_indicator(key_indicators$key[i]))
  })

  lapply(seq_len(nrow(topic_summary)), function(i) {
    observeEvent(input[[paste0("topic_", i)]], {
      tp <- topic_summary$topic[i]
      if (!identical(tp, input$topic)) updateSelectInput(session, "topic", selected = tp)
      nav_select("nav", "County explorer")
    })
  })

  observeEvent(input$jump_ind, {
    req(nzchar(input$jump_ind))
    go_indicator(input$jump_ind)
    updateSelectizeInput(session, "jump_ind", selected = "")
  }, ignoreInit = TRUE)

  observeEvent(input$jump_county, {
    req(nzchar(input$jump_county))
    go_profile(input$jump_county)
    updateSelectizeInput(session, "jump_county", selected = "")
  }, ignoreInit = TRUE)

  # ---- Explorer: topic -> indicators, stepping ------------------------------------------------
  observeEvent(input$topic, {
    ch  <- indicator_choices(input$topic)
    sel <- pending_ind()
    if (is.null(sel) || !sel %in% unlist(ch)) sel <- unlist(ch)[[1]]
    updateSelectizeInput(session, "ind", choices = ch, selected = sel)
    pending_ind(NULL)
  }, ignoreInit = TRUE)

  step_indicator <- function(by) {
    keys <- unname(unlist(indicator_choices(input$topic)))
    i <- match(input$ind, keys)
    if (is.na(i)) i <- 1L else i <- (i - 1L + by) %% length(keys) + 1L
    updateSelectizeInput(session, "ind", selected = keys[i])
  }
  observeEvent(input$ind_prev, step_indicator(-1L))
  observeEvent(input$ind_next, step_indicator(1L))

  observeEvent(input$to_table, open_table(meta()$table_id))

  # Link to the multi-year series when this indicator has one
  trend_for <- reactive(TREND_IND$indicator_id[match(meta()$key, TREND_IND$kmdhs_key)])
  output$to_trend_link <- renderUI({
    if (is.na(trend_for())) return(NULL)
    div(actionLink("to_trend", tagList(bs_icon("graph-up"), " See how this has changed over time"),
                   class = "small"))
  })
  observeEvent(input$to_trend, go_trend(trend_for()))
  observeEvent(input$to_profile, go_profile(selected_county() %||% input$profile_county))

  # ---- Current indicator ---------------------------------------------------------------------
  meta    <- reactive({ req(input$ind %in% indicators$key); indicators[match(input$ind, indicators$key), ] })
  current <- reactive(county_data |> filter(key == meta()$key))
  by_cty  <- reactive(current() |> filter(group == "County") |>
                        left_join(county_ranked |> filter(key == meta()$key) |>
                                    select(category, lower, upper, vs_kenya), by = "category"))
  nat     <- reactive(current() |> filter(group == "Total") |> slice(1))

  output$map_title <- renderUI({
    m <- meta()
    div(div(class = "crumbs", m$topic, span(class = "sep", "›"), paste("Table", m$table_id),
            span(class = "sep", "›"), m$title),
        div(m$indicator))
  })

  output$ind_info <- renderUI({
    m <- meta(); n <- nat(); d <- by_cty()
    ok <- !is.na(d$value)
    tagList(
      div(class = "ind-national",
          span(class = "small text-body-secondary", "Kenya"),
          strong(if (nrow(n)) fmt_value(n$value, m$unit) else "–")),
      if (any(ok)) p(class = "small mb-1",
                     sprintf("Highest: %s (%s). Lowest: %s (%s).",
                             d$category[ok][which.max(d$value[ok])], fmt_value(max(d$value[ok]), m$unit),
                             d$category[ok][which.min(d$value[ok])], fmt_value(min(d$value[ok]), m$unit))),
      if (m$has_ci) {
        above <- sum(d$vs_kenya %in% "Above Kenya"); below <- sum(d$vs_kenya %in% "Below Kenya")
        p(class = "small mb-1", bs_icon("bar-chart-steps"), " ",
          sprintf("Allowing for sampling error, %d %s clearly above Kenya and %d clearly below. The rest are within the margin of error.",
                  above, if (above == 1) "county is" else "counties are", below))
      },
      p(class = "universe mb-1", m$universe)
    )
  })

  output$source_note <- renderUI({
    m <- meta()
    span(class = "source-note",
         sprintf("Table %s, report page %s. Grey counties have no estimate; faded bars are based on 25–49 cases.",
                 m$table_id, m$page),
         if (m$has_ci) " Lines on the bars are 95% confidence intervals (estimate ± 2 standard errors, report Appendix B).")
  })

  # ---- Map -----------------------------------------------------------------------------------------
  draw_counties <- function(map, d, m) {
    v  <- d$value[match(COUNTY_NAMES, d$category)]
    fl <- d$flag[match(COUNTY_NAMES, d$category)]
    pal <- if (all(is.na(v))) function(x) rep(NA_FILL, length(x)) else
      colorNumeric(SEQ_RAMP, domain = range(v, na.rm = TRUE), na.color = NA_FILL)
    lo <- d$lower[match(COUNTY_NAMES, d$category)]; up <- d$upper[match(COUNTY_NAMES, d$category)]
    labels <- sprintf("<strong>%s</strong><br>%s%s%s", COUNTY_NAMES, fmt_value(v, m$unit),
                      ifelse(is.na(lo), "", paste0("<br>95% CI: ", fmt_ci(lo, up, m$unit))),
                      ifelse(is.na(fl), "", paste0("<br><em>", flag_text(fl), "</em>")))
    for (i in seq_along(COUNTY_NAMES)) {
      map <- addPolygons(
        map, lng = counties$lng[[i]], lat = counties$lat[[i]], layerId = piece_ids(COUNTY_NAMES[i], i),
        fillColor = pal(v[i]), fillOpacity = 0.95, color = "#ffffff", weight = 1, opacity = 1,
        label = lapply(rep(labels[i], COUNTY_PIECES[i]), HTML),
        # No clipping: the map is often drawn while its tab is hidden (zero size)
        options = pathOptions(noClip = TRUE),
        highlightOptions = highlightOptions(weight = 2.5, color = "#2b2222", bringToFront = TRUE)
      )
    }
    map <- clearControls(map)
    if (!all(is.na(v))) {
      map <- addLegend(map, "bottomleft", pal = pal, values = v, opacity = 0.95,
                       title = unit_label(m$unit),
                       labFormat = labelFormat(suffix = if (m$unit == "percent") "%" else ""))
    }
    map
  }

  draw_highlight <- function(map, county) {
    map <- removeShape(map, all_piece_ids("highlight"))
    if (length(county) && county %in% COUNTY_NAMES) {
      i <- match(county, COUNTY_NAMES)
      map <- addPolygons(map, lng = counties$lng[[i]], lat = counties$lat[[i]], layerId = piece_ids("highlight", i),
                         fill = FALSE, color = HIGHLIGHT, weight = 4, opacity = 1,
                         options = pathOptions(interactive = FALSE, noClip = TRUE))
    }
    map
  }

  output$map <- renderLeaflet({
    base_map() |>
      draw_counties(isolate(by_cty()), isolate(meta())) |>
      draw_highlight(isolate(selected_county()))
  })

  # Blank Kenya map shared by the explorer and the Trends tab
  base_map <- function() {
    leaflet(options = leafletOptions(attributionControl = FALSE, zoomSnap = 0.25)) |>
      fitBounds(33.9, -4.7, 41.9, 5.0) |>
      addEasyButton(easyButton(
        icon = as.character(bs_icon("arrows-fullscreen")), title = "Show all of Kenya",
        onClick = JS("function(btn, map) { var el = map.getContainer(); el._kdBounds = null; window._kdZoom[el.id] = null; el._kdFit(true); }"))) |>
      # The map is often created inside a hidden tab. el._kdBounds holds the area to show
      # (selected counties, or Kenya when null); it is refitted whenever the map gets a real size.
      htmlwidgets::onRender("
        function(el, x) {
          var map = this, timer = null;
          if (window._kdZoom && el.id in window._kdZoom) el._kdBounds = window._kdZoom[el.id];
          el._kdFit = function(animate) {
            if (el.clientWidth < 50 || el.clientHeight < 50) return;
            var b = el._kdBounds || [[-4.7, 33.9], [5.0, 41.9]];
            map.invalidateSize();
            var opts = el._kdBounds ? { padding: [40, 40], maxZoom: 9 } : {};
            if (animate) map.flyToBounds(b, Object.assign({ duration: 0.6 }, opts));
            else map.fitBounds(b, Object.assign({ animate: false }, opts));
            map.fire('moveend');   // makes the SVG layer resize even when the zoom did not change
          };
          if (!el._kdObserved) {   // refit after the container settles (tab shown, full screen)
            el._kdObserved = true;
            new ResizeObserver(function() { clearTimeout(timer); timer = setTimeout(function() { el._kdFit(false); }, 120); }).observe(el);
          }
          setTimeout(function() { el._kdFit(false); }, 300);
        }")
  }

  # Zoom a map to some counties, or back to Kenya when there are none
  zoom_to <- function(map_id, ctys) {
    ctys <- intersect(ctys, COUNTY_NAMES)
    session$sendCustomMessage("kd-zoom", list(id = map_id, bounds = if (length(ctys)) county_bounds(ctys) else NULL))
  }

  # Recolour with a proxy instead of re-rendering the whole map
  observeEvent(meta(), {
    leafletProxy("map") |> clearShapes() |> draw_counties(by_cty(), meta()) |>
      draw_highlight(selected_county())
  }, ignoreInit = TRUE)

  observeEvent(selected_county(), {
    leafletProxy("map") |> draw_highlight(selected_county())
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  observeEvent(input$map_shape_click, set_county(county_of(input$map_shape_click$id)))
  observeEvent(selected_county(), zoom_to("map", selected_county()), ignoreNULL = FALSE, ignoreInit = TRUE)
  observeEvent(input$county, {
    cty <- if (nzchar(input$county)) input$county else NULL
    if (!identical(cty, selected_county())) selected_county(cty)
  }, ignoreInit = TRUE)

  # ---- Ranked bars ---------------------------------------------------------------------------------
  output$rank_plot <- renderPlotly({
    # Counties without an estimate stay on the axis (at zero, no visible bar)
    d <- by_cty() |> arrange(!is.na(value), value) |> mutate(x = coalesce(value, 0))
    m <- meta(); n <- nat(); k <- ink()
    sel <- selected_county()
    hover <- paste0("<b>", d$category, "</b><br>",
                    ifelse(is.na(d$value), "No estimate", fmt_value(d$value, m$unit)),
                    ifelse(is.na(d$lower), "", paste0("<br>95% CI: ", fmt_ci(d$lower, d$upper, m$unit))),
                    ifelse(is.na(d$vs_kenya), "", paste0("<br>", d$vs_kenya)),
                    ifelse(is.na(d$n), "", paste0("<br>n = ", format(d$n, big.mark = ","))),
                    ifelse(is.na(d$flag), "", paste0("<br><i>", flag_text(d$flag), "</i>")))
    # Confidence intervals as error bars (none where the report gives no interval)
    err <- if (m$has_ci) list(type = "data", symmetric = FALSE, color = k$text, thickness = 1.2, width = 2,
                              array = pmax(coalesce(d$upper - d$x, 0), 0),
                              arrayminus = pmax(coalesce(d$x - d$lower, 0), 0)) else list(visible = FALSE)
    shapes <- list(); notes <- list()
    if (nrow(n) && !is.na(n$value)) {
      shapes <- list(list(type = "line", x0 = n$value, x1 = n$value, yref = "paper", y0 = 0, y1 = 1,
                          line = list(color = k$text, dash = "dot", width = 1.5)))
      notes <- list(list(x = n$value, y = 1, yref = "paper", yanchor = "bottom", xanchor = "left",
                         text = paste("Kenya", fmt_value(n$value, m$unit)), showarrow = FALSE,
                         font = list(color = k$text, size = 12)))
    }
    p <- plot_ly(
      d, x = ~x, y = ~factor(category, levels = category), type = "bar", orientation = "h",
      marker = list(color = ifelse(d$category %in% sel, k$hi, k$bar),
                    opacity = ifelse(is.na(d$flag), 1, 0.45)),
      error_x = err,
      hovertext = hover, hoverinfo = "text", customdata = ~category, source = "rank"
    ) |>
      layout(
        xaxis = list(title = list(text = unit_label(m$unit), font = list(size = 12)), color = k$muted,
                     gridcolor = k$grid, zeroline = FALSE, fixedrange = TRUE),
        yaxis = list(title = "", color = k$text, tickfont = list(size = 11), fixedrange = TRUE),
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
        margin = list(l = 110, r = 16, t = 28, b = 40), bargap = 0.3,
        font = list(family = FONT_STACK),
        hoverlabel = list(font = list(family = FONT_STACK)),
        shapes = shapes, annotations = notes
      ) |>
      config(displayModeBar = FALSE)
    event_register(p, "plotly_click")
  }) |>
    bindCache("rank_plot", input$ind, selected_county() %||% "", input$dark_mode)

  # Listen only on the explorer tab: plotly warns if this runs before the chart is first drawn
  rank_click <- reactive({
    req(identical(input$nav, "County explorer"))
    suppressWarnings(event_data("plotly_click", source = "rank"))
  })
  observeEvent(rank_click(), set_county(rank_click()$customdata[[1]]))

  # ---- County profile ----------------------------------------------------------------------------
  step_county <- function(by) {
    i <- match(input$profile_county, COUNTY_NAMES)
    updateSelectizeInput(session, "profile_county",
                         selected = COUNTY_NAMES[(i - 1L + by) %% length(COUNTY_NAMES) + 1L])
  }
  observeEvent(input$cty_prev, step_county(-1L))
  observeEvent(input$cty_next, step_county(1L))

  profile_rows <- reactive({
    req(input$profile_county %in% COUNTY_NAMES)
    county_ranked |> filter(category == input$profile_county) |>
      left_join(select(indicators, key, universe), by = "key")
  })

  output$profile_header <- renderUI({
    d <- profile_rows()
    nw <- d |> filter(key == "3.1C :: Share of all women")
    div(class = "profile-band",
        div(class = "county-code", sprintf("County %03d of 47", match(input$profile_county, COUNTY_NAMES))),
        h2(input$profile_county),
        p(class = "text-body-secondary mb-0",
          sprintf("%s county-level indicators from %s report tables.",
                  format(sum(!is.na(d$value)), big.mark = ","), n_distinct(d$table_id)),
          if (nrow(nw)) sprintf(" %s of Kenya's women age 15–49 live here.", fmt_value(nw$value, "percent"))))
  })

  output$profile_tiles <- renderUI({
    d <- profile_rows()
    tiles <- lapply(PROFILE_TILES, function(k) {
      r <- d[d$key == k, ]
      lab <- key_indicators$label[match(k, key_indicators$key)]
      if (!nrow(r)) return(NULL)
      value_box(
        title = lab,
        value = fmt_value(r$value, r$unit),
        p(class = "small mb-0",
          sprintf("Kenya %s · rank %s", fmt_value(r$national, r$unit),
                  if (is.na(r$rank)) "–" else paste(r$rank, "of", r$n_ranked)))
      )
    })
    do.call(layout_column_wrap, c(list(width = "200px", class = "mb-3"), tiles))
  })

  output$profile_plot <- renderPlotly({
    k <- ink()
    d <- key_indicators |>
      filter(county_level, unit == "percent") |>
      select(key, label) |>
      inner_join(profile_rows() |> select(key, value, national, flag), by = "key") |>
      mutate(label = factor(label, levels = rev(label)),
             hover_c = paste0("<b>", input$profile_county, "</b>: ", fmt_value(value, "percent"),
                              ifelse(is.na(flag), "", paste0("<br><i>", flag_text(flag), "</i>"))),
             hover_k = paste0("<b>Kenya</b>: ", fmt_value(national, "percent")))
    plot_ly(d) |>
      add_segments(x = ~national, xend = ~value, y = ~label, yend = ~label,
                   line = list(color = k$grid, width = 4), hoverinfo = "none", showlegend = FALSE) |>
      add_markers(x = ~national, y = ~label, name = "Kenya", text = ~hover_k, hoverinfo = "text",
                  marker = list(color = k$muted, size = 10)) |>
      add_markers(x = ~value, y = ~label, name = input$profile_county, text = ~hover_c, hoverinfo = "text",
                  marker = list(color = k$bar, size = 13, line = list(color = "#ffffff", width = 1.5),
                                opacity = ifelse(is.na(d$flag), 1, 0.5))) |>
      layout(
        xaxis = list(title = "Percent", range = c(0, 100), color = k$muted, gridcolor = k$grid,
                     zeroline = FALSE, fixedrange = TRUE),
        yaxis = list(title = "", color = k$text, fixedrange = TRUE),
        legend = list(orientation = "h", x = 0, y = 1.08, font = list(color = k$text)),
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
        margin = list(l = 10, r = 16, t = 30, b = 40),
        font = list(family = FONT_STACK)
      ) |>
      config(displayModeBar = FALSE)
  }) |>
    bindCache("profile_plot", input$profile_county, input$dark_mode)

  profile_table_data <- reactive({
    d <- profile_rows()
    if (input$profile_topic != "All topics") d <- filter(d, topic == input$profile_topic)
    arrange(d, match(table_id, catalog$table_id))
  })

  output$profile_table <- renderDT({
    d <- profile_table_data() |>
      transmute(Topic = topic, Table = table_id, Indicator = indicator,
                County = fmt_value(value, unit), Kenya = fmt_value(national, unit),
                `95% CI` = fmt_ci(lower, upper, unit),
                `vs Kenya` = coalesce(vs_kenya, ""),
                Rank = ifelse(is.na(rank), "–", paste0(rank, " of ", n_ranked)),
                Note = flag_text(flag))
    datatable(d, rownames = FALSE, selection = "single",
              options = list(pageLength = 15, dom = "ftip", scrollX = TRUE,
                             columnDefs = list(list(className = "dt-right", targets = c(3:5, 7)))))
  })

  observeEvent(input$profile_table_rows_selected, {
    k <- profile_table_data()$key[input$profile_table_rows_selected[1]]
    selectRows(dataTableProxy("profile_table"), NULL)
    go_indicator(k, input$profile_county)
  })

  # ---- Tables ----------------------------------------------------------------------------------------
  catalog_view <- reactive({
    if (identical(input$tables_topic, "All topics")) catalog else catalog[catalog$topic == input$tables_topic, ]
  })

  # ---- Trends --------------------------------------------------------------------------------------------
  observeEvent(input$tr_topic, {
    ch  <- trend_choices(input$tr_topic)
    sel <- pending_tr()
    if (is.null(sel) || !sel %in% ch) sel <- ch[[1]]
    updateSelectInput(session, "tr_ind", choices = ch, selected = sel)
    pending_tr(NULL)
  }, ignoreInit = TRUE)

  tr_meta   <- reactive({ req(input$tr_ind %in% TREND_IND$indicator_id)
                          TREND_IND[TREND_IND$indicator_id == input$tr_ind, ] })
  tr_data   <- reactive(trends |> filter(indicator_id == tr_meta()$indicator_id))
  tr_nat    <- reactive(tr_data() |> filter(level == "national") |> arrange(year))
  tr_cty    <- reactive(tr_data() |> filter(level == "county"))
  tr_cyears <- reactive(YEAR_ORDER$year_label[YEAR_ORDER$year_label %in% tr_cty()$year_label])

  # Map view ("y:<year>" or "c:<from>|<to>"), checked against this indicator's county years
  # (the radio input can still hold the previous indicator's choice for a moment)
  tr_view <- reactive({
    v <- input$tr_view %||% ""; yrs <- tr_cyears()
    yrs_in <- strsplit(sub("^[yc]:", "", v), "|", fixed = TRUE)[[1]]
    if (grepl("^[yc]:", v) && length(yrs_in) && all(yrs_in %in% yrs)) v
    else if (length(yrs)) paste0("y:", yrs[length(yrs)]) else ""
  })

  # The two surveys being compared: from the map selector, else first and last county years
  tr_pair <- reactive({
    v <- tr_view()
    yrs <- tr_cyears()
    if (startsWith(v, "c:")) strsplit(sub("^c:", "", v), "|", fixed = TRUE)[[1]]
    else if (length(yrs) >= 2) c(yrs[1], yrs[length(yrs)])
    else NULL
  })

  output$tr_title <- renderUI({
    m <- tr_meta(); n <- tr_nat()
    div(div(class = "crumbs", m$topic, span(class = "sep", "›"),
            sprintf("Kenya, %s to %s", n$year_label[1], n$year_label[nrow(n)])),
        div(m$label))
  })

  output$tr_info <- renderUI({
    m <- tr_meta(); n <- tr_nat()
    first <- n[1, ]; last <- n[nrow(n), ]
    d <- last$value - first$value
    tagList(
      div(class = "ind-national",
          span(class = "small text-body-secondary", paste0("Kenya, ", last$year_label)),
          strong(fmt_value(last$value, m$unit))),
      if (nrow(n) > 1) p(class = "small mb-1",
                         sprintf("%s from %s in %s (%s).", if (d >= 0) "Up" else "Down",
                                 fmt_value(first$value, m$unit), first$year_label, fmt_change(d, m$unit))),
      p(class = "universe mb-1",
        if (m$better == "higher") "Higher is better." else "Lower is better.",
        if (!is.na(m$note)) paste0(" ", m$note, ".")),
      if (m$indicator_id %in% EQ_IND$indicator_id)
        div(class = "mb-2", actionLink("tr_to_equity", tagList(bs_icon("people"), " See gaps by wealth, education and residence"),
                                       class = "small"))
    )
  })
  observeEvent(input$tr_to_equity, go_equity(tr_meta()$indicator_id))

  output$tr_line <- renderPlotly({
    m <- tr_meta(); k <- ink(); n <- tr_nat()
    sel <- input$tr_counties
    cd  <- tr_cty() |> filter(area %in% sel)
    yrs <- YEAR_ORDER |> filter(year_label %in% tr_data()$year_label)
    p <- plot_ly() |>
      add_trace(data = n, x = ~year, y = ~value, type = "scatter", mode = "lines+markers", name = "Kenya",
                line = list(color = k$text, width = 3), marker = list(color = k$text, size = 9),
                text = ~paste0("<b>Kenya, ", year_label, "</b><br>", fmt_value(value, m$unit)),
                hoverinfo = "text")
    ends <- n |> slice_tail(n = 1) |> mutate(lab = "Kenya")
    for (i in seq_along(sel)) {
      d <- cd |> filter(area == sel[i]) |> arrange(year)
      if (!nrow(d)) next
      p <- p |> add_trace(data = d, x = ~year, y = ~value, type = "scatter", mode = "lines+markers",
                          name = sel[i], line = list(color = k$cmp[i], width = 2.5),
                          marker = list(color = k$cmp[i], size = 8),
                          text = ~paste0("<b>", area, ", ", year_label, "</b><br>", fmt_value(value, m$unit)),
                          hoverinfo = "text")
      ends <- bind_rows(ends, d |> slice_tail(n = 1) |> mutate(lab = sel[i]))
    }
    notes <- lapply(seq_len(nrow(ends)), function(j)
      list(x = ends$year[j], y = ends$value[j], text = paste0("  ", ends$lab[j]), xanchor = "left",
           showarrow = FALSE, font = list(color = k$text, size = 12)))
    p |>
      layout(
        xaxis = list(title = "", tickmode = "array", tickvals = yrs$year, ticktext = yrs$year_label,
                     range = c(min(yrs$year) - 1, max(yrs$year) + 4), color = k$muted,
                     gridcolor = k$grid, zeroline = FALSE, fixedrange = TRUE),
        yaxis = list(title = list(text = unit_label(m$unit), font = list(size = 12)), rangemode = "tozero",
                     color = k$muted, gridcolor = k$grid, zeroline = FALSE, fixedrange = TRUE),
        legend = list(orientation = "h", x = 0, y = 1.12, font = list(color = k$text)),
        annotations = notes,
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
        margin = list(l = 50, r = 10, t = 30, b = 30), font = list(family = FONT_STACK),
        hoverlabel = list(font = list(family = FONT_STACK))
      ) |>
      config(displayModeBar = FALSE)
  }) |>
    bindCache("tr_line", input$tr_ind, paste(input$tr_counties, collapse = "|"), input$dark_mode)

  output$tr_county_section <- renderUI({
    yrs <- tr_cyears()
    if (!length(yrs)) {
      return(card(card_body(p(class = "mb-0 text-body-secondary", bs_icon("info-circle"),
        " The surveys report this indicator for Kenya as a whole only, so there is no county map."))))
    }
    views <- setNames(paste0("y:", yrs), yrs)
    if (length(yrs) >= 2) {
      pairs <- list(c(yrs[1], yrs[length(yrs)]))
      if (length(yrs) == 3) pairs <- c(pairs, list(yrs[2:3]))
      views <- c(views, setNames(vapply(pairs, function(p) paste0("c:", p[1], "|", p[2]), ""),
                                 vapply(pairs, function(p) paste0("Change ", p[1], " → ", p[2]), "")))
    }
    layout_columns(
      col_widths = c(6, 6),
      card(
        full_screen = TRUE,
        card_header(div(class = "d-flex flex-wrap gap-2 align-items-center justify-content-between",
                        span(bs_icon("calendar3"), " Map a survey year, or compare two:"),
                        radioButtons("tr_view", NULL, choices = views, inline = TRUE,
                                     selected = paste0("y:", yrs[length(yrs)])))),
        card_body(padding = 0, leafletOutput("tr_map", height = "540px")),
        card_footer(span(class = "source-note",
                         "Click a county to add it to the comparison. Change shades are relative to the largest change on the map."))
      ),
      if (length(yrs) >= 2) {
        card(
          full_screen = TRUE,
          card_header(uiOutput("tr_change_title")),
          card_body(plotlyOutput("tr_change", height = "560px")),
          card_footer(span(class = "source-note",
                           "Hollow dot: earlier survey. Filled dot: later survey, blue if better, maroon if worse. ",
                           "Best improvement at the top."))
        )
      } else {
        card(card_body(p(class = "text-body-secondary mb-0", bs_icon("info-circle"),
          sprintf(" County values exist for %s only, so change by county cannot be shown. The national trend is above.", yrs))))
      }
    )
  })

  draw_compare <- function(map, sel) {
    for (i in 1:4) map <- removeShape(map, all_piece_ids(paste0("cmp_", i)))
    for (i in seq_along(sel)) {
      j <- match(sel[i], COUNTY_NAMES)
      map <- addPolygons(map, lng = counties$lng[[j]], lat = counties$lat[[j]], layerId = piece_ids(paste0("cmp_", i), j),
                         fill = FALSE, color = ink()$cmp[i], weight = 4, opacity = 1,
                         options = pathOptions(interactive = FALSE, noClip = TRUE))
    }
    map
  }

  output$tr_map <- renderLeaflet({
    v <- tr_view()
    req(nzchar(v))
    m <- tr_meta(); d <- tr_cty()
    if (startsWith(v, "y:")) {
      yr  <- sub("^y:", "", v)
      dd  <- d[d$year_label == yr, ]
      val <- dd$value[match(COUNTY_NAMES, dd$area)]
      pal <- colorNumeric(SEQ_RAMP, domain = range(val, na.rm = TRUE), na.color = NA_FILL)
      fill <- pal(val)
      lab <- sprintf("<strong>%s, %s</strong><br>%s", COUNTY_NAMES, yr, fmt_value(val, m$unit))
      add_legend <- function(map) addLegend(map, "bottomleft", pal = pal, values = val, opacity = 0.95,
                                            title = paste(unit_label(m$unit), yr),
                                            labFormat = labelFormat(suffix = if (m$unit == "percent") "%" else ""))
    } else {
      pr <- strsplit(sub("^c:", "", v), "|", fixed = TRUE)[[1]]
      a  <- d[d$year_label == pr[1], ]; b <- d[d$year_label == pr[2], ]
      va <- a$value[match(COUNTY_NAMES, a$area)]; vb <- b$value[match(COUNTY_NAMES, b$area)]
      ch <- vb - va
      imp <- if (m$better == "higher") ch else -ch
      t <- suppressWarnings(max(abs(imp), na.rm = TRUE)); if (!is.finite(t) || t == 0) t <- 1
      cols <- c(MAROON, "#d39a8f", "#e6e1de", "#8fcbe0", "#1f7f9e")   # worse ... better, grey midpoint
      bin  <- cut(imp, c(-Inf, -t / 2, -t / 6, t / 6, t / 2, Inf), labels = FALSE)
      fill <- ifelse(is.na(bin), NA_FILL, cols[bin])
      lab <- sprintf("<strong>%s</strong><br>%s: %s<br>%s: %s<br>Change: %s", COUNTY_NAMES,
                     pr[1], fmt_value(va, m$unit), pr[2], fmt_value(vb, m$unit),
                     ifelse(is.na(ch), "–", fmt_change(ch, m$unit)))
      add_legend <- function(map) addLegend(map, "bottomleft", colors = rev(cols), opacity = 0.95,
                                            labels = c("Much better", "Better", "About the same", "Worse", "Much worse"),
                                            title = paste0("Change, ", pr[1], " to ", pr[2]))
    }
    map <- base_map()
    for (i in seq_along(COUNTY_NAMES)) {
      map <- addPolygons(map, lng = counties$lng[[i]], lat = counties$lat[[i]], layerId = piece_ids(COUNTY_NAMES[i], i),
                         fillColor = fill[i], fillOpacity = 0.95, color = "#ffffff", weight = 1, opacity = 1,
                         label = lapply(rep(lab[i], COUNTY_PIECES[i]), HTML), options = pathOptions(noClip = TRUE),
                         highlightOptions = highlightOptions(weight = 2.5, color = "#2b2222", bringToFront = TRUE))
    }
    map |> add_legend() |> draw_compare(isolate(input$tr_counties))
  })

  observeEvent(input$tr_counties, {
    leafletProxy("tr_map") |> draw_compare(input$tr_counties)
    zoom_to("tr_map", input$tr_counties)
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  observeEvent(input$tr_map_shape_click, {
    id  <- county_of(input$tr_map_shape_click$id)
    req(id %in% COUNTY_NAMES)
    cur <- input$tr_counties
    new <- if (id %in% cur) setdiff(cur, id) else tail(c(cur, id), 4)
    updateSelectizeInput(session, "tr_counties", selected = new)
  })

  output$tr_change_title <- renderUI({
    pr <- tr_pair(); req(length(pr) == 2)
    m <- tr_meta(); n <- tr_nat()
    a <- n$value[n$year_label == pr[1]]; b <- n$value[n$year_label == pr[2]]
    div(if (length(a) && length(b))
          div(class = "crumbs", sprintf("Kenya: %s → %s (%s)", fmt_value(a, m$unit), fmt_value(b, m$unit),
                                        fmt_change(b - a, m$unit))),
        div(sprintf("Change by county, %s to %s", pr[1], pr[2])))
  })

  output$tr_change <- renderPlotly({
    pr <- tr_pair(); req(length(pr) == 2)
    m <- tr_meta(); k <- ink(); sel <- input$tr_counties
    d <- tr_cty() |> filter(year_label %in% pr) |> select(area, year_label, value) |>
      pivot_wider(names_from = year_label, values_from = value)
    d <- tibble(area = d$area, a = d[[pr[1]]], b = d[[pr[2]]]) |>
      filter(!is.na(a), !is.na(b)) |>
      mutate(ch = b - a, imp = if (m$better == "higher") ch else -ch) |>
      arrange(imp)
    col   <- ifelse(d$imp > 0, k$up, ifelse(d$imp < 0, k$down, k$muted))
    ticks <- ifelse(d$area %in% sel, paste0("<b>", d$area, "</b>"), d$area)
    hover <- sprintf("<b>%s</b><br>%s: %s<br>%s: %s<br>Change: %s", d$area, pr[1], fmt_value(d$a, m$unit),
                     pr[2], fmt_value(d$b, m$unit), fmt_change(d$ch, m$unit))
    plot_ly(d) |>
      add_segments(x = ~a, xend = ~b, y = ~area, yend = ~area, line = list(color = k$grid, width = 3),
                   hoverinfo = "none", showlegend = FALSE) |>
      add_markers(x = ~a, y = ~area, text = hover, hoverinfo = "text", showlegend = FALSE,
                  marker = list(color = "rgba(0,0,0,0)", size = 8, line = list(color = k$muted, width = 1.5))) |>
      add_markers(x = ~b, y = ~area, text = hover, hoverinfo = "text", showlegend = FALSE,
                  marker = list(color = col, size = 9)) |>
      layout(
        xaxis = list(title = list(text = unit_label(m$unit), font = list(size = 12)), color = k$muted,
                     gridcolor = k$grid, zeroline = FALSE, fixedrange = TRUE),
        yaxis = list(title = "", type = "category", categoryorder = "array", categoryarray = d$area,
                     tickmode = "array", tickvals = d$area, ticktext = ticks, color = k$text,
                     tickfont = list(size = 10), fixedrange = TRUE),
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
        margin = list(l = 110, r = 16, t = 10, b = 40), font = list(family = FONT_STACK),
        hoverlabel = list(font = list(family = FONT_STACK))
      ) |>
      config(displayModeBar = FALSE)
  }) |>
    bindCache("tr_change", input$tr_ind, paste(tr_pair(), collapse = "|"), paste(input$tr_counties, collapse = "|"),
              input$dark_mode)

  output$tr_table <- renderDT({
    m <- tr_meta()
    w <- tr_data() |>
      filter(level %in% c("national", "county")) |>
      mutate(v = fmt_value(value, m$unit)) |>
      select(area, year_label, v) |>
      pivot_wider(names_from = year_label, values_from = v)
    w <- w[order(match(w$area, c("Kenya", COUNTY_NAMES))),
           c("area", intersect(YEAR_ORDER$year_label, names(w)))]
    names(w)[1] <- "Area"
    datatable(w, rownames = FALSE, selection = "none",
              options = list(pageLength = 12, dom = "ftip", scrollX = TRUE,
                             columnDefs = list(list(className = "dt-right", targets = seq_len(ncol(w) - 1)))))
  })

  output$tr_download <- downloadHandler(
    filename = function() paste0("kenya_dhs_trend_", tr_meta()$indicator_id, ".csv"),
    content  = function(file) {
      write.csv(tr_data() |> select(indicator_id, label, unit, survey_id, year_label, level, area,
                                    value, n_unweighted, source),
                file, row.names = FALSE, na = "")
    }
  )

  # County profile: how the county has changed (small multiples)
  lapply(seq_along(PROFILE_TRENDS), function(i) {
    output[[paste0("pt_", i)]] <- renderPlotly({
      req(input$profile_county %in% COUNTY_NAMES)
      id <- PROFILE_TRENDS[i]; k <- ink()
      m  <- TREND_IND[TREND_IND$indicator_id == id, ]
      d  <- trends |> filter(indicator_id == id, year >= 2014,
                             level == "national" | (level == "county" & area == input$profile_county))
      kn <- d |> filter(level == "national") |> arrange(year)
      cd <- d |> filter(level == "county") |> arrange(year)
      yrs <- YEAR_ORDER |> filter(year >= 2014)
      plot_ly() |>
        add_trace(data = kn, x = ~year, y = ~value, type = "scatter", mode = "lines+markers",
                  line = list(color = k$muted, width = 2), marker = list(color = k$muted, size = 6),
                  text = ~paste0("Kenya, ", year_label, ": ", fmt_value(value, m$unit)), hoverinfo = "text") |>
        add_trace(data = cd, x = ~year, y = ~value, type = "scatter", mode = "lines+markers",
                  line = list(color = k$bar, width = 2.5), marker = list(color = k$bar, size = 7),
                  text = ~paste0(area, ", ", year_label, ": ", fmt_value(value, m$unit)), hoverinfo = "text") |>
        layout(
          showlegend = FALSE,
          xaxis = list(title = "", tickmode = "array", tickvals = yrs$year, ticktext = yrs$year_label,
                       range = c(2012.5, 2027),
                       color = k$muted, gridcolor = k$grid, zeroline = FALSE, fixedrange = TRUE,
                       tickfont = list(size = 10)),
          yaxis = list(title = "", rangemode = "tozero", color = k$muted, gridcolor = k$grid, zeroline = FALSE,
                       fixedrange = TRUE, tickfont = list(size = 10),
                       ticksuffix = if (m$unit == "percent") "%" else ""),
          margin = list(l = 40, r = 8, t = 6, b = 24),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)", font = list(family = FONT_STACK)
        ) |>
        config(displayModeBar = FALSE)
    }) |>
      # The indicator must be in the key: these 8 outputs share code, so they share cache entries
      bindCache("profile_trend", PROFILE_TRENDS[i], input$profile_county, input$dark_mode)
  })


  # ---- Equity ------------------------------------------------------------------------------------------
  observeEvent(input$eq_topic, {
    ch  <- eq_choices(input$eq_topic)
    sel <- pending_eq()
    if (is.null(sel) || !sel %in% ch) sel <- ch[[1]]
    updateSelectInput(session, "eq_ind", choices = ch, selected = sel)
    pending_eq(NULL)
  }, ignoreInit = TRUE)

  eq_meta  <- reactive({ req(input$eq_ind %in% EQ_IND$indicator_id)
                         EQ_IND[EQ_IND$indicator_id == input$eq_ind, ] })
  eq_avail <- reactive(EQ_DIMS[EQ_DIMS %in% equity$dimension[equity$indicator_id == eq_meta()$indicator_id]])
  # Offer only the comparisons this indicator has (water, for example, has no education breakdown)
  observeEvent(eq_avail(), {
    av <- eq_avail()
    updateRadioButtons(session, "eq_dim", choices = av,
                       selected = if (isTRUE(input$eq_dim %in% av)) input$eq_dim else av[[1]])
  })
  eq_dim   <- reactive({ av <- eq_avail(); if (isTRUE(input$eq_dim %in% av)) input$eq_dim else unname(av[[1]]) })
  eq_data  <- reactive(equity |> filter(indicator_id == eq_meta()$indicator_id, dimension == eq_dim()))
  eq_years <- reactive(YEAR_ORDER$year_label[YEAR_ORDER$year_label %in% eq_data()$year_label])
  observeEvent(eq_years(), {
    y <- eq_years()
    updateSelectInput(session, "eq_year", choices = rev(y),
                      selected = if (isTRUE(input$eq_year %in% y)) input$eq_year else y[length(y)])
  })
  eq_year  <- reactive({ y <- eq_years(); if (isTRUE(input$eq_year %in% y)) input$eq_year else y[length(y)] })
  eq_nat   <- reactive(trends |> filter(indicator_id == eq_meta()$indicator_id, level == "national"))
  eq_ngroups <- reactive(c(Wealth = 5, Education = 4, Residence = 2)[[eq_dim()]])

  # The gap: most advantaged group minus least advantaged, in a given survey
  eq_gap <- function(d) {
    d <- d[order(d$group_order), ]
    if (nrow(d) < 2) return(NULL)
    list(lo = d[1, ], hi = d[nrow(d), ], gap = d$value[nrow(d)] - d$value[1])
  }

  output$eq_info <- renderUI({
    m <- eq_meta(); d <- eq_data(); y <- eq_year(); dim <- eq_dim()
    g <- eq_gap(d[d$year_label == y, ]); req(g)
    first <- eq_years()[1]
    g0 <- if (first != y) eq_gap(d[d$year_label == first, ])
    tagList(
      div(class = "ind-national",
          span(class = "small text-body-secondary",
               sprintf("Gap in %s (%s minus %s)", y, tolower(eq_group_label(dim, g$hi$group)),
                       tolower(eq_group_label(dim, g$lo$group)))),
          strong(fmt_change(g$gap, m$unit))),
      p(class = "small mb-1", sprintf("%s: %s. %s: %s.", eq_group_label(dim, g$hi$group), fmt_value(g$hi$value, m$unit),
                                      eq_group_label(dim, g$lo$group), fmt_value(g$lo$value, m$unit))),
      if (!is.null(g0)) p(class = "small mb-1", sprintf("In %s the gap was %s.", first, fmt_change(g0$gap, m$unit))),
      p(class = "universe mb-1", if (m$better == "higher") "Higher is better." else "Lower is better.",
        if (dim == "Education" && any(eq_years() %in% c("1989", "1993"))) " Before 1998, Secondary includes higher education.")
    )
  })

  output$eq_bar_title <- renderUI({
    div(div(class = "crumbs", eq_meta()$label), div(sprintf("By %s, %s", EQ_DIM_TEXT[[eq_dim()]], eq_year())))
  })
  output$eq_line_title <- renderUI({
    div(div(class = "crumbs", eq_meta()$label),
        div(sprintf("By %s, %s to %s", EQ_DIM_TEXT[[eq_dim()]], eq_years()[1], eq_years()[length(eq_years())])))
  })

  # Both Equity charts are built only while the tab is open: in the browser-only build a chart
  # whose value arrived before the tab was shown was sometimes never drawn
  output$eq_bar <- renderPlotly({
    req(identical(input$nav, "Equity"))
    m <- eq_meta(); k <- ink(); dim <- eq_dim(); y <- eq_year()
    d <- eq_data() |> filter(year_label == y) |> arrange(group_order)
    req(nrow(d))
    cols <- group_colours(eq_ngroups(), identical(input$dark_mode, "dark"))[d$group_order]
    d$lab <- vapply(d$group, function(g) eq_group_label(dim, g), "")
    nv <- eq_nat()$value[eq_nat()$year_label == y]
    hover <- sprintf("<b>%s</b><br>%s<br>n = %s", d$lab, fmt_value(d$value, m$unit), format(d$n_unweighted, big.mark = ","))
    plot_ly(d, x = ~value, y = ~lab, type = "bar", orientation = "h", marker = list(color = cols),
            text = fmt_value(d$value, m$unit), textposition = "outside", textfont = list(color = k$text, size = 12),
            cliponaxis = FALSE, hovertext = hover, hoverinfo = "text") |>
      layout(
        xaxis = list(title = list(text = unit_label(m$unit), font = list(size = 12)), color = k$muted,
                     gridcolor = k$grid, zeroline = FALSE, fixedrange = TRUE,
                     range = c(0, max(c(d$value, nv), na.rm = TRUE) * 1.18)),
        yaxis = list(title = "", type = "category", categoryorder = "array", categoryarray = rev(d$lab),
                     color = k$text, fixedrange = TRUE),
        shapes = if (length(nv)) list(list(type = "line", x0 = nv, x1 = nv, yref = "paper", y0 = 0, y1 = 1,
                                           line = list(color = k$text, dash = "dot", width = 1.5))),
        annotations = if (length(nv)) list(list(x = nv, y = 1, yref = "paper", yanchor = "bottom", xanchor = "left",
                                                text = paste("Kenya", fmt_value(nv, m$unit)), showarrow = FALSE,
                                                font = list(color = k$text, size = 12))),
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)", bargap = 0.35,
        margin = list(l = 110, r = 20, t = 28, b = 40), font = list(family = FONT_STACK),
        hoverlabel = list(font = list(family = FONT_STACK))
      ) |>
      config(displayModeBar = FALSE)
  }) |>
    bindCache("eq_bar", input$eq_ind, eq_dim(), eq_year(), input$dark_mode)

  output$eq_lines <- renderPlotly({
    req(identical(input$nav, "Equity"))
    m <- eq_meta(); k <- ink(); dim <- eq_dim()
    d <- eq_data() |> arrange(group_order, year)
    yrs <- YEAR_ORDER |> filter(year_label %in% d$year_label)
    cols <- group_colours(eq_ngroups(), identical(input$dark_mode, "dark"))
    n <- eq_nat() |> filter(year_label %in% yrs$year_label) |> arrange(year)
    p <- plot_ly() |>
      add_trace(data = n, x = ~year, y = ~value, type = "scatter", mode = "lines", name = "Kenya",
                line = list(color = k$muted, width = 2, dash = "dot"),
                text = ~paste0("Kenya, ", year_label, ": ", fmt_value(value, m$unit)), hoverinfo = "text")
    ends <- list()
    for (o in sort(unique(d$group_order))) {
      g <- d[d$group_order == o, ]
      lab <- eq_group_label(dim, g$group[1])
      p <- p |> add_trace(data = g, x = ~year, y = ~value, type = "scatter", mode = "lines+markers", name = lab,
                          line = list(color = cols[o], width = 2.5), marker = list(color = cols[o], size = 7),
                          text = paste0(lab, ", ", g$year_label, ": ", fmt_value(g$value, m$unit)), hoverinfo = "text")
      # Label only the least and most advantaged groups at the line ends; the legend names the rest
      if (o %in% range(d$group_order)) {
        last <- g[nrow(g), ]
        ends[[length(ends) + 1]] <- list(x = last$year, y = last$value, text = paste0("  ", lab), xanchor = "left",
                                         showarrow = FALSE, font = list(color = k$text, size = 11))
      }
    }
    p |>
      layout(
        xaxis = list(title = "", tickmode = "array", tickvals = yrs$year, ticktext = yrs$year_label,
                     range = c(min(yrs$year) - 1, max(yrs$year) + 6), color = k$muted, gridcolor = k$grid,
                     zeroline = FALSE, fixedrange = TRUE),
        yaxis = list(title = list(text = unit_label(m$unit), font = list(size = 12)), rangemode = "tozero",
                     color = k$muted, gridcolor = k$grid, zeroline = FALSE, fixedrange = TRUE),
        legend = list(orientation = "h", x = 0, y = 1.14, font = list(color = k$text, size = 11)),
        annotations = ends,
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
        margin = list(l = 50, r = 10, t = 36, b = 30), font = list(family = FONT_STACK),
        hoverlabel = list(font = list(family = FONT_STACK))
      ) |>
      config(displayModeBar = FALSE)
  }) |>
    bindCache("eq_lines", input$eq_ind, eq_dim(), input$dark_mode)

  output$eq_table <- renderDT({
    m <- eq_meta(); dim <- eq_dim()
    d <- eq_data() |> arrange(group_order)
    w <- d |> mutate(Group = vapply(group, function(g) eq_group_label(dim, g), ""),
                     v = fmt_value(value, m$unit)) |>
      select(group_order, Group, year_label, v) |>
      pivot_wider(names_from = year_label, values_from = v) |>
      arrange(group_order) |> select(-group_order)
    w <- w[, c("Group", intersect(YEAR_ORDER$year_label, names(w)))]
    datatable(w, rownames = FALSE, selection = "none",
              options = list(dom = "t", ordering = FALSE, scrollX = TRUE,
                             columnDefs = list(list(className = "dt-right", targets = seq_len(ncol(w) - 1)))))
  })

  output$eq_download <- downloadHandler(
    filename = function() paste0("kenya_dhs_equity_", eq_meta()$indicator_id, "_", eq_dim(), ".csv"),
    content  = function(file) {
      write.csv(eq_data() |> transmute(indicator_id, label = eq_meta()$label, survey_id, year_label,
                                       dimension, group, value, n_unweighted),
                file, row.names = FALSE, na = "")
    }
  )

  # ---- Compare ------------------------------------------------------------------------------------------
  observeEvent(input$cmp_topic, {
    ch  <- compare_tables(input$cmp_topic)
    sel <- pending_cmp_table() %||% ""
    if (!sel %in% ch) sel <- ""
    updateSelectInput(session, "cmp_table", choices = ch, selected = sel)
    pending_cmp_table(NULL)
  }, ignoreInit = TRUE)

  cmp_sel  <- reactive(intersect(input$cmp_counties, COUNTY_NAMES))
  cmp_keys <- reactive({
    tab <- input$cmp_table %||% ""
    # The table list can still belong to the previous topic for a moment
    if (!identical(input$cmp_topic, HEADLINE) && nzchar(tab) &&
        !tab %in% indicators$table_id[indicators$topic == input$cmp_topic]) tab <- ""
    compare_keys(input$cmp_topic, tab)
  })

  # One row per indicator and county, plus Kenya, in report (or spread) order
  cmp_data <- reactive({
    keys <- cmp_keys(); sel <- cmp_sel()
    d <- county_ranked |> filter(key %in% keys, category %in% sel) |>
      select(key, county = category, value, lower, upper, vs_kenya, flag, n, national)
    m <- indicators[match(keys, indicators$key), c("key", "table_id", "indicator", "unit")]
    m$label <- short_label(keys, headline = identical(input$cmp_topic, HEADLINE))
    m$national <- national$national[match(keys, national$key)]
    spread <- d |> group_by(key) |>
      summarise(spread = if (sum(!is.na(value)) >= 2) diff(range(value, na.rm = TRUE)) else NA_real_, .groups = "drop")
    m <- m |> left_join(spread, by = "key")
    if (identical(input$cmp_sort, "spread")) m <- m |> arrange(desc(spread)) else m <- m[match(keys, m$key), ]
    list(meta = m, values = d |> select(-national))
  })

  output$cmp_info <- renderUI({
    m <- cmp_data()$meta; n <- length(cmp_sel())
    tagList(
      if (n < 2) p(class = "small text-danger mb-1", bs_icon("exclamation-circle"), " Choose at least two counties."),
      p(class = "small mb-1", sprintf("%d indicators. %d percentages are in the chart; all are in the table below.",
                                      nrow(m), sum(m$unit == "percent")))
    )
  })

  output$cmp_cards <- renderUI({
    sel <- cmp_sel(); req(length(sel))
    k <- ink(); v <- cmp_data()$values
    women <- county_ranked |> filter(key == "3.1C :: Share of all women")
    div(class = "cmp-cards", lapply(seq_along(sel), function(i) {
      cv <- v[v$county == sel[i], ]
      w  <- women$value[women$category == sel[i]]
      with_ci <- sum(!is.na(cv$vs_kenya))
      div(class = "cmp-card", style = sprintf("--cmp-col:%s", k$cmp[i]),
          div(class = "name", sel[i]),
          div(class = "meta", sprintf("County %03d of 47", match(sel[i], COUNTY_NAMES)),
              if (length(w)) sprintf(" · %s of Kenya's women 15–49", fmt_value(w, "percent"))),
          div(class = "tally",
              if (with_ci) sprintf("Clearly above Kenya on %d and below on %d of the %d indicators here with confidence intervals.",
                                   sum(cv$vs_kenya %in% "Above Kenya"), sum(cv$vs_kenya %in% "Below Kenya"), with_ci)
              else "No confidence intervals for this selection."))
    }))
  })

  output$cmp_plot_title <- renderUI({
    tab <- input$cmp_table %||% ""
    div(div(class = "crumbs", input$cmp_topic,
            if (nzchar(tab)) tagList(span(class = "sep", "›"), paste("Table", tab))),
        div(tagList("Counties compared with Kenya",
                    span(class = "trend-key",
                         lapply(seq_along(cmp_sel()), function(i)
                           tagList(span(class = "sw", style = sprintf("background:%s;height:10px;width:10px;border-radius:50%%", ink()$cmp[i])),
                                   cmp_sel()[i])),
                         span(class = "sw", style = sprintf("background:%s;width:3px;height:12px", ink()$muted)), "Kenya"))))
  })

  cmp_rows <- reactive(cmp_data()$meta |> filter(unit == "percent"))

  output$cmp_plot_ui <- renderUI({
    n <- nrow(cmp_rows())
    if (!n) return(p(class = "text-body-secondary", bs_icon("info-circle"),
                     " This selection has no percentages to chart. The values are in the table below."))
    plotlyOutput("cmp_plot", height = paste0(max(260, 30 * n + 70), "px"))
  })

  output$cmp_plot <- renderPlotly({
    req(identical(input$nav, "Compare"))
    m <- cmp_rows(); req(nrow(m))
    k <- ink(); sel <- cmp_sel()
    v <- cmp_data()$values |> filter(key %in% m$key) |> left_join(select(m, key, label), by = "key")
    levs <- rev(m$label)
    rng <- v |> filter(!is.na(value)) |> group_by(label) |> summarise(lo = min(value, na.rm = TRUE), hi = max(value, na.rm = TRUE), .groups = "drop") |>
      filter(is.finite(lo))
    p <- plot_ly(source = "cmp") |>
      add_segments(data = rng, x = ~lo, xend = ~hi, y = ~label, yend = ~label,
                   line = list(color = k$grid, width = 8), hoverinfo = "none", showlegend = FALSE) |>
      add_markers(data = m, x = ~national, y = ~label, hoverinfo = "text", showlegend = FALSE,
                  text = ~paste0("<b>Kenya</b><br>", indicator, ": ", fmt_value(national, unit)),
                  marker = list(symbol = "line-ns", size = 16, line = list(color = k$muted, width = 3)))
    for (i in seq_along(sel)) {
      d <- v |> filter(county == sel[i], !is.na(value))
      if (!nrow(d)) next
      d$indicator <- m$indicator[match(d$key, m$key)]
      hover <- paste0("<b>", d$county, "</b><br>", d$indicator, ": ",
                      fmt_value(d$value, "percent"),
                      ifelse(is.na(d$lower), "", paste0("<br>95% CI: ", fmt_ci(d$lower, d$upper, "percent"))),
                      ifelse(is.na(d$vs_kenya), "", paste0("<br>", d$vs_kenya)),
                      ifelse(is.na(d$flag), "", paste0("<br><i>", flag_text(d$flag), "</i>")))
      p <- p |> add_markers(
        data = d, x = ~value, y = ~label, name = sel[i], text = hover, hoverinfo = "text", showlegend = FALSE,
        customdata = paste(d$key, d$county, sep = "||"),
        error_x = list(type = "data", symmetric = FALSE, color = k$cmp[i], thickness = 1.5, width = 0,
                       array = pmax(coalesce(d$upper - d$value, 0), 0),
                       arrayminus = pmax(coalesce(d$value - d$lower, 0), 0)),
        marker = list(color = k$cmp[i], size = 11, opacity = ifelse(is.na(d$flag), 1, 0.45),
                      line = list(color = "#ffffff", width = 1)))
    }
    p <- p |>
      layout(
        xaxis = list(title = list(text = "Percent", font = list(size = 12)), color = k$muted, gridcolor = k$grid,
                     zeroline = FALSE, fixedrange = TRUE, ticksuffix = "%", side = "top"),
        yaxis = list(title = "", type = "category", categoryorder = "array", categoryarray = levs,
                     color = k$text, tickfont = list(size = 11), fixedrange = TRUE, automargin = TRUE),
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
        margin = list(l = 10, r = 16, t = 40, b = 10), font = list(family = FONT_STACK),
        hoverlabel = list(font = list(family = FONT_STACK))
      ) |>
      config(displayModeBar = FALSE)
    event_register(p, "plotly_click")
  }) |>
    bindCache("cmp_plot", paste(cmp_sel(), collapse = "|"), paste(cmp_rows()$key, collapse = "|"), input$dark_mode)

  cmp_click <- reactive({
    req(identical(input$nav, "Compare"))
    suppressWarnings(event_data("plotly_click", source = "cmp"))
  })
  observeEvent(cmp_click(), {
    cd <- cmp_click()$customdata[[1]]
    req(length(cd), grepl("||", cd, fixed = TRUE))
    parts <- strsplit(cd, "||", fixed = TRUE)[[1]]
    go_indicator(parts[1], parts[2])
  })

  output$cmp_map <- renderLeaflet({
    sel <- cmp_sel(); k <- ink()
    fill <- ifelse(COUNTY_NAMES %in% sel, k$cmp[match(COUNTY_NAMES, sel)], SAND)
    map <- base_map()
    for (i in seq_along(COUNTY_NAMES)) {
      map <- addPolygons(map, lng = counties$lng[[i]], lat = counties$lat[[i]], layerId = piece_ids(COUNTY_NAMES[i], i),
                         fillColor = fill[i], fillOpacity = if (COUNTY_NAMES[i] %in% sel) 0.95 else 0.55,
                         color = "#ffffff", weight = 1, opacity = 1,
                         label = rep(COUNTY_NAMES[i], COUNTY_PIECES[i]), options = pathOptions(noClip = TRUE),
                         highlightOptions = highlightOptions(weight = 2.5, color = "#2b2222", bringToFront = TRUE))
    }
    map
  })

  observeEvent(input$cmp_map_shape_click, {
    id <- county_of(input$cmp_map_shape_click$id)
    req(id %in% COUNTY_NAMES)
    cur <- cmp_sel()
    updateSelectizeInput(session, "cmp_counties", selected = if (id %in% cur) setdiff(cur, id) else tail(c(cur, id), 4))
  })

  cmp_table_data <- reactive({
    x <- cmp_data(); m <- x$meta; v <- x$values; sel <- cmp_sel()
    cell <- function(val, unit, flag, vs) {
      s <- fmt_value(val, unit)
      s <- ifelse(flag %in% "25-49 cases" & !is.na(val), paste0("(", s, ")"), s)
      s <- ifelse(flag %in% "suppressed", "*", s)
      paste0(s, ifelse(vs %in% "Above Kenya", " ▲", ifelse(vs %in% "Below Kenya", " ▼", "")))
    }
    out <- tibble(key = m$key, Indicator = m$label, Table = m$table_id, Kenya = fmt_value(m$national, m$unit))
    for (cty in sel) {
      d <- v[v$county == cty, ][match(m$key, v$key[v$county == cty]), ]
      out[[cty]] <- cell(d$value, m$unit, d$flag, d$vs_kenya)
    }
    out$`Largest difference` <- ifelse(is.na(m$spread), "–",
                                       paste0(formatC(m$spread, format = "f", digits = 1), ifelse(m$unit == "percent", " pts", "")))
    out
  })

  output$cmp_table_out <- renderDT({
    d <- cmp_table_data() |> select(-key)
    datatable(d, rownames = FALSE, selection = "single",
              options = list(pageLength = 15, dom = "ftip", scrollX = TRUE, ordering = FALSE,
                             columnDefs = list(list(className = "dt-right", targets = 3:(ncol(d) - 1)))))
  })

  observeEvent(input$cmp_table_out_rows_selected, {
    k <- cmp_table_data()$key[input$cmp_table_out_rows_selected[1]]
    selectRows(dataTableProxy("cmp_table_out"), NULL)
    go_indicator(k, cmp_sel()[1])
  })

  output$cmp_download <- downloadHandler(
    filename = function() paste0("kmdhs_2025-26_compare_", paste(gsub("[^A-Za-z]", "", cmp_sel()), collapse = "_"), ".csv"),
    content  = function(file) {
      x <- cmp_data()
      d <- x$values |> left_join(select(x$meta, key, table_id, indicator, unit, national), by = "key") |>
        transmute(table_id, indicator, unit, county, value, ci_lower = lower, ci_upper = upper, vs_kenya, flag,
                  n_unweighted = n, kenya = national)
      write.csv(d, file, row.names = FALSE, na = "")
    }
  )

  observeEvent(input$cmp_to_trends, {
    updateSelectizeInput(session, "tr_counties", selected = head(cmp_sel(), 4))
    nav_select("nav", "Trends")
  })

  # ==== More views ========================================================================================
  seq_scale <- unname(Map(function(a, b) list(a, b), seq(0, 1, length.out = length(SEQ_RAMP)), SEQ_RAMP))
  div_scale <- list(list(0, "#1f7f9e"), list(0.5, "#f4efec"), list(1, MAROON))
  plain_layout <- function(p, ...) {
    p |> layout(paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)", font = list(family = FONT_STACK),
                hoverlabel = list(font = list(family = FONT_STACK)), ...) |> config(displayModeBar = FALSE)
  }
  # Heatmap with values printed in the cells; rows listed top to bottom
  heat_plot <- function(z, txt, hover, xlab, ylab, scale, zmin, zmax, k, shapes = list(), font_size = 10, xside = "top") {
    nr <- nrow(z)
    plot_ly(x = seq_len(ncol(z)), y = rev(seq_len(nr)), z = z, type = "heatmap", colorscale = scale, zmin = zmin, zmax = zmax,
            text = txt, hovertext = hover, hoverinfo = "text", texttemplate = "%{text}", showscale = FALSE,
            textfont = list(size = font_size), xgap = 1, ygap = 1) |>
      plain_layout(
        xaxis = list(tickmode = "array", tickvals = seq_len(ncol(z)), ticktext = xlab, side = xside, tickangle = if (xside == "top") -40 else 0,
                     color = k$text, tickfont = list(size = 10), fixedrange = TRUE, showgrid = FALSE, zeroline = FALSE),
        yaxis = list(tickmode = "array", tickvals = rev(seq_len(nr)), ticktext = ylab, color = k$text, tickfont = list(size = 10),
                     fixedrange = TRUE, showgrid = FALSE, zeroline = FALSE, automargin = TRUE),
        shapes = shapes, margin = list(l = 10, r = 10, t = 10, b = 10))
  }
  wrap_br <- function(x, w = 22) vapply(x, function(s) paste(strwrap(s, w), collapse = "<br>"), "")
  cat_map <- function(fill, labels, legend_cols, legend_labels, title) {
    map <- base_map()
    for (i in seq_along(COUNTY_NAMES)) {
      map <- addPolygons(map, lng = counties$lng[[i]], lat = counties$lat[[i]], layerId = piece_ids(COUNTY_NAMES[i], i),
                         fillColor = fill[i], fillOpacity = 0.9, color = "#ffffff", weight = 1, opacity = 1,
                         label = lapply(rep(labels[i], COUNTY_PIECES[i]), HTML), options = pathOptions(noClip = TRUE),
                         highlightOptions = highlightOptions(weight = 2.5, color = "#2b2222", bringToFront = TRUE))
    }
    if (is.null(legend_cols)) map else addLegend(map, "bottomleft", colors = legend_cols, labels = legend_labels, opacity = 0.9, title = title)
  }

  # ---- Care cascade ----------------------------------------------------------------------------------
  cc_drops <- local({
    m <- cascade_matrix
    d <- m[, -ncol(m), drop = FALSE] - m[, -1, drop = FALSE]          # fall from each step to the next
    idx <- apply(d, 1, function(r) if (all(is.na(r)) || max(r, na.rm = TRUE) <= 0) NA_integer_ else which.max(r))
    data.frame(county = COUNTY_NAMES, step = idx,
               size = vapply(seq_len(nrow(d)), function(i) if (is.na(idx[i])) 0 else d[i, idx[i]], 1))
  })
  CC_TRANS <- paste(CASCADE$step[-6], "→", CASCADE$step[-1])

  output$cc_title <- renderUI({
    div(div(class = "crumbs", "Maternal & newborn health › Tables 9.1C to 9.14C"),
        div(if (identical(input$cc_area, "Kenya")) "Kenya: care around birth, step by step"
            else sprintf("%s compared with Kenya, step by step", input$cc_area)))
  })

  output$cc_info <- renderUI({
    a <- input$cc_area; req(a %in% c("Kenya", COUNTY_NAMES))
    v <- cascade_values(a); d <- v[-6] - v[-1]; i <- which.max(d)
    tagList(
      p(class = "small mb-1", if (max(d, na.rm = TRUE) > 0)
        sprintf("Biggest drop in %s: %s (%s).", a, CC_TRANS[i], fmt_change(-d[i], "percent"))
        else sprintf("No step falls below the one before it in %s.", a)),
      p(class = "small mb-1", sprintf("Lowest step: %s, %s.", CASCADE$step[which.min(v)], fmt_value(min(v), "percent"))),
      p(class = "small", sprintf("Across counties, the most common place for the biggest drop is %s (%d counties).",
                                 CC_TRANS[as.integer(names(which.max(table(cc_drops$step))))], max(table(cc_drops$step)))))
  })

  output$cc_steps <- renderPlotly({
    req(identical(input$nav, "Care cascade"), input$cc_area %in% c("Kenya", COUNTY_NAMES))
    k <- ink(); a <- input$cc_area
    v <- cascade_values(a); kv <- cascade_values("Kenya")
    lab <- wrap_br(CASCADE$step, 16)
    p <- plot_ly() |>
      add_bars(x = seq_along(v), y = v, name = a, marker = list(color = k$bar), text = fmt_value(v, "percent"),
               textposition = "outside", textfont = list(color = k$text), cliponaxis = FALSE,
               hovertext = paste0("<b>", a, "</b><br>", CASCADE$step, ": ", fmt_value(v, "percent")), hoverinfo = "text")
    if (a != "Kenya")
      p <- p |> add_markers(x = seq_along(kv), y = kv, name = "Kenya", marker = list(symbol = "line-ew", size = 34,
                            line = list(color = k$text, width = 3)),
                            hovertext = paste0("<b>Kenya</b><br>", CASCADE$step, ": ", fmt_value(kv, "percent")), hoverinfo = "text")
    d <- v[-6] - v[-1]
    notes <- lapply(which(d >= 1), function(i)
      list(x = i + 0.5, y = max(v[i], v[i + 1]) + 12, text = paste0("−", formatC(d[i], format = "f", digits = 1)),
           showarrow = FALSE, font = list(color = if (i == which.max(d)) KE_RED else k$muted, size = 12)))
    p |> plain_layout(
      xaxis = list(tickmode = "array", tickvals = seq_along(v), ticktext = lab, color = k$text, fixedrange = TRUE, tickfont = list(size = 11)),
      yaxis = list(title = "Percent", range = c(0, 118), color = k$muted, gridcolor = k$grid, zeroline = FALSE, fixedrange = TRUE,
                   ticksuffix = "%"),
      legend = list(orientation = "h", x = 0, y = 1.1, font = list(color = k$text)),
      annotations = notes, bargap = 0.35, margin = list(l = 50, r = 10, t = 30, b = 60))
  }) |>
    bindCache("cc_steps", input$cc_area, input$dark_mode)

  output$cc_map <- renderLeaflet({
    st <- cc_drops$step; sz <- cc_drops$size
    pal <- colorNumeric(SEQ_RAMP, domain = range(sz), na.color = NA_FILL)
    lab <- sprintf("<strong>%s</strong><br>Biggest drop: %s points<br>%s", COUNTY_NAMES,
                   formatC(sz, format = "f", digits = 1), ifelse(is.na(st), "No step falls", CC_TRANS[st]))
    cat_map(pal(sz), lab, NULL, NULL, NULL) |>
      clearControls() |>
      addLegend("bottomleft", pal = pal, values = sz, opacity = 0.9, title = "Biggest drop (points)")
  })
  observeEvent(input$cc_map_shape_click, {
    id <- county_of(input$cc_map_shape_click$id); req(id %in% COUNTY_NAMES)
    updateSelectizeInput(session, "cc_area", selected = id)
  })

  output$cc_heat <- renderPlotly({
    req(identical(input$nav, "Care cascade"))
    k <- ink()
    ord <- switch(input$cc_sort,
                  drop = order(-cc_drops$size), facility = order(cascade_matrix[, 3]), code = seq_along(COUNTY_NAMES))
    m <- cascade_matrix[ord, ]; dr <- cc_drops[ord, ]
    txt <- matrix(formatC(m, format = "f", digits = 0), nrow(m))
    hover <- matrix(sprintf("<b>%s</b><br>%s: %s", rownames(m)[row(m)], colnames(m)[col(m)], fmt_value(m, "percent")), nrow(m))
    nr <- nrow(m)
    shapes <- lapply(which(!is.na(dr$step)), function(r) {
      x <- dr$step[r] + 1; y <- nr - r + 1
      list(type = "rect", x0 = x - 0.5, x1 = x + 0.5, y0 = y - 0.5, y1 = y + 0.5, line = list(color = KE_RED, width = 2))
    })
    heat_plot(m, txt, hover, wrap_br(CASCADE$step, 16), rownames(m), seq_scale, 0, 100, k, shapes, font_size = 10)
  }) |>
    bindCache("cc_heat", input$cc_sort, input$dark_mode)

  # ---- Small maps ------------------------------------------------------------------------------------
  observeEvent(input$sm_topic, {
    updateSelectInput(session, "sm_table", choices = set_tables(input$sm_topic))
  }, ignoreInit = TRUE)
  observeEvent(input$sm_table, {
    d <- indicators[indicators$table_id == input$sm_table, ]
    req(nrow(d))
    updateSelectizeInput(session, "sm_inds", choices = setNames(d$key, short_label(d$key)), selected = head(d$key, 12))
  })

  sm_spec <- reactive({
    if (identical(input$sm_mode, "years")) {
      m <- TREND_IND[TREND_IND$indicator_id == input$sm_trend, ]; req(nrow(m))
      d <- trends |> filter(indicator_id == m$indicator_id, level == "county")
      yrs <- YEAR_ORDER$year_label[YEAR_ORDER$year_label %in% d$year_label]
      list(vals = lapply(yrs, function(y) { x <- d[d$year_label == y, ]; x$value[match(COUNTY_NAMES, x$area)] }),
           titles = yrs, units = rep(m$unit, length(yrs)), main = paste0(m$label, ", by survey"), crumbs = "Kenya DHS 2014, 2022 and 2025–26")
    } else {
      keys <- intersect(input$sm_inds, indicators$key); req(length(keys))
      m <- indicators[match(keys, indicators$key), ]
      list(vals = lapply(keys, function(kk) county_wide[[kk]]), titles = short_label(keys), units = m$unit,
           main = catalog$title[match(input$sm_table, catalog$table_id)] %||% "", crumbs = paste(input$sm_topic, "› Table", input$sm_table))
    }
  })
  sm_grid <- reactive({ n <- length(sm_spec()$vals); nc <- if (n <= 4) n else if (n <= 9) 3 else 4; c(n = n, nc = nc, nr = ceiling(n / nc)) })

  output$sm_title <- renderUI({ s <- sm_spec(); div(div(class = "crumbs", s$crumbs), div(s$main)) })
  output$sm_plot_ui <- renderUI({
    g <- sm_grid()
    plotOutput("sm_plot", height = paste0(g[["nr"]] * if (g[["nc"]] >= 4) 300 else 380, "px"))
  })
  output$sm_plot <- renderPlot({
    req(identical(input$nav, "Small maps"))
    s <- sm_spec()
    draw_small_maps(s$vals, s$titles, s$units, shared = isTRUE(input$sm_shared), text_col = ink()$text)
  }, bg = "transparent", res = 96)

  output$sm_pdf <- downloadHandler(
    filename = function() paste0("kmdhs_small_maps_", if (identical(input$sm_mode, "years")) input$sm_trend else input$sm_table, ".pdf"),
    content = function(file) {
      s <- sm_spec()
      pdf(file, width = 11.69, height = 8.27, family = "Helvetica")
      on.exit(dev.off())
      par(oma = c(1.5, 0, 3, 0))
      draw_small_maps(s$vals, pdf_safe(s$titles), s$units, shared = isTRUE(input$sm_shared))
      mtext(pdf_safe(s$main), side = 3, outer = TRUE, line = 1.2, adj = 0.01, cex = 1.1, font = 2, col = MAROON)
      mtext(pdf_safe(paste("Source: KNBS and ICF (2026), 2025-26 Kenya Mini DHS; DHS Program API.", s$crumbs)),
            side = 1, outer = TRUE, line = 0.3, adj = 0.01, cex = 0.6)
    }
  )

  # ---- County groups -----------------------------------------------------------------------------------
  cg_res <- reactive({
    keys <- group_keys(input$cg_set); req(length(keys) >= 3)
    r <- county_groups(keys, input$cg_k, input$cg_method)
    # What sets each group apart: the indicators with the largest average standardised gap
    lab <- short_label(keys, headline = identical(input$cg_set, HEADLINE))
    gm <- sapply(seq_len(input$cg_k), function(g) colMeans(r$z[r$group == g, , drop = FALSE]))
    r$means_z <- matrix(gm, nrow = length(keys), dimnames = list(lab, NULL))
    r$means   <- sapply(seq_len(input$cg_k), function(g) colMeans(r$x[r$group == g, , drop = FALSE]))
    r$means   <- matrix(r$means, nrow = length(keys))
    r$labels  <- lab; r$units <- indicators$unit[match(keys, indicators$key)]
    r$stands_out <- vapply(seq_len(input$cg_k), function(g) {
      z <- r$means_z[, g]; top <- order(-abs(z))[1:min(3, length(z))]
      paste(paste0(ifelse(z[top] > 0, "higher ", "lower "), lc_first(lab[top])), collapse = "; ")
    }, "")
    r
  })

  output$cg_info <- renderUI({
    r <- cg_res()
    p(class = "small", sprintf("%d indicators with values for all 47 counties. Average silhouette width for %d groups: %s.",
                               ncol(r$z), input$cg_k, formatC(r$sil[[as.character(input$cg_k)]], format = "f", digits = 2)))
  })

  output$cg_map <- renderLeaflet({
    r <- cg_res(); g <- r$group; kk <- input$cg_k
    lab <- sprintf("<strong>%s</strong><br>Group %d", COUNTY_NAMES, g)
    cat_map(GROUP_COLS[g], lab, GROUP_COLS[seq_len(kk)], sprintf("Group %d (%d)", seq_len(kk), tabulate(g, kk)), "Group")
  })

  output$cg_pca_title <- renderUI({
    v <- summary(cg_res()$pca)$importance[2, 1:2]
    div(div(class = "crumbs", sprintf("The two axes capture %s of the variation", fmt_value(100 * sum(v), "percent"))),
        div("Counties mapped by similarity"))
  })

  output$cg_pca <- renderPlotly({
    req(identical(input$nav, "County groups"))
    r <- cg_res(); k <- ink(); v <- summary(r$pca)$importance[2, 1:2]
    d <- data.frame(county = COUNTY_NAMES, pc1 = r$pca$x[, 1], pc2 = r$pca$x[, 2], g = r$group)
    p <- plot_ly()
    for (g in sort(unique(d$g))) {
      dd <- d[d$g == g, ]
      p <- p |> add_markers(data = dd, x = ~pc1, y = ~pc2, name = paste("Group", g), text = ~county,
                            hovertext = paste0("<b>", dd$county, "</b><br>Group ", g), hoverinfo = "text",
                            marker = list(color = GROUP_COLS[g], size = 11, line = list(color = "#ffffff", width = 1)))
    }
    lab <- d[order(-(d$pc1^2 + d$pc2^2)), ][1:8, ]
    p |> plain_layout(
      xaxis = list(title = sprintf("First component (%s)", fmt_value(100 * v[1], "percent")), color = k$muted, gridcolor = k$grid,
                   zeroline = FALSE, fixedrange = TRUE),
      yaxis = list(title = sprintf("Second component (%s)", fmt_value(100 * v[2], "percent")), color = k$muted, gridcolor = k$grid,
                   zeroline = FALSE, fixedrange = TRUE),
      annotations = lapply(seq_len(nrow(lab)), function(i) list(x = lab$pc1[i], y = lab$pc2[i], text = lab$county[i], yshift = 11,
                                                               showarrow = FALSE, font = list(size = 10, color = k$text))),
      legend = list(orientation = "h", x = 0, y = 1.08, font = list(color = k$text)), margin = list(l = 50, r = 10, t = 30, b = 50))
  }) |>
    bindCache("cg_pca", input$cg_set, input$cg_k, input$cg_method, input$dark_mode)

  # Rows: up to 25 indicators that differ most between groups
  cg_rows <- reactive({ r <- cg_res(); head(order(-apply(r$means_z, 1, sd)), 25) })
  output$cg_profile_ui <- renderUI(plotlyOutput("cg_profile", height = paste0(120 + 26 * length(cg_rows()), "px")))
  output$cg_profile <- renderPlotly({
    req(identical(input$nav, "County groups"))
    r <- cg_res(); k <- ink(); rows <- cg_rows()
    z <- pmax(pmin(r$means_z[rows, , drop = FALSE], 2), -2)
    txt <- matrix(fmt_value(r$means[rows, , drop = FALSE], rep(r$units[rows], ncol(z))), nrow(z))
    hover <- matrix(sprintf("<b>Group %d</b><br>%s: %s<br>%s SD from the county mean", col(z), r$labels[rows][row(z)], txt,
                            formatC(r$means_z[rows, , drop = FALSE], format = "f", digits = 1)), nrow(z))
    heat_plot(z, txt, hover, sprintf("Group %d", seq_len(ncol(z))), r$labels[rows], div_scale, -2, 2, k, font_size = 10)
  }) |>
    bindCache("cg_profile", input$cg_set, input$cg_k, input$cg_method, input$dark_mode)

  output$cg_sil <- renderPlotly({
    req(identical(input$nav, "County groups"))
    r <- cg_res(); k <- ink()
    plot_ly(x = 2:6, y = r$sil, type = "bar", marker = list(color = ifelse(2:6 == input$cg_k, k$bar, k$grid)),
            text = formatC(r$sil, format = "f", digits = 2), textposition = "outside", cliponaxis = FALSE,
            textfont = list(color = k$text), hoverinfo = "none") |>
      plain_layout(xaxis = list(title = "Number of groups", color = k$muted, fixedrange = TRUE, dtick = 1),
                   yaxis = list(title = "", color = k$muted, gridcolor = k$grid, fixedrange = TRUE,
                                range = c(0, max(r$sil) * 1.25)),
                   margin = list(l = 30, r = 10, t = 10, b = 40))
  }) |>
    bindCache("cg_sil", input$cg_set, input$cg_k, input$cg_method, input$dark_mode)

  output$cg_members <- renderDT({
    r <- cg_res(); g <- r$group
    d <- data.frame(Group = paste("Group", seq_len(input$cg_k)), Counties = tabulate(g, input$cg_k),
                    Members = vapply(seq_len(input$cg_k), function(i) paste(COUNTY_NAMES[g == i], collapse = ", "), ""),
                    `Stands out for` = r$stands_out, check.names = FALSE)
    datatable(d, rownames = FALSE, selection = "none", options = list(dom = "t", ordering = FALSE, pageLength = 6))
  })

  # ---- Uncertainty -------------------------------------------------------------------------------------
  un_d <- reactive({
    req(input$un_ind %in% CI_IND$key)
    d <- county_ranked |> filter(key == input$un_ind, !is.na(value), !is.na(lower)) |> select(-rank)
    cbind(d, rank_ranges(d$value, d$lower, d$upper)) |> arrange(desc(value))
  })
  un_meta <- reactive(indicators[match(input$un_ind, indicators$key), ])

  output$un_title <- renderUI({
    m <- un_meta()
    div(div(class = "crumbs", m$topic, span(class = "sep", "›"), paste("Table", m$table_id)),
        div(paste0(m$indicator, ": estimate and 95% confidence interval")))
  })

  output$un_info <- renderUI({
    d <- un_d(); n <- nrow(d); span <- d$worst - d$best
    tagList(
      p(class = "small mb-1", sprintf("The typical county could plausibly rank anywhere across %d places (median range).", round(median(span)) + 1)),
      p(class = "small mb-1", sprintf("%d of %d counties are certainly in the top 10, and %d certainly in the bottom 10.",
                                      sum(d$worst <= 10), n, sum(d$best >= n - 9))),
      p(class = "small mb-1", sprintf("%d counties could rank anywhere from the top 10 to the bottom 10.",
                                      sum(d$best <= 10 & d$worst >= n - 9))),
      actionLink("un_to_map", tagList(bs_icon("map"), " Map this indicator"), class = "small")
    )
  })
  observeEvent(input$un_to_map, go_indicator(input$un_ind))

  output$un_cat <- renderPlotly({
    req(identical(input$nav, "Uncertainty"))
    d <- un_d(); m <- un_meta(); k <- ink()
    nv <- national$national[national$key == m$key]
    yl <- factor(d$category, levels = rev(d$category))
    hover <- sprintf("<b>%s</b><br>%s (95%% CI %s)<br>Rank %d, plausibly %d to %d", d$category, fmt_value(d$value, m$unit),
                     fmt_ci(d$lower, d$upper, m$unit), d$rank, d$best, d$worst)
    plot_ly(x = d$value, y = yl, type = "scatter", mode = "markers", hovertext = hover, hoverinfo = "text",
            marker = list(color = ifelse(d$vs_kenya %in% "Above Kenya", k$up, ifelse(d$vs_kenya %in% "Below Kenya", k$down, k$muted)), size = 8),
            error_x = list(type = "data", symmetric = FALSE, array = d$upper - d$value, arrayminus = d$value - d$lower,
                           color = k$muted, thickness = 1.5, width = 0)) |>
      plain_layout(
        xaxis = list(title = unit_label(m$unit), color = k$muted, gridcolor = k$grid, zeroline = FALSE, fixedrange = TRUE, side = "top"),
        yaxis = list(title = "", color = k$text, tickfont = list(size = 10), fixedrange = TRUE),
        shapes = if (length(nv)) list(list(type = "line", x0 = nv, x1 = nv, yref = "paper", y0 = 0, y1 = 1,
                                           line = list(color = k$text, dash = "dot", width = 1.5))),
        annotations = if (length(nv)) list(list(x = nv, y = 0, yref = "paper", yanchor = "top", text = paste("Kenya", fmt_value(nv, m$unit)),
                                                showarrow = FALSE, font = list(color = k$text, size = 11))),
        margin = list(l = 110, r = 10, t = 40, b = 30))
  }) |>
    bindCache("un_cat", input$un_ind, input$dark_mode)

  output$un_ranks <- renderPlotly({
    req(identical(input$nav, "Uncertainty"))
    d <- un_d(); k <- ink()
    yl <- factor(d$category, levels = rev(d$category))
    hover <- sprintf("<b>%s</b><br>Rank %d, plausibly %d to %d", d$category, d$rank, d$best, d$worst)
    plot_ly() |>
      add_segments(x = d$best, xend = d$worst, y = yl, yend = yl, line = list(color = k$grid, width = 7), hoverinfo = "none", showlegend = FALSE) |>
      add_markers(x = d$rank, y = yl, hovertext = hover, hoverinfo = "text", showlegend = FALSE,
                  marker = list(color = k$bar, size = 8)) |>
      plain_layout(
        xaxis = list(title = "Rank (1 = highest)", range = c(0, nrow(d) + 1), color = k$muted, gridcolor = k$grid, zeroline = FALSE,
                     fixedrange = TRUE, side = "top", tickvals = c(1, 10, 20, 30, 40, nrow(d))),
        yaxis = list(title = "", color = k$text, tickfont = list(size = 10), fixedrange = TRUE),
        margin = list(l = 110, r = 10, t = 40, b = 30))
  }) |>
    bindCache("un_ranks", input$un_ind, input$dark_mode)

  # ---- Topic heatmap -------------------------------------------------------------------------------------
  observeEvent(input$hm_topic, {
    n <- sum(indicators$topic == input$hm_topic)
    all_lab <- if (n <= HEAT_MAX) "All tables in this topic" else sprintf("First %d indicators in this topic", HEAT_MAX)
    updateSelectInput(session, "hm_table", choices = c(setNames("", all_lab), set_tables(input$hm_topic)),
                      selected = if (n <= HEAT_MAX) "" else unname(set_tables(input$hm_topic)[1]))
  })
  hm_keys <- reactive({
    req(input$hm_topic %in% TOPICS)
    tab <- input$hm_table %||% ""
    keys <- if (nzchar(tab) && tab %in% indicators$table_id[indicators$topic == input$hm_topic]) indicators$key[indicators$table_id == tab]
            else indicators$key[indicators$topic == input$hm_topic]
    head(keys, HEAT_MAX)
  })
  hm_mat <- reactive({
    keys <- hm_keys()
    m <- sapply(keys, function(kk) county_wide[[kk]]); m <- matrix(m, nrow = length(COUNTY_NAMES), dimnames = list(COUNTY_NAMES, keys))
    ord <- switch(input$hm_order,
                  alpha = order(COUNTY_NAMES),
                  first = order(-m[, 1], na.last = TRUE),
                  cluster = {
                    z <- scale(m); z[is.na(z)] <- 0; z[, colSums(is.finite(scale(m))) == 0] <- 0
                    hclust(dist(z), method = "ward.D2")$order
                  },
                  seq_along(COUNTY_NAMES))
    m[ord, , drop = FALSE]
  })
  hm_pct <- function(m) apply(m, 2, function(v) (rank(v, na.last = "keep", ties.method = "average") - 1) / max(1, sum(!is.na(v)) - 1))

  output$hm_info <- renderUI({
    n_all <- if (nzchar(input$hm_table %||% "")) sum(indicators$table_id == input$hm_table) else sum(indicators$topic == input$hm_topic)
    p(class = "small", sprintf("%d indicators by 47 counties.", length(hm_keys())),
      if (n_all > HEAT_MAX) sprintf(" This selection has %d; the first %d are shown. Pick a report table to see the rest.", n_all, HEAT_MAX))
  })
  output$hm_title <- renderUI({
    tab <- input$hm_table %||% ""
    div(div(class = "crumbs", input$hm_topic, if (nzchar(tab)) tagList(span(class = "sep", "›"), paste("Table", tab))),
        div(if (nzchar(tab)) catalog$title[catalog$table_id == tab] else "All indicators in this topic"))
  })
  output$hm_plot_ui <- renderUI(plotlyOutput("hm_plot", height = "1250px"))
  output$hm_plot <- renderPlotly({
    req(identical(input$nav, "Heatmap"))
    m <- hm_mat(); k <- ink(); keys <- colnames(m); units <- indicators$unit[match(keys, indicators$key)]
    lab <- short_label(keys)
    txt <- matrix(sub("%$", "", fmt_value(m, rep(units, each = nrow(m)))), nrow(m)); txt[is.na(m)] <- ""
    hover <- matrix(sprintf("<b>%s</b><br>%s: %s", rownames(m)[row(m)], lab[col(m)], fmt_value(m, rep(units, each = nrow(m)))), nrow(m))
    heat_plot(hm_pct(m), txt, hover, wrap_br(lab, 24), rownames(m), seq_scale, 0, 1, k,
              font_size = if (ncol(m) > 18) 8 else 10)
  }) |>
    bindCache("hm_plot", paste(hm_keys(), collapse = "|"), input$hm_order, input$dark_mode)

  output$hm_pdf <- downloadHandler(
    filename = function() paste0("kmdhs_heatmap_", if (nzchar(input$hm_table %||% "")) input$hm_table else gsub("[^A-Za-z]", "", input$hm_topic), ".pdf"),
    content = function(file) {
      m <- hm_mat(); keys <- colnames(m)
      tab <- input$hm_table %||% ""
      heat_pdf(file, m, short_label(keys), rownames(m), indicators$unit[match(keys, indicators$key)],
               if (nzchar(tab)) paste0("Table ", tab, ": ", catalog$title[catalog$table_id == tab]) else input$hm_topic,
               paste0(input$hm_topic, " - 47 counties, Kenya Mini DHS 2025-26"))
    }
  )

  # ---- County one-pager (PDF) ------------------------------------------------------------------------------
  output$profile_pdf <- downloadHandler(
    filename = function() paste0("kmdhs_2025-26_", gsub("[^A-Za-z]", "", input$profile_county), "_summary.pdf"),
    content = function(file) onepager_pdf(file, input$profile_county)
  )

  # ---- For researchers: relationship between two county indicators --------------------------------
  observeEvent(input$rs_swap, {
    x <- input$rs_x; y <- input$rs_y
    updateSelectizeInput(session, "rs_x", selected = y)
    updateSelectizeInput(session, "rs_y", selected = x)
  })

  rs_data <- reactive({
    req(input$rs_x %in% indicators$key, input$rs_y %in% indicators$key)
    d <- tibble(county = COUNTY_NAMES, x = county_wide[[input$rs_x]], y = county_wide[[input$rs_y]]) |>
      filter(!is.na(x), !is.na(y))
    req(nrow(d) >= 5)
    fit <- lm(y ~ x, data = d)
    d$cook <- cooks.distance(fit)
    list(d = d, fit = fit,
         mx = indicators[match(input$rs_x, indicators$key), ], my = indicators[match(input$rs_y, indicators$key), ])
  })

  rs_stats <- reactive({
    r <- rs_data(); d <- r$d
    infl <- d |> arrange(desc(cook)) |> head(3)
    rest <- d |> filter(!county %in% infl$county)
    list(n = nrow(d), r = cor(d$x, d$y), rho = cor(d$x, d$y, method = "spearman"),
         slope = unname(coef(r$fit)[2]), infl = infl$county, r_rest = cor(rest$x, rest$y))
  })

  output$rs_stats <- renderUI({
    s <- rs_stats(); r <- rs_data()
    strength <- function(v) { a <- abs(v); if (a >= .7) "strong" else if (a >= .4) "moderate" else if (a >= .2) "weak" else "little or no" }
    tagList(
      hr(class = "my-2"),
      div(class = "d-flex gap-4 rs-stat",
          div(span(class = "small text-body-secondary d-block", "Pearson r"), strong(formatC(s$r, format = "f", digits = 2))),
          div(span(class = "small text-body-secondary d-block", "Spearman ρ"), strong(formatC(s$rho, format = "f", digits = 2))),
          div(span(class = "small text-body-secondary d-block", "Counties"), strong(s$n))),
      p(class = "small mt-2 mb-1",
        sprintf("%s linear association (r) and %s association in rank order (ρ).",
                tools::toTitleCase(strength(s$r)), strength(s$rho))),
      p(class = "small mb-1",
        sprintf("On the fitted line, each 1-unit rise in %s goes with a %s of %s in %s.", lc_first(r$mx$indicator),
                if (s$slope >= 0) "rise" else "fall", formatC(abs(s$slope), format = "f", digits = 2), lc_first(r$my$indicator))),
      p(class = "small mb-1",
        sprintf("Without the three counties that pull the fit most (%s), r = %s.", paste(s$infl, collapse = ", "),
                formatC(s$r_rest, format = "f", digits = 2)),
        if (abs(s$r - s$r_rest) >= 0.2) strong(" A few counties drive much of this pattern.")),
      if (abs(s$r - s$rho) >= 0.25)
        p(class = "small mb-1", bs_icon("exclamation-triangle"), " ",
          "r and ρ disagree: the straight-line fit may rest on a group of outlying counties. Look at the plot before trusting r."),
      p(class = "source-note mb-0",
        "A county-level pattern does not show that one thing causes the other, or that it holds for individual women. ",
        "Both values carry sampling error.")
    )
  })

  output$rs_title <- renderUI({
    r <- rs_data()
    div(div(class = "crumbs", sprintf("Table %s › Table %s", r$mx$table_id, r$my$table_id)),
        div(sprintf("%s vs %s", r$my$indicator, r$mx$indicator)))
  })

  output$rs_scatter <- renderPlotly({
    req(identical(input$nav, "For researchers"))
    r <- rs_data(); d <- r$d; k <- ink(); mx <- r$mx; my <- r$my
    lab <- if (isTRUE(input$rs_label_all)) d$county else d$county[order(-d$cook)][1:min(5, nrow(d))]
    nx <- national$national[national$key == mx$key]; ny <- national$national[national$key == my$key]
    xs <- range(d$x); line <- tibble(x = xs, y = predict(r$fit, newdata = tibble(x = xs)))
    hover <- sprintf("<b>%s</b><br>%s: %s<br>%s: %s", d$county, mx$indicator, fmt_value(d$x, mx$unit),
                     my$indicator, fmt_value(d$y, my$unit))
    shapes <- list()
    if (length(nx)) shapes <- c(shapes, list(list(type = "line", x0 = nx, x1 = nx, yref = "paper", y0 = 0, y1 = 1,
                                                  line = list(color = k$muted, dash = "dot", width = 1))))
    if (length(ny)) shapes <- c(shapes, list(list(type = "line", y0 = ny, y1 = ny, xref = "paper", x0 = 0, x1 = 1,
                                                  line = list(color = k$muted, dash = "dot", width = 1))))
    dl <- d[d$county %in% lab, ]
    notes <- lapply(seq_len(nrow(dl)), function(i)
      list(x = dl$x[i], y = dl$y[i], text = dl$county[i], showarrow = FALSE, yshift = 11,
           font = list(color = k$text, size = 11)))
    p <- plot_ly(source = "rs") |>
      add_lines(data = line, x = ~x, y = ~y, line = list(color = k$muted, dash = "dash", width = 1.5),
                hoverinfo = "none", showlegend = FALSE) |>
      add_markers(data = d, x = ~x, y = ~y, text = hover, hoverinfo = "text", customdata = ~county, showlegend = FALSE,
                  marker = list(color = k$bar, size = 10, opacity = 0.85, line = list(color = "#ffffff", width = 1))) |>
      layout(
        xaxis = list(title = list(text = paste0(mx$indicator, " (", unit_label(mx$unit), ")"), font = list(size = 12)),
                     color = k$muted, gridcolor = k$grid, zeroline = FALSE, fixedrange = TRUE),
        yaxis = list(title = list(text = paste0(my$indicator, " (", unit_label(my$unit), ")"), font = list(size = 12)),
                     color = k$muted, gridcolor = k$grid, zeroline = FALSE, fixedrange = TRUE),
        shapes = shapes, annotations = notes,
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
        margin = list(l = 60, r = 16, t = 16, b = 50), font = list(family = FONT_STACK),
        hoverlabel = list(font = list(family = FONT_STACK))
      ) |>
      config(displayModeBar = FALSE)
    event_register(p, "plotly_click")
  }) |>
    bindCache("rs_scatter", input$rs_x, input$rs_y, isTRUE(input$rs_label_all), input$dark_mode)

  rs_click <- reactive({
    req(identical(input$nav, "For researchers"))
    suppressWarnings(event_data("plotly_click", source = "rs"))
  })
  observeEvent(rs_click(), {
    cty <- rs_click()$customdata[[1]]
    req(isTRUE(cty %in% COUNTY_NAMES))
    go_profile(cty)
  })

  lapply(seq_along(RESEARCH_IDEAS), function(i) {
    x <- RESEARCH_IDEAS[[i]]
    if (!is.null(x$try)) observeEvent(input[[paste0("rs_try_", i)]], {
      updateSelectizeInput(session, "rs_x", selected = x$try[1])
      updateSelectizeInput(session, "rs_y", selected = x$try[2])
      session$sendCustomMessage("kd-scroll", "rs_top")
    })
    if (!is.null(x$link)) observeEvent(input[[paste0("rs_link_", i)]], {
      switch(x$link[1], trends = go_trend(x$link[2]), equity = go_equity(x$link[2]),
             explorer = go_indicator(x$link[2]))
    })
  })

  # ---- Tables: catalog and table view (catalog_view is defined above) ----------------------------
  output$catalog_table <- renderDT({
    v <- catalog_view()
    sel <- match(isolate(table_sel()), v$table_id)
    datatable(
      v |> transmute(Table = table_id, Title = title, Page = page),
      rownames = FALSE,
      selection = list(mode = "single", selected = if (is.na(sel)) NULL else sel),
      options = list(pageLength = 12, dom = "ftip", scrollX = TRUE,
                     displayStart = if (is.na(sel)) 0 else (sel - 1) %/% 12 * 12)
    )
  })

  observeEvent(input$catalog_table_rows_selected, {
    table_sel(catalog_view()$table_id[input$catalog_table_rows_selected[1]])
  })

  table_rows <- reactive(kmdhs |> filter(table_id == !!table_sel()))

  output$table_title <- renderUI({
    r <- catalog[catalog$table_id == table_sel(), ]
    div(div(class = "crumbs", r$topic, span(class = "sep", "›"), paste("Report page", r$page)),
        div(strong(paste0("Table ", r$table_id, ": ", r$title))),
        div(class = "source-note fw-normal", r$universe))
  })

  output$table_view <- renderDT({
    d <- table_rows() |>
      mutate(num = ifelse(unit == "per 1,000", formatC(value, format = "f", digits = 0),
                          formatC(value, format = "f", digits = 1)),
             cell = case_when(flag %in% "suppressed"   ~ "*",
                              is.na(value)             ~ "–",
                              flag %in% "25-49 cases"  ~ paste0("(", num, ")"),
                              TRUE                     ~ num)) |>
      select(Panel = panel, Group = group, Category = category, indicator, cell) |>
      pivot_wider(names_from = indicator, values_from = cell)
    if (all(is.na(d$Panel))) d$Panel <- NULL
    datatable(d, rownames = FALSE, selection = "none", extensions = "FixedColumns",
              options = list(pageLength = 50, dom = "ftip", scrollX = TRUE,
                             fixedColumns = list(leftColumns = if ("Panel" %in% names(d)) 3 else 2)))
  })

  output$download_table <- downloadHandler(
    filename = function() paste0("kmdhs_2025-26_table_", table_sel(), ".csv"),
    content  = function(file) write.csv(table_rows(), file, row.names = FALSE, na = "")
  )
}
