# STEAM ANALYTICS — Market Explorer (R Shiny + bslib + Plotly)
# Етап M: інтерактивна аналітика на запечатаних snapshots + контрольований Live Mode.
# Запуск: Rscript scripts/steam_analytics.R --stage=dashboard

library(shiny)
library(bslib)
library(plotly)
library(DT)

source(file.path("..", "R", "load_all.R"))
source(file.path("..", "R", "chart_theme.R"))

root <- project_root("..")

discover_snapshots <- function() {
  snap_root <- file.path(root, "data", "snapshots")
  if (!dir.exists(snap_root)) return(data.frame(id = character(), path = character(), kind = character(),
                                                research_ready = logical(), ref_date = character(), stringsAsFactors = FALSE))
  dirs <- sort(list.dirs(snap_root, recursive = FALSE, full.names = TRUE), decreasing = TRUE)
  dirs <- dirs[!grepl("^\\.staging_", basename(dirs))]
  rows <- lapply(dirs, function(d) {
    mf_p <- file.path(d, "manifest.json")
    if (!file.exists(mf_p)) return(NULL)
    mf <- tryCatch(jsonlite::fromJSON(mf_p, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(mf)) return(NULL)
    data.frame(
      id = mf$snapshot_id %||% basename(d),
      path = d,
      kind = mf$snapshot_kind %||% "unknown",
      research_ready = isTRUE(mf$is_research_ready),
      ref_date = mf$collection_period$reference_date %||% "",
      last_utc = mf$collection_period$last_utc %||% "",
      stringsAsFactors = FALSE
    )
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) return(data.frame(id = character(), path = character(), kind = character(),
                                      research_ready = logical(), ref_date = character(), last_utc = character(), stringsAsFactors = FALSE))
  do.call(rbind, rows)
}

load_research_tables <- function() {
  tbl_dir <- file.path(root, "outputs", "tables")
  kr_p <- file.path(root, "outputs", "metadata", "key_results.json")
  list(
    key_results = if (file.exists(kr_p)) jsonlite::fromJSON(kr_p, simplifyVector = TRUE) else NULL,
    replication = if (file.exists(file.path(tbl_dir, "replication_table4.csv"))) readr::read_csv(file.path(tbl_dir, "replication_table4.csv"), show_col_types = FALSE) else NULL,
    regression = if (file.exists(file.path(tbl_dir, "regression_models.csv"))) readr::read_csv(file.path(tbl_dir, "regression_models.csv"), show_col_types = FALSE) else NULL,
    robustness = if (file.exists(file.path(tbl_dir, "robustness_checks.csv"))) readr::read_csv(file.path(tbl_dir, "robustness_checks.csv"), show_col_types = FALSE) else NULL,
    verdicts = if (file.exists(file.path(tbl_dir, "hypotheses_verdicts.csv"))) readr::read_csv(file.path(tbl_dir, "hypotheses_verdicts.csv"), show_col_types = FALSE) else NULL
  )
}

ui <- bslib::page_navbar(
  title = "STEAM ANALYTICS — Market Explorer",
  theme = bslib::bs_theme(
    version = 5,
    bg = STEAM_PALETTE$bg_dark,
    fg = STEAM_PALETTE$text_dark,
    primary = STEAM_PALETTE$cyan,
    secondary = STEAM_PALETTE$amber,
    base_font = bslib::font_google("Inter")
  ),
  sidebar = bslib::sidebar(
    width = 300,
    bg = STEAM_PALETTE$surface_dark,
    radioButtons("app_mode", "Режим даних:",
                 choices = c("Research Mode (зафіксований snapshot)" = "research",
                             "Live Mode (останні оновлення / інспекція)" = "live"),
                 selected = "research"),
    selectInput("snapshot_id", "Snapshot:", choices = character()),
    conditionalPanel(
      condition = "input.app_mode == 'live'",
      actionButton("refresh_live", "Перевірити нові snapshots / онлайн", class = "btn-outline-info btn-sm w-100 mb-2"),
      textOutput("live_status")
    ),
    hr(),
    selectInput("genre_filter", "Жанр:", choices = c("Усі" = "all")),
    sliderInput("price_range", "Ціна (USD):", min = 0, max = 100, value = c(0, 100), step = 1),
    sliderInput("year_range", "Рік релізу:", min = 2000, max = 2026, value = c(2000, 2026), step = 1, sep = ""),
    selectInput("indie_filter", "Категорія Indie:", choices = c("Усі" = "all", "Indie" = "indie", "Non-Indie" = "non_indie")),
    selectInput("biz_filter", "Бізнес-модель:", choices = c("Усі" = "all", "Платні (paid)" = "paid", "Безкоштовні (free)" = "free")),
    selectInput("mode_filter", "Ігровий режим:", choices = c("Усі" = "all", "single" = "single", "multi" = "multi", "both" = "both")),
    selectInput("plat_filter", "Платформа:", choices = c("Усі" = "all", "Windows" = "windows", "Mac" = "mac", "Linux" = "linux"))
  ),
  bslib::nav_panel(
    "Overview",
    uiOutput("kpi_row"),
    br(),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(bslib::card_header("Розподіл базової ціни (платні ігри)"), plotlyOutput("ov_price_hist", height = "340px")),
      bslib::card(bslib::card_header("Концентрація популярності (ECDF відгуків)"), plotlyOutput("ov_rev_ecdf", height = "340px"))
    )
  ),
  bslib::nav_panel(
    "Market",
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(bslib::card_header("Топ жанрів у поточній вибірці"), plotlyOutput("mkt_genres", height = "380px")),
      bslib::card(bslib::card_header("Динаміка виходів ігор за роками"), plotlyOutput("mkt_years", height = "380px"))
    )
  ),
  bslib::nav_panel(
    "Popularity",
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(bslib::card_header("Ціна vs Відгуки (log1p шкала, групування Indie)"), plotlyOutput("pop_scatter", height = "420px")),
      bslib::card(bslib::card_header("Indie vs Non-Indie за режимами"), plotlyOutput("pop_modes", height = "420px"))
    )
  ),
  bslib::nav_panel(
    "Game Explorer",
    bslib::card(
      bslib::card_header("Таблиця ігор (відфільтрована вибірка)"),
      DTOutput("games_table")
    )
  ),
  bslib::nav_panel(
    "Research",
    bslib::card(
      bslib::card_header("Офіційні результати дослідження (відтворюються зі збережених таблиць, незмінні в Live Mode)"),
      uiOutput("research_banner"),
      h5("Вердикти гіпотез H1–H3"),
      DTOutput("res_verdicts_dt"),
      br(),
      bslib::layout_columns(
        col_widths = c(6, 6),
        bslib::card(bslib::card_header("Реплікація Table 4 (Spearman, 95% ДІ)"), plotlyOutput("res_rep_plot", height = "340px")),
        bslib::card(bslib::card_header("Стійкість коефіцієнта log1p(price) у M3"), plotlyOutput("res_rob_plot", height = "340px"))
      )
    )
  )
)

server <- function(input, output, session) {
  snaps_rv <- reactiveVal(discover_snapshots())
  live_msg <- reactiveVal("Режим читання збереженого snapshot.")

  observe({
    sn <- snaps_rv()
    req(nrow(sn) > 0)
    if (input$app_mode == "research") {
      sub <- sn[sn$research_ready, , drop = FALSE]
      if (nrow(sub) == 0) sub <- sn
      choices <- stats::setNames(sub$id, paste0(sub$id, " (", sub$ref_date, ")"))
      updateSelectInput(session, "snapshot_id", choices = choices, selected = sub$id[1])
    } else {
      choices <- stats::setNames(sn$id, paste0(sn$id, " [", sn$kind, "]"))
      updateSelectInput(session, "snapshot_id", choices = choices, selected = sn$id[1])
    }
  })

  observeEvent(input$refresh_live, {
    sn <- discover_snapshots()
    snaps_rv(sn)
    cfg <- load_config(file.path(root, "config", "collection.yml"))
    probe_ok <- tryCatch({
      ctx <- new_http_context(cfg)
      r <- fetch_current_players(ctx, 730L)
      identical(r$status, "ok")
    }, error = function(e) FALSE)
    if (probe_ok) {
      live_msg(sprintf("Оновлено %s UTC: Steam API доступний (онлайн CS2 перевірено); опубліковане дослідження незмінне.", utc_iso()))
    } else {
      live_msg(sprintf("Оновлено %s UTC: Steam API недоступний або без мережі — працюємо на збережених snapshots.", utc_iso()))
    }
  })
  output$live_status <- renderText(live_msg())

  active_snapshot <- reactive({
    sn <- snaps_rv()
    if (nrow(sn) == 0) return(NULL)
    row <- sn[sn$id == input$snapshot_id, , drop = FALSE]
    if (nrow(row) == 0) row <- sn[1, , drop = FALSE]
    row
  })

  games_raw <- reactive({
    row <- active_snapshot()
    if (is.null(row)) return(data.frame())
    df <- read_snapshot_games(row$path, verify = TRUE)
    df <- df[df$in_analysis_base %in% TRUE, , drop = FALSE]
    df$release_year <- suppressWarnings(as.integer(format(df$release_date, "%Y")))
    df
  })

  observeEvent(games_raw(), {
    df <- games_raw()
    if (nrow(df) == 0) return()
    g_cols <- names(df)[grepl("^genre_", names(df))]
    g_names <- sub("^genre_", "", g_cols)
    updateSelectInput(session, "genre_filter", choices = c("Усі" = "all", stats::setNames(g_cols, g_names)))
    p_max <- ceiling(max(df$price_usd, na.rm = TRUE))
    if (is.finite(p_max) && p_max > 0) updateSliderInput(session, "price_range", min = 0, max = p_max, value = c(0, p_max))
    yrs <- df$release_year[!is.na(df$release_year)]
    if (length(yrs)) updateSliderInput(session, "year_range", min = min(yrs), max = max(yrs), value = c(min(yrs), max(yrs)))
  })

  filtered_games <- reactive({
    df <- games_raw()
    if (nrow(df) == 0) return(df)
    if (!identical(input$genre_filter, "all") && input$genre_filter %in% names(df)) {
      df <- df[df[[input$genre_filter]] %in% TRUE, , drop = FALSE]
    }
    df <- df[is.na(df$price_usd) | (df$price_usd >= input$price_range[1] & df$price_usd <= input$price_range[2]), , drop = FALSE]
    df <- df[is.na(df$release_year) | (df$release_year >= input$year_range[1] & df$release_year <= input$year_range[2]), , drop = FALSE]
    if (input$indie_filter == "indie") df <- df[df$genre_indie %in% TRUE, , drop = FALSE]
    if (input$indie_filter == "non_indie") df <- df[df$genre_indie %in% FALSE, , drop = FALSE]
    if (input$biz_filter != "all") df <- df[df$price_status %in% input$biz_filter, , drop = FALSE]
    if (input$mode_filter != "all") df <- df[df$mode_group %in% input$mode_filter, , drop = FALSE]
    if (input$plat_filter == "windows") df <- df[df$platform_windows %in% TRUE, , drop = FALSE]
    if (input$plat_filter == "mac") df <- df[df$platform_mac %in% TRUE, , drop = FALSE]
    if (input$plat_filter == "linux") df <- df[df$platform_linux %in% TRUE, , drop = FALSE]
    df
  })

  output$kpi_row <- renderUI({
    df <- filtered_games()
    sn <- active_snapshot()
    ref_txt <- if (!is.null(sn)) sn$last_utc else "немає snapshot"
    med_p <- stats::median(df$price_usd[df$price_status == "paid"], na.rm = TRUE)
    med_r <- stats::median(df$total_reviews, na.rm = TRUE)
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      bslib::value_box("Ігор у вибірці", format(nrow(df), big.mark = " "), theme = "primary"),
      bslib::value_box("Медіана ціни (платні)", if (is.finite(med_p)) sprintf("$%.2f", med_p) else "—", theme = "info"),
      bslib::value_box("Медіана відгуків", if (is.finite(med_r)) format(round(med_r), big.mark = " ") else "—", theme = "secondary"),
      bslib::value_box("Дата збору (UTC)", ref_txt, theme = "dark")
    )
  })

  output$ov_price_hist <- renderPlotly({
    df <- filtered_games()
    paid <- df[df$price_status == "paid" & !is.na(df$price_usd), ]
    validate(need(nrow(paid) > 0, "Немає платних ігор за обраними фільтрами"))
    p <- plot_ly(paid, x = ~price_usd, type = "histogram", marker = list(color = STEAM_PALETTE$cyan))
    plotly_steam_dark(p, xlab = "Базова ціна (USD)", ylab = "Кількість ігор", font_size = 14)
  })

  output$ov_rev_ecdf <- renderPlotly({
    df <- filtered_games()
    validate(need(nrow(df) > 0, "Немає ігор"))
    x <- sort(log1p(df$total_reviews))
    y <- seq_along(x) / length(x)
    p <- plot_ly(x = x, y = y, type = "scatter", mode = "lines", line = list(color = STEAM_PALETTE$amber, width = 3))
    plotly_steam_dark(p, xlab = "log1p(total_reviews)", ylab = "Кумулятивна частка", font_size = 14)
  })

  output$mkt_genres <- renderPlotly({
    df <- filtered_games()
    validate(need(nrow(df) > 0, "Немає ігор"))
    g_cols <- names(df)[grepl("^genre_", names(df))]
    cnts <- vapply(g_cols, function(c) sum(df[[c]] %in% TRUE), integer(1))
    gd <- data.frame(genre = sub("^genre_", "", g_cols), n = unname(cnts))
    gd <- gd[order(gd$n), ]
    p <- plot_ly(gd, x = ~n, y = ~factor(genre, levels = genre), type = "bar", orientation = "h",
                 marker = list(color = STEAM_PALETTE$cyan))
    plotly_steam_dark(p, xlab = "Кількість ігор", ylab = "", font_size = 14)
  })

  output$mkt_years <- renderPlotly({
    df <- filtered_games()
    yrs <- df$release_year[!is.na(df$release_year)]
    validate(need(length(yrs) > 0, "Немає розібраних дат релізу"))
    yt <- as.data.frame(table(year = yrs))
    p <- plot_ly(yt, x = ~year, y = ~Freq, type = "bar", marker = list(color = STEAM_PALETTE$blue))
    plotly_steam_dark(p, xlab = "Рік релізу", ylab = "Ігор", font_size = 14)
  })

  output$pop_scatter <- renderPlotly({
    df <- filtered_games()
    sub <- df[!is.na(df$price_usd) & !is.na(df$genre_indie), ]
    validate(need(nrow(sub) > 0, "Немає даних для побудови"))
    if (nrow(sub) > 2500) sub <- sub[with_local_seed(1L, sample.int(nrow(sub), 2500)), ]
    sub$indie_lbl <- ifelse(sub$genre_indie, "Indie", "Non-Indie")
    p <- plot_ly(sub, x = ~log1p(price_usd), y = ~log1p(total_reviews), color = ~indie_lbl,
                 colors = c("Indie" = STEAM_PALETTE$indie, "Non-Indie" = STEAM_PALETTE$non_indie),
                 text = ~paste0(name, "<br>$", price_usd, " | відгуків: ", total_reviews),
                 type = "scatter", mode = "markers", marker = list(opacity = 0.55, size = 6))
    plotly_steam_dark(p, xlab = "log1p(price_usd)", ylab = "log1p(total_reviews)", font_size = 14)
  })

  output$pop_modes <- renderPlotly({
    df <- filtered_games()
    sub <- df[!is.na(df$mode_group) & !is.na(df$genre_indie), ]
    validate(need(nrow(sub) > 0, "Немає ігор із визначеним режимом"))
    sub$indie_lbl <- ifelse(sub$genre_indie, "Indie", "Non-Indie")
    p <- plot_ly(sub, x = ~mode_group, y = ~log1p(total_reviews), color = ~indie_lbl,
                 colors = c("Indie" = STEAM_PALETTE$indie, "Non-Indie" = STEAM_PALETTE$non_indie),
                 type = "box") |> layout(boxmode = "group")
    plotly_steam_dark(p, xlab = "Режим", ylab = "log1p(total_reviews)", font_size = 14)
  })

  output$games_table <- renderDT({
    df <- filtered_games()
    cols <- intersect(c("appid", "name", "price_status", "price_usd", "total_reviews", "positive_share",
                        "age_years", "mode_group", "genres", "current_players"), names(df))
    DT::datatable(df[, cols, drop = FALSE], options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })

  rt <- reactive(load_research_tables())
  output$research_banner <- renderUI({
    kr <- rt()$key_results
    if (is.null(kr)) return(div(class = "alert alert-warning", "Офіційні результати аналізу ще не згенеровані (outputs/metadata/key_results.json відсутній)."))
    div(class = "alert alert-info",
        sprintf("Зафіксований дослідницький snapshot: %s | Дата відліку: %s | База N = %d | Платних у M3: N = %d",
                kr$snapshot_id, kr$reference_date, kr$n_analysis_base, kr$n_paid_regression))
  })
  output$res_verdicts_dt <- renderDT({
    v <- rt()$verdicts
    validate(need(!is.null(v), "Немає outputs/tables/hypotheses_verdicts.csv"))
    DT::datatable(v, options = list(dom = "t"), rownames = FALSE)
  })
  output$res_rep_plot <- renderPlotly({
    rep <- rt()$replication
    validate(need(!is.null(rep), "Немає replication_table4.csv"))
    a <- rep[rep$sample_variant == "A_all", ]
    a$grp <- paste(a$indie_label, a$mode_group, sep = " / ")
    p <- plot_ly(a, x = ~v1_spearman, y = ~grp, type = "scatter", mode = "markers", name = "Наш Spearman",
                 error_x = list(type = "data", symmetric = FALSE,
                                array = ~(v1_ci_high - v1_spearman), arrayminus = ~(v1_spearman - v1_ci_low)),
                 marker = list(color = STEAM_PALETTE$cyan, size = 10)) |>
      add_markers(x = ~orig_r, y = ~grp, name = "Rizani 2023", marker = list(color = STEAM_PALETTE$amber, symbol = "diamond", size = 11))
    plotly_steam_dark(p, xlab = "Коефіцієнт кореляції", ylab = "", font_size = 14)
  })
  output$res_rob_plot <- renderPlotly({
    rob <- rt()$robustness
    validate(need(!is.null(rob), "Немає robustness_checks.csv"))
    sub <- rob[!is.na(rob$estimate) & rob$spec_id != "R6", ]
    p <- plot_ly(sub, x = ~estimate, y = ~factor(spec_id, levels = rev(spec_id)), type = "scatter", mode = "markers",
                 error_x = list(type = "data", symmetric = FALSE,
                                array = ~(ci_high - estimate), arrayminus = ~(estimate - ci_low)),
                 marker = list(color = STEAM_PALETTE$cyan, size = 9))
    plotly_steam_dark(p, xlab = "Оцінка log1p(price)", ylab = "", font_size = 14)
  })
}

shiny::shinyApp(ui, server)
