# STEAM ANALYTICS — Market Explorer (R Shiny + bslib + Plotly)
# Етап M: інтерактивна аналітика на запечатаних snapshots + контрольована інспекція.
# Запуск: Rscript scripts/steam_analytics.R --stage=dashboard

library(shiny)
library(bslib)
library(plotly)
library(DT)

source(file.path("..", "R", "load_all.R"), encoding = "UTF-8")
source(file.path("..", "R", "chart_theme.R"), encoding = "UTF-8")
source(file.path("R", "helpers.R"), encoding = "UTF-8")

root <- project_root("..")

ui <- bslib::page_navbar(
  title = "STEAM ANALYTICS — Market Explorer",
  fillable = FALSE,
  theme = bslib::bs_theme(
    version = 5,
    bg = STEAM_PALETTE$bg_dark,
    fg = STEAM_PALETTE$text_dark,
    primary = STEAM_PALETTE$cyan,
    secondary = STEAM_PALETTE$amber,
    base_font = bslib::font_google("Inter")
  ),
  sidebar = bslib::sidebar(
    width = 320,
    bg = STEAM_PALETTE$surface_dark,
    radioButtons("app_mode", "Режим даних:",
                 choices = c("Research Mode (зафіксоване дослідження)" = "research",
                             "Live Mode (локальні snapshots / API статус)" = "live"),
                 selected = if (identical(Sys.getenv("STEAM_TEST_MODE", ""), "1")) "live" else "research"),
    selectInput("snapshot_id", "Snapshot:", choices = character()),
    uiOutput("snapshot_info_box"),
    conditionalPanel(
      condition = "input.app_mode == 'live'",
      actionButton("refresh_snapshots", "Оновити список локальних snapshots", class = "btn-outline-info btn-sm w-100 mb-2"),
      actionButton("check_api", "Перевірити доступність Steam API", class = "btn-outline-secondary btn-sm w-100 mb-2"),
      textOutput("live_status")
    ),
    hr(),
    selectInput("genre_filter", "Жанр:", choices = c("Усі" = "all")),
    sliderInput("price_range", "Ціна (USD):", min = 0, max = 100, value = c(0, 100), step = 1),
    sliderInput("year_range", "Рік релізу:", min = 2000, max = 2026, value = c(2000, 2026), step = 1, sep = ""),
    checkboxInput("include_na", "Включати записи з невідомою ціною/роком (NA)", value = FALSE),
    selectInput("indie_filter", "Категорія Indie:", choices = c("Усі" = "all", "Indie" = "indie", "Non-Indie" = "non_indie")),
    selectInput("biz_filter", "Бізнес-модель:", choices = c("Усі" = "all", "Платні (paid)" = "paid", "Безкоштовні (free)" = "free")),
    selectInput("mode_filter", "Ігровий режим:", choices = c("Усі" = "all", "single" = "single", "multi" = "multi", "both" = "both")),
    selectInput("plat_filter", "Платформа:", choices = c("Усі" = "all", "Windows" = "windows", "Mac" = "mac", "Linux" = "linux")),
    actionButton("reset_filters", "Скинути всі фільтри", class = "btn-outline-warning btn-sm w-100 mt-2")
  ),
  bslib::nav_panel(
    "Overview",
    uiOutput("mode_banner"),
    uiOutput("kpi_row"),
    br(),
    bslib::layout_columns(
      col_widths = c(6, 6),
      fill = FALSE,
      bslib::card(min_height = "380px", bslib::card_header("Розподіл базової ціни (платні ігри)"), plotlyOutput("ov_price_hist", height = "340px")),
      bslib::card(min_height = "380px", bslib::card_header("Концентрація популярності (ECDF відгуків)"), plotlyOutput("ov_rev_ecdf", height = "340px"))
    )
  ),
  bslib::nav_panel(
    "Market",
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(bslib::card_header("Топ жанрів у відфільтрованій вибірці"), plotlyOutput("mkt_genres", height = "380px")),
      bslib::card(bslib::card_header("Динаміка виходів ігор за роками"), plotlyOutput("mkt_years", height = "380px"))
    )
  ),
  bslib::nav_panel(
    "Popularity",
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(bslib::card_header("Ціна vs Відгуки (log1p шкала, Indie vs Non-Indie)"), plotlyOutput("pop_scatter", height = "420px")),
      bslib::card(bslib::card_header("Indie vs Non-Indie за режимами"), plotlyOutput("pop_modes", height = "420px"))
    )
  ),
  bslib::nav_panel(
    "Game Explorer",
    bslib::card(
      fill = FALSE,
      bslib::card_header(textOutput("explorer_header")),
      div(style = "width: 100%; overflow-x: auto;", DTOutput("games_table"))
    )
  ),
  bslib::nav_panel(
    "Research",
    bslib::card(
      fill = FALSE,
      bslib::card_header("Зафіксовані результати дослідження (глобальні фільтри бокової панелі не змінюють таблиці висновків)"),
      uiOutput("research_banner"),
      h5("Вердикти гіпотез H1–H3"),
      div(class = "mb-3", style = "width: 100%; overflow-x: auto;", DTOutput("res_verdicts_dt")),
      bslib::layout_columns(
        col_widths = c(6, 6),
        fill = FALSE,
        bslib::card(min_height = "380px", bslib::card_header("Реплікація Table 4 (Spearman, 95% ДІ)"), plotlyOutput("res_rep_plot", height = "340px")),
        bslib::card(min_height = "380px", bslib::card_header("Стійкість OLS-оцінок log1p(price) (без NB R6)"), plotlyOutput("res_rob_plot", height = "340px"))
      )
    )
  )
)

server <- function(input, output, session) {
  snaps_rv <- reactiveVal(dashboard_load_snapshot_list(root))
  live_msg <- reactiveVal("Локальний режим перегляду. Новий збір із дашборду вимкнено.")

  # Якщо передано STEAM_SNAPSHOT_DIR у тестовому режимі, додаємо його в список для ізольованого QA
  all_snapshots <- reactive({
    sn <- snaps_rv()
    env_snap <- Sys.getenv("STEAM_SNAPSHOT_DIR", "")
    if (nzchar(env_snap) && dir.exists(file.path(env_snap)) && file.exists(file.path(env_snap, "manifest.json"))) {
      mf <- tryCatch(jsonlite::fromJSON(file.path(env_snap, "manifest.json"), simplifyVector = FALSE), error = function(e) NULL)
      if (!is.null(mf)) {
        id <- mf$snapshot_id %||% basename(env_snap)
        if (!id %in% sn$snapshot_id) {
          extra <- data.frame(
            snapshot_id = id,
            path = normalizePath(env_snap, winslash = "/", mustWork = FALSE),
            snapshot_kind = mf$snapshot_kind %||% "test_fixture",
            is_research_ready = isTRUE(mf$is_research_ready),
            reference_date = mf$collection_period$reference_date %||% "",
            last_utc = mf$collection_period$last_utc %||% "",
            n_rows = as.integer(mf$sample$n_rows %||% NA_integer_),
            n_analysis_base = as.integer(mf$sample$n_analysis_base %||% NA_integer_),
            stringsAsFactors = FALSE
          )
          sn <- rbind(extra, sn)
        }
      }
    }
    sn
  })

  observe({
    sn <- all_snapshots()
    if (nrow(sn) == 0L) {
      updateSelectInput(session, "snapshot_id", choices = c("Немає жодного snapshot" = ""), selected = "")
      return()
    }
    if (identical(input$app_mode, "research")) {
      sub <- sn[sn$is_research_ready, , drop = FALSE]
      if (nrow(sub) == 0L) {
        updateSelectInput(session, "snapshot_id", choices = c("Основне дослідження ще не завершено" = ""), selected = "")
      } else {
        choices <- stats::setNames(sub$snapshot_id, paste0(sub$snapshot_id, " (", sub$reference_date, ")"))
        updateSelectInput(session, "snapshot_id", choices = choices, selected = sub$snapshot_id[1])
      }
    } else {
      choices <- stats::setNames(sn$snapshot_id, paste0(sn$snapshot_id, " [", sn$snapshot_kind, "]"))
      updateSelectInput(session, "snapshot_id", choices = choices, selected = sn$snapshot_id[1])
    }
  })

  observeEvent(input$refresh_snapshots, {
    sn <- dashboard_load_snapshot_list(root)
    snaps_rv(sn)
    lk <- dashboard_collection_lock_info(root)
    lock_note <- if (isTRUE(lk$locked)) sprintf(" | Активний збір PID=%s (%s): запуск нового збору заблоковано.", lk$pid, lk$stage) else ""
    live_msg(sprintf("Оновлено список локальних snapshots (%s UTC): знайдено %d.%s", utc_iso(), nrow(sn), lock_note))
  })

  observeEvent(input$check_api, {
    cfg <- load_config(file.path(root, "config", "collection.yml"))
    probe_ok <- tryCatch({
      ctx <- new_http_context(cfg)
      r <- fetch_current_players(ctx, 730L)
      identical(r$status, "ok")
    }, error = function(e) FALSE)
    if (probe_ok) {
      live_msg(sprintf("Перевірка Steam API (%s UTC): доступний; опубліковане дослідження залишається незмінним.", utc_iso()))
    } else {
      live_msg(sprintf("Перевірка Steam API (%s UTC): мережа або Steam недоступні — працюємо на збережених даних.", utc_iso()))
    }
  })
  output$live_status <- renderText(live_msg())

  active_snapshot <- reactive({
    sn <- all_snapshots()
    if (identical(input$app_mode, "research")) {
      sn <- sn[sn$is_research_ready %in% TRUE, , drop = FALSE]
    }
    sid <- input$snapshot_id
    if (is.null(sid) || !nzchar(sid) || nrow(sn) == 0L) return(NULL)
    row <- sn[sn$snapshot_id == sid, , drop = FALSE]
    if (nrow(row) == 0L) NULL else row[1, , drop = FALSE]
  })

  games_state <- reactive({
    row <- active_snapshot()
    if (is.null(row)) {
      msg <- if (identical(input$app_mode, "research")) {
        "Основне дослідження ще не завершено (дослідницьких snapshots ще немає)."
      } else {
        "Локальних snapshots ще не знайдено."
      }
      return(list(ok = FALSE, reason = msg, df = data.frame()))
    }
    tryCatch({
      df <- read_snapshot_games(row$path, verify = TRUE)
      df <- df[df$in_analysis_base %in% TRUE, , drop = FALSE]
      df$release_year <- suppressWarnings(as.integer(format(df$release_date, "%Y")))
      list(ok = TRUE, reason = "OK", df = df)
    }, error = function(e) {
      list(ok = FALSE, reason = paste("Помилка цілісності snapshot:", conditionMessage(e)), df = data.frame())
    })
  })

  games_raw <- reactive(games_state()$df)

  observeEvent(games_raw(), {
    df <- games_raw()
    if (nrow(df) == 0L) return()
    g_cols <- names(df)[grepl("^genre_", names(df))]
    g_names <- sub("^genre_", "", g_cols)
    updateSelectInput(session, "genre_filter", choices = c("Усі" = "all", stats::setNames(g_cols, g_names)), selected = "all")
    p_vals <- df$price_usd[!is.na(df$price_usd) & is.finite(df$price_usd)]
    p_max <- if (length(p_vals)) max(1, ceiling(max(p_vals))) else 100
    updateSliderInput(session, "price_range", min = 0, max = p_max, value = c(0, p_max))
    yrs <- df$release_year[!is.na(df$release_year)]
    if (length(yrs)) {
      updateSliderInput(session, "year_range", min = min(yrs), max = max(yrs), value = c(min(yrs), max(yrs)))
    }
  })

  observeEvent(input$reset_filters, {
    df <- games_raw()
    updateSelectInput(session, "genre_filter", selected = "all")
    updateSelectInput(session, "indie_filter", selected = "all")
    updateSelectInput(session, "biz_filter", selected = "all")
    updateSelectInput(session, "mode_filter", selected = "all")
    updateSelectInput(session, "plat_filter", selected = "all")
    updateCheckboxInput(session, "include_na", value = FALSE)
    if (nrow(df) > 0L) {
      p_vals <- df$price_usd[!is.na(df$price_usd) & is.finite(df$price_usd)]
      p_max <- if (length(p_vals)) max(1, ceiling(max(p_vals))) else 100
      updateSliderInput(session, "price_range", value = c(0, p_max))
      yrs <- df$release_year[!is.na(df$release_year)]
      if (length(yrs)) updateSliderInput(session, "year_range", value = c(min(yrs), max(yrs)))
    }
  })

  filtered_games <- reactive({
    df <- games_raw()
    dashboard_filter_games(
      df,
      genre = input$genre_filter,
      price_range = input$price_range,
      year_range = input$year_range,
      indie = input$indie_filter,
      biz = input$biz_filter,
      mode = input$mode_filter,
      plat = input$plat_filter,
      include_na = isTRUE(input$include_na)
    )
  })

  output$snapshot_info_box <- renderUI({
    row <- active_snapshot()
    if (is.null(row)) {
      return(div(class = "small text-warning mb-2", "Snapshot не обрано / не готовий."))
    }
    div(class = "small text-info mb-2",
        sprintf("Тип: %s | Дата даних: %s | В базі: %s",
                row$snapshot_kind, row$last_utc, fmt_int(row$n_analysis_base)))
  })

  output$mode_banner <- renderUI({
    st <- games_state()
    if (!st$ok) {
      return(div(class = "alert alert-warning", st$reason))
    }
    df <- st$df
    miss_notes <- character()
    if (all(is.na(df$current_players))) miss_notes <- c(miss_notes, "current_players відсутній")
    if (all(is.na(df$n_platforms))) miss_notes <- c(miss_notes, "повні платформи відсутні")
    if (identical(Sys.getenv("STEAM_TEST_MODE", ""), "1")) {
      return(div(class = "alert alert-danger", "TEST DATA — NOT RESEARCH RESULTS (тестовий режим QA)."))
    }
    if (length(miss_notes)) {
      return(div(class = "alert alert-secondary", paste("Необов'язкові характеристики недоступні:", paste(miss_notes, collapse = "; "))))
    }
    NULL
  })

  output$kpi_row <- renderUI({
    st <- games_state()
    validate(need(st$ok, st$reason))
    df <- filtered_games()
    sn <- active_snapshot()
    ref_txt <- if (!is.null(sn)) sn$last_utc else "—"
    paid_p <- df$price_usd[df$price_status == "paid" & !is.na(df$price_usd)]
    med_p <- if (length(paid_p)) stats::median(paid_p) else NA_real_
    rev_v <- df$total_reviews[!is.na(df$total_reviews)]
    med_r <- if (length(rev_v)) stats::median(rev_v) else NA_real_
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      fill = FALSE,
      bslib::value_box("Знайдено ігор", fmt_int(nrow(df)), theme = "primary"),
      bslib::value_box("Медіана ціни (платні)", if (is.finite(med_p)) fmt_usd(med_p) else "—", theme = "info"),
      bslib::value_box("Медіана відгуків", if (is.finite(med_r)) fmt_int(med_r) else "—", theme = "secondary"),
      bslib::value_box("Фактичний час даних (UTC)",
                       tags$div(style = "font-size: 0.95rem; line-height: 1.25;",
                                tags$div(substr(ref_txt, 1, 10)),
                                tags$small(class = "opacity-75", substr(ref_txt, 12, nchar(ref_txt)))),
                       theme = "dark")
    )
  })

  output$ov_price_hist <- renderPlotly({
    st <- games_state(); validate(need(st$ok, st$reason))
    df <- filtered_games()
    paid <- df[df$price_status == "paid" & !is.na(df$price_usd), ]
    validate(need(nrow(paid) > 0, "Немає платних ігор за обраними фільтрами"))
    p <- plot_ly(paid, x = ~price_usd, type = "histogram", marker = list(color = STEAM_PALETTE$paid))
    plotly_steam_dark(p, xlab = "Базова ціна (USD)", ylab = "Кількість ігор", font_size = 14)
  })

  output$ov_rev_ecdf <- renderPlotly({
    st <- games_state(); validate(need(st$ok, st$reason))
    df <- filtered_games()
    validate(need(nrow(df) > 0, "Немає ігор за обраними фільтрами"))
    x <- sort(log1p(df$total_reviews))
    y <- seq_along(x) / length(x)
    p <- plot_ly(x = x, y = y, type = "scatter", mode = "lines", line = list(color = STEAM_PALETTE$amber, width = 3))
    plotly_steam_dark(p, xlab = "log1p(total_reviews)", ylab = "Кумулятивна частка", font_size = 14)
  })

  output$mkt_genres <- renderPlotly({
    st <- games_state(); validate(need(st$ok, st$reason))
    df <- filtered_games()
    validate(need(nrow(df) > 0, "Немає ігор за обраними фільтрами"))
    g_cols <- names(df)[grepl("^genre_", names(df))]
    cnts <- vapply(g_cols, function(c) sum(df[[c]] %in% TRUE), integer(1))
    gd <- data.frame(genre = sub("^genre_", "", g_cols), n = unname(cnts))
    gd <- gd[gd$n > 0, , drop = FALSE]
    validate(need(nrow(gd) > 0, "Жанри відсутні у відфільтрованій вибірці"))
    gd <- gd[order(gd$n), ]
    p <- plot_ly(gd, x = ~n, y = ~factor(genre, levels = genre), type = "bar", orientation = "h",
                 marker = list(color = STEAM_PALETTE$cyan))
    plotly_steam_dark(p, xlab = "Кількість ігор", ylab = "", font_size = 14)
  })

  output$mkt_years <- renderPlotly({
    st <- games_state(); validate(need(st$ok, st$reason))
    df <- filtered_games()
    yrs <- df$release_year[!is.na(df$release_year)]
    validate(need(length(yrs) > 0, "Немає розібраних дат релізу"))
    yt <- as.data.frame(table(year = yrs))
    p <- plot_ly(yt, x = ~year, y = ~Freq, type = "bar", marker = list(color = STEAM_PALETTE$blue))
    plotly_steam_dark(p, xlab = "Рік релізу", ylab = "Ігор", font_size = 14)
  })

  output$pop_scatter <- renderPlotly({
    st <- games_state(); validate(need(st$ok, st$reason))
    df <- filtered_games()
    sub <- df[!is.na(df$price_usd) & !is.na(df$genre_indie), ]
    validate(need(nrow(sub) > 0, "Немає даних із відомою ціною та тегом Indie"))
    if (nrow(sub) > 2500) sub <- sub[with_local_seed(1L, sample.int(nrow(sub), 2500)), ]
    sub$indie_lbl <- ifelse(sub$genre_indie, "Indie", "Non-Indie")
    p <- plot_ly(sub, x = ~log1p(price_usd), y = ~log1p(total_reviews), color = ~indie_lbl,
                 colors = c("Indie" = STEAM_PALETTE$indie, "Non-Indie" = STEAM_PALETTE$non_indie),
                 text = ~paste0(name, "<br>$", price_usd, " | відгуків: ", total_reviews),
                 type = "scatter", mode = "markers", marker = list(opacity = 0.55, size = 6))
    plotly_steam_dark(p, xlab = "log1p(price_usd)", ylab = "log1p(total_reviews)", font_size = 14)
  })

  output$pop_modes <- renderPlotly({
    st <- games_state(); validate(need(st$ok, st$reason))
    df <- filtered_games()
    sub <- df[!is.na(df$mode_group) & !is.na(df$genre_indie), ]
    validate(need(nrow(sub) > 0, "Немає ігор із визначеним режимом"))
    sub$indie_lbl <- ifelse(sub$genre_indie, "Indie", "Non-Indie")
    p <- plot_ly(sub, x = ~mode_group, y = ~log1p(total_reviews), color = ~indie_lbl,
                 colors = c("Indie" = STEAM_PALETTE$indie, "Non-Indie" = STEAM_PALETTE$non_indie),
                 type = "box") |> layout(boxmode = "group")
    plotly_steam_dark(p, xlab = "Режим", ylab = "log1p(total_reviews)", font_size = 14)
  })

  output$explorer_header <- renderText({
    sprintf("Таблиця ігор (знайдено: %s)", fmt_int(nrow(filtered_games())))
  })

  output$games_table <- renderDT({
    st <- games_state(); validate(need(st$ok, st$reason))
    df <- filtered_games()
    cols <- intersect(c("appid", "name", "price_status", "price_usd", "total_reviews", "positive_share",
                        "age_years", "mode_group", "genres", "n_platforms", "current_players"), names(df))
    tbl <- df[, cols, drop = FALSE]
    if ("price_usd" %in% names(tbl)) tbl$price_usd <- round(tbl$price_usd, 2)
    if ("positive_share" %in% names(tbl)) tbl$positive_share <- round(tbl$positive_share, 3)
    if ("age_years" %in% names(tbl)) tbl$age_years <- round(tbl$age_years, 2)
    DT::datatable(tbl, class = "compact stripe nowrap",
                  options = list(pageLength = 15, scrollX = TRUE, autoWidth = FALSE), rownames = FALSE)
  })

  matched_research <- reactive({
    row <- active_snapshot()
    if (is.null(row) || (identical(input$app_mode, "research") && !isTRUE(row$is_research_ready))) {
      return(list(ok = FALSE, reason = if (identical(input$app_mode, "research")) {
        "Основне дослідження ще не завершено."
      } else {
        "Оберіть snapshot для зіставлення з науковими результатами."
      }))
    }
    dashboard_load_matched_research(root, row$snapshot_id, app_mode = input$app_mode)
  })

  output$research_banner <- renderUI({
    mr <- matched_research()
    if (!mr$ok) {
      return(div(class = "alert alert-warning", mr$reason))
    }
    kr <- mr$analysis$key_results
    cls <- if (isTRUE(mr$analysis$manifest$is_test_mode)) "alert alert-danger" else "alert alert-info"
    div(class = cls,
        sprintf("%sЗафіксований snapshot: %s | Run: %s | Дата відліку: %s | База N = %d | У M3 N = %d. Фільтри ліворуч не змінюють зафіксовані таблиці.",
                if (isTRUE(mr$analysis$manifest$is_test_mode)) "TEST DATA — NOT RESEARCH RESULTS | " else "",
                kr$snapshot_id, kr$analysis_run_id, kr$reference_date, kr$n_analysis_base, kr$n_paid_regression))
  })

  output$res_verdicts_dt <- renderDT({
    mr <- matched_research(); validate(need(mr$ok, mr$reason))
    DT::datatable(
      mr$analysis$verdicts,
      class = "compact stripe",
      options = list(
        dom = "t",
        autoWidth = FALSE,
        columnDefs = list(
          list(width = "60px", targets = 0),
          list(width = "24%", targets = c(1, 2, 4)),
          list(width = "16%", targets = 3)
        )
      ),
      rownames = FALSE
    )
  })

  output$res_rep_plot <- renderPlotly({
    mr <- matched_research(); validate(need(mr$ok, mr$reason))
    rep <- mr$analysis$replication
    a <- rep[rep$sample_variant == "A_all" & is.finite(rep$v1_spearman), ]
    validate(need(nrow(a) > 0, "Недостатньо груп для графіка реплікації"))
    a$grp <- paste(a$indie_label, a$mode_group, sep = " / ")
    p <- plot_ly(a, x = ~v1_spearman, y = ~grp, type = "scatter", mode = "markers", name = "Наш Spearman",
                 error_x = list(type = "data", symmetric = FALSE,
                                array = ~(v1_ci_high - v1_spearman), arrayminus = ~(v1_spearman - v1_ci_low)),
                 marker = list(color = STEAM_PALETTE$cyan, size = 10)) |>
      add_markers(x = ~orig_r, y = ~grp, name = "Rizani 2023", marker = list(color = STEAM_PALETTE$amber, symbol = "diamond", size = 11))
    plotly_steam_dark(p, xlab = "Коефіцієнт кореляції", ylab = "", font_size = 13) |>
      plotly::layout(
        margin = list(l = 140, r = 20, t = 40, b = 60),
        legend = list(orientation = "h", x = 0, y = -0.22)
      )
  })

  output$res_rob_plot <- renderPlotly({
    mr <- matched_research(); validate(need(mr$ok, mr$reason))
    rob <- mr$analysis$robustness
    sub <- rob[rob$scale_comparable_ols %in% TRUE & rob$exec_status == "SUCCESS" & is.finite(rob$estimate), ]
    validate(need(nrow(sub) > 0, "Немає успішних OLS-перевірок"))
    p <- plot_ly(sub, x = ~estimate, y = ~factor(spec_id, levels = rev(spec_id)), type = "scatter", mode = "markers",
                 error_x = list(type = "data", symmetric = FALSE,
                                array = ~(ci_high - estimate), arrayminus = ~(estimate - ci_low)),
                 marker = list(color = STEAM_PALETTE$cyan, size = 9))
    plotly_steam_dark(p, xlab = "Оцінка log1p(price)", ylab = "", font_size = 14)
  })
}

shiny::shinyApp(ui, server)
