# Робочий простір 01: Market Overview — інтерактивний аналіз зафіксованої наукової вибірки 10 000 ігор.

market_overview_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "si-scope-banner",
      strong("Наукова вибірка дослідження: "),
      textOutput(ns("scope_note"), inline = TRUE),
      " · Це не весь каталог Steam; зовнішні запити не змінюють цей датасет."
    ),
    bslib::layout_sidebar(
      fillable = FALSE,
      sidebar = bslib::sidebar(
        width = 275,
        bg = "#1C1C21",
        h6("Фільтри вибірки 10 000", class = "text-uppercase text-muted mb-2"),
        si_select_input(ns("genre"), "Жанр:", choices = c("Усі" = "all")),
        sliderInput(ns("price_range"), "Базова ціна (USD):", min = 0, max = 100, value = c(0, 100), step = 1),
        sliderInput(ns("year_range"), "Рік релізу:", min = 2000, max = 2026, value = c(2000, 2026), step = 1, sep = ""),
        si_select_input(ns("indie"), "Сегмент Indie:", choices = c("Усі" = "all", "Лише Indie" = "indie", "Без тегу Indie" = "non_indie")),
        si_select_input(ns("biz"), "Модель монетизації:", choices = c("Усі" = "all", "Платні (paid)" = "paid", "Безкоштовні (F2P)" = "free")),
        si_select_input(ns("mode"), "Режим гри:", choices = c("Усі" = "all", "Одиночний (single)" = "single", "Мережевий (multi)" = "multi", "Обидва (both)" = "both")),
        si_select_input(ns("plat"), "Платформа:", choices = c("Усі" = "all", "Windows" = "windows", "macOS" = "mac", "Linux" = "linux")),
        checkboxInput(ns("include_na"), "Включати записи з NA ціною/роком", value = FALSE),
        actionButton(ns("reset"), "Скинути фільтри", class = "btn btn-outline-warning btn-sm w-100 mt-1")
      ),
      uiOutput(ns("kpi_cards")),
      bslib::layout_columns(
        col_widths = c(6, 6), fill = FALSE,
        bslib::card(bslib::card_header("Розподіл базової ціни (платні ігри)"), plotlyOutput(ns("p_price"), height = "310px")),
        bslib::card(bslib::card_header("Концентрація відгуків (ECDF) і частка верхнього 1%"), plotlyOutput(ns("p_rev_ecdf"), height = "310px"))
      ),
      br(),
      bslib::layout_columns(
        col_widths = c(6, 6), fill = FALSE,
        bslib::card(bslib::card_header("Зв'язок ціни та відгуків (log-шкали)"), plotlyOutput(ns("p_scatter"), height = "330px")),
        bslib::card(bslib::card_header("Топ жанрів у відфільтрованій вибірці"), plotlyOutput(ns("p_genres"), height = "330px"))
      ),
      br(),
      bslib::layout_columns(
        col_widths = c(4, 4, 4), fill = FALSE,
        bslib::card(bslib::card_header("Динаміка виходів за роками"), plotlyOutput(ns("p_years"), height = "290px")),
        bslib::card(bslib::card_header("Indie vs Non-Indie · F2P vs Paid"), plotlyOutput(ns("p_segments"), height = "290px")),
        bslib::card(bslib::card_header("Платформи, режими та частка позитивних оцінок"), plotlyOutput(ns("p_plat_pos"), height = "290px"))
      )
    )
  )
}

market_overview_server <- function(id, ctx_rv) {
  moduleServer(id, function(input, output, session) {
    base_df <- reactive({
      ctx <- ctx_rv()
      req(isTRUE(ctx$ok))
      ctx$games
    })

    observeEvent(base_df(), {
      df <- base_df()
      g_cols <- names(df)[grepl("^genre_", names(df))]
      g_lbls <- tools::toTitleCase(gsub("_", " ", sub("^genre_", "", g_cols)))
      updateSelectInput(session, "genre", choices = c("Усі" = "all", stats::setNames(g_cols, g_lbls)), selected = "all")
      p_vals <- df$price_usd[is.finite(df$price_usd)]
      p_max <- if (length(p_vals)) max(1, ceiling(max(p_vals))) else 100
      updateSliderInput(session, "price_range", min = 0, max = p_max, value = c(0, p_max))
      yrs <- df$release_year[is.finite(df$release_year)]
      if (length(yrs)) updateSliderInput(session, "year_range", min = min(yrs), max = max(yrs), value = c(min(yrs), max(yrs)))
    }, ignoreInit = FALSE)

    observeEvent(input$reset, {
      df <- base_df()
      updateSelectInput(session, "genre", selected = "all")
      updateSelectInput(session, "indie", selected = "all")
      updateSelectInput(session, "biz", selected = "all")
      updateSelectInput(session, "mode", selected = "all")
      updateSelectInput(session, "plat", selected = "all")
      updateCheckboxInput(session, "include_na", value = FALSE)
      p_vals <- df$price_usd[is.finite(df$price_usd)]
      p_max <- if (length(p_vals)) max(1, ceiling(max(p_vals))) else 100
      updateSliderInput(session, "price_range", value = c(0, p_max))
      yrs <- df$release_year[is.finite(df$release_year)]
      if (length(yrs)) updateSliderInput(session, "year_range", value = c(min(yrs), max(yrs)))
    })

    filtered <- reactive({
      dashboard_filter_games(
        base_df(),
        genre = input$genre, price_range = input$price_range, year_range = input$year_range,
        indie = input$indie, biz = input$biz, mode = input$mode, plat = input$plat,
        include_na = isTRUE(input$include_na)
      )
    })

    output$scope_note <- renderText({
      ctx <- ctx_rv()
      if (!isTRUE(ctx$ok)) return("дані не завантажені")
      sprintf("зріз %s (%s ігор у базі)", ctx$snapshot_id, fmt_int(nrow(ctx$games)))
    })

    output$kpi_cards <- renderUI({
      df <- filtered()
      n_f <- nrow(df)
      paid_p <- df$price_usd[df$price_status == "paid" & is.finite(df$price_usd) & df$price_usd > 0]
      med_p <- if (length(paid_p)) stats::median(paid_p) else NA_real_
      rev_v <- sort(df$total_reviews[is.finite(df$total_reviews)])
      med_r <- if (length(rev_v)) stats::median(rev_v) else NA_real_
      top1_s <- if (length(rev_v) >= 100 && sum(rev_v) > 0) {
        sum(rev_v[seq(floor(length(rev_v) * 0.99) + 1L, length(rev_v))]) / sum(rev_v)
      } else NA_real_
      f2p_pct <- if (n_f > 0) mean(df$is_free %in% TRUE) else NA_real_
      pos_med <- if (n_f > 0 && any(is.finite(df$positive_share))) stats::median(df$positive_share, na.rm = TRUE) else NA_real_

      div(
        class = "si-kpi-grid",
        si_kpi_tile("Ігор у вибірці", fmt_int(n_f), sprintf("із %s у базі", fmt_int(nrow(base_df()))), "lime"),
        si_kpi_tile("Медіанна ціна (USD)", fmt_usd(med_p), sprintf("F2P: %s", fmt_pct(f2p_pct)), "uv"),
        si_kpi_tile("Медіана відгуків", fmt_int(med_r), if (is.finite(top1_s)) sprintf("Топ-1%% = %s відгуків", fmt_pct(top1_s)) else "Концентрація", "cyan"),
        si_kpi_tile("Медіана позитивних", fmt_pct(pos_med), sprintf("Indie: %s", fmt_pct(if (n_f) mean(df$genre_indie %in% TRUE) else NA_real_)), "amber")
      )
    })

    output$p_price <- renderPlotly({
      df <- filtered()
      p <- df$price_usd[df$price_status == "paid" & is.finite(df$price_usd) & df$price_usd > 0]
      validate(need(length(p) > 0, "Немає платних ігор із відомою ціною"))
      pl <- plot_ly(x = p[p <= 100], type = "histogram", nbinsx = 30, marker = list(color = "#7955E8"))
      plotly_intel_dark(pl, xlab = "Базова ціна (USD, до $100)", ylab = "Кількість ігор")
    })

    output$p_rev_ecdf <- renderPlotly({
      df <- filtered()
      r <- df$total_reviews[is.finite(df$total_reviews)]
      validate(need(length(r) > 0, "Немає даних про відгуки"))
      x <- log1p(sort(r)); y <- seq_along(x) / length(x)
      if (length(x) > 1200) { idx <- round(seq(1, length(x), length.out = 1200)); x <- x[idx]; y <- y[idx] }
      pl <- plot_ly(x = x, y = y, type = "scatter", mode = "lines", line = list(color = "#C9F54A", width = 2.5))
      plotly_intel_dark(pl, xlab = "log1p(відгуки)", ylab = "Кумулятивна частка ігор")
    })

    output$p_scatter <- renderPlotly({
      df <- filtered()
      sub <- df[df$price_status == "paid" & is.finite(df$price_usd) & df$price_usd > 0 & is.finite(df$total_reviews), ]
      validate(need(nrow(sub) > 10, "Замало платних ігор"))
      if (nrow(sub) > 2000) sub <- sub[sample(seq_len(nrow(sub)), 2000), ]
      sub$seg <- ifelse(sub$genre_indie %in% TRUE, "Indie", "Без тегу Indie")
      pl <- plot_ly(sub, x = ~log1p(price_usd), y = ~log1p(total_reviews), color = ~seg,
                    colors = c("Indie" = "#F59E0B", "Без тегу Indie" = "#7955E8"),
                    text = ~paste0(name, "<br>$", price_usd, " · відгуків: ", total_reviews),
                    type = "scatter", mode = "markers", marker = list(opacity = 0.55, size = 6))
      plotly_intel_dark(pl, xlab = "log1p(ціна USD)", ylab = "log1p(відгуки)")
    })

    output$p_genres <- renderPlotly({
      df <- filtered(); validate(need(nrow(df) > 0, "Немає записів"))
      g_cols <- names(df)[grepl("^genre_", names(df))]
      cnt <- vapply(g_cols, function(c) sum(df[[c]] %in% TRUE, na.rm = TRUE), integer(1))
      gdf <- data.frame(genre = tools::toTitleCase(gsub("_", " ", sub("^genre_", "", g_cols))), n = cnt, stringsAsFactors = FALSE)
      gdf <- utils::head(gdf[order(-gdf$n), ], 10L)
      gdf$genre <- factor(gdf$genre, levels = rev(gdf$genre))
      pl <- plot_ly(gdf, x = ~n, y = ~genre, type = "bar", orientation = "h", marker = list(color = "#38BDF8"))
      plotly_intel_dark(pl, xlab = "Кількість ігор", ylab = "")
    })

    output$p_years <- renderPlotly({
      df <- filtered()
      yrs <- df$release_year[is.finite(df$release_year)]
      validate(need(length(yrs) > 0, "Немає дат релізу"))
      yt <- as.data.frame(table(year = yrs), stringsAsFactors = FALSE)
      yt$year <- as.integer(yt$year)
      pl <- plot_ly(yt, x = ~year, y = ~Freq, type = "bar", marker = list(color = "#7955E8"))
      plotly_intel_dark(pl, xlab = "Рік релізу", ylab = "Ігор")
    })

    output$p_segments <- renderPlotly({
      df <- filtered(); validate(need(nrow(df) > 0, "Немає записів"))
      df$ind_lbl <- ifelse(df$genre_indie %in% TRUE, "Indie", "Non-Indie")
      df$biz_lbl <- ifelse(df$is_free %in% TRUE, "F2P", "Платні")
      tab <- as.data.frame(table(ind = df$ind_lbl, biz = df$biz_lbl), stringsAsFactors = FALSE)
      pl <- plot_ly(tab, x = ~ind, y = ~Freq, color = ~biz, colors = c("F2P" = "#C9F54A", "Платні" = "#7955E8"), type = "bar") |>
        plotly::layout(barmode = "stack")
      plotly_intel_dark(pl, xlab = "Сегмент", ylab = "Ігор")
    })

    output$p_plat_pos <- renderPlotly({
      df <- filtered(); validate(need(nrow(df) > 0, "Немає записів"))
      sub <- df[!is.na(df$mode_group) & is.finite(df$positive_share), ]
      validate(need(nrow(sub) > 5, "Немає даних режиму й оцінок"))
      pl <- plot_ly(sub, x = ~mode_group, y = ~(100 * positive_share), type = "box",
                    marker = list(color = "#C9F54A"), line = list(color = "#C9F54A"))
      plotly_intel_dark(pl, xlab = "Режим гри", ylab = "Позитивні відгуки (%)")
    })
  })
}
