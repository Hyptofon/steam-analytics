# Робочий простір 01: Market Overview — інтерактивний аналіз зафіксованої наукової вибірки 10 000 ігор.

si_chart_desc <- function(txt) {
  div(class = "si-chart-desc", txt)
}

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
        sliderInput(ns("price_range"), "Базова ціна (USD):", min = 0, max = 200, value = c(0, 200), step = 1),
        sliderInput(ns("year_range"), "Рік релізу:", min = 2006, max = 2026, value = c(2006, 2026), step = 1, sep = ""),
        si_select_input(ns("indie"), "Сегмент Indie:", choices = c("Усі" = "all", "Лише Indie" = "indie", "Без тегу Indie" = "non_indie")),
        si_select_input(ns("biz"), "Модель монетизації:", choices = c("Усі" = "all", "Платні (paid)" = "paid", "Безкоштовні (F2P)" = "free")),
        si_select_input(ns("mode"), "Режим гри:", choices = c("Усі" = "all", "Одиночний (single)" = "single", "Мережевий (multi)" = "multi", "Обидва (both)" = "both")),
        si_select_input(ns("plat"), "Платформа:", choices = c("Усі" = "all", "Windows" = "windows", "macOS" = "mac", "Linux" = "linux")),
        checkboxInput(ns("include_na"), "Включати записи з NA ціною/роком", value = FALSE),
        actionButton(ns("reset"), "Скинути фільтри", class = "btn btn-outline-warning btn-sm w-100 mt-1")
      ),
      uiOutput(ns("active_filters_bar")),
      uiOutput(ns("kpi_cards")),
      bslib::layout_columns(
        col_widths = c(6, 6), fill = FALSE,
        bslib::card(
          bslib::card_header("Розподіл базової ціни (платні ігри)"),
          si_chart_desc("Скільки платних ігор потрапляє в кожен ціновий діапазон (без урахування F2P). Пунктир показує медіану ціни."),
          plotlyOutput(ns("p_price"), height = "300px")
        ),
        bslib::card(
          bslib::card_header("Масштаб популярності: кошики за кількістю відгуків"),
          si_chart_desc("Розподіл ігор за реальним числом відгуків: видно перекіс Steam — більшість ігор мають <100 відгуків, тоді як топ-хіти акумулюють основну частку оцінок."),
          plotlyOutput(ns("p_rev_ecdf"), height = "300px")
        )
      ),
      br(),
      bslib::layout_columns(
        col_widths = c(6, 6), fill = FALSE,
        bslib::card(
          bslib::card_header("Ціна vs популярність (платні ігри, лог-шкала відгуків)"),
          si_chart_desc("Кожна точка — платна гра (вісь X — базова ціна у $, вісь Y — реальна кількість відгуків у логарифмічній шкалі). Колір розрізняє Indie та Non-Indie."),
          plotlyOutput(ns("p_scatter"), height = "320px")
        ),
        bslib::card(
          bslib::card_header(textOutput(ns("genres_title"), inline = TRUE)),
          si_chart_desc("Ігри Steam зазвичай мають кілька жанрових тегів. Показано найпоширеніші жанри у поточній вибірці (нульові категорії приховані; при виборі жанру — супутні теги)."),
          plotlyOutput(ns("p_genres"), height = "320px")
        )
      ),
      br(),
      bslib::layout_columns(
        col_widths = c(4, 4, 4), fill = FALSE,
        bslib::card(
          bslib::card_header("Динаміка виходів за роками"),
          si_chart_desc("Кількість релізів у поточній вибірці по роках виходу в Steam."),
          plotlyOutput(ns("p_years"), height = "285px")
        ),
        bslib::card(
          bslib::card_header("Сегменти: Indie vs Non-Indie · F2P vs Платні"),
          si_chart_desc("Структура вибірки за типом розробки (Indie / Non-Indie) і монетизацією (F2P / Платні)."),
          plotlyOutput(ns("p_segments"), height = "285px")
        ),
        bslib::card(
          bslib::card_header("Підтримка платформ і медіана схвалення"),
          si_chart_desc("Кількість ігор та % охоплення ОС (Windows, macOS, Linux); підписи й підказки також показують медіанний % позитивних відгуків."),
          plotlyOutput(ns("p_plat_pos"), height = "285px")
        )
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
      p_max <- if (length(p_vals)) max(1, ceiling(max(p_vals))) else 200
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
      p_max <- if (length(p_vals)) max(1, ceiling(max(p_vals))) else 200
      updateSliderInput(session, "price_range", value = c(0, p_max))
      yrs <- df$release_year[is.finite(df$release_year)]
      if (length(yrs)) updateSliderInput(session, "year_range", value = c(min(yrs), max(yrs)))
    })

    filtered <- reactive({
      dashboard_filter_games(
        base_df(),
        genre = input$genre %||% "all",
        price_range = input$price_range,
        year_range = input$year_range,
        indie = input$indie %||% "all",
        biz = input$biz %||% "all",
        mode = input$mode %||% "all",
        plat = input$plat %||% "all",
        include_na = isTRUE(input$include_na)
      )
    })

    output$scope_note <- renderText({
      ctx <- ctx_rv()
      if (!isTRUE(ctx$ok)) return("дані не завантажені")
      date <- as.Date(ctx$analysis$key_results$reference_date %||% NA_character_, format = "%Y-%m-%d")
      label <- if (is.na(date)) "зріз Steam" else paste("зріз Steam від", format(date, "%d.%m.%Y"))
      sprintf("%s · %s у базі · %s після фільтрів. Ціна й рік із NA включаються окремою опцією.",
              label, fmt_int(nrow(ctx$games)), fmt_int(nrow(filtered())))
    })

    output$active_filters_bar <- renderUI({
      df <- filtered()
      bdf <- base_df()
      tags_list <- list()
      if (!identical(input$genre %||% "all", "all")) {
        tags_list[[length(tags_list) + 1L]] <- span(class = "si-filter-pill", paste("Жанр:", tools::toTitleCase(gsub("_", " ", sub("^genre_", "", input$genre)))))
      }
      if (!identical(input$indie %||% "all", "all")) tags_list[[length(tags_list) + 1L]] <- span(class = "si-filter-pill", paste("Indie:", input$indie))
      if (!identical(input$biz %||% "all", "all")) tags_list[[length(tags_list) + 1L]] <- span(class = "si-filter-pill", paste("Модель:", input$biz))
      if (!identical(input$mode %||% "all", "all")) tags_list[[length(tags_list) + 1L]] <- span(class = "si-filter-pill", paste("Режим:", input$mode))
      if (!identical(input$plat %||% "all", "all")) tags_list[[length(tags_list) + 1L]] <- span(class = "si-filter-pill", paste("Платформа:", toupper(input$plat)))
      pr <- input$price_range
      if (!is.null(pr) && length(pr) == 2L && (pr[1] > 0 || pr[2] < ceiling(max(bdf$price_usd, na.rm = TRUE)))) {
        tags_list[[length(tags_list) + 1L]] <- span(class = "si-filter-pill", sprintf("Ціна: $%s–$%s", pr[1], pr[2]))
      }
      yr <- input$year_range
      if (!is.null(yr) && length(yr) == 2L && (yr[1] > min(bdf$release_year, na.rm = TRUE) || yr[2] < max(bdf$release_year, na.rm = TRUE))) {
        tags_list[[length(tags_list) + 1L]] <- span(class = "si-filter-pill", sprintf("Роки: %s–%s", yr[1], yr[2]))
      }
      div(
        class = "si-active-filters",
        strong(sprintf("Показано: %s з %s ігор", fmt_int(nrow(df)), fmt_int(nrow(bdf)))),
        if (length(tags_list)) tagList(span("· Активні фільтри:"), tags_list) else span("· Показано повну вибірку (без звуження фільтрами)")
      )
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
        si_kpi_tile("Медіанна ціна (USD)", fmt_usd(med_p), sprintf("Платних: %s · F2P: %s", fmt_int(length(paid_p)), fmt_pct(f2p_pct)), "uv"),
        si_kpi_tile("Медіана відгуків", fmt_int(med_r), if (is.finite(top1_s)) sprintf("Топ-1%% = %s усіх відгуків", fmt_pct(top1_s)) else "Концентрація", "cyan"),
        si_kpi_tile("Медіана позитивних", fmt_pct(pos_med), sprintf("Indie: %s", fmt_pct(if (n_f) mean(df$genre_indie %in% TRUE) else NA_real_)), "amber")
      )
    })

    output$p_price <- renderPlotly({
      df <- filtered()
      p <- df$price_usd[df$price_status == "paid" & is.finite(df$price_usd) & df$price_usd > 0]
      validate(need(length(p) > 0, "У відфільтрованій вибірці немає платних ігор із відомою ціною"))
      med <- stats::median(p)
      pl <- plot_ly(x = p, type = "histogram", nbinsx = 30, marker = list(color = "#7955E8"),
                    hovertemplate = "Ціна ~$%{x:.0f}<br>Ігор: %{y}<extra></extra>")
      plotly_intel_dark(pl, xlab = "Базова ціна (USD)", ylab = "Кількість ігор") |>
        plotly::layout(shapes = list(list(
          type = "line", x0 = med, x1 = med, y0 = 0, y1 = 1, yref = "paper",
          line = list(color = "#C9F54A", width = 2, dash = "dash")
        )))
    })

    output$p_rev_ecdf <- renderPlotly({
      df <- filtered()
      r <- df$total_reviews[is.finite(df$total_reviews)]
      validate(need(length(r) > 0, "Немає даних про відгуки"))
      lvls <- c("0", "1–9", "10–99", "100–999", "1 000–9 999", "10 000+")
      tier <- ifelse(r == 0, "0",
              ifelse(r < 10, "1–9",
              ifelse(r < 100, "10–99",
              ifelse(r < 1000, "100–999",
              ifelse(r < 10000, "1 000–9 999", "10 000+")))))
      tot_rev_all <- sum(r)
      b_df <- do.call(rbind, lapply(lvls, function(lv) {
        idx <- tier == lv
        cnt <- sum(idx)
        rev_sum <- sum(r[idx])
        data.frame(
          tier = factor(lv, levels = lvls),
          n = cnt,
          pct_games = 100 * cnt / length(r),
          pct_reviews = if (tot_rev_all > 0) 100 * rev_sum / tot_rev_all else 0,
          stringsAsFactors = FALSE
        )
      }))
      pl <- plot_ly(
        b_df, x = ~tier, y = ~n, type = "bar",
        marker = list(color = c("#52525B", "#7955E8", "#38BDF8", "#38BDF8", "#C9F54A", "#F59E0B")),
        text = ~sprintf("%.1f%%", pct_games), textposition = "outside",
        hovertemplate = "Діапазон: %{x} відгуків<br>Ігор: %{y:,} (%{text})<br>Частка від усіх відгуків: %{customdata:.1f}%<extra></extra>",
        customdata = ~pct_reviews
      )
      plotly_intel_dark(pl, xlab = "Кількість відгуків на гру", ylab = "Кількість ігор")
    })

    output$p_scatter <- renderPlotly({
      df <- filtered()
      sub <- df[df$price_status == "paid" & is.finite(df$price_usd) & df$price_usd > 0 & is.finite(df$total_reviews), ]
      validate(need(nrow(sub) > 10, "Замало платних ігор для побудови точкової діаграми"))
      if (nrow(sub) > 2000) {
        set.seed(20261126)
        sub <- sub[sample(seq_len(nrow(sub)), 2000), ]
      }
      sub$seg <- ifelse(sub$genre_indie %in% TRUE, "Indie", "Без тегу Indie")
      sub$rev_plot <- pmax(1, sub$total_reviews)
      sub$pos_txt <- ifelse(is.finite(sub$positive_share), sprintf("%.1f%%", 100 * sub$positive_share), "—")
      pl <- plot_ly(
        sub, x = ~price_usd, y = ~rev_plot, color = ~seg,
        colors = c("Indie" = "#F59E0B", "Без тегу Indie" = "#7955E8"),
        text = ~paste0(name, "<br>Ціна: $", sprintf("%.2f", price_usd),
                       "<br>Відгуки: ", fmt_int(total_reviews),
                       "<br>Позитивних: ", pos_txt),
        hoverinfo = "text", type = "scatter", mode = "markers", marker = list(opacity = 0.58, size = 6)
      )
      plotly_intel_dark(pl, xlab = "Базова ціна (USD)", ylab = "Кількість відгуків (лог-шкала)") |>
        plotly::layout(yaxis = list(type = "log", gridcolor = "#2E2E38", tickfont = list(color = "#A1A1AA")))
    })

    output$genres_title <- renderText({
      if (!identical(input$genre %||% "all", "all")) {
        "Супутні жанри до обраного фільтра"
      } else {
        "Топ жанрів у відфільтрованій вибірці"
      }
    })

    output$p_genres <- renderPlotly({
      df <- filtered(); validate(need(nrow(df) > 0, "Немає записів"))
      g_cols <- names(df)[grepl("^genre_", names(df))]
      sel_g <- input$genre %||% "all"
      if (!identical(sel_g, "all")) g_cols <- setdiff(g_cols, sel_g)
      validate(need(length(g_cols) > 0, "Немає супутніх жанрів"))
      cnt <- vapply(g_cols, function(c) sum(df[[c]] %in% TRUE, na.rm = TRUE), integer(1))
      gdf <- data.frame(
        genre = tools::toTitleCase(gsub("_", " ", sub("^genre_", "", g_cols))),
        n = cnt,
        pct = 100 * cnt / nrow(df),
        stringsAsFactors = FALSE
      )
      gdf <- gdf[gdf$n > 0L, , drop = FALSE]
      validate(need(nrow(gdf) > 0, "У вибраній групі немає супутніх жанрів"))
      gdf <- utils::head(gdf[order(-gdf$n), , drop = FALSE], 10L)
      gdf$genre <- factor(gdf$genre, levels = rev(gdf$genre))
      pl <- plot_ly(
        gdf, x = ~n, y = ~genre, type = "bar", orientation = "h",
        marker = list(color = "#38BDF8"),
        text = ~sprintf("%.1f%%", pct),
        hovertemplate = "%{y}<br>Ігор: %{x:,} (%{text} вибірки)<extra></extra>"
      )
      plotly_intel_dark(pl, xlab = "Кількість ігор", ylab = "") |>
        plotly::layout(margin = list(l = 115, r = 20, t = 20, b = 50))
    })

    output$p_years <- renderPlotly({
      df <- filtered()
      yrs <- df$release_year[is.finite(df$release_year)]
      validate(need(length(yrs) > 0, "Немає дат релізу"))
      yt <- as.data.frame(table(year = yrs), stringsAsFactors = FALSE)
      yt$year <- as.integer(yt$year)
      pl <- plot_ly(
        yt, x = ~year, y = ~Freq, type = "bar", marker = list(color = "#7955E8"),
        hovertemplate = "Рік %{x}: %{y:,} ігор<extra></extra>"
      )
      plotly_intel_dark(pl, xlab = "Рік релізу", ylab = "Ігор")
    })

    output$p_segments <- renderPlotly({
      df <- filtered(); validate(need(nrow(df) > 0, "Немає записів"))
      df$ind_lbl <- ifelse(df$genre_indie %in% TRUE, "Indie", "Non-Indie")
      df$biz_lbl <- ifelse(df$is_free %in% TRUE, "F2P", "Платні")
      tab <- as.data.frame(table(ind = df$ind_lbl, biz = df$biz_lbl), stringsAsFactors = FALSE)
      tab$pct <- 100 * tab$Freq / nrow(df)
      pl <- plot_ly(
        tab, x = ~ind, y = ~Freq, color = ~biz, colors = c("F2P" = "#C9F54A", "Платні" = "#7955E8"),
        type = "bar", text = ~sprintf("%.1f%%", pct),
        hovertemplate = "%{x} · %{fullData.name}<br>Ігор: %{y:,} (%{text})<extra></extra>"
      ) |> plotly::layout(barmode = "stack")
      plotly_intel_dark(pl, xlab = "Сегмент", ylab = "Ігор")
    })

    output$p_plat_pos <- renderPlotly({
      df <- filtered(); validate(need(nrow(df) > 0, "Немає записів"))
      plats <- list(
        list(lbl = "Windows", col = "platform_windows"),
        list(lbl = "macOS",   col = "platform_mac"),
        list(lbl = "Linux",   col = "platform_linux")
      )
      pdf <- do.call(rbind, lapply(plats, function(p) {
        idx <- df[[p$col]] %in% TRUE
        cnt <- sum(idx)
        pos_m <- if (cnt > 0 && any(is.finite(df$positive_share[idx]))) {
          100 * stats::median(df$positive_share[idx], na.rm = TRUE)
        } else NA_real_
        data.frame(
          platform = p$lbl, n = cnt, pct = 100 * cnt / nrow(df),
          pos_med = pos_m,
          pos_lbl = if (is.finite(pos_m)) sprintf("%.1f%%", pos_m) else "—",
          stringsAsFactors = FALSE
        )
      }))
      pdf <- pdf[order(pdf$n), , drop = FALSE]
      pdf$platform <- factor(pdf$platform, levels = pdf$platform)
      pl <- plot_ly(
        pdf, x = ~n, y = ~platform, type = "bar", orientation = "h",
        marker = list(color = "#C9F54A"),
        text = ~sprintf("%.1f%% (схвалення %s)", pct, pos_lbl), textposition = "auto",
        hovertemplate = "%{y}<br>Ігор: %{x:,} (%{customdata})<extra></extra>",
        customdata = ~sprintf("%.1f%% · медіана позитивних %s", pct, pos_lbl)
      )
      plotly_intel_dark(pl, xlab = "Кількість ігор", ylab = "") |>
        plotly::layout(margin = list(l = 80, r = 20, t = 20, b = 50))
    })
  })
}
