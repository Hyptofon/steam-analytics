# Робочий простір 03: Game Intelligence — повний профіль та історична аналітика довільної гри Steam.

game_intelligence_ui <- function(id) {
  ns <- NS(id)
  tagList(
    bslib::card(
      fill = FALSE,
      class = "mb-3",
      div(
        class = "d-flex justify-content-between align-items-center flex-wrap gap-2 si-filter-row",
        div(
          class = "d-flex align-items-center gap-2 flex-wrap",
          numericInput(ns("appid_input"), NULL, value = NA_integer_, min = 1L, width = "140px"),
          actionButton(ns("load_btn"), "Завантажити AppID", class = "btn btn-sm", style = "background:#C9F54A;color:#141414;font-weight:700;"),
          actionButton(ns("refresh_btn"), "Оновити зараз", class = "btn btn-outline-light btn-sm"),
          actionButton(ns("add_cmp_btn"), "+ До Comparison Lab", class = "btn btn-sm", style = "background:#7955E8;color:#fff;font-weight:600;")
        ),
        div(
          class = "d-flex align-items-center gap-2 si-filter-row",
          si_select_input(ns("currency"), NULL, choices = c("USD ($)" = "USD", "UAH (₴)" = "UAH", "EUR (€)" = "EUR"), selected = "USD", width = "125px"),
          si_select_input(ns("player_range"), NULL,
                          choices = c("24 год" = "24h", "7 днів" = "7d", "30 днів" = "30d", "90 днів" = "90d", "1 рік" = "1y", "Уся історія" = "all"),
                          selected = "30d", width = "145px")
        )
      )
    ),
    uiOutput(ns("hero_ui")),
    bslib::navset_card_underline(
      id = ns("subtabs"),
      bslib::nav_panel(
        "Overview",
        uiOutput(ns("overview_kpi")),
        bslib::layout_columns(
          col_widths = c(7, 5), fill = FALSE,
          bslib::card(bslib::card_header("Опис, платформи та характеристики"), uiOutput(ns("overview_details"))),
          bslib::card(bslib::card_header("Актуальні регіональні ціни"), div(style = "overflow-x:auto;", DTOutput(ns("reg_prices_dt"))))
        )
      ),
      bslib::nav_panel(
        "Players",
        uiOutput(ns("players_kpi")),
        bslib::card(
          bslib::card_header("Історія одночасних гравців (не дорівнює унікальним користувачам за добу)"),
          plotlyOutput(ns("players_plot"), height = "350px"),
          div(class = "small text-muted mt-2", textOutput(ns("players_note")))
        )
      ),
      bslib::nav_panel(
        "Prices",
        uiOutput(ns("prices_kpi")),
        bslib::card(
          bslib::card_header("Історія цін і розпродажів (Step Chart, без змішування валют)"),
          plotlyOutput(ns("prices_plot"), height = "340px"),
          div(class = "small text-muted mt-2", textOutput(ns("prices_note")))
        )
      ),
      bslib::nav_panel(
        "Reviews",
        uiOutput(ns("reviews_kpi")),
        bslib::card(
          bslib::card_header("Динаміка накопичених відгуків і частки позитивних оцінок"),
          plotlyOutput(ns("reviews_plot"), height = "340px"),
          div(class = "small text-muted mt-2", textOutput(ns("reviews_note")))
        )
      ),
      bslib::nav_panel(
        "Events",
        div(class = "si-scope-banner",
            strong("Синхронізована часова шкала: "),
            "поєднує зміни цін/знижок, технічні оновлення білдів/depot і зміни метаданих (PICS). Зміни метаданих не є патчами, а збіги в часі не доводять причинності."),
        bslib::card(
          bslib::card_header("Онлайн і зафіксовані події цін / оновлень"),
          plotlyOutput(ns("events_plot"), height = "320px")
        ),
        br(),
        bslib::card(
          bslib::card_header("Журнал подій (ціни + PICS)"),
          div(style = "overflow-x:auto;", DTOutput(ns("events_dt")))
        )
      ),
      bslib::nav_panel(
        "Market Benchmark",
        div(class = "si-scope-banner",
            strong("Рамка зіставлення: "),
            "перцентилі розраховано відносно нашої зафіксованої наукової вибірки 10 000 випущених ігор Steam (не рейтинг усього Steam)."),
        bslib::card(
          fill = FALSE, class = "mb-3",
          bslib::card_header("Налаштування групи подібних ігор (Peer Group)"),
          div(
            class = "row g-2 si-filter-row",
            div(class = "col-md-3", si_select_input(ns("bm_genre"), "Жанр:", choices = c("Усі жанри" = "all"))),
            div(class = "col-md-2", si_select_input(ns("bm_age"), "Вік:", choices = c("Будь-який" = "all", "< 2 років" = "lt2", "2–5 років" = "2_5", "5–10 років" = "5_10", "10+ років" = "gt10"))),
            div(class = "col-md-2", si_select_input(ns("bm_indie"), "Indie:", choices = c("Усі" = "all", "Indie" = "indie", "Non-Indie" = "non_indie"))),
            div(class = "col-md-2", si_select_input(ns("bm_mode"), "Режим:", choices = c("Усі" = "all", "single", "multi", "both"))),
            div(class = "col-md-3", si_select_input(ns("bm_biz"), "Модель:", choices = c("Усі" = "all", "Платні (paid)" = "paid", "Безкоштовні (free)" = "free")))
          )
        ),
        bslib::card(
          fill = FALSE,
          bslib::card_header("Позиція гри в загальній вибірці та серед подібних ігор"),
          div(style = "overflow-x:auto;", DTOutput(ns("bm_table"))),
          uiOutput(ns("bm_snapshot_cmp"))
        )
      )
    ),
    div(
      class = "si-attribution",
      span("Джерела актуальних та історичних даних: ", tags$a(href = "https://steamidx.com", target = "_blank", "Data from Steam Index"), " · Офіційні інтерфейси Steam"),
      textOutput(ns("intel_cache_meta"), inline = TRUE)
    )
  )
}

game_intelligence_server <- function(id, runtime, ctx_rv, selected_appid_rv, on_add_compare) {
  moduleServer(id, function(input, output, session) {
    force_refresh_rv <- reactiveVal(0L)

    observeEvent(selected_appid_rv(), {
      aid <- selected_appid_rv()
      if (!is.null(aid) && is.finite(aid) && aid > 0L) {
        updateNumericInput(session, "appid_input", value = as.integer(aid))
      }
    })

    observeEvent(input$load_btn, {
      aid <- suppressWarnings(as.integer(input$appid_input))
      if (!is.na(aid) && aid > 0L) {
        selected_appid_rv(aid)
      } else {
        showNotification("Введіть коректний числовий AppID.", type = "warning")
      }
    })

    observeEvent(input$refresh_btn, {
      force_refresh_rv(force_refresh_rv() + 1L)
    })

    observeEvent(input$add_cmp_btn, {
      aid <- selected_appid_rv()
      if (!is.null(aid) && is.finite(aid) && aid > 0L) on_add_compare(aid)
    })

    observeEvent(ctx_rv(), {
      ctx <- ctx_rv()
      if (isTRUE(ctx$ok) && nrow(ctx$games) > 0L) {
        g_cols <- names(ctx$games)[grepl("^genre_", names(ctx$games))]
        g_names <- tools::toTitleCase(gsub("_", " ", sub("^genre_", "", g_cols)))
        updateSelectInput(session, "bm_genre", choices = c("Усі жанри" = "all", stats::setNames(sub("^genre_", "", g_cols), g_names)))
      }
    })

    bundle <- reactive({
      aid <- selected_appid_rv()
      req(!is.null(aid), is.finite(aid), aid > 0L)
      ctx <- ctx_rv()
      games <- if (isTRUE(ctx$ok)) ctx$games else NULL
      bypass <- force_refresh_rv() > 0L
      res <- fetch_game_intelligence_bundle(
        runtime = runtime,
        app_id = aid,
        snapshot_games = games,
        player_range = input$player_range %||% "30d",
        price_currency = input$currency %||% "USD",
        currencies = c("USD", "UAH", "EUR"),
        bypass_cache = bypass
      )
      if (bypass) isolate(force_refresh_rv(0L))
      res
    })

    output$hero_ui <- renderUI({
      b <- bundle()
      if (!isTRUE(b$ok)) {
        return(div(class = "si-scope-banner warn", b$message %||% "Гру не знайдено."))
      }
      p <- b$profile
      plats <- paste(c(
        if (isTRUE(p$platforms$windows)) "Windows",
        if (isTRUE(p$platforms$mac)) "macOS",
        if (isTRUE(p$platforms$linux)) "Linux"
      ), collapse = " · ")
      cur_p <- if (isTRUE(b$current_prices$ok) && nrow(b$current_prices$df) > 0L) {
        sub_p <- b$current_prices$df[b$current_prices$df$currency == (input$currency %||% "USD"), , drop = FALSE]
        if (nrow(sub_p) == 0L) b$current_prices$df[1, , drop = FALSE] else sub_p[1, , drop = FALSE]
      } else NULL
      disc <- if (!is.null(cur_p)) cur_p$discount_percent %||% 0L else 0L

      div(
        class = "si-game-hero",
        tags$img(src = p$header_image, alt = p$name, class = "si-game-cover"),
        div(
          div(
            span(class = paste("si-badge", if (isTRUE(b$in_research_sample)) "sample" else "external"),
                 if (isTRUE(b$in_research_sample)) "У вибірці дослідження (10 000)" else "Поза вибіркою (повний Steam)"),
            span(class = "si-badge", toupper(p$type %||% "game")),
            if (is.finite(disc) && disc > 0L) span(class = "si-badge sale", sprintf("Знижка -%d%%", disc)),
            if (!is.na(p$steam_deck) && nzchar(p$steam_deck)) span(class = "si-badge", paste("Deck:", p$steam_deck)),
            span(class = "si-badge", paste("Джерело:", b$profile_res$source))
          ),
          h2(style = "margin:6px 0 4px 0; font-weight:800;", p$name),
          div(style = "color:#A1A1AA; font-size:0.9rem; margin-bottom:10px;",
              sprintf("AppID: %d · Реліз: %s · Розробник: %s · Видавець: %s · Платформи: %s",
                      p$appid,
                      p$release_date %||% "—",
                      if (length(p$developers)) paste(p$developers, collapse = ", ") else "—",
                      if (length(p$publishers)) paste(p$publishers, collapse = ", ") else "—",
                      if (nzchar(plats)) plats else "—")),
          div(
            class = "d-flex gap-2 flex-wrap",
            tags$a(href = p$store_url, target = "_blank", class = "btn btn-outline-light btn-sm", "Сторінка в Steam ↗"),
            tags$a(href = p$steamidx_url, target = "_blank", class = "btn btn-outline-info btn-sm", "Профіль Steam Index ↗")
          )
        )
      )
    })

    output$intel_cache_meta <- renderText({
      b <- bundle()
      if (!isTRUE(b$ok)) return("")
      pr <- b$profile_res
      st_lbl <- if (isTRUE(pr$is_stale)) "кеш (stale fallback)" else if (isTRUE(pr$from_cache)) "кеш (свіжий)" else "живий запит"
      sprintf("Стан: %s · Завантажено: %s · Спостереження: %s",
              st_lbl, pr$fetched_utc %||% "—", pr$observed_utc %||% "—")
    })

    output$overview_kpi <- renderUI({
      b <- bundle(); req(isTRUE(b$ok)); p <- b$profile
      cur_df <- if (isTRUE(b$current_prices$ok)) b$current_prices$df else data.frame()
      c_row <- if (nrow(cur_df)) {
        r <- cur_df[cur_df$currency == (input$currency %||% "USD"), , drop = FALSE]
        if (nrow(r)) r[1, , drop = FALSE] else cur_df[1, , drop = FALSE]
      } else NULL
      p_txt <- if (!is.null(c_row)) fmt_currency_val(c_row$final_price, c_row$currency, c_row$price_state) else if (isTRUE(p$is_free)) "Безкоштовна (F2P)" else "—"
      p_sub <- if (!is.null(c_row) && is.finite(c_row$discount_percent) && c_row$discount_percent > 0) {
        sprintf("Базова: %s (-%d%%)", fmt_currency_val(c_row$initial_price, c_row$currency, "paid"), c_row$discount_percent)
      } else "Без активної знижки"

      div(
        class = "si-kpi-grid",
        si_kpi_tile("Актуальна ціна", p_txt, p_sub, "lime"),
        si_kpi_tile("Поточний онлайн", fmt_int(p$current_players),
                    if (is.finite(p$all_time_peak_players %||% NA_real_)) paste("Історичний пік (Steam Index):", fmt_int(p$all_time_peak_players)) else "Моментальне значення", "cyan"),
        si_kpi_tile("Усього відгуків", fmt_int(p$total_reviews), p$review_summary %||% "Агреговано Steam", "uv"),
        si_kpi_tile("Позитивних оцінок", if (is.finite(p$positive_percent %||% NA_real_)) sprintf("%.1f%%", p$positive_percent) else "—",
                    if (is.finite(p$metacritic_score %||% NA_integer_)) paste("Metacritic:", p$metacritic_score) else "Користувацький рейтинг", "amber")
      )
    })

    output$overview_details <- renderUI({
      b <- bundle(); req(isTRUE(b$ok)); p <- b$profile
      tagList(
        p(style = "line-height:1.55; color:#E4E4E7;", if (nzchar(p$short_description)) p$short_description else "Опис недоступний."),
        tags$hr(style = "border-color:#2E2E38;"),
        p(tags$strong("Жанри: "), if (length(p$genres)) paste(p$genres, collapse = ", ") else "—"),
        p(tags$strong("Категорії та режими: "), if (length(p$categories)) paste(utils::head(p$categories, 8L), collapse = " · ") else "—"),
        if (length(p$tags)) p(tags$strong("Популярні теги: "), paste(utils::head(p$tags, 10L), collapse = " · "))
      )
    })

    output$reg_prices_dt <- renderDT({
      b <- bundle(); req(isTRUE(b$ok))
      df <- if (isTRUE(b$current_prices$ok)) b$current_prices$df else data.frame()
      validate(need(nrow(df) > 0, "Ціни для вибраних регіонів відсутні або гра недоступна"))
      tbl <- data.frame(
        Валюта = df$currency,
        Стан = df$price_state,
        Базова = vapply(seq_len(nrow(df)), function(i) fmt_currency_val(df$initial_price[i], df$currency[i], df$price_state[i]), character(1)),
        Поточна = vapply(seq_len(nrow(df)), function(i) fmt_currency_val(df$final_price[i], df$currency[i], df$price_state[i]), character(1)),
        Знижка = paste0(ifelse(is.na(df$discount_percent), 0L, df$discount_percent), "%"),
        stringsAsFactors = FALSE
      )
      DT::datatable(tbl, class = "compact stripe", options = list(dom = "t", paging = FALSE), rownames = FALSE)
    })

    # --- Players ---
    pl_sum <- reactive({
      b <- bundle(); req(isTRUE(b$ok))
      summarize_player_analytics(b$players_history)
    })

    output$players_kpi <- renderUI({
      s <- pl_sum()
      div(
        class = "si-kpi-grid",
        si_kpi_tile("Поточний онлайн", fmt_int(s$current), "Моментальне значення", "cyan"),
        si_kpi_tile("Пік за період", fmt_int(s$peak), if (is.finite(s$all_time_peak %||% NA_real_)) paste("Абс. пік:", fmt_int(s$all_time_peak)) else "У межах періоду", "lime"),
        si_kpi_tile("Мінімум за період", fmt_int(s$min_val), paste("Точок:", s$n_points), "uv"),
        si_kpi_tile("Середнє за інтервалами", fmt_int(s$mean_sampled), if (is.finite(s$pct_change %||% NA_real_)) sprintf("Зміна за період: %+.1f%%", s$pct_change) else "—", "amber")
      )
    })

    output$players_note <- renderText({ pl_sum()$note })

    output$players_plot <- renderPlotly({
      b <- bundle(); req(isTRUE(b$ok))
      pl <- b$players_history
      validate(need(isTRUE(pl$ok) && nrow(pl$df) > 0, pl$message %||% "Історія онлайну для цього періоду недоступна."))
      d <- pl$df
      p <- plot_ly(d, x = ~at_utc, y = ~players, type = "scatter", mode = "lines",
                   fill = "tozeroy", fillcolor = "rgba(56,189,248,0.14)",
                   line = list(color = "#38BDF8", width = 2.2),
                   text = ~paste0(at_iso, "<br>Гравців: ", fmt_int(players)), hoverinfo = "text")
      plotly_intel_dark(p, xlab = "Час (UTC)", ylab = "Одночасні гравці")
    })

    # --- Prices ---
    pr_sum <- reactive({
      b <- bundle(); req(isTRUE(b$ok))
      cur_df <- if (isTRUE(b$current_prices$ok)) b$current_prices$df else data.frame()
      summarize_price_analytics(b$price_history, cur_df, input$currency %||% "USD")
    })

    output$prices_kpi <- renderUI({
      s <- pr_sum()
      div(
        class = "si-kpi-grid",
        si_kpi_tile("Поточна ціна", fmt_currency_val(s$current_final, s$currency, s$price_state), paste("Валюта:", s$currency), "lime"),
        si_kpi_tile("Історичний мінімум", fmt_currency_val(s$hist_min, s$currency, "paid"), substr(s$hist_min_at %||% "", 1L, 10L), "cyan"),
        si_kpi_tile("Базовий максимум", fmt_currency_val(s$hist_max, s$currency, "paid"), "Серед зафіксованих змін", "uv"),
        si_kpi_tile("Акції та знижки", sprintf("%d із %d змін", s$n_sales, s$n_changes),
                    if (is.finite(s$sale_share_events %||% NA_real_)) sprintf("Частка знижок: %.0f%%", 100 * s$sale_share_events) else "—", "coral")
      )
    })

    output$prices_note <- renderText({ pr_sum()$note })

    output$prices_plot <- renderPlotly({
      b <- bundle(); req(isTRUE(b$ok))
      ph <- b$price_history
      validate(need(isTRUE(ph$ok) && nrow(ph$df) > 0, ph$message %||% "Історія цін недоступна або порожня."))
      d <- ph$df
      p <- plot_ly(d, x = ~at_utc, y = ~final_price, type = "scatter", mode = "lines+markers",
                   name = "Фінальна ціна", line = list(shape = "hv", color = "#C9F54A", width = 2.6),
                   marker = list(color = "#C9F54A", size = 7)) |>
        add_trace(x = ~at_utc, y = ~initial_price, type = "scatter", mode = "lines",
                  name = "Базова ціна", line = list(shape = "hv", color = "#92928C", width = 1.6, dash = "dot"))
      plotly_intel_dark(p, xlab = "Дата зміни (UTC)", ylab = paste("Ціна,", ph$currency))
    })

    # --- Reviews ---
    rv_sum <- reactive({
      b <- bundle(); req(isTRUE(b$ok))
      summarize_review_analytics(b$reviews_history, b$profile)
    })

    output$reviews_kpi <- renderUI({
      s <- rv_sum()
      div(
        class = "si-kpi-grid",
        si_kpi_tile("Усього відгуків", fmt_int(s$total), paste("Точок історії:", s$n_points), "uv"),
        si_kpi_tile("Позитивні", fmt_int(s$positive), if (is.finite(s$positive_percent %||% NA_real_)) sprintf("%.1f%%", s$positive_percent) else "—", "lime"),
        si_kpi_tile("Негативні", fmt_int(s$negative), "", "coral"),
        si_kpi_tile("Чиста зміна за період", if (is.finite(s$net_change_total %||% NA_real_)) sprintf("%+s", fmt_int(s$net_change_total)) else "—",
                    if (is.finite(s$pct_delta_pos_share %||% NA_real_)) sprintf("Δ частки позитивних: %+.2f п.п.", s$pct_delta_pos_share) else "—", "cyan")
      )
    })

    output$reviews_note <- renderText({ rv_sum()$note })

    output$reviews_plot <- renderPlotly({
      b <- bundle(); req(isTRUE(b$ok))
      rh <- b$reviews_history
      validate(need(isTRUE(rh$ok) && nrow(rh$df) > 0, rh$message %||% "Історія відгуків недоступна."))
      d <- rh$df
      p <- plot_ly(d, x = ~at_utc, y = ~total_reviews, type = "scatter", mode = "lines",
                   name = "Усього відгуків", line = list(color = "#7955E8", width = 2.4)) |>
        add_trace(x = ~at_utc, y = ~(100 * positive_share), yaxis = "y2", type = "scatter", mode = "lines",
                  name = "Позитивних (%)", line = list(color = "#C9F54A", width = 2.0))
      plotly_intel_dark(p, xlab = "Дата (UTC)", ylab = "Накопичені відгуки") |>
        plotly::layout(yaxis2 = list(overlaying = "y", side = "right", title = "Позитивні (%)",
                                     tickfont = list(color = "#C9F54A"), gridcolor = "transparent"))
    })

    # --- Events ---
    ev_df <- reactive({
      b <- bundle(); req(isTRUE(b$ok))
      build_game_timeline_events(b$price_history, b$changes_history, b$players_history, b$reviews_history)
    })

    output$events_plot <- renderPlotly({
      b <- bundle(); req(isTRUE(b$ok))
      pl <- b$players_history
      ev <- ev_df()
      validate(need((isTRUE(pl$ok) && nrow(pl$df) > 0) || nrow(ev) > 0, "Немає історичних точок або подій для шкали."))
      p <- plot_ly()
      if (isTRUE(pl$ok) && nrow(pl$df) > 0) {
        p <- p |> add_trace(data = pl$df, x = ~at_utc, y = ~players, type = "scatter", mode = "lines",
                            name = "Гравці онлайн", line = list(color = "#38BDF8", width = 2))
        if (nrow(ev) > 0) {
          t_min <- min(pl$df$at_utc); t_max <- max(pl$df$at_utc)
          ev_vis <- ev[ev$at_utc >= t_min & ev$at_utc <= t_max, , drop = FALSE]
          if (nrow(ev_vis) > 0) {
            y_mark <- rep(max(pl$df$players, na.rm = TRUE) * 0.92, nrow(ev_vis))
            p <- p |> add_trace(x = ev_vis$at_utc, y = y_mark, type = "scatter", mode = "markers",
                                name = "Події ціни / PICS", text = ~paste0(ev_vis$category, "<br>", ev_vis$detail),
                                hoverinfo = "text", marker = list(color = "#E87155", size = 9, symbol = "diamond"))
          }
        }
      }
      plotly_intel_dark(p, xlab = "Час (UTC)", ylab = "Гравці онлайн")
    })

    output$events_dt <- renderDT({
      ev <- ev_df()
      validate(need(nrow(ev) > 0, "Подій цін або PICS-оновлень не зафіксовано"))
      disp <- ev[, c("at_iso", "category", "detail", "caveat"), drop = FALSE]
      names(disp) <- c("Час (UTC)", "Категорія", "Деталі", "Аналітичне зауваження")
      DT::datatable(disp, class = "compact stripe", options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
    })

    # --- Market Benchmark ---
    bm_res <- reactive({
      b <- bundle(); req(isTRUE(b$ok))
      ctx <- ctx_rv(); req(isTRUE(ctx$ok))
      cur_df <- if (isTRUE(b$current_prices$ok)) b$current_prices$df else data.frame()
      benchmark_game_against_sample(
        profile = b$profile,
        prices_df = cur_df,
        snapshot_games = ctx$games,
        snapshot_row = b$snapshot_row,
        peer_filters = list(
          genre = input$bm_genre %||% "all",
          age_band = input$bm_age %||% "all",
          indie = input$bm_indie %||% "all",
          mode_group = input$bm_mode %||% "all",
          biz = input$bm_biz %||% "all"
        )
      )
    })

    output$bm_table <- renderDT({
      bm <- bm_res()
      tbl <- bm$table
      names(tbl) <- c("Метрика", "Значення гри", "N вибірки", "Медіана вибірки", "Позиція у вибірці",
                      "N подібних", "Медіана подібних", "Позиція серед подібних")
      DT::datatable(tbl, class = "compact stripe", options = list(dom = "t", paging = FALSE, scrollX = TRUE), rownames = FALSE)
    })

    output$bm_snapshot_cmp <- renderUI({
      bm <- bm_res()
      if (is.null(bm$snapshot_comparison)) {
        return(div(class = "small text-muted mt-2", bm$disclaimer))
      }
      sc <- bm$snapshot_comparison
      rows <- lapply(seq_len(nrow(sc)), function(i) {
        tags$tr(
          tags$td(sc$indicator[[i]]),
          tags$td(sc$snapshot_2026_11_28[[i]]),
          tags$td(sc$current_observed[[i]])
        )
      })
      tagList(
        tags$hr(style = "border-color:#2E2E38;"),
        h6("Зіставлення: зафіксований snapshot (2026-11-28) vs актуальні показники гри"),
        tags$div(
          class = "table-responsive",
          tags$table(
            class = "table table-dark table-sm table-striped align-middle mt-2 mb-1",
            tags$thead(
              tags$tr(
                tags$th("Показник"),
                tags$th("Snapshot (2026-11-28)"),
                tags$th("Актуальні дані")
              )
            ),
            tags$tbody(rows)
          )
        ),
        div(class = "small text-muted mt-2", bm$disclaimer)
      )
    })
  })
}
