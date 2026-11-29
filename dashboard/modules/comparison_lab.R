# Робочий простір 04: Comparison Lab — порівняння 2–5 довільних ігор Steam.

comparison_lab_ui <- function(id) {
  ns <- NS(id)
  tagList(
    bslib::card(
      fill = FALSE, class = "mb-3",
      bslib::card_header("Панель порівняння 2–5 ігор Steam (незалежно від наявності у вибірці)"),
      div(
        class = "row g-2 align-items-end mb-2 si-filter-row",
        div(class = "col-md-3", numericInput(ns("add_appid"), "Додати гру за AppID:", value = NA_integer_, min = 1L)),
        div(class = "col-md-2", actionButton(ns("add_btn"), "+ Додати", class = "btn btn-sm w-100", style = "background:#C9F54A;color:#141414;font-weight:700;height:38px;")),
        div(class = "col-md-2", si_select_input(ns("currency"), "Валюта цін:", choices = c("USD", "UAH", "EUR"), selected = "USD")),
        div(class = "col-md-2", si_select_input(ns("range"), "Часове вікно:", choices = c("7 днів" = "7d", "30 днів" = "30d", "90 днів" = "90d", "1 рік" = "1y", "Уся історія" = "all"), selected = "30d")),
        div(class = "col-md-2", si_select_input(ns("scale_mode"), "Шкала рядів:", choices = c("Абсолютні значення" = "abs", "Індекс (база = 100)" = "idx100", "Small multiples" = "facets"))),
        div(class = "col-md-1", actionButton(ns("clear_btn"), "Очистити", class = "btn btn-outline-danger btn-sm w-100", style = "height:38px;"))
      ),
      uiOutput(ns("chips_ui"))
    ),
    uiOutput(ns("summary_box")),
    bslib::card(
      fill = FALSE, class = "mb-3",
      bslib::card_header("Порівняння актуальних показників і фактичного покриття історії"),
      div(style = "overflow-x:auto;", DTOutput(ns("cur_table")))
    ),
    bslib::layout_columns(
      col_widths = c(6, 6), fill = FALSE,
      bslib::card(bslib::card_header("Player History (одночасні гравці)"), plotlyOutput(ns("p_players"), height = "320px")),
      bslib::card(bslib::card_header("Price History (step chart у вибраній валюті)"), plotlyOutput(ns("p_prices"), height = "320px"))
    ),
    br(),
    bslib::layout_columns(
      col_widths = c(6, 6), fill = FALSE,
      bslib::card(bslib::card_header("Review History (накопичені відгуки)"), plotlyOutput(ns("p_reviews"), height = "320px")),
      bslib::card(bslib::card_header("Positive Review Share (% позитивних оцінок)"), plotlyOutput(ns("p_pos_share"), height = "320px"))
    ),
    div(
      class = "si-attribution",
      span("Порівняльна аналітика спирається на ", tags$a(href = "https://steamidx.com", target = "_blank", "Data from Steam Index"), " та офіційний Steam API"),
      span("Пропуски ніколи не замінюються нулями; індекс 100 рахується лише від першої спільної ненульової дати.")
    )
  )
}

comparison_lab_server <- function(id, runtime, compare_ids_rv) {
  moduleServer(id, function(input, output, session) {
    color_map_rv <- reactiveVal(character(0))

    observeEvent(compare_ids_rv(), {
      color_map_rv(assign_comparison_colors(compare_ids_rv(), existing_map = isolate(color_map_rv())))
    }, ignoreInit = FALSE)

    observeEvent(input$add_btn, {
      aid <- suppressWarnings(as.integer(input$add_appid))
      if (is.na(aid) || aid <= 0L) {
        showNotification("Вкажіть числовий AppID.", type = "warning"); return()
      }
      cur <- compare_ids_rv()
      if (aid %in% cur) {
        showNotification("Ця гра вже у списку порівняння.", type = "message"); return()
      }
      if (length(cur) >= 5L) {
        showNotification("Можна порівнювати до 5 ігор одночасно.", type = "warning"); return()
      }
      compare_ids_rv(c(cur, aid))
    })

    observeEvent(input$clear_btn, {
      compare_ids_rv(integer(0))
      color_map_rv(character(0))
    })

    bundle <- reactive({
      ids <- compare_ids_rv()
      if (length(ids) < 2L) return(list(ok = FALSE, message = sprintf("Додано ігор: %d. Для порівняння оберіть від 2 до 5 ігор у Game Explorer або через AppID.", length(ids))))
      load_comparison_bundle(runtime, ids, range = input$range %||% "30d", currency = input$currency %||% "USD",
                             color_map = color_map_rv())
    })

    output$chips_ui <- renderUI({
      ids <- compare_ids_rv()
      if (!length(ids)) return(div(class = "small text-muted", "Список порівняння порожній."))
      b <- bundle()
      cd <- if (isTRUE(b$ok)) b$current_df else data.frame()
      cmap <- color_map_rv()
      tagList(lapply(seq_along(ids), function(i) {
        aid <- ids[i]
        col <- cmap[[as.character(aid)]] %||% COMPARISON_COLORS[((i - 1L) %% length(COMPARISON_COLORS)) + 1L]
        nm <- if (nrow(cd) > 0L && aid %in% cd$appid) cd$name[cd$appid == aid][1] else paste0("App ", aid)
        rm_id <- paste0("rm_", aid)
        up_id <- paste0("up_", aid)
        if (is.null(session$userData[[rm_id]])) {
          session$userData[[rm_id]] <- TRUE
          observeEvent(input[[rm_id]], {
            compare_ids_rv(setdiff(compare_ids_rv(), aid))
          }, ignoreInit = TRUE)
          observeEvent(input[[up_id]], {
            cur <- compare_ids_rv()
            pos <- match(aid, cur)
            if (!is.na(pos) && pos > 1L) {
              tmp <- cur[pos - 1L]; cur[pos - 1L] <- cur[pos]; cur[pos] <- tmp
              compare_ids_rv(cur)
            }
          }, ignoreInit = TRUE)
        }
        span(
          class = "si-cmp-chip",
          span(class = "si-color-dot", style = paste0("background:", col, ";")),
          strong(nm),
          span(class = "text-muted", paste0("#", aid)),
          if (i > 1L) actionLink(session$ns(up_id), "↑", title = "Вгору", style = "color:#38BDF8;text-decoration:none;font-weight:700;"),
          actionLink(session$ns(rm_id), "✕", title = "Видалити", style = "color:#E87155;text-decoration:none;font-weight:700;")
        )
      }))
    })

    output$summary_box <- renderUI({
      b <- bundle()
      if (!isTRUE(b$ok)) {
        return(div(class = "si-scope-banner warn", b$message))
      }
      bullets <- build_comparison_summary(b)
      div(
        class = "si-scope-banner",
        strong("Детерміноване аналітичне резюме:"),
        tags$ul(style = "margin:6px 0 0 18px;", lapply(bullets, tags$li))
      )
    })

    output$cur_table <- renderDT({
      b <- bundle(); validate(need(isTRUE(b$ok), b$message))
      cs <- b$coverage_summary
      cd <- b$current_df
      validate(need(!is.null(cs) && nrow(cs) > 0L, "Немає вибраних ігор"))
      rows <- lapply(seq_len(nrow(cs)), function(i) {
        aid <- cs$appid[i]
        r <- if (!is.null(cd) && nrow(cd) > 0L && aid %in% cd$appid) cd[cd$appid == aid, , drop = FALSE][1, , drop = FALSE] else NULL
        data.frame(
          AppID = aid,
          Назва = cs$name[i],
          Валюта = if (!is.null(r) && !is.na(r$currency)) r$currency else "—",
          Ціна = if (!is.null(r)) fmt_currency_val(r$final_price, r$currency, r$price_state) else "Недоступно",
          Знижка = if (!is.null(r) && is.finite(r$discount_percent %||% NA_real_)) paste0(r$discount_percent, "%") else "—",
          Онлайн = if (!is.null(r) && is.finite(r$current_players %||% NA_real_)) fmt_int(r$current_players) else "—",
          Пік_весь = if (!is.null(r) && is.finite(r$all_time_peak %||% NA_real_)) fmt_int(r$all_time_peak) else "—",
          Відгуки = if (!is.null(r) && is.finite(r$total_reviews %||% NA_real_)) fmt_int(r$total_reviews) else "—",
          Позитивних = if (!is.null(r) && is.finite(r$positive_percent %||% NA_real_)) sprintf("%.1f%%", r$positive_percent) else "—",
          Джерело = cs$current_source[i],
          Свіжість = if (isTRUE(cs$is_stale[i])) "stale кеш" else if (!is.na(cs$current_fetched_utc[i])) substr(cs$current_fetched_utc[i], 1L, 16L) else "недоступно",
          Покриття_історії = sprintf("%d/%d/%d", cs$players_n[i], cs$prices_n[i], cs$reviews_n[i]),
          stringsAsFactors = FALSE
        )
      })
      disp <- do.call(rbind, rows)
      DT::datatable(disp, class = "compact stripe", options = list(dom = "t", paging = FALSE, scrollX = TRUE), rownames = FALSE)
    })

    render_cmp_series <- function(series_map, val_col, ylab, step = FALSE, allow_norm = TRUE,
                                  metric_type = "players") {
      b <- bundle(); validate(need(isTRUE(b$ok), b$message))
      is_idx <- allow_norm && identical(input$scale_mode, "idx100")
      is_fac <- identical(input$scale_mode, "facets")
      rd <- range_to_days(input$range %||% "30d")
      ref_dt <- as.Date(Sys.time(), tz = "UTC")
      al <- align_comparison_series(
        series_map, value_col = val_col, range_days = rd, normalize_base100 = is_idx,
        metric_type = metric_type, carry_forward_price = step, ref_end_date = ref_dt
      )
      validate(need(isTRUE(al$ok) && nrow(al$df) > 0, al$reason %||% "Історія за вибраний період недоступна."))
      if (is_idx && !isTRUE(al$can_normalize)) {
        validate(need(FALSE, al$reason))
      }
      d <- al$df
      cd <- b$current_df
      d$label <- vapply(d$appid, function(aid) {
        r <- if (!is.null(cd) && nrow(cd) > 0L) cd$name[cd$appid == aid] else character(0)
        if (length(r)) r[1] else paste("App", aid)
      }, character(1))

      if (is_fac) {
        plots <- lapply(b$app_ids, function(aid) {
          sub <- d[d$appid == aid, , drop = FALSE]
          col <- b$colors[[as.character(aid)]]
          nm <- if (nrow(sub)) sub$label[1] else paste("App", aid)
          pl <- plot_ly(sub, x = ~day, y = ~plot_value, type = "scatter", mode = "lines",
                        connectgaps = FALSE, name = nm,
                        line = list(color = col, width = 2, shape = if (step) "hv" else "linear"))
          plotly_intel_dark(pl, ylab = ylab, font_size = 11)
        })
        return(plotly::subplot(plots, nrows = length(plots), shareX = TRUE, titleY = TRUE))
      }

      p <- plot_ly()
      for (aid in b$app_ids) {
        sub <- d[d$appid == aid, , drop = FALSE]
        if (nrow(sub) == 0L) next
        col <- b$colors[[as.character(aid)]]
        p <- p |> add_trace(data = sub, x = ~day, y = ~plot_value, type = "scatter", mode = "lines",
                            connectgaps = FALSE, name = sub$label[1],
                            line = list(color = col, width = 2.4, shape = if (step) "hv" else "linear"))
      }
      y_lbl <- if (is_idx) sprintf("Індекс (база 100 на %s)", format(al$base_date)) else ylab
      plotly_intel_dark(p, xlab = "Дата (UTC)", ylab = y_lbl)
    }

    output$p_players <- renderPlotly({
      b <- bundle(); req(isTRUE(b$ok))
      render_cmp_series(b$players_map, "players", "Гравці онлайн", step = FALSE, allow_norm = TRUE, metric_type = "players")
    })

    output$p_prices <- renderPlotly({
      b <- bundle(); req(isTRUE(b$ok))
      render_cmp_series(b$prices_map, "final_price", paste("Ціна,", b$currency), step = TRUE, allow_norm = FALSE, metric_type = "price")
    })

    output$p_reviews <- renderPlotly({
      b <- bundle(); req(isTRUE(b$ok))
      render_cmp_series(b$reviews_map, "total_reviews", "Накопичені відгуки", step = FALSE, allow_norm = TRUE, metric_type = "reviews")
    })

    output$p_pos_share <- renderPlotly({
      b <- bundle(); req(isTRUE(b$ok))
      rm_pct <- lapply(b$reviews_map, function(d) {
        if (is.data.frame(d) && nrow(d) && "positive_share" %in% names(d)) d$pos_pct <- 100 * d$positive_share
        d
      })
      render_cmp_series(rm_pct, "pos_pct", "Позитивні відгуки (%)", step = FALSE, allow_norm = FALSE, metric_type = "positive_share")
    })
  })
}
