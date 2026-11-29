# Робочий простір 02: Game Explorer — універсальний пошук будь-якої доступної гри Steam.

game_explorer_ui <- function(id) {
  ns <- NS(id)
  tagList(
    bslib::card(
      fill = FALSE,
      bslib::card_header("Універсальний пошук будь-якої гри Steam (назва, AppID або Store URL)"),
      div(
        class = "row g-2 align-items-end si-filter-row",
        div(class = "col-md-4", textInput(ns("q"), "Пошуковий запит:", placeholder = "Напр.: Fallout 4, 377160 або store.steampowered.com/app/...")),
        div(class = "col-md-2", si_select_input(ns("type_filter"), "Тип:", choices = c("Усі типи" = "all", "Ігри (game)" = "game", "DLC" = "dlc", "Демо" = "demo", "Інструменти" = "tool"))),
        div(class = "col-md-2", si_select_input(ns("scope_filter"), "Контекст:", choices = c("Весь Steam + каталог" = "all", "Лише вибірка 10k" = "research_only", "Лише поза вибіркою" = "outside_only"))),
        div(class = "col-md-2", si_select_input(ns("currency"), "Валюта:", choices = c("USD", "UAH", "EUR"), selected = "USD")),
        div(class = "col-md-2", actionButton(ns("go"), "Знайти", class = "btn btn-primary w-100", style = "background:#C9F54A;color:#141414;font-weight:700;border:none;height:38px;"))
      )
    ),
    br(),
    uiOutput(ns("search_meta")),
    bslib::card(
      fill = FALSE,
      bslib::card_header(
        div(
          class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          textOutput(ns("res_title"), inline = TRUE),
          div(
            class = "d-flex gap-2 align-items-center",
            actionButton(ns("open_selected"), "Відкрити Game Intelligence →", class = "btn btn-sm", style = "background:#7955E8;color:#fff;font-weight:600;"),
            actionButton(ns("add_compare"), "+ Додати до Comparison Lab", class = "btn btn-outline-light btn-sm")
          )
        )
      ),
      div(style = "width:100%; overflow-x:auto;", DTOutput(ns("table"))),
      div(
        class = "d-flex justify-content-between align-items-center mt-2",
        actionButton(ns("prev_page"), "← Попередня", class = "btn btn-outline-secondary btn-sm"),
        textOutput(ns("page_info"), inline = TRUE),
        actionButton(ns("next_page"), "Наступна →", class = "btn btn-outline-secondary btn-sm")
      ),
      div(
        class = "si-attribution",
        span("Пошук поза вибіркою використовує локальний індекс і ", tags$a(href = "https://steamidx.com", target = "_blank", "Data from Steam Index"), " · «Розробник / Рік» для зовнішніх ігор доступні при пошуку за назвою або після відкриття у Game Intelligence (batch API не повертає ці поля)."),
        textOutput(ns("provider_note"), inline = TRUE)
      )
    )
  )
}

game_explorer_server <- function(id, runtime, ctx_rv, catalog_rv, external_query_rv,
                                 on_open_game, on_add_compare) {
  moduleServer(id, function(input, output, session) {
    page_rv <- reactiveVal(1L)
    submitted_q <- reactiveVal("")

    observeEvent(external_query_rv(), {
      eq <- external_query_rv()
      if (!is.null(eq) && nzchar(trimws(eq))) {
        updateTextInput(session, "q", value = eq)
        submitted_q(eq)
        page_rv(1L)
      }
    })

    # Легкий debounce при наборі або негайно по кнопці Знайти
    q_debounced <- debounce(reactive(input$q), 550)
    observeEvent(q_debounced(), {
      submitted_q(q_debounced() %||% "")
      page_rv(1L)
    }, ignoreInit = TRUE)

    observeEvent(input$go, {
      submitted_q(input$q %||% "")
      page_rv(1L)
    })

    observeEvent(list(input$type_filter, input$scope_filter, input$currency), { page_rv(1L) }, ignoreInit = TRUE)
    observeEvent(input$prev_page, { page_rv(max(1L, page_rv() - 1L)) })
    observeEvent(input$next_page, { page_rv(page_rv() + 1L) })

    search_res <- reactive({
      ctx <- ctx_rv()
      games <- if (isTRUE(ctx$ok)) ctx$games else NULL
      cat_df <- catalog_rv()
      search_steam_catalog(
        runtime = runtime,
        query = submitted_q(),
        snapshot_games = games,
        catalog_df = cat_df,
        type_filter = input$type_filter %||% "all",
        scope_filter = input$scope_filter %||% "all",
        currency = input$currency %||% "USD",
        page = page_rv(),
        page_size = 20L
      )
    })

    output$search_meta <- renderUI({
      r <- search_res()
      if (isTRUE(r$api$used_remote) && !identical(r$api$status, "ok") && !identical(r$api$status, "cache_hit") && !identical(r$api$status, "stale_cache")) {
        return(div(class = "si-scope-banner warn",
                   sprintf("Дистанційний пошук обмежено (%s): %s. Показано локальні збіги з вибірки та каталогу.",
                           r$api$status %||% "offline", r$api$message %||% "офлайн")))
      }
      NULL
    })

    output$res_title <- renderText({
      r <- search_res()
      sprintf("Знайдено позицій: %s", fmt_int(r$total_matches))
    })

    output$page_info <- renderText({
      r <- search_res()
      sprintf("Сторінка %d з %d", r$page, r$total_pages)
    })

    output$provider_note <- renderText({
      r <- search_res()
      sprintf("Джерело: %s (%s)", r$api$source %||% "local", r$api$status %||% "ok")
    })

    output$table <- renderDT({
      r <- search_res()
      df <- r$items
      validate(need(nrow(df) > 0, "За цим запитом нічого не знайдено. Спробуйте іншу назву, числовий AppID або URL Steam."))
      disp <- data.frame(
        AppID = df$appid,
        Назва = df$name,
        Тип = df$type,
        Вибірка = ifelse(df$in_research_sample, "У вибірці 10k", "Поза вибіркою"),
        Розробник = ifelse(nzchar(df$developer), df$developer, "—"),
        Рік = ifelse(is.na(df$release_year), "—", as.character(df$release_year)),
        Ціна = vapply(seq_len(nrow(df)), function(i) fmt_currency_val(df$final_price[i], df$currency[i], df$price_state[i]), character(1)),
        Знижка = ifelse(is.na(df$discount_percent) | df$discount_percent == 0L, "—", paste0("-", df$discount_percent, "%")),
        Онлайн = ifelse(is.na(df$current_players), "—", fmt_int(df$current_players)),
        Джерело = df$source,
        stringsAsFactors = FALSE
      )
      DT::datatable(disp, selection = "single", class = "compact stripe hover",
                    options = list(dom = "t", paging = FALSE, scrollX = TRUE, order = list()), rownames = FALSE)
    })

    selected_appid <- reactive({
      sel <- input$table_rows_selected
      df <- search_res()$items
      if (is.null(sel) || !length(sel) || nrow(df) == 0L) return(NA_integer_)
      as.integer(df$appid[sel[1]])
    })

    observeEvent(input$open_selected, {
      aid <- selected_appid()
      if (is.na(aid)) {
        showNotification("Виберіть рядок гри у таблиці.", type = "warning")
      } else {
        on_open_game(aid)
      }
    })

    observeEvent(input$add_compare, {
      aid <- selected_appid()
      if (is.na(aid)) {
        showNotification("Виберіть рядок гри у таблиці.", type = "warning")
      } else {
        on_add_compare(aid)
      }
    })
  })
}
