# Робочий простір 05: Research Lab — зафіксовані наукові результати дослідження (H1–H3, моделі, стійкість, post-hoc, межі).
# Фільтри Market Overview та зовнішні запити ніколи не змінюють зафіксовані таблиці й вердикти.

research_lab_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("banner")),
    bslib::card(
      fill = FALSE, class = "mb-3",
      bslib::card_header("Вердикти гіпотез дослідження H1–H3 (протокол v1.0.2)"),
      div(style = "overflow-x:auto;", DTOutput(ns("verdicts_dt")))
    ),
    bslib::layout_columns(
      col_widths = c(6, 6), fill = FALSE,
      bslib::card(bslib::card_header("Реплікація H1: Table 4 Spearman (95% ДІ) vs Rizani et al. (2023)"), plotlyOutput(ns("rep_plot"), height = "340px")),
      bslib::card(bslib::card_header("Стійкість H2: 9 OLS-сумісних перевірок (плюс R6 NB окремо)"), plotlyOutput(ns("rob_plot"), height = "340px"))
    ),
    br(),
    bslib::layout_columns(
      col_widths = c(6, 6), fill = FALSE,
      bslib::card(bslib::card_header("Основні регресійні моделі M1–M3, M3_CL, M3F та H3 контраст"), div(style = "overflow-x:auto;", DTOutput(ns("models_dt")))),
      bslib::card(bslib::card_header("Post-hoc специфікаційні тести, кластери та GVIF діагностика"), div(style = "overflow-x:auto;", DTOutput(ns("posthoc_dt"))))
    ),
    br(),
    bslib::card(
      fill = FALSE,
      bslib::card_header("Методологія та чесні обмеження наукового висновку"),
      tags$ul(
        style = "margin-bottom:0; line-height:1.55;",
        tags$li(tags$strong("Спостережний зріз: "), "регресія M3 оцінює між-ігрову статистичну асоціацію за фіксованих контрольних змінних, а не причинний ефект зміни цінника."),
        tags$li(tags$strong("Популярність ≠ продажі: "), "накопичені відгуки вимірюють слід активності гравців і не тотожні тиражу чи доходу."),
        tags$li(tags$strong("Реплікація H1: "), "у варіанті з безкоштовними іграми сегмент Indie/multi показав значущий від'ємний зв'язок (-0.218); серед суто платних усі 6 груп позитивні, але 2 мультиплеєрні групи не досягають протокольного мінімуму N = 200."),
        tags$li(tags$strong("Нелінійність та ізоляція: "), "post-hoc сплайн фіксує нелінійність форми кривої; зовнішні дані платформи ніколи не змінюють запечатану вибірку.")
      )
    )
  )
}

research_lab_server <- function(id, ctx_rv) {
  moduleServer(id, function(input, output, session) {
    an_rv <- reactive({
      ctx <- ctx_rv()
      req(isTRUE(ctx$ok))
      ctx$analysis
    })

    output$banner <- renderUI({
      ctx <- ctx_rv()
      if (!isTRUE(ctx$ok)) {
        return(div(class = "si-scope-banner warn", ctx$reason %||% "Не вдалося завантажити опубліковане дослідження."))
      }
      an <- ctx$analysis
      kr <- an$key_results
      div(
        class = "si-scope-banner",
        sprintf("Зафіксований snapshot: %s | Запуск: %s | Дата відліку: %s | База N = %s | У M3 N = %s | У M3F N = %s · Незмінний published bundle.",
                kr$snapshot_id, kr$analysis_run_id, kr$reference_date,
                fmt_int(kr$n_analysis_base), fmt_int(kr$n_paid_regression), fmt_int(kr$n_all_m3f))
      )
    })

    output$verdicts_dt <- renderDT({
      an <- an_rv()
      DT::datatable(an$verdicts, class = "compact stripe", options = list(dom = "t", paging = FALSE, scrollX = TRUE), rownames = FALSE)
    })

    output$rep_plot <- renderPlotly({
      an <- an_rv()
      rep <- an$replication
      a <- rep[rep$sample_variant == "A_all" & is.finite(rep$v1_spearman), , drop = FALSE]
      validate(need(nrow(a) > 0, "Недостатньо груп"))
      a$grp <- paste(a$indie_label, a$mode_group, sep = " / ")
      p <- plot_ly(a, x = ~v1_spearman, y = ~grp, type = "scatter", mode = "markers", name = "Наше дослідження",
                   error_x = list(type = "data", symmetric = FALSE,
                                  array = ~(v1_ci_high - v1_spearman), arrayminus = ~(v1_spearman - v1_ci_low)),
                   marker = list(color = "#C9F54A", size = 10)) |>
        add_markers(x = ~orig_r, y = ~grp, name = "Rizani 2023", marker = list(color = "#F59E0B", symbol = "diamond", size = 10))
      plotly_intel_dark(p, xlab = "Коефіцієнт кореляції Spearman", ylab = "") |>
        plotly::layout(margin = list(l = 135, r = 20, t = 25, b = 55), legend = list(orientation = "h", x = 0, y = -0.22))
    })

    output$rob_plot <- renderPlotly({
      an <- an_rv()
      rob <- an$robustness
      sub <- rob[rob$scale_comparable_ols %in% TRUE & rob$exec_status == "SUCCESS" & is.finite(rob$estimate), , drop = FALSE]
      validate(need(nrow(sub) > 0, "Немає OLS-сумісних перевірок"))
      p <- plot_ly(sub, x = ~estimate, y = ~spec_id, type = "scatter", mode = "markers",
                   error_x = list(type = "data", symmetric = FALSE,
                                  array = ~(ci_high - estimate), arrayminus = ~(estimate - ci_low)),
                   marker = list(color = "#7955E8", size = 9))
      plotly_intel_dark(p, xlab = "Оцінка нахилу log1p(price)", ylab = "") |>
        plotly::layout(margin = list(l = 115, r = 20, t = 25, b = 55))
    })

    output$models_dt <- renderDT({
      an <- an_rv()
      reg <- an$regression
      sub <- reg[reg$term %in% c("P", "is_free_num"), c("model", "term", "n", "estimate", "std_error", "ci_low", "ci_high", "r_squared"), drop = FALSE]
      sub$estimate  <- round(sub$estimate, 4)
      sub$std_error <- round(sub$std_error, 4)
      sub$ci_low    <- round(sub$ci_low, 4)
      sub$ci_high   <- round(sub$ci_high, 4)
      sub$r_squared <- round(sub$r_squared, 4)
      DT::datatable(sub, class = "compact stripe", options = list(dom = "t", paging = FALSE, scrollX = TRUE), rownames = FALSE)
    })

    output$posthoc_dt <- renderDT({
      an <- an_rv()
      ph <- an$posthoc_spec_tests
      validate(need(!is.null(ph) && nrow(ph) > 0, "Post-hoc тести відсутні"))
      disp <- ph[, c("check", "se_type", "f_stat", "p_value", "status"), drop = FALSE]
      disp$f_stat  <- round(disp$f_stat, 2)
      disp$p_value <- fmt_pval(disp$p_value)
      DT::datatable(disp, class = "compact stripe", options = list(dom = "t", paging = FALSE, scrollX = TRUE), rownames = FALSE)
    })
  })
}
