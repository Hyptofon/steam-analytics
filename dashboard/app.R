# STEAM INTELLIGENCE PLATFORM — Research & Market Analytics (Dashboard V2)
# Поєднує наукове дослідження 10 000 ігор із пошуком, профілями, історією та порівнянням будь-яких ігор Steam.
# Запуск: Rscript scripts/steam_analytics.R --stage=dashboard

library(shiny)
library(bslib)
library(plotly)
library(DT)

root <- normalizePath(if (file.exists("config/collection.yml")) "." else "..", winslash = "/", mustWork = TRUE)
source(file.path(root, "R", "load_all.R"), encoding = "UTF-8")
source(file.path(root, "R", "chart_theme.R"), encoding = "UTF-8")
source(file.path(root, "dashboard", "R", "helpers.R"), encoding = "UTF-8")
load_intelligence_modules(root)

hosted_view <- file.path(root, "data", "dashboard-view.rds")
is_hosted <- file.exists(hosted_view)
hosted_context <- if (is_hosted) dashboard_load_hosted_view(hosted_view) else NULL
presentation_href <- if (is_hosted) {
  "https://steam-analytics-web.vercel.app/presentation/presentation.html"
} else {
  "materials/presentation/presentation.html"
}
report_href <- if (is_hosted) {
  "https://steam-analytics-web.vercel.app/reports/Report.html"
} else {
  "materials/reports/Report.html"
}

ui <- bslib::page_navbar(
  id = "main_nav",
  title = HTML("STEAM <span class='si-accent-dot'>//</span> INTELLIGENCE PLATFORM"),
  window_title = "STEAM // INTELLIGENCE PLATFORM",
  fillable = FALSE,
  theme = bslib::bs_theme(
    version = 5,
    bg = "#141414",
    fg = "#F5F2EB",
    primary = "#C9F54A",
    secondary = "#7955E8",
    base_font = "Inter, Segoe UI, system-ui, sans-serif"
  ),
  header = tagList(
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "css/intelligence.css"),
      tags$script(src = "js/intelligence.js")
    )
  ),
  bslib::nav_panel("01. Market Overview", value = "overview", market_overview_ui("mod_overview")),
  bslib::nav_panel("02. Game Explorer", value = "explorer", game_explorer_ui("mod_explorer")),
  bslib::nav_panel("03. Game Intelligence", value = "intelligence", game_intelligence_ui("mod_intelligence")),
  bslib::nav_panel("04. Comparison Lab", value = "compare", comparison_lab_ui("mod_compare")),
  bslib::nav_spacer(),
  bslib::nav_menu(
    "Матеріали",
    bslib::nav_item(tags$a("Презентація", class = "dropdown-item",
                           href = presentation_href, target = "_blank", rel = "noopener")),
    bslib::nav_item(tags$a("Науковий звіт", class = "dropdown-item",
                           href = report_href, target = "_blank", rel = "noopener"))
  ),
  bslib::nav_item(
    div(
      class = "si-topbar-tools",
      div(
        class = "si-global-search-wrap",
        htmltools::tagQuery(textInput("global_search_q", NULL, placeholder = "Швидкий пошук Steam (/): назва, AppID або URL"))$find("input")$addAttrs(`aria-label` = "Швидкий пошук Steam")$allTags(),
        actionButton("global_search_go", "Пошук", class = "btn btn-sm", style = "background:#C9F54A;color:#141414;font-weight:700;height:34px;")
      ),
      uiOutput("provider_status_pills")
    )
  )
)

server <- function(input, output, session) {
  runtime <- new_intel_runtime(root = root)
  ctx_rv <- reactiveVal(hosted_context %||% dashboard_load_published_context(root))

  # Лінивий індекс локального каталогу AppID (читається лише при потребі)
  catalog_cache_val <- NULL
  catalog_rv <- reactive({
    if (!is.null(catalog_cache_val)) return(catalog_cache_val)
    ctx <- ctx_rv()
    df <- ctx$catalog %||% load_local_catalog_index(
      root = root,
      snapshot_dir = if (isTRUE(ctx$ok)) ctx$snapshot_dir else NULL,
      snapshot_games = if (isTRUE(ctx$ok)) ctx$games else NULL
    )
    catalog_cache_val <<- df
    df
  })

  # Стан вибраної гри та списку порівняння зберігається між переключеннями вкладок (без хардкоду AppID)
  init_games <- isolate(ctx_rv()$games)
  default_ids <- if (!is.null(init_games) && nrow(init_games) >= 2L) {
    ord <- init_games[order(-ifelse(is.na(init_games$total_reviews), -1, init_games$total_reviews)), , drop = FALSE]
    as.integer(utils::head(ord$appid, 2L))
  } else integer(0)

  selected_appid_rv <- reactiveVal(if (length(default_ids)) default_ids[1] else NA_integer_)
  compare_ids_rv    <- reactiveVal(default_ids)
  explorer_query_rv <- reactiveVal("")

  # Компактний індикатор статусу провайдерів (без старого Live Mode!)
  output$provider_status_pills <- renderUI({
    # Залежність від вибраної гри/навігації оновлює лічильник квоти після запитів
    selected_appid_rv()
    compare_ids_rv()
    has_idx <- steamidx_has_key()
    rem <- runtime$rate$steamidx$remaining
    lim <- runtime$rate$steamidx$limit %||% 1440L
    idx_txt <- if (!has_idx) {
      "Steam Index: без ключа (offline/Steam API)"
    } else if (!is.na(rem)) {
      sprintf("Steam Index: %d/%d", rem, lim)
    } else {
      "Steam Index: підключено"
    }
    cs <- intel_cache_stats(runtime$cache_dir)
    div(
      class = "d-flex gap-2 align-items-center",
      span(class = paste("si-provider-pill", if (has_idx) "ok" else "warn"), idx_txt),
      span(class = "si-provider-pill", sprintf("Кеш: %d", cs$n_files))
    )
  })

  # Глобальний пошук у topbar
  observeEvent(input$global_search_go, {
    q <- trimws(input$global_search_q %||% "")
    if (!nzchar(q)) return()
    p <- parse_steam_query(q)
    if (identical(p$kind, "appid")) {
      selected_appid_rv(p$appid)
      bslib::nav_select("main_nav", "intelligence", session = session)
    } else {
      explorer_query_rv(q)
      bslib::nav_select("main_nav", "explorer", session = session)
    }
  })

  open_game_profile <- function(aid) {
    selected_appid_rv(as.integer(aid))
    bslib::nav_select("main_nav", "intelligence", session = session)
  }

  add_to_comparison <- function(aid) {
    aid <- as.integer(aid)
    cur <- compare_ids_rv()
    if (aid %in% cur) {
      showNotification("Гра вже додана до Comparison Lab.", type = "message"); return()
    }
    if (length(cur) >= 5L) {
      showNotification("У Comparison Lab можна порівнювати до 5 ігор.", type = "warning"); return()
    }
    compare_ids_rv(c(cur, aid))
    showNotification(sprintf("Додано гру #%d до Comparison Lab (%d/5).", aid, length(cur) + 1L), type = "message")
  }

  market_overview_server("mod_overview", ctx_rv)
  game_explorer_server("mod_explorer", runtime, ctx_rv, catalog_rv, explorer_query_rv, open_game_profile, add_to_comparison)
  game_intelligence_server("mod_intelligence", runtime, ctx_rv, selected_appid_rv, add_to_comparison)
  comparison_lab_server("mod_compare", runtime, compare_ids_rv)
}

shinyApp(ui, server, onStart = function() {
  if (is_hosted) return(invisible(NULL))
  materials_dir <- tempfile("steam-materials-")
  for (file in c("presentation/presentation.html", "reports/Report.html")) {
    target <- file.path(materials_dir, file)
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(file.path(root, file), target)) {
      stop("Не вдалося опублікувати HTML-матеріал: ", file, call. = FALSE)
    }
  }
  shiny::addResourcePath("materials", materials_dir)
})
