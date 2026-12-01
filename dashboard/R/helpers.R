# Спільні допоміжні функції для Dashboard V2 (STEAM INTELLIGENCE PLATFORM).
# Без старого Live Mode: виключно завантаження верифікованої вибірки/bundle, фільтрація, форматування та UI-елементи.

load_intelligence_modules <- function(root) {
  subdirs <- c("storage", "providers", "live_analytics")
  for (sd in subdirs) {
    dir_p <- file.path(root, "R", sd)
    if (dir.exists(dir_p)) {
      fs <- sort(list.files(dir_p, pattern = "\\.R$", full.names = TRUE))
      for (f in fs) source(f, encoding = "UTF-8")
    }
  }
  mod_dir <- file.path(root, "dashboard", "modules")
  if (dir.exists(mod_dir)) {
    ms <- sort(list.files(mod_dir, pattern = "\\.R$", full.names = TRUE))
    for (f in ms) source(f, encoding = "UTF-8")
  }
  invisible(TRUE)
}

dashboard_filter_games <- function(df, genre = "all", price_range = c(0, Inf), year_range = c(1990, 2030),
                                   indie = "all", biz = "all", mode = "all", plat = "all",
                                   include_na = FALSE) {
  if (is.null(df) || nrow(df) == 0L) return(df)
  if (!is.null(genre) && !identical(genre, "all") && genre %in% names(df)) {
    df <- df[df[[genre]] %in% TRUE, , drop = FALSE]
  }
  if (!is.null(price_range) && length(price_range) == 2L && all(is.finite(price_range))) {
    p_ok <- !is.na(df$price_usd) & df$price_usd >= price_range[1] & df$price_usd <= price_range[2]
    if (isTRUE(include_na)) p_ok <- p_ok | is.na(df$price_usd)
    df <- df[p_ok, , drop = FALSE]
  }
  if (!is.null(year_range) && length(year_range) == 2L && all(is.finite(year_range))) {
    y_ok <- !is.na(df$release_year) & df$release_year >= year_range[1] & df$release_year <= year_range[2]
    if (isTRUE(include_na)) y_ok <- y_ok | is.na(df$release_year)
    df <- df[y_ok, , drop = FALSE]
  }
  if (identical(indie, "indie")) df <- df[df$genre_indie %in% TRUE, , drop = FALSE]
  if (identical(indie, "non_indie")) df <- df[df$genre_indie %in% FALSE, , drop = FALSE]
  if (identical(biz, "paid")) {
    paid_st <- if (isTRUE(include_na)) c("paid", "paid_no_price") else "paid"
    df <- df[df$price_status %in% paid_st, , drop = FALSE]
  } else if (identical(biz, "free")) {
    df <- df[df$price_status %in% "free" | (df$is_free %in% TRUE), , drop = FALSE]
  }
  if (!is.null(mode) && !identical(mode, "all")) df <- df[df$mode_group %in% mode, , drop = FALSE]
  if (identical(plat, "windows")) df <- df[df$platform_windows %in% TRUE, , drop = FALSE]
  if (identical(plat, "mac")) df <- df[df$platform_mac %in% TRUE, , drop = FALSE]
  if (identical(plat, "linux")) df <- df[df$platform_linux %in% TRUE, , drop = FALSE]
  df
}

# Завантажує виключно опублікований верифікований research snapshot + analysis bundle (без перемикача режимів).
dashboard_load_published_context <- function(root) {
  tryCatch({
    an <- load_published_analysis(
      root = root,
      verify_snapshot_chain = TRUE,
      require_notebooks = TRUE,
      require_posthoc = TRUE
    )
    snap_dir <- resolve_snapshot_for_bundle(an$manifest, root = root)
    df <- read_snapshot_games(snap_dir, verify = TRUE)
    df <- df[df$in_analysis_base %in% TRUE, , drop = FALSE]
    df$release_year <- suppressWarnings(as.integer(format(df$release_date, "%Y")))
    list(ok = TRUE, snapshot_dir = snap_dir, snapshot_id = an$manifest$snapshot_id,
         analysis = an, games = df, reason = "OK")
  }, error = function(e) {
    list(ok = FALSE, snapshot_dir = NULL, snapshot_id = NA_character_,
         analysis = NULL, games = data.frame(), reason = conditionMessage(e))
  })
}

# На хостингу читаємо лише поля, потрібні для інтерактивного перегляду.
dashboard_load_hosted_view <- function(path) {
  view <- readRDS(path)
  games <- view$games
  list(ok = TRUE, snapshot_dir = NULL,
       analysis = list(key_results = list(reference_date = view$reference_date)),
       games = games, catalog = view$catalog, reason = "OK")
}

si_kpi_tile <- function(label, value, sub = "", accent = "uv") {
  div(
    class = paste("si-kpi-tile", accent),
    div(class = "si-kpi-label", label),
    div(class = "si-kpi-val", value),
    if (nzchar(sub)) div(class = "si-kpi-sub", sub) else NULL
  )
}

fmt_currency_val <- function(val, cur = "USD", price_state = "paid") {
  if (identical(price_state, "free_to_play")) return("Безкоштовна (F2P)")
  if (identical(price_state, "temporarily_free")) return("Тимчасово безкоштовна (-100%)")
  if (is.null(val) || !is.finite(val)) return("—")
  sym <- switch(toupper(cur), USD = "$", EUR = "€", UAH = "₴", GBP = "£", paste0(toupper(cur), " "))
  if (toupper(cur) %in% c("UAH", "PLN")) {
    paste0(formatC(val, format = "f", digits = 2, big.mark = " "), " ", sym)
  } else {
    paste0(sym, formatC(val, format = "f", digits = 2, big.mark = " "))
  }
}

plotly_intel_dark <- function(p, title = NULL, xlab = NULL, ylab = NULL, font_size = 13) {
  plotly::layout(
    p,
    title = if (is.null(title)) NULL else list(text = title, font = list(size = font_size + 2, color = "#F5F2EB")),
    paper_bgcolor = "#1C1C21",
    plot_bgcolor = "#1C1C21",
    font = list(size = font_size, color = "#F5F2EB", family = "Inter, Segoe UI, sans-serif"),
    xaxis = list(title = xlab, gridcolor = "#2E2E38", zerolinecolor = "#3A3A48",
                 tickfont = list(size = font_size - 1, color = "#A1A1AA"), automargin = TRUE),
    yaxis = list(title = ylab, gridcolor = "#2E2E38", zerolinecolor = "#3A3A48",
                 tickfont = list(size = font_size - 1, color = "#A1A1AA"), automargin = TRUE),
    margin = list(l = 65, r = 24, t = if (is.null(title)) 24 else 50, b = 55),
    legend = list(font = list(color = "#F5F2EB", size = 12))
  )
}

# Випадаючий список, прив'язаний до <body> (dropdownParent = "body"), щоб не обрізатися межами bslib::card чи sidebar.
si_select_input <- function(inputId, label, choices, selected = NULL, multiple = FALSE, width = NULL, ...) {
  shiny::selectizeInput(
    inputId = inputId,
    label = label,
    choices = choices,
    selected = selected,
    multiple = multiple,
    width = width,
    options = list(dropdownParent = "body", ...)
  )
}
