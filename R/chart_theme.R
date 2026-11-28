# Єдина візуальна мова проєкту: Scientific Gaming Editorial.
# Палітра, ggplot2-теми (світла дослідницька / темна презентаційна), форматування чисел
# і безпечні стани відсутності даних.

STEAM_PALETTE <- list(
  bg_dark       = "#0F172A",
  surface_dark  = "#1E293B",
  grid_dark     = "#334155",
  text_dark     = "#F1F5F9",
  muted_dark    = "#94A3B8",

  bg_light      = "#FFFFFF",
  surface_light = "#F8FAFC",
  grid_light    = "#E2E8F0",
  text_light    = "#0F172A",
  muted_light   = "#475569",

  cyan          = "#38BDF8",
  blue          = "#2563EB",
  amber         = "#F59E0B",
  emerald       = "#10B981",
  coral         = "#EF4444",
  neutral       = "#64748B",

  # Розділені семантичні кольори без накладання категорій в одному контексті
  indie         = "#F59E0B",
  non_indie     = "#2563EB",
  paid          = "#38BDF8",
  free          = "#10B981"
)

fmt_int <- function(x) {
  ifelse(is.na(x) | !is.finite(x), "—", format(round(x), big.mark = " ", scientific = FALSE, trim = TRUE))
}

fmt_num <- function(x, digits = 2L) {
  ifelse(is.na(x) | !is.finite(x), "—", formatC(x, format = "f", digits = digits, big.mark = " "))
}

fmt_usd <- function(x, digits = 2L) {
  ifelse(is.na(x) | !is.finite(x), "—", paste0("$", formatC(x, format = "f", digits = digits, big.mark = " ")))
}

fmt_pct <- function(x, digits = 1L) {
  ifelse(is.na(x) | !is.finite(x), "—", paste0(formatC(100 * x, format = "f", digits = digits), "%"))
}

fmt_ci <- function(est, low, high, digits = 3L) {
  ok <- is.finite(est) & is.finite(low) & is.finite(high)
  ifelse(!ok, "—", sprintf(paste0("%.", digits, "f [%.", digits, "f; %.", digits, "f]"), est, low, high))
}

# Ніколи не перетворює вкрай мале p-value на "0.000".
fmt_pval <- function(p) {
  vapply(p, function(v) {
    if (is.na(v) || !is.finite(v)) return("—")
    if (v < 0.0001) return("< 0.0001")
    if (v < 0.001) return("< 0.001")
    sprintf("%.4f", v)
  }, character(1))
}

theme_steam_eda <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = STEAM_PALETTE$bg_light, color = NA),
      panel.background = ggplot2::element_rect(fill = STEAM_PALETTE$bg_light, color = NA),
      panel.grid.major = ggplot2::element_line(color = STEAM_PALETTE$grid_light, linewidth = 0.45),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title.position = "plot",
      plot.title = ggplot2::element_text(color = STEAM_PALETTE$text_light, face = "bold", size = base_size + 2, margin = ggplot2::margin(b = 5)),
      plot.subtitle = ggplot2::element_text(color = STEAM_PALETTE$muted_light, size = base_size - 1, margin = ggplot2::margin(b = 10)),
      plot.caption = ggplot2::element_text(color = STEAM_PALETTE$muted_light, size = base_size - 2.5, hjust = 0, margin = ggplot2::margin(t = 8)),
      axis.title = ggplot2::element_text(color = STEAM_PALETTE$text_light, size = base_size - 0.5),
      axis.text = ggplot2::element_text(color = STEAM_PALETTE$muted_light, size = base_size - 1.5),
      strip.text = ggplot2::element_text(color = STEAM_PALETTE$text_light, face = "bold", size = base_size - 0.5),
      legend.position = "top",
      legend.title = ggplot2::element_text(color = STEAM_PALETTE$text_light, size = base_size - 1),
      legend.text = ggplot2::element_text(color = STEAM_PALETTE$muted_light, size = base_size - 1),
      plot.margin = ggplot2::margin(12, 16, 10, 12)
    )
}

theme_steam_dark <- function(base_size = 14) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = STEAM_PALETTE$bg_dark, color = NA),
      panel.background = ggplot2::element_rect(fill = STEAM_PALETTE$bg_dark, color = NA),
      panel.grid.major = ggplot2::element_line(color = STEAM_PALETTE$grid_dark, linewidth = 0.45),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title.position = "plot",
      plot.title = ggplot2::element_text(color = STEAM_PALETTE$text_dark, face = "bold", size = base_size + 3, margin = ggplot2::margin(b = 6)),
      plot.subtitle = ggplot2::element_text(color = STEAM_PALETTE$muted_dark, size = base_size - 1, margin = ggplot2::margin(b = 10)),
      plot.caption = ggplot2::element_text(color = STEAM_PALETTE$muted_dark, size = base_size - 3, hjust = 0, margin = ggplot2::margin(t = 8)),
      axis.title = ggplot2::element_text(color = STEAM_PALETTE$text_dark, size = base_size),
      axis.text = ggplot2::element_text(color = STEAM_PALETTE$muted_dark, size = base_size - 1.5),
      strip.text = ggplot2::element_text(color = STEAM_PALETTE$text_dark, face = "bold", size = base_size),
      legend.position = "top",
      legend.title = ggplot2::element_text(color = STEAM_PALETTE$text_dark, size = base_size - 1),
      legend.text = ggplot2::element_text(color = STEAM_PALETTE$muted_dark, size = base_size - 1),
      plot.margin = ggplot2::margin(14, 16, 12, 14)
    )
}

plot_insufficient_data <- function(title, message = "Недостатньо даних для цієї візуалізації", caption = NULL) {
  ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0.5, y = 0.5, label = message, size = 4.5,
                      color = STEAM_PALETTE$muted_light, fontface = "italic") +
    ggplot2::xlim(0, 1) + ggplot2::ylim(0, 1) +
    ggplot2::labs(title = title, caption = caption) +
    theme_steam_eda() +
    ggplot2::theme(axis.text = ggplot2::element_blank(),
                   axis.title = ggplot2::element_blank(),
                   panel.grid.major = ggplot2::element_blank())
}

plotly_steam_dark <- function(p, title = NULL, xlab = NULL, ylab = NULL, font_size = 20) {
  plotly::layout(
    p,
    title = if (is.null(title)) NULL else list(text = title, font = list(size = font_size + 2, color = STEAM_PALETTE$text_dark)),
    paper_bgcolor = STEAM_PALETTE$bg_dark,
    plot_bgcolor = STEAM_PALETTE$bg_dark,
    font = list(size = font_size, color = STEAM_PALETTE$text_dark),
    xaxis = list(title = xlab, gridcolor = STEAM_PALETTE$grid_dark, zerolinecolor = STEAM_PALETTE$grid_dark,
                 tickfont = list(size = font_size, color = STEAM_PALETTE$muted_dark), automargin = TRUE),
    yaxis = list(title = ylab, gridcolor = STEAM_PALETTE$grid_dark, zerolinecolor = STEAM_PALETTE$grid_dark,
                 tickfont = list(size = font_size, color = STEAM_PALETTE$muted_dark), automargin = TRUE),
    margin = list(l = 95, r = 40, t = if (is.null(title)) 30 else 60, b = 70)
  )
}
