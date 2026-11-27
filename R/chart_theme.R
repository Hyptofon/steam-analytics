# Єдина візуальна мова проєкту: Scientific Gaming Editorial.
# Містить палітру, ggplot2-теми для світлого дослідницького режиму (Notebook / Report)
# і темного презентаційного режиму (Slides / Dashboard), а також helpers для Plotly.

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

  indie         = "#F59E0B",
  non_indie     = "#38BDF8",
  paid          = "#38BDF8",
  free          = "#F59E0B"
)

theme_steam_eda <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = STEAM_PALETTE$bg_light, color = NA),
      panel.background = ggplot2::element_rect(fill = STEAM_PALETTE$bg_light, color = NA),
      panel.grid.major = ggplot2::element_line(color = STEAM_PALETTE$grid_light, linewidth = 0.45),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(color = STEAM_PALETTE$text_light, face = "bold", size = base_size + 2, margin = ggplot2::margin(b = 6)),
      plot.subtitle = ggplot2::element_text(color = STEAM_PALETTE$muted_light, size = base_size - 1, margin = ggplot2::margin(b = 10)),
      plot.caption = ggplot2::element_text(color = STEAM_PALETTE$muted_light, size = base_size - 2.5, hjust = 0, margin = ggplot2::margin(t = 8)),
      axis.title = ggplot2::element_text(color = STEAM_PALETTE$text_light, size = base_size),
      axis.text = ggplot2::element_text(color = STEAM_PALETTE$muted_light, size = base_size - 1.5),
      strip.text = ggplot2::element_text(color = STEAM_PALETTE$text_light, face = "bold", size = base_size - 0.5),
      legend.position = "top",
      legend.title = ggplot2::element_text(color = STEAM_PALETTE$text_light, size = base_size - 1),
      legend.text = ggplot2::element_text(color = STEAM_PALETTE$muted_light, size = base_size - 1),
      plot.margin = ggplot2::margin(12, 14, 10, 12)
    )
}

theme_steam_dark <- function(base_size = 14) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = STEAM_PALETTE$bg_dark, color = NA),
      panel.background = ggplot2::element_rect(fill = STEAM_PALETTE$bg_dark, color = NA),
      panel.grid.major = ggplot2::element_line(color = STEAM_PALETTE$grid_dark, linewidth = 0.45),
      panel.grid.minor = ggplot2::element_blank(),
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

plotly_steam_dark <- function(p, title = NULL, xlab = NULL, ylab = NULL, font_size = 20) {
  plotly::layout(
    p,
    title = if (is.null(title)) NULL else list(text = title, font = list(size = font_size + 2, color = STEAM_PALETTE$text_dark)),
    paper_bgcolor = STEAM_PALETTE$bg_dark,
    plot_bgcolor = STEAM_PALETTE$bg_dark,
    font = list(size = font_size, color = STEAM_PALETTE$text_dark),
    xaxis = list(title = xlab, gridcolor = STEAM_PALETTE$grid_dark, zerolinecolor = STEAM_PALETTE$grid_dark,
                 tickfont = list(size = font_size, color = STEAM_PALETTE$muted_dark)),
    yaxis = list(title = ylab, gridcolor = STEAM_PALETTE$grid_dark, zerolinecolor = STEAM_PALETTE$grid_dark,
                 tickfont = list(size = font_size, color = STEAM_PALETTE$muted_dark)),
    margin = list(l = 80, r = 40, t = if (is.null(title)) 30 else 60, b = 70)
  )
}
