# Презентаційний графічний модуль (STEAM / BEYOND THE NUMBERS — R Plotly + Editorial SVG).
# Основні аналітичні графіки (S05, S07–S13) будуються на R Plotly з font >= 20px, лініями >= 3px,
# коректною responsive-геометрією (100% контейнера, без width:960px) та розділеними text/hovertext.
# Резервні візуалізації (B01–B06) експортуються у SVG/PNG.

BEYOND_PAL <- list(
  carbon       = "#141414",
  carbon_surf  = "#1E1E22",
  carbon_grid  = "#2B2B31",
  carbon_text  = "#F5F2EB",
  carbon_muted = "#B0AEA6",
  lime         = "#C9F54A",
  uv_dark      = "#8B6DF0",
  coral_dark   = "#E87155",
  ochre_dark   = "#E5A83B",
  teal_dark    = "#34D399",

  paper        = "#F4F0E8",
  paper_surf   = "#EAE4D7",
  paper_grid   = "#DCD5C6",
  paper_text   = "#18181B",
  paper_muted  = "#524E48",
  uv_light     = "#5B3CC4",
  coral_light  = "#C2412D",
  ochre_light  = "#B47B2B",
  indie_light  = "#D97706",
  teal_light   = "#0F766E",
  stone        = "#8C8B85"
)

beyond_plotly_base <- function(p,
                               dark = FALSE,
                               height = 430,
                               margin = list(l = 80, r = 36, t = 28, b = 70),
                               showlegend = FALSE) {
  fg <- if (dark) BEYOND_PAL$carbon_text else BEYOND_PAL$paper_text
  grid_c <- if (dark) BEYOND_PAL$carbon_grid else BEYOND_PAL$paper_grid

  p <- p |>
    plotly::layout(
      autosize = TRUE,
      height = height,
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font = list(family = "Segoe UI, Arial, sans-serif", size = 20, color = fg),
      margin = margin,
      showlegend = showlegend,
      hoverlabel = list(
        bgcolor = if (dark) "#232329" else "#FFFFFF",
        bordercolor = if (dark) BEYOND_PAL$lime else BEYOND_PAL$uv_light,
        font = list(family = "Segoe UI, Arial, sans-serif", size = 18, color = fg)
      ),
      xaxis = list(
        gridcolor = grid_c,
        zeroline = FALSE,
        automargin = TRUE,
        title = list(font = list(size = 20, color = fg)),
        tickfont = list(size = 18, color = fg)
      ),
      yaxis = list(
        gridcolor = grid_c,
        zeroline = FALSE,
        automargin = TRUE,
        title = list(font = list(size = 20, color = fg)),
        tickfont = list(size = 18, color = fg)
      )
    ) |>
    plotly::config(displayModeBar = FALSE, responsive = TRUE)

  # Критично: замінюємо стандартну htmlwidgets sizingPolicy (960x480), щоб графік не виходив за вузькі колонки
  p$width <- "100%"
  p$height <- height
  if (!is.null(p$sizingPolicy)) {
    p$sizingPolicy$defaultWidth <- "100%"
    p$sizingPolicy$defaultHeight <- height
    p$sizingPolicy$padding <- 0
    if (!is.null(p$sizingPolicy$browser)) {
      p$sizingPolicy$browser$defaultWidth <- "100%"
      p$sizingPolicy$browser$defaultHeight <- height
    }
    if (!is.null(p$sizingPolicy$knitr)) {
      p$sizingPolicy$knitr$defaultWidth <- "100%"
      p$sizingPolicy$knitr$defaultHeight <- height
      p$sizingPolicy$knitr$figure <- FALSE
    }
  }
  p
}

# --- S05: Розподіл відгуків у натуральних одиницях на логарифмічній шкалі (Plotly) ---
make_plotly_s05_reviews <- function(m, height = 435) {
  rev_raw <- m$base$total_reviews[is.finite(m$base$total_reviews)]
  x <- log1p(rev_raw)
  # Окремий інтервал [0, 0.55) ізолює нульові значення (log1p(0)=0 < 0.55 < log1p(1)=0.693)
  brks <- c(0, seq(0.55, max(x) + 0.35, length.out = 26L))
  hs <- graphics::hist(x, breaks = brks, plot = FALSE, right = FALSE)
  bin_id <- findInterval(x, brks, rightmost.closed = TRUE, all.inside = TRUE)

  q99_x <- log1p(m$eda$q99_rev)
  med_x <- log1p(m$eda$med_rev)
  q90_x <- log1p(m$eda$q90_rev)
  is_top <- hs$mids >= q99_x
  cols <- ifelse(is_top, BEYOND_PAL$uv_light, "#ACA597")
  cols[1L] <- BEYOND_PAL$coral_light
  max_y <- max(hs$counts) * 1.16

  range_lbls <- vapply(seq_along(hs$counts), function(k) {
    vals <- rev_raw[bin_id == k]
    if (length(vals) == 0L) return("Порожній інтервал")
    lo <- min(vals)
    hi <- max(vals)
    if (lo == hi) {
      sprintf("%s відгуків", format(lo, big.mark = " ", trim = TRUE))
    } else {
      sprintf("%s–%s відгуків", format(lo, big.mark = " ", trim = TRUE), format(hi, big.mark = " ", trim = TRUE))
    }
  }, character(1))

  df <- data.frame(
    mid = hs$mids,
    cnt = hs$counts,
    col = cols,
    htxt = sprintf("%s<br>Ігор: <b>%s</b>", range_lbls, format(hs$counts, big.mark = " ", trim = TRUE)),
    stringsAsFactors = FALSE
  )

  rev_br <- log1p(c(0, 10, 100, 1000, 10000, 100000))
  rev_lb <- c("0", "10", "100", "1 тис.", "10 тис.", "100 тис.")

  p <- plotly::plot_ly(
    df, x = ~mid, y = ~cnt, type = "bar",
    marker = list(color = df$col, line = list(color = BEYOND_PAL$paper, width = 1.2)),
    hovertext = ~htxt,
    hovertemplate = "%{hovertext}<extra></extra>"
  ) |>
    beyond_plotly_base(dark = FALSE, height = height, margin = list(l = 84, r = 24, t = 28, b = 70)) |>
    plotly::layout(
      bargap = 0.05,
      shapes = list(
        list(type = "line", x0 = med_x, x1 = med_x, y0 = 0, y1 = max_y * 0.94,
             line = list(color = BEYOND_PAL$coral_light, width = 3.8)),
        list(type = "line", x0 = q90_x, x1 = q90_x, y0 = 0, y1 = max_y * 0.70,
             line = list(color = BEYOND_PAL$uv_light, width = 3.2, dash = "dash"))
      ),
      annotations = list(
        list(x = med_x + 0.16, y = max_y * 0.90, xanchor = "left", showarrow = FALSE,
             text = sprintf("<b>Медіана = %s</b>", m$fmt_int(m$eda$med_rev)),
             font = list(size = 20, color = BEYOND_PAL$coral_light)),
        list(x = q90_x + 0.16, y = max_y * 0.65, xanchor = "left", showarrow = FALSE,
             text = sprintf("<b>90%% ≤ %s</b>", m$fmt_int(m$eda$q90_rev)),
             font = list(size = 19, color = BEYOND_PAL$uv_light)),
        list(x = log1p(m$eda$max_rev) - 0.15, y = max_y * 0.34, xanchor = "right", showarrow = FALSE,
             text = sprintf("<b>Топ-1%% (%.1f%% усіх відгуків)</b>", 100 * m$eda$top1_share),
             font = list(size = 19, color = BEYOND_PAL$uv_light))
      ),
      xaxis = list(
        title = list(text = "Кількість відгуків (вісь log1p із натуральними мітками)", font = list(size = 20)),
        tickvals = rev_br, ticktext = rev_lb, tickfont = list(size = 18),
        gridcolor = BEYOND_PAL$paper_grid
      ),
      yaxis = list(
        title = list(text = "Кількість ігор", font = list(size = 20)),
        range = c(0, max_y), tickfont = list(size = 18),
        gridcolor = BEYOND_PAL$paper_grid
      )
    )
  p
}

# Place estimates in the right margin, aligned to the corresponding plot rows.
plotly_estimate_column <- function(y, labels, colors, title, title_color) {
  header <- list(xref = "paper", x = 1.035, yref = "paper", y = 1.035,
                 xanchor = "left", yanchor = "bottom", showarrow = FALSE,
                 text = title, font = list(size = 15, color = title_color))
  values <- lapply(seq_along(y), function(i) {
    list(xref = "paper", x = 1.035, yref = "y", y = y[[i]],
         xanchor = "left", yanchor = "middle", showarrow = FALSE, text = labels[[i]],
         font = list(size = 19, color = colors[[i]]))
  })
  c(list(header), values)
}

# --- S07: Реплікація H1 — 6 груп (Усі ігри vs Лише платні) на Plotly ---
make_plotly_s07_h1 <- function(m, variant = c("A_all", "B_paid"), height = 435) {
  variant <- match.arg(variant)
  seg_uk <- c("Indie" = "Indie", "Non-Indie" = "Без Indie")
  mod_uk <- c("single" = "Одиночна", "multi" = "Мультиплеєр", "both" = "Обидва")
  replication <- m$analysis$replication
  rep_v <- replication[replication$sample_variant == variant, , drop = FALSE]
  rep_v$lbl <- sprintf("%s · %s (n=%s)", unname(seg_uk[rep_v$indie_label]), unname(mod_uk[rep_v$mode_group]),
                       format(rep_v$n, big.mark = " ", trim = TRUE))
  rep_v <- rep_v[rev(seq_len(nrow(rep_v))), , drop = FALSE]
  rep_v$y_idx <- seq_len(nrow(rep_v))
  reference_y <- rep_v$y_idx + 0.20
  estimate_y <- rep_v$y_idx - 0.17
  row_bounds <- c(0.45, nrow(rep_v) + 0.55)
  rep_v$col <- ifelse(rep_v$n < 200, BEYOND_PAL$stone,
                      ifelse(rep_v$v1_spearman < 0, BEYOND_PAL$coral_dark, BEYOND_PAL$lime))

  # Identical domain and ticks in both panels include every confidence interval.
  bounds <- range(c(0, replication$orig_r, replication$v1_ci_low, replication$v1_ci_high), finite = TRUE)
  tick_step <- 0.2
  tick_bounds <- c(floor(bounds[1] / tick_step), ceiling(bounds[2] / tick_step)) * tick_step
  axis_range <- tick_bounds + c(-0.025, 0.025)
  shps <- list(list(type = "line", x0 = 0, x1 = 0, y0 = row_bounds[1], y1 = row_bounds[2],
                    layer = "below",
                    line = list(color = BEYOND_PAL$carbon_muted, width = 2, dash = "dash")))
  for (i in seq_len(nrow(rep_v))) {
    shps[[length(shps) + 1L]] <- list(
      type = "line",
      x0 = rep_v$v1_ci_low[i], x1 = rep_v$v1_ci_high[i],
      y0 = estimate_y[i], y1 = estimate_y[i], layer = "below",
      line = list(color = rep_v$col[i], width = 3.8, dash = if (rep_v$n[i] < 200) "dot" else "solid")
    )
  }

  plotly::plot_ly() |>
    plotly::add_markers(
      x = rep_v$orig_r, y = reference_y,
      name = "Rizani et al. (2023)",
      marker = list(symbol = "diamond", size = 12, color = BEYOND_PAL$ochre_dark),
      hovertext = sprintf("%s<br>Rizani et al. (2023): r = %.2f", rep_v$lbl, rep_v$orig_r),
      hovertemplate = "%{hovertext}<extra></extra>"
    ) |>
    plotly::add_markers(
      x = rep_v$v1_spearman, y = estimate_y,
      name = "Наша оцінка (95% ДІ)",
      marker = list(size = 12, color = rep_v$col),
      hovertext = sprintf("%s<br>Наш Spearman: %.3f [%.3f; %.3f]",
                          rep_v$lbl, rep_v$v1_spearman, rep_v$v1_ci_low, rep_v$v1_ci_high),
      hovertemplate = "%{hovertext}<extra></extra>"
    ) |>
    beyond_plotly_base(dark = TRUE, height = height, margin = list(l = 243, r = 87, t = 61, b = 67), showlegend = TRUE) |>
    plotly::layout(
      shapes = shps,
      annotations = plotly_estimate_column(
        estimate_y, sprintf("<b>%+.2f</b>", rep_v$v1_spearman), rep_v$col, "Наша ρ", BEYOND_PAL$carbon_muted
      ),
      legend = list(
        orientation = "h", x = 0, y = 1.18, yanchor = "top",
        font = list(size = 16, color = BEYOND_PAL$carbon_text),
        bgcolor = "rgba(0,0,0,0)"
      ),
      xaxis = list(
        title = list(text = "Кореляція ціни й відгуків · пунктир ДІ при n < 200",
                     font = list(size = 17, color = BEYOND_PAL$carbon_text)),
        automargin = FALSE, range = axis_range, tickvals = seq(tick_bounds[1], tick_bounds[2], by = tick_step),
        tickfont = list(size = 16, color = BEYOND_PAL$carbon_text), gridcolor = BEYOND_PAL$carbon_grid
      ),
      yaxis = list(
        tickvals = rep_v$y_idx, ticktext = rep_v$lbl, range = row_bounds, automargin = FALSE,
        tickfont = list(size = 16, color = BEYOND_PAL$carbon_text), gridcolor = "rgba(0,0,0,0)"
      )
    )
}

# --- S08: Роль F2P — чистий diverging dumbbell / point-range для Indie · мультиплеєр (Plotly) ---
make_plotly_s08_f2p <- function(m, height = 395) {
  df <- data.frame(
    variant = c(
      sprintf("Усі ігри (n = %s, із $0 F2P)", m$fmt_int(m$h1$rep_a_ind_m$n)),
      sprintf("Лише платні (n = %s < 200)", m$fmt_int(m$h1$rep_b_ind_m$n))
    ),
    y_idx = c(2, 1),
    rho = c(m$h1$rep_a_ind_m$v1_spearman, m$h1$rep_b_ind_m$v1_spearman),
    lo  = c(m$h1$rep_a_ind_m$v1_ci_low,  m$h1$rep_b_ind_m$v1_ci_low),
    hi  = c(m$h1$rep_a_ind_m$v1_ci_high, m$h1$rep_b_ind_m$v1_ci_high),
    col = c(BEYOND_PAL$coral_dark, BEYOND_PAL$lime),
    stringsAsFactors = FALSE
  )

  shps <- list(
    list(type = "line", x0 = 0, x1 = 0, y0 = 0.4, y1 = 2.6,
         line = list(color = BEYOND_PAL$carbon_muted, width = 3, dash = "dash")),
    list(type = "line", x0 = df$lo[1], x1 = df$hi[1], y0 = 2, y1 = 2,
         line = list(color = df$col[1], width = 5.5)),
    list(type = "line", x0 = df$lo[2], x1 = df$hi[2], y0 = 1, y1 = 1,
         line = list(color = df$col[2], width = 5.5, dash = "dot"))
  )

  plotly::plot_ly(df) |>
    plotly::add_segments(
      x = df$rho[1], xend = df$rho[2], y = 2, yend = 1,
      line = list(color = "#52525E", width = 3, dash = "dot"),
      hoverinfo = "skip"
    ) |>
    plotly::add_markers(
      x = ~rho, y = ~y_idx,
      marker = list(size = 18, color = df$col),
      hovertext = sprintf("%s<br>Spearman = %+.3f [%.3f; %.3f]", df$variant, df$rho, df$lo, df$hi),
      hovertemplate = "%{hovertext}<extra></extra>"
    ) |>
    beyond_plotly_base(dark = TRUE, height = height, margin = list(l = 235, r = 34, t = 28, b = 70)) |>
    plotly::layout(
      shapes = shps,
      annotations = list(
        list(x = -0.04, y = df$y_idx[1] + 0.30, xanchor = "right", showarrow = FALSE,
             text = sprintf("<b>%+.3f</b>  [%.3f; %.3f]", df$rho[1], df$lo[1], df$hi[1]),
             font = list(size = 20, color = df$col[1])),
        list(x = 0.04, y = df$y_idx[2] + 0.30, xanchor = "left", showarrow = FALSE,
             text = sprintf("<b>%+.3f</b>  [%.3f; %.3f]", df$rho[2], df$lo[2], df$hi[2]),
             font = list(size = 20, color = df$col[2]))
      ),
      xaxis = list(
        title = list(text = "Кореляція Spearman у сегменті Indie · мультиплеєр", font = list(size = 20, color = BEYOND_PAL$carbon_text)),
        range = c(-0.56, 0.68), tickvals = c(-0.4, -0.2, 0, 0.2, 0.4, 0.6),
        tickfont = list(size = 18, color = BEYOND_PAL$carbon_text), gridcolor = BEYOND_PAL$carbon_grid
      ),
      yaxis = list(
        tickvals = df$y_idx, ticktext = df$variant, range = c(0.4, 2.65),
        tickfont = list(size = 18, color = BEYOND_PAL$carbon_text), gridcolor = "rgba(0,0,0,0)"
      )
    )
}

# --- S09: Покрокова регресія M1 -> M2 -> M3 (Plotly) ---
make_plotly_s09_models <- function(m, height = 425) {
  df <- data.frame(
    step = c(
      "M1 · лише ціна",
      "M2 · + вік, Indie, режим",
      "M3 · + жанри, EA, ОС"
    ),
    y_idx = c(3, 2, 1),
    est = c(m$reg$m1$estimate, m$reg$m2$estimate, m$reg$m3$estimate),
    lo  = c(m$reg$m1$ci_low,   m$reg$m2$ci_low,   m$reg$m3$ci_low),
    hi  = c(m$reg$m1$ci_high,  m$reg$m2$ci_high,  m$reg$m3$ci_high),
    r2  = c(m$reg$m1$r2,       m$reg$m2$r2,       m$reg$m3$r2),
    col = c(BEYOND_PAL$stone, BEYOND_PAL$stone, BEYOND_PAL$uv_light),
    stringsAsFactors = FALSE
  )
  shps <- list(list(type = "line", x0 = 0, x1 = 0, y0 = 0.4, y1 = 3.6,
                    line = list(color = BEYOND_PAL$coral_light, width = 3, dash = "dash")))
  for (i in seq_len(nrow(df))) {
    shps[[length(shps) + 1L]] <- list(
      type = "line", x0 = df$lo[i], x1 = df$hi[i], y0 = df$y_idx[i], y1 = df$y_idx[i],
      line = list(color = df$col[i], width = if (i == 3L) 6 else 4.5)
    )
  }
  lbl_txt <- c(
    sprintf("<b>%.3f</b> · R²=%.1f%%", df$est[1], 100 * df$r2[1]),
    sprintf("<b>%.3f</b> · R²=%.1f%%", df$est[2], 100 * df$r2[2]),
    sprintf("<b>%.4f</b> [%.3f; %.3f]", df$est[3], df$lo[3], df$hi[3])
  )
  annots <- lapply(seq_len(nrow(df)), function(i) {
    list(x = df$lo[i], y = df$y_idx[i] + 0.32, xanchor = "left", showarrow = FALSE,
         text = lbl_txt[i], font = list(size = 19, color = df$col[i]))
  })
  plotly::plot_ly(df) |>
    plotly::add_markers(
      x = ~est, y = ~y_idx, marker = list(size = c(15, 15, 19), color = df$col),
      hovertext = sprintf("%s<br>Умовний нахил = %.4f [%.4f; %.4f]<br>R² = %.2f%%", df$step, df$est, df$lo, df$hi, 100 * df$r2),
      hovertemplate = "%{hovertext}<extra></extra>"
    ) |>
    beyond_plotly_base(dark = FALSE, height = height, margin = list(l = 225, r = 42, t = 28, b = 68)) |>
    plotly::layout(
      shapes = shps,
      annotations = annots,
      xaxis = list(title = list(text = "Умовний нахил log1p(ціна) → log1p(відгуки)", font = list(size = 20)),
                   range = c(-0.04, 1.32), tickvals = c(0, 0.25, 0.5, 0.75, 1.0, 1.25), tickfont = list(size = 18), gridcolor = BEYOND_PAL$paper_grid),
      yaxis = list(tickvals = df$y_idx, ticktext = df$step, range = c(0.4, 3.65),
                   tickfont = list(size = 19), gridcolor = "rgba(0,0,0,0)")
    )
}

# --- S10: Практичні цінові контрасти M3 (Plotly, без $ у тексті) ---
make_plotly_s10_contrasts <- function(m, height = 400) {
  pc <- m$reg$pc
  pc$lbl <- sprintf("%.2f → %.2f USD", pc$price_a, pc$price_b)
  pc$y_idx <- rev(seq_len(nrow(pc)))
  pc$is_main <- abs(pc$price_a - 9.99) < 0.05
  pc$col <- ifelse(pc$is_main, BEYOND_PAL$uv_light, BEYOND_PAL$stone)

  shps <- list(list(type = "line", x0 = 1, x1 = 1, y0 = 0.4, y1 = nrow(pc) + 0.6,
                    line = list(color = BEYOND_PAL$coral_light, width = 3, dash = "dash")))
  for (i in seq_len(nrow(pc))) {
    shps[[length(shps) + 1L]] <- list(
      type = "line", x0 = pc$ratio_ci_low[i], x1 = pc$ratio_ci_high[i], y0 = pc$y_idx[i], y1 = pc$y_idx[i],
      line = list(color = pc$col[i], width = if (pc$is_main[i]) 6.0 else 4.5)
    )
  }
  plotly::plot_ly(pc) |>
    plotly::add_markers(
      x = ~ratio_1p, y = ~y_idx, marker = list(size = ifelse(pc$is_main, 19, 15), color = pc$col),
      hovertext = sprintf("%s<br>Множник (1 + відгуки): %.3f× [%.2f; %.2f]", pc$lbl, pc$ratio_1p, pc$ratio_ci_low, pc$ratio_ci_high),
      hovertemplate = "%{hovertext}<extra></extra>"
    ) |>
    plotly::add_text(
      x = ~ratio_1p, y = ~y_idx + 0.30,
      text = sprintf("<b>%.3f×  [%.2f; %.2f]</b>", pc$ratio_1p, pc$ratio_ci_low, pc$ratio_ci_high),
      textfont = list(size = 20, color = pc$col), hoverinfo = "skip"
    ) |>
    beyond_plotly_base(dark = FALSE, height = height, margin = list(l = 195, r = 36, t = 28, b = 68)) |>
    plotly::layout(
      shapes = shps,
      xaxis = list(title = list(text = "Множник геометричного середнього (1 + відгуки)", font = list(size = 20)),
                   range = c(0.95, 2.08), tickvals = c(1.0, 1.25, 1.5, 1.75, 2.0), tickfont = list(size = 18), gridcolor = BEYOND_PAL$paper_grid),
      yaxis = list(tickvals = pc$y_idx, ticktext = pc$lbl, range = c(0.4, nrow(pc) + 0.65),
                   tickfont = list(size = 19), gridcolor = "rgba(0,0,0,0)")
    )
}

# --- S11: Перевірки стійкості H2 (9 OLS-специфікацій, R6 NB окремо, Plotly) ---
make_plotly_s11_robustness <- function(m, height = 435) {
  lbls <- c(
    M3_base = "Базова модель M3",
    R1 = "Ціна зі знижкою (R1)",
    R3 = "Без топ-1% хітів (R3)",
    R4a = "Лінійний вік (R4a)",
    R4b = "Ефекти року виходу (R4b)",
    R4c = "Точна дата до дня (R4c)",
    R5a = "Лише вік (R5a)",
    R5b = "Вік + Indie (R5b)",
    R5c = "Модель M2 (R5c)",
    R9 = "Кластерні SE (R9)"
  )
  df <- m$analysis$robustness[m$analysis$robustness$spec_id %in% names(lbls), , drop = FALSE]
  df$lbl <- unname(lbls[df$spec_id])
  df <- df[rev(seq_len(nrow(df))), , drop = FALSE]
  df$y_idx <- seq_len(nrow(df))
  df$col <- ifelse(df$spec_id == "M3_base", BEYOND_PAL$uv_light, BEYOND_PAL$teal_light)

  shps <- list(list(type = "line", x0 = 0, x1 = 0, y0 = 0.4, y1 = nrow(df) + 0.6,
                    line = list(color = BEYOND_PAL$coral_light, width = 3, dash = "dash")))
  for (i in seq_len(nrow(df))) {
    shps[[length(shps) + 1L]] <- list(
      type = "line", x0 = df$ci_low[i], x1 = df$ci_high[i], y0 = df$y_idx[i], y1 = df$y_idx[i],
      layer = "below", line = list(color = df$col[i], width = 3.8)
    )
  }
  plotly::plot_ly(df) |>
    plotly::add_markers(
      x = ~estimate, y = ~y_idx, marker = list(size = 13, color = df$col),
      hovertext = sprintf("%s<br>Оцінка = %.4f [%.4f; %.4f] (N=%s)", df$lbl, df$estimate, df$ci_low, df$ci_high, format(df$n, big.mark = " ")),
      hovertemplate = "%{hovertext}<extra></extra>"
    ) |>
    beyond_plotly_base(dark = FALSE, height = height, margin = list(l = 224, r = 96, t = 37, b = 66)) |>
    plotly::layout(
      shapes = shps,
      annotations = plotly_estimate_column(
        df$y_idx, sprintf("<b>%.3f</b>", df$estimate), df$col, "Оцінка", BEYOND_PAL$paper_muted
      ),
      xaxis = list(title = list(text = "Оцінка нахилу ціни (OLS log1p, 95% ДІ)", font = list(size = 20)),
                   range = c(-0.05, 1.28), tickvals = c(0, 0.3, 0.6, 0.9, 1.2), tickfont = list(size = 18), gridcolor = BEYOND_PAL$paper_grid),
      yaxis = list(tickvals = df$y_idx, ticktext = df$lbl, range = c(0.4, nrow(df) + 0.6),
                   tickfont = list(size = 18), gridcolor = "rgba(0,0,0,0)")
    )
}

# --- S12: Двопанельний графік перестановочного плацебо-тесту (без стискання гістограми, Plotly) ---
make_plotly_s12_placebo <- function(m, height = 420) {
  plc <- m$analysis$placebo[is.finite(m$analysis$placebo$beta), , drop = FALSE]
  obs_b <- m$key_results$placebo$observed_beta
  hs <- graphics::hist(plc$beta, breaks = 26, plot = FALSE)
  max_y <- max(hs$counts) * 1.18
  df <- data.frame(
    mid = hs$mids,
    cnt = hs$counts,
    htxt = sprintf("Плацебо ≈ %.3f<br>Ітерацій: <b>%d</b>", hs$mids, hs$counts),
    stringsAsFactors = FALSE
  )

  p_left <- plotly::plot_ly(
    df, x = ~mid, y = ~cnt, type = "bar",
    marker = list(color = "#9F9B92", line = list(color = BEYOND_PAL$paper, width = 1)),
    hovertext = ~htxt,
    hovertemplate = "%{hovertext}<extra></extra>"
  ) |>
    plotly::layout(
      bargap = 0.05,
      shapes = list(
        list(type = "rect", x0 = m$key_results$placebo$perm_q025, x1 = m$key_results$placebo$perm_q975,
             y0 = 0, y1 = max_y * 0.96, fillcolor = "rgba(91, 60, 196, 0.07)", line = list(width = 0), layer = "below"),
        list(type = "line", x0 = m$key_results$placebo$perm_mean, x1 = m$key_results$placebo$perm_mean,
             y0 = 0, y1 = max_y * 0.90, line = list(color = BEYOND_PAL$uv_light, width = 3, dash = "dot"))
      ),
      annotations = list(
        list(x = m$key_results$placebo$perm_mean, y = max_y * 0.94, xanchor = "center", showarrow = FALSE,
             text = sprintf("<b>Плацебо: %.3f</b> (95%%: [%.3f; %.3f])", m$key_results$placebo$perm_mean, m$key_results$placebo$perm_q025, m$key_results$placebo$perm_q975),
             font = list(size = 18, color = BEYOND_PAL$uv_light))
      ),
      xaxis = list(
        title = list(text = "Перестановочні оцінки (масштаб поблизу 0)", font = list(size = 19)),
        range = c(-0.105, 0.105), tickvals = c(-0.08, -0.04, 0, 0.04, 0.08),
        tickfont = list(size = 17), gridcolor = BEYOND_PAL$paper_grid
      ),
      yaxis = list(
        title = list(text = "Кількість ітерацій", font = list(size = 20)),
        range = c(0, max_y), tickfont = list(size = 18), gridcolor = BEYOND_PAL$paper_grid
      )
    )

  p_right <- plotly::plot_ly() |>
    plotly::add_markers(
      x = obs_b, y = max_y * 0.45,
      marker = list(symbol = "diamond", size = 18, color = BEYOND_PAL$coral_light),
      hovertext = sprintf("Спостережувана M2 = %.4f<br>емпіричне p = %.4f", obs_b, m$key_results$placebo$empirical_p),
      hovertemplate = "%{hovertext}<extra></extra>"
    ) |>
    plotly::layout(
      shapes = list(
        list(type = "line", x0 = obs_b, x1 = obs_b, y0 = 0, y1 = max_y * 0.92,
             line = list(color = BEYOND_PAL$coral_light, width = 4.5))
      ),
      annotations = list(
        list(x = obs_b - 0.015, y = max_y * 0.78, xanchor = "right", showarrow = FALSE,
             text = sprintf("<b>Факт M2<br>%.4f</b><br>p = %.4f", obs_b, m$key_results$placebo$empirical_p),
             font = list(size = 19, color = BEYOND_PAL$coral_light)),
        list(x = 0.855, y = max_y * 0.12, xanchor = "left", showarrow = FALSE,
             text = "∥ розрив", font = list(size = 17, color = BEYOND_PAL$paper_muted))
      ),
      xaxis = list(
        title = list(text = "Спостережена M2", font = list(size = 19)),
        range = c(0.84, 1.12), tickvals = c(0.9, 1.0, 1.1),
        tickfont = list(size = 17), gridcolor = BEYOND_PAL$paper_grid
      ),
      yaxis = list(range = c(0, max_y), showticklabels = FALSE, gridcolor = BEYOND_PAL$paper_grid)
    )

  plotly::subplot(p_left, p_right, widths = c(0.68, 0.32), shareY = TRUE, titleX = TRUE, margin = 0.04) |>
    beyond_plotly_base(dark = FALSE, height = height, margin = list(l = 80, r = 24, t = 28, b = 70), showlegend = FALSE)
}

# --- S13: Неоднорідність H3 (Non-Indie vs Indie, Plotly, без $) ---
make_plotly_s13_h3 <- function(m, height = 420) {
  h3c <- m$reg$h3_curve
  non_d <- h3c[h3c$segment == "Ігри без тегу Indie", , drop = FALSE]
  ind_d <- h3c[h3c$segment == "Ігри з тегом Indie", , drop = FALSE]
  price_br <- log1p(c(1, 2, 5, 10, 20, 40))
  price_lb <- c("1", "2", "5", "10", "20", "40 USD")
  rev_br <- log1p(c(1, 10, 100, 1000))
  rev_lb <- c("1", "10", "100", "1 тис.")

  plotly::plot_ly() |>
    plotly::add_ribbons(x = non_d$P, ymin = non_d$ci_low, ymax = non_d$ci_high,
                        fillcolor = "rgba(91, 60, 196, 0.16)", line = list(color = "transparent"),
                        showlegend = FALSE, hoverinfo = "skip") |>
    plotly::add_ribbons(x = ind_d$P, ymin = ind_d$ci_low, ymax = ind_d$ci_high,
                        fillcolor = "rgba(217, 119, 6, 0.16)", line = list(color = "transparent"),
                        showlegend = FALSE, hoverinfo = "skip") |>
    plotly::add_lines(
      x = non_d$P, y = non_d$y,
      name = sprintf("Без тегу Indie (нахил %.3f)", m$reg$h3_non$estimate),
      line = list(color = BEYOND_PAL$uv_light, width = 4.5),
      hovertext = sprintf("Без Indie · ціна %.2f USD → log1p(відгуки) %.2f", non_d$price_usd, non_d$y),
      hovertemplate = "%{hovertext}<extra></extra>"
    ) |>
    plotly::add_lines(
      x = ind_d$P, y = ind_d$y,
      name = sprintf("З тегом Indie (нахил %.3f)", m$reg$h3_ind$estimate),
      line = list(color = BEYOND_PAL$indie_light, width = 4.5),
      hovertext = sprintf("Indie · ціна %.2f USD → log1p(відгуки) %.2f", ind_d$price_usd, ind_d$y),
      hovertemplate = "%{hovertext}<extra></extra>"
    ) |>
    beyond_plotly_base(dark = FALSE, height = height, margin = list(l = 86, r = 36, t = 46, b = 70), showlegend = TRUE) |>
    plotly::layout(
      legend = list(
        orientation = "h", x = 0, y = 1.13,
        font = list(size = 18, color = BEYOND_PAL$paper_text),
        bgcolor = "rgba(0,0,0,0)"
      ),
      xaxis = list(title = list(text = "Базова ціна, USD (шкала log1p)", font = list(size = 20)),
                   tickvals = price_br, ticktext = price_lb, tickfont = list(size = 18), gridcolor = BEYOND_PAL$paper_grid),
      yaxis = list(title = list(text = "Прогнозовані відгуки (шкала log1p)", font = list(size = 20)),
                   tickvals = rev_br, ticktext = rev_lb, tickfont = list(size = 18), gridcolor = BEYOND_PAL$paper_grid)
    )
}

# --- Резервні візуалізації B01–B06 (чисті SVG / PNG без обрізання) ---
theme_beyond_paper <- function(base_size = 16) {
  ggplot2::theme_minimal(base_size = base_size, base_family = "Segoe UI") +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = BEYOND_PAL$paper, color = NA),
      panel.background = ggplot2::element_rect(fill = BEYOND_PAL$paper, color = NA),
      panel.grid.major = ggplot2::element_line(color = BEYOND_PAL$paper_grid, linewidth = 0.55),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title.position = "plot",
      plot.title = ggplot2::element_text(size = base_size + 3, face = "bold", color = BEYOND_PAL$paper_text),
      plot.subtitle = ggplot2::element_text(size = base_size - 1, color = BEYOND_PAL$paper_muted, margin = ggplot2::margin(b = 10)),
      axis.title = ggplot2::element_text(size = base_size, face = "bold", color = BEYOND_PAL$paper_text),
      axis.text = ggplot2::element_text(size = base_size - 0.5, color = BEYOND_PAL$paper_text),
      strip.text = ggplot2::element_text(size = base_size, face = "bold", color = BEYOND_PAL$paper_text),
      legend.position = "none",
      plot.margin = ggplot2::margin(10, 22, 10, 10)
    )
}

save_chart_svg <- function(plot_obj, path, width = 10.4, height = 4.35) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  grDevices::svg(filename = path, width = width, height = height, bg = "transparent")
  on.exit(grDevices::dev.off(), add = TRUE)
  print(plot_obj)
  path
}

save_chart_png <- function(plot_obj, path, width = 10.4, height = 4.3, res = 200) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  grDevices::png(filename = path, width = width * res, height = height * res, res = res, bg = "transparent")
  on.exit(grDevices::dev.off(), add = TRUE)
  print(plot_obj)
  path
}

generate_all_presentation_charts <- function(m, charts_dir) {
  dir.create(charts_dir, recursive = TRUE, showWarnings = FALSE)
  library(ggplot2)
  files <- list()
  seg_uk <- c("Indie" = "Indie", "Non-Indie" = "Без тегу Indie")
  mod_uk <- c("single" = "Лише одиночна", "multi" = "Лише мультиплеєр", "both" = "Обидва режими")

  # B01 — Усі 6 груп: Усі ігри vs Лише платні
  rep_ab <- m$analysis$replication[m$analysis$replication$sample_variant %in% c("A_all", "B_paid") & is.finite(m$analysis$replication$v1_spearman), , drop = FALSE]
  rep_ab$grp_lbl <- factor(sprintf("%s · %s", unname(seg_uk[rep_ab$indie_label]), unname(mod_uk[rep_ab$mode_group])),
                           levels = rev(unique(sprintf("%s · %s", unname(seg_uk[rep_ab$indie_label]), unname(mod_uk[rep_ab$mode_group])))))
  rep_ab$var_lbl <- factor(ifelse(rep_ab$sample_variant == "A_all", "Усі ігри вибірки (із F2P)", "Лише платні ігри"),
                           levels = c("Лише платні ігри", "Усі ігри вибірки (із F2P)"))
  p_b01 <- ggplot(rep_ab, aes(x = grp_lbl, y = v1_spearman, color = (n >= 200 & v1_spearman > 0))) +
    geom_hline(yintercept = 0, linetype = "dashed", color = BEYOND_PAL$stone, linewidth = 1.1) +
    geom_pointrange(aes(ymin = v1_ci_low, ymax = v1_ci_high), linewidth = 1.4, size = 0.9) +
    geom_point(aes(y = orig_r), color = BEYOND_PAL$ochre_light, shape = 18, size = 4.4) +
    geom_text(aes(label = sprintf("r=%.2f (n=%d)", v1_spearman, as.integer(n))), vjust = -1.1, size = 4.0, fontface = "bold") +
    scale_color_manual(values = c("TRUE" = BEYOND_PAL$uv_light, "FALSE" = BEYOND_PAL$coral_light)) +
    coord_flip() + facet_wrap(~ var_lbl) +
    scale_y_continuous(breaks = c(-0.5, -0.25, 0, 0.25, 0.5, 0.75), limits = c(-0.58, 0.88)) +
    labs(subtitle = "95% ДІ Spearman (2026) проти орієнтирів Rizani et al. (2023, жовтий ромб)", x = NULL, y = "Коефіцієнт кореляції") +
    theme_beyond_paper(base_size = 15) +
    theme(panel.grid.major.y = element_blank(), panel.spacing = grid::unit(1.8, "lines"))
  files$b01 <- save_chart_svg(p_b01, file.path(charts_dir, "b01_all_six_groups.svg"), width = 10.6, height = 4.35)

  # B02 — F2P медіани у 6 групах
  f2p <- m$analysis$posthoc_f2p_breakdown
  f2p$grp <- factor(sprintf("%s · %s (%.0f%% F2P)", unname(seg_uk[f2p$indie_label]), unname(mod_uk[f2p$mode_group]), 100 * f2p$share_f2p),
                    levels = rev(sprintf("%s · %s (%.0f%% F2P)", unname(seg_uk[f2p$indie_label]), unname(mod_uk[f2p$mode_group]), 100 * f2p$share_f2p)))
  f2p_long <- rbind(
    data.frame(grp = f2p$grp, kind = "Безкоштовні (F2P)", med = f2p$median_reviews_f2p),
    data.frame(grp = f2p$grp, kind = "Платні", med = f2p$median_reviews_paid)
  )
  p_b02 <- ggplot(f2p_long, aes(x = grp, y = med, fill = kind)) +
    geom_col(position = position_dodge(width = 0.66), width = 0.58) +
    geom_text(aes(label = sprintf("%.0f", med)), position = position_dodge(width = 0.66), hjust = -0.2, size = 4.4, fontface = "bold") +
    scale_fill_manual(values = c("Безкоштовні (F2P)" = BEYOND_PAL$teal_light, "Платні" = BEYOND_PAL$uv_light)) +
    coord_flip() + ylim(0, max(f2p_long$med, na.rm = TRUE) * 1.22) +
    labs(subtitle = "Post-hoc медіанна кількість відгуків (зелений = F2P, фіолетовий = платні)", x = NULL, y = "Медіана відгуків") +
    theme_beyond_paper(base_size = 15) +
    theme(legend.position = "top", legend.title = element_blank(), panel.grid.major.y = element_blank())
  files$b02 <- save_chart_svg(p_b02, file.path(charts_dir, "b02_f2p_medians.svg"), width = 10.4, height = 4.35)

  # B03 — Повні регресійні моделі (M1, M2, M3, M3_CL, M3F)
  reg_b3 <- rbind(
    data.frame(lbl = sprintf("M1: лише ціна (N=%s, R²=%.1f%%)", m$fmt_int(m$reg$m1$n), 100 * m$reg$m1$r2),
               est = m$reg$m1$estimate, lo = m$reg$m1$ci_low, hi = m$reg$m1$ci_high, grp = "paid"),
    data.frame(lbl = sprintf("M2: + вік, Indie, режим (N=%s, R²=%.1f%%)", m$fmt_int(m$reg$m2$n), 100 * m$reg$m2$r2),
               est = m$reg$m2$estimate, lo = m$reg$m2$ci_low, hi = m$reg$m2$ci_high, grp = "paid"),
    data.frame(lbl = sprintf("M3: повна HC3 (N=%s, R²=%.1f%%)", m$fmt_int(m$reg$m3$n), 100 * m$reg$m3$r2),
               est = m$reg$m3$estimate, lo = m$reg$m3$ci_low, hi = m$reg$m3$ci_high, grp = "paid"),
    data.frame(lbl = sprintf("M3_CL: кластери %s (SE=%.4f)", m$fmt_int(m$reg$clusters$n_clusters), m$reg$m3_cl$std_error),
               est = m$reg$m3_cl$estimate, lo = m$reg$m3_cl$ci_low, hi = m$reg$m3_cl$ci_high, grp = "cluster"),
    data.frame(lbl = sprintf("M3F: платні + F2P (N=%s, R²=%.1f%%)", m$fmt_int(m$reg$m3f_p$n), 100 * m$reg$m3f_p$r2),
               est = m$reg$m3f_p$estimate, lo = m$reg$m3f_p$ci_low, hi = m$reg$m3f_p$ci_high, grp = "m3f")
  )
  reg_b3$lbl <- factor(reg_b3$lbl, levels = rev(reg_b3$lbl))
  p_b03 <- ggplot(reg_b3, aes(x = lbl, y = est, color = grp)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = BEYOND_PAL$stone, linewidth = 1.0) +
    geom_pointrange(aes(ymin = lo, ymax = hi), linewidth = 1.6, size = 1.0) +
    geom_text(aes(label = sprintf("%.4f [%.3f; %.3f]", est, lo, hi)), vjust = -1.25, size = 4.4, fontface = "bold") +
    scale_color_manual(values = c("paid" = BEYOND_PAL$uv_light, "cluster" = BEYOND_PAL$indie_light, "m3f" = BEYOND_PAL$teal_light)) +
    coord_flip() + ylim(0, 1.28) +
    labs(subtitle = sprintf("У M3F індикатор безкоштовності додає %+.4f [%.3f; %.3f] на шкалі log1p",
                            m$reg$m3f_f$estimate, m$reg$m3f_f$ci_low, m$reg$m3f_f$ci_high),
         x = NULL, y = "Коефіцієнт ціни на лог-шкалі (95% ДІ)") +
    theme_beyond_paper(base_size = 15) +
    theme(panel.grid.major.y = element_blank())
  files$b03 <- save_chart_svg(p_b03, file.path(charts_dir, "b03_models_full.svg"), width = 10.6, height = 3.45)

  # B04 — Повна карта стійкості (обов'язкові + додаткові підгрупи/R5e)
  rob_all <- m$analysis$robustness[m$analysis$robustness$exec_status == "SUCCESS" & m$analysis$robustness$scale_comparable_ols %in% TRUE, , drop = FALSE]
  b4_lbl <- c(
    M3_base = "База M3", R1 = "R1: ціна зі знижкою", R3 = "R3: без топ-1%",
    R4a = "R4a: лінійний вік", R4b = "R4b: роки релізу FE", R4c = "R4c: точні дати",
    R5a = "R5a: лише вік", R5b = "R5b: вік+Indie", R5c = "R5c: M2", R9 = "R9: Cluster SE",
    M3_on_R5e_sample = "M3 на підвибірці мов", R5e = "R5e: + локалізація",
    R7_Indie = "R7: лише Indie", `R7_Non-Indie` = "R7: Non-Indie",
    R8_single = "R8: single", R8_multi = "R8: multi", R8_both = "R8: both"
  )
  rob_all$lbl <- ifelse(rob_all$spec_id %in% names(b4_lbl), unname(b4_lbl[rob_all$spec_id]), rob_all$spec_id)
  distinct_n <- rob_all$n != m$reg$m3$n
  rob_all$lbl[distinct_n] <- paste0(rob_all$lbl[distinct_n], " · n=", m$fmt_int(rob_all$n[distinct_n]))
  rob_all$lbl <- factor(rob_all$lbl, levels = rev(rob_all$lbl))
  rob_all$grp <- ifelse(rob_all$spec_id == "M3_base", "base", ifelse(rob_all$h2_mandatory %in% TRUE, "mand", "extra"))
  p_b04 <- ggplot(rob_all, aes(x = lbl, y = estimate, color = grp)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = BEYOND_PAL$coral_light, linewidth = 1.0) +
    geom_pointrange(aes(ymin = ci_low, ymax = ci_high), linewidth = 1.2, size = 0.75) +
    geom_text(aes(y = ci_high + 0.06, label = sprintf("%.2f", estimate)), hjust = 0, size = 3.8, fontface = "bold") +
    scale_color_manual(values = c("base" = BEYOND_PAL$uv_light, "mand" = BEYOND_PAL$teal_light, "extra" = BEYOND_PAL$indie_light)) +
    coord_flip() + ylim(-0.05, 2.55) +
    labs(subtitle = sprintf("Усі OLS-специфікації; R6 NB = %.3f [%.2f; %.2f] (окрема шкала); R10 = NOT_APPLICABLE",
                            m$reg$r6$estimate, m$reg$r6$ci_low, m$reg$r6$ci_high),
         x = NULL, y = "Оцінка нахилу (95% ДІ)") +
    theme_beyond_paper(base_size = 14) +
    theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 13))
  files$b04 <- save_chart_svg(p_b04, file.path(charts_dir, "b04_full_robustness.svg"), width = 10.8, height = 4.45)

  # B05 — Діагностика M3 (Residuals vs Fitted + Q-Q Plot)
  rd <- m$analysis$diagnostics_residuals
  rd_sc <- if (nrow(rd) > 4000L) rd[with_local_seed(1L, sample.int(nrow(rd), 4000L)), ] else rd
  p_d1 <- ggplot(rd_sc, aes(x = fitted, y = resid)) +
    geom_point(alpha = 0.25, color = BEYOND_PAL$stone, size = 1.1) +
    geom_hline(yintercept = 0, linetype = "dashed", color = BEYOND_PAL$coral_light, linewidth = 1.0) +
    geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = BEYOND_PAL$uv_light, linewidth = 1.3) +
    labs(title = "Залишки vs підігнані", subtitle = sprintf("Scatter %d із N=%s", nrow(rd_sc), m$fmt_int(nrow(rd))),
         x = "Підігнане log1p(відгуки)", y = "Залишок") +
    theme_beyond_paper(base_size = 14.5)
  p_d2 <- ggplot(rd, aes(sample = std_resid)) +
    stat_qq(alpha = 0.25, color = BEYOND_PAL$uv_light, size = 1.1) +
    stat_qq_line(color = BEYOND_PAL$coral_light, linewidth = 1.1) +
    labs(title = "Q-Q стандартизованих залишків", subtitle = sprintf("Повна вибірка N=%s · макс. GVIF=%.3f", m$fmt_int(nrow(rd)), m$reg$max_gvif),
         x = "Теоретичні N(0,1)", y = "Емпіричні") +
    theme_beyond_paper(base_size = 14.5)
  p_b05 <- patchwork::wrap_plots(p_d1, p_d2, ncol = 2L) &
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = BEYOND_PAL$paper, color = NA))
  files$b05 <- save_chart_png(p_b05, file.path(charts_dir, "b05_diagnostics.png"), width = 10.6, height = 4.25, res = 200)

  # B06 — Нелінійність ns(P, df=3) + Топ-6 Cook's D
  crv <- m$analysis$posthoc_price_curve
  price_br <- log1p(c(1, 2, 5, 10, 20, 50, 100, 200))
  price_lb <- c("1", "2", "5", "10", "20", "50", "100", "200")
  rug_df <- data.frame(P = sort(unique(m$paid$P)))
  p_nl <- ggplot(crv, aes(x = P)) +
    geom_ribbon(aes(ymin = ci_spline_low, ymax = ci_spline_high), fill = BEYOND_PAL$uv_light, alpha = 0.16) +
    geom_line(aes(y = y_spline), color = BEYOND_PAL$uv_light, linewidth = 1.6) +
    geom_line(aes(y = y_linear), color = BEYOND_PAL$coral_light, linewidth = 1.3, linetype = "dashed") +
    geom_rug(data = rug_df, aes(x = P, y = NULL), sides = "b", alpha = 0.3, color = BEYOND_PAL$stone) +
    scale_x_continuous(breaks = price_br, labels = price_lb) +
    labs(title = "Сплайн ns(P, df=3) vs лінійна M3", subtitle = sprintf("Post-hoc F=%.1f (HC3); дорогий сегмент рідко представлений", m$reg$sp_p_hc3$f_stat[1]),
         x = "Базова ціна, USD (лог-шкала)", y = "Прогноз log1p(відгуки)") +
    theme_beyond_paper(base_size = 14)

  inf <- utils::head(m$analysis$posthoc_influential, 6L)
  inf$game_lbl <- factor(substr(inf$name, 1, 22), levels = rev(substr(inf$name, 1, 22)))
  p_ck <- ggplot(inf, aes(x = game_lbl, y = cooks_d)) +
    geom_hline(yintercept = inf$cook_threshold_4n[1], linetype = "dashed", color = BEYOND_PAL$coral_light, linewidth = 1.1) +
    geom_segment(aes(xend = game_lbl, y = 0, yend = cooks_d), color = BEYOND_PAL$stone, linewidth = 1.1) +
    geom_point(color = BEYOND_PAL$uv_light, size = 4.2) +
    geom_text(aes(label = sprintf("%.4f", cooks_d)), hjust = -0.15, size = 4.0, fontface = "bold") +
    coord_flip() + ylim(0, max(inf$cooks_d) * 1.30) +
    labs(title = "Топ-6 за Cook's Distance",
         subtitle = sprintf("Макс. %.4f (< 0.5–1.0); %d > 4/n", m$reg$top1_infl$cooks_d[1], m$reg$cooks_gt_4n),
         x = NULL, y = "Cook's D") +
    theme_beyond_paper(base_size = 14) + theme(panel.grid.major.y = element_blank())
  p_b06 <- patchwork::wrap_plots(p_nl, p_ck, ncol = 2L) &
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = BEYOND_PAL$paper, color = NA))
  files$b06 <- save_chart_svg(p_b06, file.path(charts_dir, "b06_nonlinearity_cook.svg"), width = 10.8, height = 4.25)

  files
}
