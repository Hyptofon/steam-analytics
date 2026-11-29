# Презентаційний графічний модуль (STEAM / BEYOND THE NUMBERS).
# Пояснювальні візуалізації (explanatory charts) для аудиторії без знання R чи складної статистики.
# Векторний експорт у SVG (grDevices::svg) + високощільний PNG для великої точкової/hex-сітки S07.

BEYOND_PAL <- list(
  carbon       = "#141414",
  carbon_surf  = "#1E1E22",
  carbon_grid  = "#2B2B31",
  carbon_text  = "#F5F2EB",
  carbon_muted = "#A8A69E",
  lime         = "#C9F54A",
  uv_dark      = "#8B6DF0",
  coral_dark   = "#E87155",
  ochre_dark   = "#E5A83B",
  teal_dark    = "#34D399",

  paper        = "#F4F0E8",
  paper_surf   = "#EAE4D7",
  paper_grid   = "#DCD5C6",
  paper_text   = "#18181B",
  paper_muted  = "#57534E",
  uv_light     = "#5B3CC4",
  coral_light  = "#C2412D",
  ochre_light  = "#B47B2B",
  indie_light  = "#D97706",
  teal_light   = "#0F766E",
  stone        = "#92928C"
)

theme_beyond_paper <- function(base_size = 17) {
  ggplot2::theme_minimal(base_size = base_size, base_family = "Segoe UI") +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = BEYOND_PAL$paper, color = NA),
      panel.background = ggplot2::element_rect(fill = BEYOND_PAL$paper, color = NA),
      panel.grid.major = ggplot2::element_line(color = BEYOND_PAL$paper_grid, linewidth = 0.55),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = ggplot2::element_text(size = base_size + 3, face = "bold", color = BEYOND_PAL$paper_text, lineheight = 1.15, margin = ggplot2::margin(b = 6)),
      plot.subtitle = ggplot2::element_text(size = base_size - 1, color = BEYOND_PAL$paper_muted, lineheight = 1.15, margin = ggplot2::margin(b = 12)),
      plot.caption = ggplot2::element_text(size = base_size - 3, color = BEYOND_PAL$paper_muted, hjust = 0, margin = ggplot2::margin(t = 10)),
      axis.title = ggplot2::element_text(size = base_size, face = "bold", color = BEYOND_PAL$paper_text),
      axis.text = ggplot2::element_text(size = base_size - 0.5, color = BEYOND_PAL$paper_text),
      strip.text = ggplot2::element_text(size = base_size, face = "bold", color = BEYOND_PAL$paper_text),
      legend.position = "none",
      plot.margin = ggplot2::margin(12, 22, 12, 12)
    )
}

theme_beyond_dark <- function(base_size = 17) {
  ggplot2::theme_minimal(base_size = base_size, base_family = "Segoe UI") +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = BEYOND_PAL$carbon, color = NA),
      panel.background = ggplot2::element_rect(fill = BEYOND_PAL$carbon, color = NA),
      panel.grid.major = ggplot2::element_line(color = BEYOND_PAL$carbon_grid, linewidth = 0.55),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = ggplot2::element_text(size = base_size + 3, face = "bold", color = BEYOND_PAL$carbon_text, lineheight = 1.15, margin = ggplot2::margin(b = 6)),
      plot.subtitle = ggplot2::element_text(size = base_size - 1, color = BEYOND_PAL$carbon_muted, lineheight = 1.15, margin = ggplot2::margin(b = 12)),
      plot.caption = ggplot2::element_text(size = base_size - 3, color = BEYOND_PAL$carbon_muted, hjust = 0, margin = ggplot2::margin(t = 10)),
      axis.title = ggplot2::element_text(size = base_size, face = "bold", color = BEYOND_PAL$carbon_text),
      axis.text = ggplot2::element_text(size = base_size - 0.5, color = BEYOND_PAL$carbon_text),
      strip.text = ggplot2::element_text(size = base_size, face = "bold", color = BEYOND_PAL$carbon_text),
      legend.position = "none",
      plot.margin = ggplot2::margin(12, 22, 12, 12)
    )
}

save_chart_svg <- function(plot_obj, path, width = 8.4, height = 5.0) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  grDevices::svg(filename = path, width = width, height = height, bg = "transparent")
  on.exit(grDevices::dev.off(), add = TRUE)
  print(plot_obj)
  path
}

save_chart_png <- function(plot_obj, path, width = 8.4, height = 5.0, res = 220) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  grDevices::png(filename = path, width = width * res, height = height * res, res = res, bg = "transparent")
  on.exit(grDevices::dev.off(), add = TRUE)
  print(plot_obj)
  path
}

fmt_rev_tick <- function(x_log1p) {
  v <- round(expm1(x_log1p))
  vapply(v, function(z) {
    if (z <= 0) "0"
    else if (z < 1000) as.character(z)
    else paste0(format(round(z / 1000), big.mark = " ", trim = TRUE), " тис.")
  }, character(1))
}

generate_all_presentation_charts <- function(m, charts_dir) {
  dir.create(charts_dir, recursive = TRUE, showWarnings = FALSE)
  library(ggplot2)
  files <- list()

  # S05 — Розподіл відгуків у натуральних одиницях на log1p-шкалі
  rev_br <- log1p(c(0, 10, 100, 1000, 10000, 100000))
  rev_lb <- c("0", "10", "100", "1 тис.", "10 тис.", "100 тис.")
  med_x  <- log1p(m$eda$med_rev)
  q90_x  <- log1p(m$eda$q90_rev)
  h_cnt  <- max(graphics::hist(log1p(m$base$total_reviews), breaks = 34, plot = FALSE)$counts)
  p_s05 <- ggplot(m$base, aes(x = log1p(total_reviews))) +
    annotate("rect", xmin = log1p(m$eda$q99_rev), xmax = Inf, ymin = 0, ymax = Inf,
             fill = BEYOND_PAL$uv_light, alpha = 0.12) +
    geom_histogram(bins = 34, fill = BEYOND_PAL$stone, color = BEYOND_PAL$paper, alpha = 0.88) +
    geom_vline(xintercept = med_x, color = BEYOND_PAL$coral_light, linewidth = 1.5) +
    geom_vline(xintercept = q90_x, color = BEYOND_PAL$uv_light, linewidth = 1.1, linetype = "dashed") +
    annotate("text", x = med_x + 0.25, y = h_cnt * 1.03, hjust = 0, vjust = 1, size = 5.0, fontface = "bold",
             color = BEYOND_PAL$coral_light,
             label = sprintf("Медіана = %s відгуків\n(половина ігор має менше)", m$fmt_int(m$eda$med_rev))) +
    annotate("text", x = q90_x + 0.25, y = h_cnt * 0.65, hjust = 0, size = 4.7, fontface = "bold",
             color = BEYOND_PAL$uv_light,
             label = sprintf("90%% ігор ≤ %s", m$fmt_int(m$eda$q90_rev))) +
    annotate("text", x = log1p(m$eda$max_rev) - 0.15, y = h_cnt * 0.36, hjust = 1, size = 4.6, fontface = "bold",
             color = BEYOND_PAL$uv_light,
             label = sprintf("Верхній 1%% хітів\nдо %s відгуків", m$fmt_int(m$eda$max_rev))) +
    scale_x_continuous(breaks = rev_br, labels = rev_lb) +
    scale_y_continuous(limits = c(0, h_cnt * 1.14), expand = expansion(mult = c(0, 0.04))) +
    labs(subtitle = sprintf("Усі %s ігор вибірки · лог-шкала, позначки у звичайних числах", m$fmt_int(m$funnel$n_base)),
         x = "Кількість відгуків (логарифмічна шкала)", y = "Кількість ігор") +
    theme_beyond_paper(base_size = 16.0)
  files$s05 <- save_chart_svg(p_s05, file.path(charts_dir, "s05_reviews_dist.svg"), width = 8.4, height = 4.9)

  # S06 — Структура цін платних ігор + медіана $5.99
  pb <- m$paid_base
  pb$tier <- cut(pb$price_usd,
                 breaks = c(0, 1.99, 4.99, 9.99, 19.99, 39.99, Inf),
                 labels = c("$0.99–$1.99", "$2–$4.99", "$5–$9.99", "$10–$19.99", "$20–$39.99", "$40+"),
                 right = TRUE)
  t_df <- as.data.frame(table(tier = pb$tier), stringsAsFactors = FALSE)
  t_df$pct <- t_df$Freq / nrow(pb)
  t_df$tier <- factor(t_df$tier, levels = levels(pb$tier))
  t_df$is_mid <- t_df$tier %in% c("$2–$4.99", "$5–$9.99")
  p_s06 <- ggplot(t_df, aes(x = tier, y = Freq, fill = is_mid)) +
    geom_col(width = 0.68) +
    geom_text(aes(label = sprintf("%s\n(%.0f%%)", format(Freq, big.mark = " ", trim = TRUE), 100 * pct)),
              vjust = -0.25, size = 4.7, fontface = "bold", color = BEYOND_PAL$paper_text, lineheight = 0.95) +
    scale_fill_manual(values = c("TRUE" = BEYOND_PAL$uv_light, "FALSE" = "#B4AFA4")) +
    ylim(0, max(t_df$Freq) * 1.24) +
    labs(subtitle = sprintf("Розподіл базової ціни серед %s платних ігор · медіана = $%.2f", m$fmt_int(nrow(pb)), m$eda$med_price),
         x = "Ціновий діапазон (USD)", y = "Кількість ігор") +
    theme_beyond_paper(base_size = 16) +
    theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(size = 14.5))
  files$s06 <- save_chart_svg(p_s06, file.path(charts_dir, "s06_price_tiers.svg"), width = 8.2, height = 4.7)

  # S07 — Hex/density зв'язку ціни та відгуків (8 598 платних ігор) + медіани за ціновими групами
  price_br <- log1p(c(1, 2, 5, 10, 20, 50, 100, 200))
  price_lb <- c("$1", "$2", "$5", "$10", "$20", "$50", "$100", "$200")
  bm <- m$price_bands[is.finite(m$price_bands$median_reviews), , drop = FALSE]
  p_s07 <- ggplot(m$paid, aes(x = P, y = Y)) +
    geom_bin2d(bins = 28) +
    scale_fill_gradient(low = "#E2DCD0", high = BEYOND_PAL$uv_light, name = "Ігор у комірці") +
    geom_line(data = bm, aes(x = log1p(median_price), y = log1p(median_reviews)),
              color = BEYOND_PAL$coral_light, linewidth = 1.7) +
    geom_point(data = bm, aes(x = log1p(median_price), y = log1p(median_reviews)),
               color = BEYOND_PAL$coral_light, fill = BEYOND_PAL$paper, shape = 21, size = 4.2, stroke = 1.6) +
    annotate("text", x = log1p(22), y = log1p(80000), hjust = 0, size = 4.9, fontface = "bold",
             color = BEYOND_PAL$coral_light,
             label = "Червона лінія:\nмедіана відгуків\nу кожній ціновій групі") +
    annotate("text", x = log1p(1.05), y = log1p(55000), hjust = 0, size = 4.6,
             color = BEYOND_PAL$paper_muted,
             label = "Насичені клітинки =\nнаймасовіша зона ігор") +
    scale_x_continuous(breaks = price_br, labels = price_lb) +
    scale_y_continuous(breaks = rev_br, labels = rev_lb) +
    labs(subtitle = sprintf("Спільна вибірка платних ігор (%s позицій) · обидві шкали логарифмічні, необумовлений огляд", m$fmt_int(nrow(m$paid))),
         x = "Базова ціна, дол. США (логарифмічна шкала)", y = "Кількість відгуків (лог-шкала)") +
    theme_beyond_paper(base_size = 16) +
    theme(legend.position = c(0.86, 0.22),
          legend.background = element_rect(fill = scales::alpha(BEYOND_PAL$paper, 0.88), color = BEYOND_PAL$paper_grid),
          legend.title = element_text(size = 12.5, face = "bold"),
          legend.text = element_text(size = 12))
  files$s07 <- save_chart_png(p_s07, file.path(charts_dir, "s07_density_bridge.png"), width = 8.4, height = 5.0, res = 220)

  # S09 / S09b — Темна сцена: Dumbbell 6 груп H1 (Усі ігри та Лише платні для інтерактивного перемикача)
  seg_uk <- c("Indie" = "Indie", "Non-Indie" = "Без тегу Indie")
  mod_uk <- c("single" = "Лише одиночна", "multi" = "Лише мультиплеєр", "both" = "Обидва режими")
  mk_h1_dumbbell <- function(variant, sub_txt, annotate_gap = FALSE) {
    rep_v <- m$analysis$replication[m$analysis$replication$sample_variant == variant, , drop = FALSE]
    rep_v$grp_lbl <- sprintf("%s · %s (n = %s)",
                             unname(seg_uk[rep_v$indie_label]),
                             unname(mod_uk[rep_v$mode_group]),
                             format(rep_v$n, big.mark = " ", trim = TRUE))
    rep_v$status_cat <- ifelse(rep_v$n < 200, "small", ifelse(rep_v$v1_spearman < 0, "neg", "pos"))
    rep_v$grp_lbl <- factor(rep_v$grp_lbl, levels = rev(rep_v$grp_lbl))

    p <- ggplot(rep_v, aes(y = grp_lbl)) +
      geom_vline(xintercept = 0, linetype = "dashed", color = BEYOND_PAL$carbon_muted, linewidth = 1.0) +
      geom_segment(aes(x = v1_ci_low, xend = v1_ci_high, yend = grp_lbl, color = status_cat, linetype = (status_cat == "small")),
                   linewidth = 1.6) +
      geom_segment(aes(x = v1_spearman, xend = orig_r, yend = grp_lbl), color = BEYOND_PAL$carbon_grid, linewidth = 1.0, alpha = 0.85) +
      geom_point(aes(x = orig_r), color = BEYOND_PAL$ochre_dark, shape = 18, size = 5.0) +
      geom_point(aes(x = v1_spearman, color = status_cat), size = 4.4) +
      geom_text(aes(x = v1_spearman, label = sprintf("%+.2f", v1_spearman), color = status_cat),
                vjust = -1.05, size = 4.5, fontface = "bold") +
      scale_color_manual(values = c("pos" = BEYOND_PAL$lime, "neg" = BEYOND_PAL$coral_dark, "small" = BEYOND_PAL$stone)) +
      scale_linetype_manual(values = c("FALSE" = "solid", "TRUE" = "dotted")) +
      scale_x_continuous(breaks = c(-0.3, 0, 0.3, 0.6), limits = c(-0.56, 0.72)) +
      scale_y_discrete(expand = expansion(add = c(0.55, 0.85))) +
      labs(subtitle = sub_txt, x = "Рангова кореляція ціни й відгуків", y = NULL) +
      theme_beyond_dark(base_size = 15.0) +
      theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 14.5))
    if (isTRUE(annotate_gap)) {
      p <- p + annotate("text", x = -0.22, y = 4.62, color = BEYOND_PAL$coral_dark, size = 4.2, fontface = "bold", hjust = 0.5,
                        label = "Різкий розрив зі ст. 2023")
    }
    p
  }
  p_s09  <- mk_h1_dumbbell("A_all", "Усі ігри (+F2P): крапка = 2026 р., ромб = 2023 р., пунктир < 200", annotate_gap = TRUE)
  p_s09b <- mk_h1_dumbbell("B_paid", "Лише платні ігри: крапка = 2026 р., ромб = 2023 р., пунктир < 200", annotate_gap = FALSE)
  files$s09  <- save_chart_svg(p_s09,  file.path(charts_dir, "s09_h1_dumbbell.svg"),      width = 8.9, height = 4.9)
  files$s09b <- save_chart_svg(p_s09b, file.path(charts_dir, "s09b_h1_dumbbell_paid.svg"), width = 8.9, height = 4.9)

  # S10 — Дві перспективи: знак кореляції (Усі vs Платні) + медіани відгуків у мультиплеєрі
  sh_df <- data.frame(
    variant = factor(c("Усі ігри\n(разом із $0 F2P)", "Лише платні\n(n = 161 < 200)"),
                     levels = c("Усі ігри\n(разом із $0 F2P)", "Лише платні\n(n = 161 < 200)")),
    rho = c(m$h1$rep_a_ind_m$v1_spearman, m$h1$rep_b_ind_m$v1_spearman),
    lo  = c(m$h1$rep_a_ind_m$v1_ci_low,  m$h1$rep_b_ind_m$v1_ci_low),
    hi  = c(m$h1$rep_a_ind_m$v1_ci_high, m$h1$rep_b_ind_m$v1_ci_high),
    col = c("neg", "pos"),
    stringsAsFactors = FALSE
  )
  sh_df$lbl_y <- ifelse(sh_df$rho < 0, sh_df$lo - 0.035, sh_df$hi + 0.035)
  p_s10 <- ggplot(sh_df, aes(x = variant, y = rho, fill = col)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = BEYOND_PAL$carbon_muted, linewidth = 1.0) +
    geom_col(width = 0.44, alpha = 0.92) +
    geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.14, color = BEYOND_PAL$carbon_text, linewidth = 1.2) +
    geom_text(aes(y = lbl_y, label = sprintf("%+.3f", rho), vjust = ifelse(rho < 0, 1, 0)),
              color = BEYOND_PAL$carbon_text, size = 5.6, fontface = "bold") +
    scale_fill_manual(values = c("neg" = BEYOND_PAL$coral_dark, "pos" = BEYOND_PAL$lime)) +
    ylim(-0.48, 0.64) +
    labs(subtitle = "Сегмент Indie · мультиплеєр: вплив $0 F2P",
         x = NULL, y = "Кореляція ціни й відгуків") +
    theme_beyond_dark(base_size = 15.5) +
    theme(panel.grid.major.x = element_blank())
  files$s10 <- save_chart_svg(p_s10, file.path(charts_dir, "s10_f2p_shift.svg"), width = 6.2, height = 4.6)

  # S11 — Послідовна побудова моделі M1 -> M2 -> M3
  m_prog <- data.frame(
    step = factor(c("1. Лише ціна\n(пояснено 12.5%)",
                    "2. + Вік, Indie і режим\n(пояснено 27.0%)",
                    "3. + Жанри, дочасний доступ, ОС\n(пояснено 30.0%)"),
                  levels = rev(c("1. Лише ціна\n(пояснено 12.5%)",
                                 "2. + Вік, Indie і режим\n(пояснено 27.0%)",
                                 "3. + Жанри, дочасний доступ, ОС\n(пояснено 30.0%)"))),
    est = c(m$reg$m1$estimate, m$reg$m2$estimate, m$reg$m3$estimate),
    lo  = c(m$reg$m1$ci_low,   m$reg$m2$ci_low,   m$reg$m3$ci_low),
    hi  = c(m$reg$m1$ci_high,  m$reg$m2$ci_high,  m$reg$m3$ci_high),
    key = c(FALSE, FALSE, TRUE),
    stringsAsFactors = FALSE
  )
  p_s11 <- ggplot(m_prog, aes(x = step, y = est, color = key)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = BEYOND_PAL$stone, linewidth = 1.0) +
    geom_pointrange(aes(ymin = lo, ymax = hi), linewidth = 1.8, size = 1.05) +
    geom_text(aes(label = sprintf("%.3f  [%.3f; %.3f]", est, lo, hi)),
              vjust = -1.35, size = 4.9, fontface = "bold") +
    scale_color_manual(values = c("FALSE" = BEYOND_PAL$stone, "TRUE" = BEYOND_PAL$uv_light)) +
    coord_flip() +
    ylim(-0.02, 1.32) +
    labs(subtitle = sprintf("Та сама вибірка %s платних ігор · 95%% ДІ (робастні похибки)", m$fmt_int(m$funnel$n_paid_reg)),
         x = NULL, y = "Коефіцієнт ціни (лог-шкала)") +
    theme_beyond_paper(base_size = 15.5) +
    theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 14.5, face = "bold"),
          plot.margin = ggplot2::margin(12, 26, 12, 12))
  files$s11 <- save_chart_svg(p_s11, file.path(charts_dir, "s11_model_progression.svg"), width = 8.4, height = 4.6)

  # S12 — Модельні контрасти ціни (фокус $9.99 -> $19.99 + порівняння сусідніх пар)
  pc_df <- m$reg$pc
  pc_df$lbl <- factor(sprintf("$%.2f → $%.2f", pc_df$price_a, pc_df$price_b),
                      levels = rev(sprintf("$%.2f → $%.2f", pc_df$price_a, pc_df$price_b)))
  pc_df$is_main <- abs(pc_df$price_a - 9.99) < 0.05
  p_s12 <- ggplot(pc_df, aes(x = lbl, y = ratio_1p, color = is_main)) +
    geom_hline(yintercept = 1, linetype = "dashed", color = BEYOND_PAL$stone, linewidth = 1.0) +
    geom_pointrange(aes(ymin = ratio_ci_low, ymax = ratio_ci_high), linewidth = 2.0, size = 1.15) +
    geom_text(aes(label = sprintf("%.3f×  [%.2f; %.2f]", ratio_1p, ratio_ci_low, ratio_ci_high)),
              vjust = -1.35, size = 5.0, fontface = "bold") +
    scale_color_manual(values = c("FALSE" = BEYOND_PAL$stone, "TRUE" = BEYOND_PAL$uv_light)) +
    coord_flip() +
    ylim(0.95, 2.08) +
    labs(subtitle = "Умовний множник (1 + відгуки) за рівних контролів",
         x = NULL, y = "Множник відносної переваги (95% ДІ)") +
    theme_beyond_paper(base_size = 15.5) +
    theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 15.5, face = "bold"))
  files$s12 <- save_chart_svg(p_s12, file.path(charts_dir, "s12_price_contrasts.svg"), width = 8.0, height = 4.2)

  # S13 — 10 перевірок стійкості з людськими назвами (9 OLS-сумісних + окремий блок про NB у слайді)
  human_rob_labels <- c(
    M3_base = "Повна базова модель (орієнтир)",
    R1 = "Ціна зі знижкою на момент збору",
    R3 = "Без верхнього 1% суперхітів",
    R4a = "Вік як пряма лінійна змінна",
    R4b = "Контроль за окремими роками виходу",
    R4c = "Лише ігри з точною датою до дня",
    R5a = "Мінімальний контроль: лише вік",
    R5b = "Контроль: вік + тег Indie",
    R5c = "Контроль: вік + тег Indie + режим",
    R9 = "Поправка на кластери розробників"
  )
  rob_ols <- m$analysis$robustness[m$analysis$robustness$spec_id %in% names(human_rob_labels), , drop = FALSE]
  rob_ols$h_lbl <- factor(unname(human_rob_labels[rob_ols$spec_id]),
                          levels = rev(unname(human_rob_labels)))
  rob_ols$is_ref <- rob_ols$spec_id == "M3_base"
  p_s13 <- ggplot(rob_ols, aes(x = h_lbl, y = estimate, color = is_ref)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = BEYOND_PAL$coral_light, linewidth = 1.0) +
    geom_pointrange(aes(ymin = ci_low, ymax = ci_high), linewidth = 1.4, size = 0.85) +
    geom_text(aes(label = sprintf("%.2f", estimate)), vjust = -1.05, size = 4.2, fontface = "bold") +
    scale_color_manual(values = c("FALSE" = BEYOND_PAL$teal_light, "TRUE" = BEYOND_PAL$uv_light)) +
    coord_flip() +
    ylim(0, 1.25) +
    labs(subtitle = "Усі 9 порівнянних варіантів мають 95% ДІ строго вище 0",
         x = NULL, y = "Оцінка зв'язку ціни й відгуків (95% ДІ)") +
    theme_beyond_paper(base_size = 15.5) +
    theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 14.5))
  files$s13 <- save_chart_svg(p_s13, file.path(charts_dir, "s13_robustness_human.svg"), width = 8.4, height = 5.0)

  # S14 — Реальна модельна крива взаємодії H3 (Non-Indie vs Indie у спільному діапазоні цін)
  h3c <- m$reg$h3_curve
  ends <- do.call(rbind, lapply(split(h3c, h3c$segment), function(d) d[nrow(d), , drop = FALSE]))
  ends$lbl_y <- ifelse(grepl("без тегу", ends$segment), ends$y + 0.42, ends$y - 0.65)
  ends$lbl_vj <- ifelse(grepl("без тегу", ends$segment), 0, 1)
  p_s14 <- ggplot(h3c, aes(x = P, y = y, color = segment, fill = segment)) +
    geom_ribbon(aes(ymin = ci_low, ymax = ci_high), alpha = 0.16, color = NA) +
    geom_line(linewidth = 2.0) +
    geom_text(data = ends, aes(y = lbl_y, vjust = lbl_vj,
                               label = sprintf("%s\nнахил %.2f", segment,
                                               ifelse(grepl("без тегу", segment), m$reg$h3_non$estimate, m$reg$h3_ind$estimate))),
              hjust = 1.02, size = 4.6, fontface = "bold", lineheight = 0.95) +
    scale_color_manual(values = c("Ігри без тегу Indie" = BEYOND_PAL$uv_light, "Ігри з тегом Indie" = BEYOND_PAL$indie_light)) +
    scale_fill_manual(values = c("Ігри без тегу Indie" = BEYOND_PAL$uv_light, "Ігри з тегом Indie" = BEYOND_PAL$indie_light)) +
    scale_x_continuous(breaks = log1p(c(1, 2, 5, 10, 20, 40)), labels = c("$1", "$2", "$5", "$10", "$20", "$40")) +
    scale_y_continuous(breaks = log1p(c(1, 10, 100, 1000)), labels = c("1", "10", "100", "1 тис."),
                       expand = expansion(mult = c(0.12, 0.22))) +
    labs(subtitle = "Типова одиночна гра медіанного віку (спільний діапазон цін, 95% ДІ)",
         x = "Базова ціна, дол. США (логарифмічна шкала)", y = "Прогнозовані відгуки (лог-шкала)") +
    theme_beyond_paper(base_size = 15.5)
  files$s14 <- save_chart_svg(p_s14, file.path(charts_dir, "s14_h3_interaction.svg"), width = 8.4, height = 4.9)

  # S15 — Межа розміру мультиплеєрних підгруп проти порогу 200 ігор
  lim_df <- data.frame(
    grp = factor(c("Indie · усі мультиплеєрні",
                   "Indie · лише платні мультиплеєрні",
                   "Без Indie · усі мультиплеєрні",
                   "Без Indie · лише платні мультиплеєрні"),
                 levels = rev(c("Indie · усі мультиплеєрні",
                                "Indie · лише платні мультиплеєрні",
                                "Без Indie · усі мультиплеєрні",
                                "Без Indie · лише платні мультиплеєрні"))),
    n = c(m$h1$rep_a_ind_m$n, m$h1$rep_b_ind_m$n, m$h1$rep_a_non_m$n, m$h1$rep_b_non_m$n),
    ok = c(TRUE, FALSE, FALSE, FALSE),
    stringsAsFactors = FALSE
  )
  p_s15 <- ggplot(lim_df, aes(x = grp, y = n, fill = ok)) +
    geom_hline(yintercept = 200, linetype = "dashed", color = BEYOND_PAL$coral_light, linewidth = 1.3) +
    geom_col(width = 0.56) +
    geom_text(aes(label = sprintf("%d ігор", n)), hjust = -0.15, size = 4.9, fontface = "bold", color = BEYOND_PAL$paper_text) +
    annotate("text", x = 4.38, y = 205, hjust = 0, vjust = 0.5, size = 4.5, fontface = "bold",
             color = BEYOND_PAL$coral_light, label = "Поріг N = 200") +
    scale_fill_manual(values = c("TRUE" = BEYOND_PAL$teal_light, "FALSE" = BEYOND_PAL$coral_light)) +
    coord_flip() +
    ylim(0, 365) +
    labs(subtitle = "4 мультиплеєрні підгрупи: 3 з них нижчі порогу 200",
         x = NULL, y = "Кількість ігор у групі") +
    theme_beyond_paper(base_size = 15.0) +
    theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 14.5))
  files$s15 <- save_chart_svg(p_s15, file.path(charts_dir, "s15_subgroup_limits.svg"), width = 8.0, height = 4.2)

  # --- РЕЗЕРВНІ ВІЗУАЛІЗАЦІЇ B01–B12 (без сирих CSV-стін) ---

  # B01 — Усі 6 груп: Усі ігри vs Лише платні
  rep_ab <- m$analysis$replication[m$analysis$replication$sample_variant %in% c("A_all", "B_paid") & is.finite(m$analysis$replication$v1_spearman), , drop = FALSE]
  rep_ab$grp_lbl <- sprintf("%s · %s", unname(seg_uk[rep_ab$indie_label]), unname(mod_uk[rep_ab$mode_group]))
  rep_ab$grp_lbl <- factor(rep_ab$grp_lbl, levels = rev(unique(rep_ab$grp_lbl)))
  rep_ab$var_lbl <- factor(
    ifelse(rep_ab$sample_variant == "A_all", "Усі ігри вибірки", "Лише платні ігри"),
    levels = c("Лише платні ігри", "Усі ігри вибірки")
  )
  p_b01 <- ggplot(rep_ab, aes(x = grp_lbl, y = v1_spearman, color = (n >= 200 & v1_spearman > 0))) +
    geom_hline(yintercept = 0, linetype = "dashed", color = BEYOND_PAL$stone, linewidth = 1.0) +
    geom_pointrange(aes(ymin = v1_ci_low, ymax = v1_ci_high), linewidth = 1.3, size = 0.85) +
    geom_point(aes(y = orig_r), color = BEYOND_PAL$ochre_light, shape = 18, size = 4.2) +
    geom_text(aes(label = sprintf("r=%.2f (n=%d)", v1_spearman, n)), vjust = -1.1, size = 3.8, fontface = "bold") +
    scale_color_manual(values = c("TRUE" = BEYOND_PAL$uv_light, "FALSE" = BEYOND_PAL$coral_light)) +
    coord_flip() + facet_wrap(~ var_lbl) +
    scale_y_continuous(breaks = c(-0.5, -0.25, 0, 0.25, 0.5, 0.75), limits = c(-0.56, 0.86)) +
    labs(subtitle = "95% ДІ нашої оцінки Spearman проти точкових орієнтирів 2023 р. (жовтий ромб)", x = NULL, y = "Коефіцієнт кореляції") +
    theme_beyond_paper(base_size = 14.5) +
    theme(panel.grid.major.y = element_blank(), panel.spacing = grid::unit(1.8, "lines"))
  files$b01 <- save_chart_svg(p_b01, file.path(charts_dir, "b01_all_six_groups.svg"), width = 10.6, height = 5.0)

  # B02 — F2P частка і медіани у всіх 6 групах
  f2p <- m$analysis$posthoc_f2p_breakdown
  f2p$grp <- sprintf("%s · %s", unname(seg_uk[f2p$indie_label]), unname(mod_uk[f2p$mode_group]))
  f2p$grp <- factor(f2p$grp, levels = rev(f2p$grp))
  f2p_long <- rbind(
    data.frame(grp = f2p$grp, kind = "Безкоштовні (F2P)", med = f2p$median_reviews_f2p, share = f2p$share_f2p),
    data.frame(grp = f2p$grp, kind = "Платні", med = f2p$median_reviews_paid, share = f2p$share_paid)
  )
  p_b02 <- ggplot(f2p_long, aes(x = grp, y = med, fill = kind)) +
    geom_col(position = position_dodge(width = 0.65), width = 0.58) +
    geom_text(aes(label = sprintf("%.0f", med)), position = position_dodge(width = 0.65), hjust = -0.2, size = 4.4, fontface = "bold") +
    scale_fill_manual(values = c("Безкоштовні (F2P)" = BEYOND_PAL$teal_light, "Платні" = BEYOND_PAL$uv_light)) +
    coord_flip() + ylim(0, max(f2p_long$med, na.rm = TRUE) * 1.2) +
    labs(subtitle = "Розвідувальне порівняння медіанної кількості відгуків (зелений = безкоштовні, фіолетовий = платні)", x = NULL, y = "Медіана кількості відгуків") +
    theme_beyond_paper(base_size = 15) +
    theme(legend.position = "top", legend.title = element_blank(), panel.grid.major.y = element_blank())
  files$b02 <- save_chart_svg(p_b02, file.path(charts_dir, "b02_f2p_medians.svg"), width = 10.0, height = 4.8)

  # B03 — Повні регресійні моделі (M1, M2, M3, M3_CL, M3F)
  reg_b3 <- rbind(
    data.frame(lbl = sprintf("M1: лише ціна (N=%s, R²=%.1f%%)", m$fmt_int(m$reg$m1$n), 100 * m$reg$m1$r2),
               est = m$reg$m1$estimate, lo = m$reg$m1$ci_low, hi = m$reg$m1$ci_high, grp = "paid"),
    data.frame(lbl = sprintf("M2: + вік, Indie, режим (N=%s, R²=%.1f%%)", m$fmt_int(m$reg$m2$n), 100 * m$reg$m2$r2),
               est = m$reg$m2$estimate, lo = m$reg$m2$ci_low, hi = m$reg$m2$ci_high, grp = "paid"),
    data.frame(lbl = sprintf("M3: повна модель HC3 (N=%s, R²=%.1f%%)", m$fmt_int(m$reg$m3$n), 100 * m$reg$m3$r2),
               est = m$reg$m3$estimate, lo = m$reg$m3$ci_low, hi = m$reg$m3$ci_high, grp = "paid"),
    data.frame(lbl = sprintf("M3_CL: кластери %s (SE=%.4f)", m$fmt_int(m$reg$clusters$n_clusters), m$reg$m3_cl$std_error),
               est = m$reg$m3_cl$estimate, lo = m$reg$m3_cl$ci_low, hi = m$reg$m3_cl$ci_high, grp = "cluster"),
    data.frame(lbl = sprintf("M3F: платні + F2P (N=%s, R²=%.1f%%)", m$fmt_int(m$reg$m3f_p$n), 100 * m$reg$m3f_p$r2),
               est = m$reg$m3f_p$estimate, lo = m$reg$m3f_p$ci_low, hi = m$reg$m3f_p$ci_high, grp = "m3f")
  )
  reg_b3$lbl <- factor(reg_b3$lbl, levels = rev(reg_b3$lbl))
  p_b03 <- ggplot(reg_b3, aes(x = lbl, y = est, color = grp)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = BEYOND_PAL$stone) +
    geom_pointrange(aes(ymin = lo, ymax = hi), linewidth = 1.6, size = 1.0) +
    geom_text(aes(label = sprintf("%.4f  [%.3f; %.3f]", est, lo, hi)), vjust = -1.25, size = 4.6, fontface = "bold") +
    scale_color_manual(values = c("paid" = BEYOND_PAL$uv_light, "cluster" = BEYOND_PAL$indie_light, "m3f" = BEYOND_PAL$teal_light)) +
    coord_flip() + ylim(0, 1.25) +
    labs(subtitle = sprintf("У M3F окремий індикатор безкоштовності додає %+.4f [%.3f; %.3f] на лог-шкалі",
                            m$reg$m3f_f$estimate, m$reg$m3f_f$ci_low, m$reg$m3f_f$ci_high),
         x = NULL, y = "Коефіцієнт ціни на лог-шкалі (95% ДІ)") +
    theme_beyond_paper(base_size = 15) +
    theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 14))
  files$b03 <- save_chart_svg(p_b03, file.path(charts_dir, "b03_models_full.svg"), width = 10.4, height = 4.8)

  # B04a & B04b — Карта перевірок стійкості (без сирих ідентифікаторів R і без обрізання країв)
  rob_all <- m$analysis$robustness[m$analysis$robustness$exec_status == "SUCCESS" & m$analysis$robustness$scale_comparable_ols %in% TRUE, , drop = FALSE]
  b4_lbl_map <- c(
    M3_base   = "Базова модель M3 (повні контролі)",
    R1        = "R1 — Ціна зі знижкою на день збору",
    R3        = "R3 — Без верхнього 1% суперхітів",
    R4a       = "R4a — Лінійний вік замість сплайна",
    R4b       = "R4b — Фіксовані ефекти року релізу",
    R4c       = "R4c — Лише ігри з точною датою до дня",
    R5a       = "R5a — Лише контроль віку",
    R5b       = "R5b — Вік + тег Indie",
    R5c       = "R5c — Модель M2 (вік + Indie + режим)",
    R9        = "R9 — Кластерні помилки за розробником",
    M3_on_R5e_sample = "База на вибірці з даними про мови",
    R5e       = "R5e — Додано пост-релізну локалізацію",
    R7_Indie  = "R7 — Сегмент лише Indie",
    `R7_Non-Indie` = "R7 — Сегмент без тегу Indie",
    R8_single = "R8 — Лише одиночний режим",
    R8_multi  = "R8 — Лише мережевий режим",
    R8_both   = "R8 — Обидва режими"
  )
  mk_b4_lbl <- function(sid, n_val, include_n = FALSE) {
    base_txt <- ifelse(sid %in% names(b4_lbl_map), unname(b4_lbl_map[sid]), sid)
    if (isTRUE(include_n)) sprintf("%s (n=%s)", base_txt, format(n_val, big.mark = " ", trim = TRUE)) else base_txt
  }

  b4_mand <- rob_all[rob_all$h2_mandatory %in% TRUE | rob_all$spec_id == "M3_base", , drop = FALSE]
  b4_mand$lbl <- mk_b4_lbl(b4_mand$spec_id, b4_mand$n, include_n = FALSE)
  b4_mand$lbl <- factor(b4_mand$lbl, levels = rev(b4_mand$lbl))
  p_b04a <- ggplot(b4_mand, aes(x = lbl, y = estimate, color = (spec_id == "M3_base"))) +
    geom_hline(yintercept = 0, linetype = "dashed", color = BEYOND_PAL$coral_light) +
    geom_pointrange(aes(ymin = ci_low, ymax = ci_high), linewidth = 1.4, size = 0.85) +
    geom_text(aes(label = sprintf("%.3f [%.3f; %.3f]", estimate, ci_low, ci_high)), vjust = -1.1, size = 4.1, fontface = "bold") +
    scale_color_manual(values = c("FALSE" = BEYOND_PAL$teal_light, "TRUE" = BEYOND_PAL$uv_light)) +
    coord_flip() + ylim(0, 1.32) +
    labs(subtitle = sprintf("9 OLS-сумісних перевірок; окремо R6 (лічильна модель): %.4f [%.3f; %.3f]",
                            m$reg$r6$estimate, m$reg$r6$ci_low, m$reg$r6$ci_high),
         x = NULL, y = "Оцінка нахилу (95% ДІ)") +
    theme_beyond_paper(base_size = 14.5) +
    theme(panel.grid.major.y = element_blank(), plot.margin = ggplot2::margin(12, 26, 12, 12))
  files$b04a <- save_chart_svg(p_b04a, file.path(charts_dir, "b04a_mandatory_rob.svg"), width = 10.6, height = 5.0)

  b4_sub <- rob_all[!(rob_all$h2_mandatory %in% TRUE) & rob_all$spec_id != "M3_base", , drop = FALSE]
  b4_sub$lbl <- mk_b4_lbl(b4_sub$spec_id, b4_sub$n, include_n = TRUE)
  b4_sub$lbl <- factor(b4_sub$lbl, levels = rev(b4_sub$lbl))
  p_b04b <- ggplot(b4_sub, aes(x = lbl, y = estimate)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = BEYOND_PAL$coral_light) +
    geom_pointrange(aes(ymin = ci_low, ymax = ci_high), color = BEYOND_PAL$uv_light, linewidth = 1.4, size = 0.85) +
    geom_text(aes(label = sprintf("%.3f [%.3f; %.3f]", estimate, ci_low, ci_high)), vjust = -1.1, size = 4.1, fontface = "bold", color = BEYOND_PAL$paper_text) +
    coord_flip() +
    scale_y_continuous(breaks = c(0, 0.5, 1.0, 1.5, 2.0), limits = c(-0.18, 2.55)) +
    labs(subtitle = "Підгрупи (Indie, режими) та чутливість до мов (R5e); R10 — не застосовується",
         x = NULL, y = "Оцінка нахилу (95% ДІ)") +
    theme_beyond_paper(base_size = 14.5) +
    theme(panel.grid.major.y = element_blank(), plot.margin = ggplot2::margin(12, 26, 12, 12))
  files$b04b <- save_chart_svg(p_b04b, file.path(charts_dir, "b04b_subgroups_rob.svg"), width = 10.6, height = 4.45)

  # B05 — Плацебо-розподіл (1 000 перестановок)
  plc <- m$analysis$placebo[is.finite(m$analysis$placebo$beta), , drop = FALSE]
  obs_b <- m$key_results$placebo$observed_beta
  plc_h <- max(graphics::hist(plc$beta, breaks = 32, plot = FALSE)$counts)
  p_b05 <- ggplot(plc, aes(x = beta)) +
    geom_histogram(bins = 32, fill = BEYOND_PAL$stone, color = BEYOND_PAL$paper, alpha = 0.88) +
    geom_vline(xintercept = obs_b, color = BEYOND_PAL$coral_light, linewidth = 1.8) +
    annotate("text", x = obs_b - 0.03, y = plc_h * 0.82, hjust = 1, size = 5.0, fontface = "bold",
             color = BEYOND_PAL$coral_light,
             label = sprintf("Фактична оцінка M2 = %.4f\n(емпіричне p = %.4f, %d перестановок)",
                             obs_b, m$key_results$placebo$empirical_p, nrow(plc))) +
    labs(subtitle = "Перестановка цін усередині 10 страт вік × Indie (не зберігає режим гри і кластери)",
         x = "Оцінка нахилу після перестановки ціни", y = "Кількість ітерацій") +
    theme_beyond_paper(base_size = 15.5)
  files$b05 <- save_chart_svg(p_b05, file.path(charts_dir, "b05_placebo.svg"), width = 9.8, height = 4.7)

  # B06 — Post-hoc нелінійність ціни (природні долари!)
  crv <- m$analysis$posthoc_price_curve
  rug_df <- data.frame(P = sort(unique(m$paid$P)))
  p_b06 <- ggplot(crv, aes(x = P)) +
    geom_ribbon(aes(ymin = ci_spline_low, ymax = ci_spline_high), fill = BEYOND_PAL$uv_light, alpha = 0.16) +
    geom_line(aes(y = y_spline), color = BEYOND_PAL$uv_light, linewidth = 1.8) +
    geom_line(aes(y = y_linear), color = BEYOND_PAL$coral_light, linewidth = 1.4, linetype = "dashed") +
    geom_rug(data = rug_df, aes(x = P, y = NULL), sides = "b", alpha = 0.35, color = BEYOND_PAL$stone) +
    scale_x_continuous(breaks = price_br, labels = price_lb) +
    annotate("text", x = log1p(2.2), y = 5.35, hjust = 0, size = 4.7, fontface = "bold",
             color = BEYOND_PAL$uv_light, label = "Суцільна: гнучкий сплайн (post-hoc)") +
    annotate("text", x = log1p(22), y = min(crv$y_linear) + 0.55, hjust = 0, size = 4.6, fontface = "bold",
             color = BEYOND_PAL$coral_light, label = "Пунктир: лінійне середнє M3") +
    labs(subtitle = sprintf("Розвідувальний тест: F = %.1f (HC3, p < 0.0001) · вище $60 даних небагато (широкий ДІ)",
                            m$reg$sp_p_hc3$f_stat[1]),
         x = "Базова ціна, дол. США (лог-шкала)", y = "Прогнозоване log1p(відгуки)") +
    theme_beyond_paper(base_size = 15.5)
  files$b06 <- save_chart_svg(p_b06, file.path(charts_dir, "b06_nonlinearity.svg"), width = 9.8, height = 4.4)

  # B07 — Топ-10 впливових спостережень (ranked dot plot замість таблиці)
  inf <- m$analysis$posthoc_influential
  inf$game_lbl <- sprintf("%s ($%.2f, %s відг.)", substr(inf$name, 1, 28), inf$price_usd, format(inf$total_reviews, big.mark = " ", trim = TRUE))
  inf$game_lbl <- factor(inf$game_lbl, levels = rev(inf$game_lbl))
  p_b07 <- ggplot(inf, aes(x = game_lbl, y = cooks_d)) +
    geom_hline(yintercept = inf$cook_threshold_4n[1], linetype = "dashed", color = BEYOND_PAL$coral_light, linewidth = 1.1) +
    geom_segment(aes(xend = game_lbl, y = 0, yend = cooks_d), color = BEYOND_PAL$stone, linewidth = 1.1) +
    geom_point(color = BEYOND_PAL$uv_light, size = 4.5) +
    geom_text(aes(label = sprintf("%.4f (%.1f×)", cooks_d, ratio_to_4n)), hjust = -0.12, size = 4.2, fontface = "bold") +
    annotate("text", x = 1.4, y = inf$cook_threshold_4n[1] + 0.0004, hjust = 0, size = 4.2, fontface = "bold",
             color = BEYOND_PAL$coral_light, label = sprintf("Поріг 4/n = %.5f (%d ігор вище)", inf$cook_threshold_4n[1], m$reg$cooks_gt_4n)) +
    coord_flip() + ylim(0, max(inf$cooks_d) * 1.28) +
    labs(subtitle = "Усі значення < 0.013 (далеко нижче критичного порогу 0.5–1.0); записи залишено у вибірці",
         x = NULL, y = "Впливовість (Cook's Distance)") +
    theme_beyond_paper(base_size = 14.5) +
    theme(panel.grid.major.y = element_blank())
  files$b07 <- save_chart_svg(p_b07, file.path(charts_dir, "b07_influential_dots.svg"), width = 10.2, height = 4.9)

  # B12a — Топ жанрів Steam у базі
  gdf <- utils::head(m$eda$genres_df, 10L)
  gdf$genre <- factor(gdf$genre, levels = rev(gdf$genre))
  p_b12a <- ggplot(gdf, aes(x = genre, y = 100 * share)) +
    geom_col(fill = BEYOND_PAL$uv_light, width = 0.62) +
    geom_text(aes(label = sprintf("%.1f%% (медіана відгуків: %.0f)", 100 * share, median_reviews)),
              hjust = -0.06, size = 4.3, fontface = "bold", color = BEYOND_PAL$paper_text) +
    coord_flip() + ylim(0, 112) +
    labs(subtitle = "Частка ігор із відповідним жанровим тегом у базі 10 000 та їхня медіанна популярність",
         x = NULL, y = "Частка ігор у базі (%)") +
    theme_beyond_paper(base_size = 15) +
    theme(panel.grid.major.y = element_blank())
  files$b12a <- save_chart_svg(p_b12a, file.path(charts_dir, "b12a_genres.svg"), width = 10.0, height = 4.9)

  # B12b — Вік і локалізація (подвійна міні-панель)
  adf <- m$eda$age_df
  adf$cohort <- factor(adf$cohort, levels = adf$cohort)
  ldf <- m$eda$lang_df
  ldf$bucket <- factor(ldf$bucket, levels = ldf$bucket)
  p_a <- ggplot(adf, aes(x = cohort, y = median_reviews)) +
    geom_col(fill = BEYOND_PAL$indie_light, width = 0.6) +
    geom_text(aes(label = sprintf("%.0f", median_reviews)), vjust = -0.35, size = 4.6, fontface = "bold") +
    ylim(0, max(adf$median_reviews) * 1.2) +
    labs(subtitle = "За віком гри", x = NULL, y = "Медіана відгуків") +
    theme_beyond_paper(base_size = 14) + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(angle = 15, hjust = 1))
  p_l <- ggplot(ldf, aes(x = bucket, y = median_reviews)) +
    geom_col(fill = BEYOND_PAL$teal_light, width = 0.6) +
    geom_text(aes(label = sprintf("%.0f", median_reviews)), vjust = -0.35, size = 4.6, fontface = "bold") +
    ylim(0, max(ldf$median_reviews) * 1.2) +
    labs(subtitle = "За кількістю мов (у т.ч. пост-релізна локалізація)", x = NULL, y = NULL) +
    theme_beyond_paper(base_size = 14) + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(angle = 15, hjust = 1))
  p_b12b <- patchwork::wrap_plots(p_a, p_l, ncol = 2L) &
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = BEYOND_PAL$paper, color = NA))
  files$b12b <- save_chart_svg(p_b12b, file.path(charts_dir, "b12b_age_lang.svg"), width = 10.2, height = 4.7)

  files
}
