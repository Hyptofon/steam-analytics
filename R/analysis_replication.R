# Модуль реплікації Table 4 Rizani, Khalid & Iida (2023) — Гіпотеза H1.
# Відповідає протоколу REPLICATION_PROTOCOL.md §9–10.

RIZANI_TABLE4 <- data.frame(
  indie_label = c("Indie", "Indie", "Indie", "Non-Indie", "Non-Indie", "Non-Indie"),
  mode_group  = c("single", "multi", "both", "single", "multi", "both"),
  orig_r      = c(0.33, 0.35, 0.37, 0.34, 0.36, 0.44),
  stringsAsFactors = FALSE
)

fisher_ci_r <- function(r, n, z = stats::qnorm(0.975), spearman = FALSE) {
  if (is.na(r) || is.na(n) || n < 5L) return(c(low = NA_real_, high = NA_real_))
  rc <- max(min(r, 0.999999), -0.999999)
  se <- if (spearman) sqrt((1 + rc^2 / 2) / (n - 3)) else 1 / sqrt(n - 3)
  zr <- atanh(rc)
  c(low = tanh(zr - z * se), high = tanh(zr + z * se))
}

safe_cor_test <- function(x, y, method) {
  n <- length(x)
  if (n < 5L || stats::sd(x) == 0 || stats::sd(y) == 0) {
    return(list(est = NA_real_, ci_low = NA_real_, ci_high = NA_real_, p = NA_real_))
  }
  ct <- suppressWarnings(stats::cor.test(x, y, method = method, exact = FALSE))
  est <- unname(ct$estimate[[1]])
  ci <- fisher_ci_r(est, n, spearman = identical(method, "spearman"))
  list(est = est, ci_low = ci[["low"]], ci_high = ci[["high"]], p = ct$p.value)
}

prepare_replication_sample <- function(games, variant = c("A_all", "B_paid")) {
  variant <- match.arg(variant)
  ok <- (games$in_analysis_base %in% TRUE) &
        !is.na(games$price_usd) &
        !is.na(games$genre_indie) &
        (games$mode_group %in% c("single", "multi", "both"))
  if (variant == "B_paid") ok <- ok & (games$price_usd > 0)
  sub <- games[ok, , drop = FALSE]
  sub$indie_label <- ifelse(sub$genre_indie, "Indie", "Non-Indie")
  sub
}

compute_replication_table4 <- function(games, variant = c("A_all", "B_paid"), min_n = 200L) {
  variant <- match.arg(variant)
  df <- prepare_replication_sample(games, variant)
  rows <- lapply(seq_len(nrow(RIZANI_TABLE4)), function(i) {
    il <- RIZANI_TABLE4$indie_label[i]
    mg <- RIZANI_TABLE4$mode_group[i]
    orig <- RIZANI_TABLE4$orig_r[i]
    g <- df[df$indie_label == il & df$mode_group == mg, , drop = FALSE]
    n <- nrow(g)

    v1 <- safe_cor_test(g$price_usd, g$total_reviews, "spearman")
    v2 <- safe_cor_test(g$price_usd, g$total_reviews, "pearson")
    v3 <- safe_cor_test(log1p(g$price_usd), log1p(g$total_reviews), "pearson")
    has_fin <- !is.na(g$price_final_usd)
    v4 <- safe_cor_test(g$price_final_usd[has_fin], g$total_reviews[has_fin], "spearman")

    orig_in_ci <- !is.na(v1$ci_low) && (orig >= v1$ci_low && orig <= v1$ci_high)
    mag_verdict <- if (is.na(v1$est)) NA_character_
                   else if (orig_in_ci) "узгоджена"
                   else if (v1$est < orig) "нижча"
                   else "вища"

    data.frame(
      sample_variant = variant,
      indie_label = il,
      mode_group = mg,
      n = n,
      v1_spearman = v1$est, v1_ci_low = v1$ci_low, v1_ci_high = v1$ci_high, v1_p = v1$p,
      v2_pearson = v2$est, v2_ci_low = v2$ci_low, v2_ci_high = v2$ci_high, v2_p = v2$p,
      v3_pearson_log = v3$est, v3_ci_low = v3$ci_low, v3_ci_high = v3$ci_high, v3_p = v3$p,
      v4_spearman_final = v4$est, v4_ci_low = v4$ci_low, v4_ci_high = v4$ci_high, v4_p = v4$p,
      orig_r = orig,
      diff_v1_orig = v1$est - orig,
      orig_in_v1_ci = orig_in_ci,
      magnitude_verdict = mag_verdict,
      stringsAsFactors = FALSE
    )
  })
  tab <- do.call(rbind, rows)
  tab$v1_p_holm <- stats::p.adjust(tab$v1_p, method = "holm")

  # Критерії підтвердження кожної групи (§10.1)
  tab$k1_pos_ci <- !is.na(tab$v1_spearman) & tab$v1_spearman > 0 & tab$v1_ci_low > 0
  tab$k2_holm <- !is.na(tab$v1_p_holm) & tab$v1_p_holm < 0.05
  signs_pos <- (tab$v1_spearman > 0) & (tab$v2_pearson > 0) & (tab$v3_pearson_log > 0) & (tab$v4_spearman_final > 0)
  ci_pos_count <- as.integer(tab$v1_ci_low > 0) + as.integer(tab$v2_ci_low > 0) +
                  as.integer(tab$v3_ci_low > 0) + as.integer(tab$v4_ci_low > 0)
  tab$k3_variant_stable <- !is.na(signs_pos) & signs_pos & (ci_pos_count >= 3L)
  tab$k4_n_ok <- tab$n >= min_n
  tab$confirmed <- tab$k1_pos_ci & tab$k2_holm & tab$k3_variant_stable & tab$k4_n_ok
  tab$opposite <- !is.na(tab$v1_ci_high) & tab$v1_ci_high < 0 & tab$k4_n_ok
  tab$positive_evidence <- !is.na(tab$v1_ci_low) & tab$v1_ci_low > 0 & tab$k4_n_ok
  tab$group_verdict <- ifelse(!tab$k4_n_ok, "недостатньо даних",
                       ifelse(tab$confirmed, "підтверджена",
                       ifelse(tab$opposite, "значуще протилежна",
                       ifelse(tab$positive_evidence, "слабкі позитивні докази", "не підтверджена"))))
  tab
}

summarize_replication_verdict <- function(tab) {
  c_conf <- sum(tab$confirmed %in% TRUE)
  n_opp <- sum(tab$opposite %in% TRUE)
  p_plus <- sum(tab$positive_evidence %in% TRUE)
  has_small <- any(!tab$k4_n_ok)

  overall <- if (has_small) {
    "Невизначене"
  } else if (c_conf == 6L) {
    "Повне підтвердження"
  } else if (c_conf >= 3L && c_conf <= 5L && n_opp == 0L) {
    "Часткове підтвердження"
  } else if (p_plus <= 1L) {
    "Відсутнє підтвердження"
  } else {
    "Невизначене"
  }
  list(
    overall_verdict = overall,
    n_confirmed = c_conf,
    n_opposite = n_opp,
    n_positive_evidence = p_plus,
    n_insufficient = sum(!tab$k4_n_ok),
    note = "Наближена реплікація; визначення оригіналу невідомі; джерело відгуків інше (GetAppReviews замість SteamSpy)."
  )
}
