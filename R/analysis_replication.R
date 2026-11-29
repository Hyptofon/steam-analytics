# Модуль реплікації Table 4 Rizani, Khalid & Iida (2023) — Гіпотеза H1.
# Відповідає протоколу REPLICATION_PROTOCOL.md §9–10.

RIZANI_TABLE4 <- data.frame(
  indie_label = c("Indie", "Indie", "Indie", "Non-Indie", "Non-Indie", "Non-Indie"),
  mode_group  = c("single", "multi", "both", "single", "multi", "both"),
  orig_r      = c(0.33, 0.35, 0.37, 0.34, 0.36, 0.44),
  stringsAsFactors = FALSE
)

# ДІ через перетворення Фішера:
#   * Pearson: SE = 1 / sqrt(n - 3)
#   * Spearman (Bonett-Wright): SE = sqrt((1 + r^2 / 2) / (n - 3))
fisher_ci_r <- function(r, n, z = stats::qnorm(0.975), spearman = FALSE) {
  if (is.na(r) || !is.finite(r) || is.na(n) || n < 5L) {
    return(c(low = NA_real_, high = NA_real_, clamped = FALSE))
  }
  clamped <- abs(r) >= 0.999999
  rc <- max(min(r, 0.999999), -0.999999)
  se <- if (spearman) sqrt((1 + rc^2 / 2) / (n - 3)) else 1 / sqrt(n - 3)
  zr <- atanh(rc)
  c(low = tanh(zr - z * se), high = tanh(zr + z * se), clamped = as.numeric(clamped))
}

safe_cor_test <- function(x, y, method = c("spearman", "pearson")) {
  method <- match.arg(method)
  ok <- is.finite(x) & is.finite(y)
  xv <- x[ok]
  yv <- y[ok]
  n <- length(xv)
  if (n < 5L || stats::sd(xv) == 0 || stats::sd(yv) == 0) {
    return(list(n = n, est = NA_real_, ci_low = NA_real_, ci_high = NA_real_,
                p = NA_real_, has_ties = NA, valid = FALSE))
  }
  tie_flag <- identical(method, "spearman") && (anyDuplicated(xv) > 0L || anyDuplicated(yv) > 0L)
  warns <- character()
  ct <- withCallingHandlers(
    stats::cor.test(xv, yv, method = method, exact = FALSE),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  est <- unname(ct$estimate[[1]])
  if (!is.finite(est)) {
    return(list(n = n, est = NA_real_, ci_low = NA_real_, ci_high = NA_real_,
                p = NA_real_, has_ties = tie_flag, valid = FALSE))
  }
  ci <- fisher_ci_r(est, n, spearman = identical(method, "spearman"))
  list(
    n = n,
    est = est,
    ci_low = unname(ci[["low"]]),
    ci_high = unname(ci[["high"]]),
    p = ct$p.value,
    has_ties = tie_flag,
    valid = is.finite(est) && is.finite(ci[["low"]]) && is.finite(ci[["high"]]) && is.finite(ct$p.value)
  )
}

prepare_replication_sample <- function(games, variant = c("A_all", "B_paid")) {
  variant <- match.arg(variant)
  ok <- (games$in_analysis_base %in% TRUE) &
        !is.na(games$price_usd) & is.finite(games$price_usd) &
        !is.na(games$total_reviews) & is.finite(games$total_reviews) &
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
    v4 <- safe_cor_test(g$price_final_usd, g$total_reviews, "spearman")

    orig_in_ci <- isTRUE(v1$valid) && (orig >= v1$ci_low && orig <= v1$ci_high)
    mag_verdict <- if (!isTRUE(v1$valid)) "не оцінено"
                   else if (orig_in_ci) "описово узгоджена (у 95% ДІ, не доказ рівності)"
                   else if (v1$est < orig) "описово нижча"
                   else "описово вища"

    data.frame(
      sample_variant = variant,
      indie_label = il,
      mode_group = mg,
      n = n,
      n_v1 = v1$n,
      n_v2 = v2$n,
      n_v3 = v3$n,
      n_v4 = v4$n,
      v1_has_ties = isTRUE(v1$has_ties),
      v1_spearman = v1$est, v1_ci_low = v1$ci_low, v1_ci_high = v1$ci_high, v1_p = v1$p,
      v2_pearson = v2$est, v2_ci_low = v2$ci_low, v2_ci_high = v2$ci_high, v2_p = v2$p,
      v3_pearson_log = v3$est, v3_ci_low = v3$ci_low, v3_ci_high = v3$ci_high, v3_p = v3$p,
      v4_spearman_final = v4$est, v4_ci_low = v4$ci_low, v4_ci_high = v4$ci_high, v4_p = v4$p,
      orig_r = orig,
      diff_v1_orig = v1$est - orig,
      orig_in_v1_ci = orig_in_ci,
      magnitude_verdict = mag_verdict,
      equivalence_proven = FALSE,
      stringsAsFactors = FALSE
    )
  })
  tab <- do.call(rbind, rows)
  tab$v1_p_holm <- stats::p.adjust(tab$v1_p, method = "holm")

  # Критерії підтвердження кожної групи (§10.1)
  v1_ok <- is.finite(tab$v1_spearman) & is.finite(tab$v1_ci_low) & is.finite(tab$v1_ci_high)
  v2_ok <- is.finite(tab$v2_pearson) & is.finite(tab$v2_ci_low)
  v3_ok <- is.finite(tab$v3_pearson_log) & is.finite(tab$v3_ci_low)
  v4_ok <- is.finite(tab$v4_spearman_final) & is.finite(tab$v4_ci_low)

  tab$k1_pos_ci <- v1_ok & tab$v1_spearman > 0 & tab$v1_ci_low > 0
  tab$k2_holm <- is.finite(tab$v1_p_holm) & tab$v1_p_holm < 0.05
  signs_pos <- v1_ok & v2_ok & v3_ok & v4_ok &
               (tab$v1_spearman > 0) & (tab$v2_pearson > 0) &
               (tab$v3_pearson_log > 0) & (tab$v4_spearman_final > 0)
  ci_pos_count <- as.integer(v1_ok & tab$v1_ci_low > 0) +
                  as.integer(v2_ok & tab$v2_ci_low > 0) +
                  as.integer(v3_ok & tab$v3_ci_low > 0) +
                  as.integer(v4_ok & tab$v4_ci_low > 0)
  tab$k3_variant_stable <- signs_pos & (ci_pos_count >= 3L)
  tab$k4_n_ok <- !is.na(tab$n) & tab$n >= min_n & v1_ok
  tab$confirmed <- tab$k1_pos_ci & tab$k2_holm & tab$k3_variant_stable & tab$k4_n_ok
  tab$opposite <- v1_ok & tab$v1_ci_high < 0 & tab$k4_n_ok
  tab$positive_evidence <- v1_ok & tab$v1_ci_low > 0 & tab$k4_n_ok
  tab$group_verdict <- ifelse(is.na(tab$n) | tab$n < min_n, "недостатньо даних",
                       ifelse(!v1_ok, "не оцінено (вироджена/константна вибірка)",
                       ifelse(tab$confirmed, "підтверджена",
                       ifelse(tab$opposite, "значуще протилежна",
                       ifelse(tab$positive_evidence, "слабкі позитивні докази", "не підтверджена")))))
  tab
}

summarize_replication_verdict <- function(tab) {
  expected_keys <- paste(RIZANI_TABLE4$indie_label, RIZANI_TABLE4$mode_group, sep = "::")
  if (is.null(tab) || nrow(tab) == 0L) {
    return(list(
      overall_verdict = "Невизначене",
      n_expected = 6L, n_present = 0L, n_confirmed = 0L,
      n_opposite = 0L, n_positive_evidence = 0L, n_insufficient = 6L,
      completeness_ok = FALSE,
      note = "Таблиця реплікації порожня або відсутня."
    ))
  }
  got_keys <- paste(tab$indie_label, tab$mode_group, sep = "::")
  if (anyDuplicated(got_keys) > 0L) {
    stop("У таблиці реплікації виявлено дубльовані групи: ",
         paste(unique(got_keys[duplicated(got_keys)]), collapse = ", "), call. = FALSE)
  }
  missing_groups <- setdiff(expected_keys, got_keys)
  completeness_ok <- length(missing_groups) == 0L

  c_conf <- sum(tab$confirmed %in% TRUE)
  n_opp <- sum(tab$opposite %in% TRUE)
  p_plus <- sum(tab$positive_evidence %in% TRUE)
  has_incomplete <- !completeness_ok || any(!(tab$k4_n_ok %in% TRUE))

  overall <- if (has_incomplete) {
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
  miss_note <- if (length(missing_groups)) paste0(" Відсутні групи: ", paste(missing_groups, collapse = ", "), ".") else ""
  list(
    overall_verdict = overall,
    n_expected = 6L,
    n_present = sum(expected_keys %in% got_keys),
    n_confirmed = c_conf,
    n_opposite = n_opp,
    n_positive_evidence = p_plus,
    n_insufficient = sum(!(tab$k4_n_ok %in% TRUE)) + length(missing_groups),
    completeness_ok = completeness_ok,
    note = paste0(
      "Наближена реплікація; визначення оригіналу невідомі; джерело відгуків інше (GetAppReviews замість SteamSpy); ",
      "потрапляння оригіналу в наш 95% ДІ є описовою близькістю, а не формальним доказом еквівалентності.",
      miss_note
    )
  )
}

# Post-hoc розвідувальний опис частки безкоштовних ігор та медіан відгуків у 6 групах H1 (B5).
compute_h1_f2p_breakdown <- function(games) {
  df <- prepare_replication_sample(games, "A_all")
  rows <- lapply(seq_len(nrow(RIZANI_TABLE4)), function(i) {
    il <- RIZANI_TABLE4$indie_label[i]
    mg <- RIZANI_TABLE4$mode_group[i]
    g <- df[df$indie_label == il & df$mode_group == mg, , drop = FALSE]
    f2p <- g[g$price_usd == 0, , drop = FALSE]
    pd  <- g[g$price_usd > 0, , drop = FALSE]
    data.frame(
      indie_label = il,
      mode_group = mg,
      n_all = nrow(g),
      n_f2p = nrow(f2p),
      share_f2p = if (nrow(g) > 0L) nrow(f2p) / nrow(g) else NA_real_,
      median_reviews_f2p = if (nrow(f2p) > 0L) stats::median(f2p$total_reviews, na.rm = TRUE) else NA_real_,
      q75_reviews_f2p = if (nrow(f2p) > 0L) as.numeric(stats::quantile(f2p$total_reviews, 0.75, names = FALSE, na.rm = TRUE)) else NA_real_,
      n_paid = nrow(pd),
      share_paid = if (nrow(g) > 0L) nrow(pd) / nrow(g) else NA_real_,
      median_reviews_paid = if (nrow(pd) > 0L) stats::median(pd$total_reviews, na.rm = TRUE) else NA_real_,
      q75_reviews_paid = if (nrow(pd) > 0L) as.numeric(stats::quantile(pd$total_reviews, 0.75, names = FALSE, na.rm = TRUE)) else NA_real_,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}
