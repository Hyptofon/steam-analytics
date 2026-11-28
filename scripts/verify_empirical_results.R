# Незалежний перерахунок ключових емпіричних результатів STEAM ANALYTICS
# без використання готових статистичних/аналітичних функцій конвеєра (R/analysis_*.R).
# Опирається виключно на запечатаний snapshot, правила docs/REPLICATION_PROTOCOL.md v1.0.2
# та базові пакети R (stats, splines, sandwich, lmtest, MASS, digest, jsonlite, readr).

suppressPackageStartupMessages({
  library(readr)
  library(jsonlite)
  library(digest)
  library(splines)
  library(sandwich)
  library(lmtest)
  library(MASS)
})

# Повна незалежна реалізація таблиці рішень H1 за REPLICATION_PROTOCOL.md v1.0.2 (J3)
eval_h1_independent <- function(rep_tab, min_n = 200L) {
  req_groups <- expand.grid(
    indie_label = c("Indie", "Non-Indie"),
    mode_group  = c("single", "multi", "both"),
    stringsAsFactors = FALSE
  )
  expected_keys <- paste(req_groups$indie_label, req_groups$mode_group, sep = "::")
  if (is.null(rep_tab) || nrow(rep_tab) == 0L) return("Невизначене")
  got_keys <- paste(rep_tab$indie_label, rep_tab$mode_group, sep = "::")
  if (anyDuplicated(got_keys) > 0L) stop("Дубльовані групи H1 у таблиці реплікації.", call. = FALSE)
  completeness_ok <- length(setdiff(expected_keys, got_keys)) == 0L

  v1_ok <- is.finite(rep_tab$v1_spearman) & is.finite(rep_tab$v1_ci_low) & is.finite(rep_tab$v1_ci_high)
  v2_ok <- is.finite(rep_tab$v2_pearson) & is.finite(rep_tab$v2_ci_low)
  v3_ok <- is.finite(rep_tab$v3_pearson_log) & is.finite(rep_tab$v3_ci_low)
  v4_ok <- is.finite(rep_tab$v4_spearman_final) & is.finite(rep_tab$v4_ci_low)

  k1 <- v1_ok & (rep_tab$v1_spearman > 0) & (rep_tab$v1_ci_low > 0)
  k2 <- is.finite(rep_tab$v1_p_holm) & (rep_tab$v1_p_holm < 0.05)
  signs_pos <- v1_ok & v2_ok & v3_ok & v4_ok &
               (rep_tab$v1_spearman > 0) & (rep_tab$v2_pearson > 0) &
               (rep_tab$v3_pearson_log > 0) & (rep_tab$v4_spearman_final > 0)
  ci_pos_n <- as.integer(v1_ok & rep_tab$v1_ci_low > 0) +
              as.integer(v2_ok & rep_tab$v2_ci_low > 0) +
              as.integer(v3_ok & rep_tab$v3_ci_low > 0) +
              as.integer(v4_ok & rep_tab$v4_ci_low > 0)
  k3 <- signs_pos & (ci_pos_n >= 3L)
  k4 <- !is.na(rep_tab$n) & (rep_tab$n >= min_n) & v1_ok

  confirmed <- k1 & k2 & k3 & k4
  opposite  <- v1_ok & (rep_tab$v1_ci_high < 0) & k4
  pos_evid  <- v1_ok & (rep_tab$v1_ci_low > 0) & k4

  has_incomplete <- !completeness_ok || any(!k4)
  if (has_incomplete) return("Невизначене")
  c_conf <- sum(confirmed %in% TRUE)
  n_opp  <- sum(opposite %in% TRUE)
  p_plus <- sum(pos_evid %in% TRUE)
  if (c_conf == 6L) return("Повне підтвердження")
  if (c_conf >= 3L && c_conf <= 5L && n_opp == 0L) return("Часткове підтвердження")
  if (p_plus <= 1L) return("Відсутнє підтвердження")
  "Невизначене"
}

# Повна незалежна реалізація таблиці рішень H2 за REPLICATION_PROTOCOL.md v1.0.2 (J3)
eval_h2_independent <- function(m2_row, m3_row, rob_tab,
                                mand_ids = c("R1", "R3", "R4a", "R4b", "R4c", "R5a", "R5b", "R5c", "R6", "R9")) {
  m2_ok <- !is.null(m2_row) && nrow(m2_row) == 1L && identical(as.character(m2_row$model_status), "SUCCESS") &&
           all(is.finite(c(m2_row$estimate, m2_row$ci_low, m2_row$ci_high)))
  m3_ok <- !is.null(m3_row) && nrow(m3_row) == 1L && identical(as.character(m3_row$model_status), "SUCCESS") &&
           all(is.finite(c(m3_row$estimate, m3_row$ci_low, m3_row$ci_high)))
  m2_failed <- is.null(m2_row) || nrow(m2_row) != 1L || identical(as.character(m2_row$model_status), "FAILED") ||
               (!m2_ok && !identical(as.character(m2_row$model_status), "INSUFFICIENT_DATA"))
  m3_failed <- is.null(m3_row) || nrow(m3_row) != 1L || identical(as.character(m3_row$model_status), "FAILED") ||
               (!m3_ok && !identical(as.character(m3_row$model_status), "INSUFFICIENT_DATA"))

  if (!m2_ok || !m3_ok) {
    if (isTRUE(m2_failed) || isTRUE(m3_failed)) return("Не оцінено (помилка базових моделей M2/M3)")
    return("Недостатньо доказів (M2/M3 науково не оцінювані)")
  }
  if (is.null(rob_tab) || anyDuplicated(rob_tab$spec_id) > 0L) {
    stop("У таблиці стійкості відсутні дані або продубльовані spec_id.", call. = FALSE)
  }

  req_rows <- rob_tab[match(mand_ids, rob_tab$spec_id), , drop = FALSE]
  missing_specs <- mand_ids[is.na(req_rows$spec_id)]
  valid_exec <- !is.na(req_rows$spec_id) &
                (req_rows$exec_status %in% "SUCCESS") &
                is.finite(req_rows$estimate) & is.finite(req_rows$ci_low) & is.finite(req_rows$ci_high)
  any_req_failed <- any(!is.na(req_rows$spec_id) & (req_rows$exec_status %in% "FAILED"))
  all_req_executed <- (length(missing_specs) == 0L) && (sum(valid_exec) == length(mand_ids))

  if (!all_req_executed) {
    if (isTRUE(any_req_failed)) return("Недостатньо доказів (технічний збій обов'язкових перевірок)")
    return("Недостатньо доказів (неповний набір обов'язкових перевірок)")
  }

  m2_sig_pos <- (m2_row$estimate > 0) && (m2_row$ci_low > 0)
  m3_sig_pos <- (m3_row$estimate > 0) && (m3_row$ci_low > 0)
  m3_sig_neg <- (m3_row$estimate < 0) && (m3_row$ci_high < 0)
  all_pos_sign <- all(req_rows$estimate > 0)
  all_ci_pos   <- all(req_rows$ci_low > 0)
  any_sig_pos_req <- any(valid_exec & req_rows$ci_low > 0)

  if (m3_sig_neg) return("Обернений зв'язок")
  if (m2_sig_pos && m3_sig_pos && all_pos_sign && all_ci_pos) return("Підтверджена")
  if (m3_sig_pos || m2_sig_pos || any_sig_pos_req) return("Частково підтверджена")
  "Не підтверджена"
}

# Повна незалежна реалізація критерію H3 за REPLICATION_PROTOCOL.md v1.0.2 (J3)
eval_h3_independent <- function(diff_est, diff_ci_low, diff_ci_high, status = "SUCCESS", reason = NULL) {
  if (!identical(status, "SUCCESS") || !all(is.finite(c(diff_est, diff_ci_low, diff_ci_high)))) {
    return(paste0("Не оцінено (", if (!is.null(reason) && nzchar(reason)) reason else "недостатньо даних або помилка взаємодії", ")"))
  }
  if (diff_ci_low > 0 || diff_ci_high < 0) {
    return("Підтверджена (неоднорідність виявлена)")
  }
  "Не підтверджена (ДІ контрасту охоплює 0)"
}

run_independent_verification <- function(root = ".", analysis_dir = NULL, write_csv = TRUE, out_path = NULL) {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)

  if (is.null(analysis_dir) || !nzchar(analysis_dir)) {
    pub_path <- file.path(root, "outputs", "published_research.json")
    if (!file.exists(pub_path)) stop("Відсутній outputs/published_research.json: ", pub_path, call. = FALSE)
    pub <- jsonlite::fromJSON(pub_path, simplifyVector = TRUE)
    run_dir <- file.path(root, pub$research_dir)
    snap_id <- pub$snapshot_id
    expected_lifecycle <- "PUBLISHED"
  } else {
    run_dir <- normalizePath(analysis_dir, winslash = "/", mustWork = TRUE)
    mf_tmp <- jsonlite::fromJSON(file.path(run_dir, "analysis_manifest.json"), simplifyVector = TRUE)
    snap_id <- mf_tmp$snapshot_id
    expected_lifecycle <- mf_tmp$lifecycle_state
  }

  snap_dir <- file.path(root, "data", "snapshots", snap_id)
  games_path <- file.path(snap_dir, "games.csv")
  snap_mf_path <- file.path(snap_dir, "manifest.json")
  an_mf_path <- file.path(run_dir, "analysis_manifest.json")
  if (!file.exists(games_path) || !file.exists(snap_mf_path)) stop("Відсутній snapshot або games.csv: ", snap_dir, call. = FALSE)
  if (!file.exists(an_mf_path)) stop("Відсутній analysis_manifest.json: ", run_dir, call. = FALSE)

  snap_mf <- jsonlite::fromJSON(snap_mf_path, simplifyVector = TRUE)
  an_mf   <- jsonlite::fromJSON(an_mf_path, simplifyVector = FALSE)

  rows <- list()
  add_row <- function(check, category, expected, computed, source, diff_txt, status) {
    rows[[length(rows) + 1L]] <<- data.frame(
      check = check,
      check_category = category,
      expected = as.character(expected),
      independently_computed = as.character(computed),
      difference = as.character(diff_txt),
      status = as.character(status),
      source = as.character(source),
      stringsAsFactors = FALSE
    )
  }
  add_num <- function(check, expected, computed, source, category = "independent_numerical", tol = 1e-10) {
    exp_n <- suppressWarnings(as.numeric(expected))
    cmp_n <- suppressWarnings(as.numeric(computed))
    diff_val <- abs(cmp_n - exp_n)
    ok <- is.finite(exp_n) && is.finite(cmp_n) && is.finite(diff_val) && (diff_val <= tol)
    add_row(
      check, category,
      if (is.finite(exp_n)) sprintf("%.12g", exp_n) else "NA",
      if (is.finite(cmp_n)) sprintf("%.12g", cmp_n) else "NA",
      source,
      if (is.finite(diff_val)) sprintf("%.4e", diff_val) else "NON_FINITE",
      if (ok) "PASS" else "FAIL"
    )
  }
  add_chr <- function(check, expected, computed, source, category = "independent_numerical") {
    exp_s <- if (length(expected) == 1L && !is.na(expected)) as.character(expected) else "NA"
    cmp_s <- if (length(computed) == 1L && !is.na(computed)) as.character(computed) else "NA"
    ok <- identical(exp_s, cmp_s) && !identical(exp_s, "NA")
    add_row(check, category, exp_s, cmp_s, source, if (ok) "0" else "MISMATCH", if (ok) "PASS" else "FAIL")
  }
  add_bool <- function(check, ok_cond, source, category = "structural_validation") {
    add_row(check, category, "TRUE", as.character(isTRUE(ok_cond)), source,
            if (isTRUE(ok_cond)) "0" else "FALSE", if (isTRUE(ok_cond)) "PASS" else "FAIL")
  }

  # I. Криптографічна цілісність (integrity_validation)
  games_entry <- snap_mf$files[snap_mf$files$path == "games.csv", , drop = FALSE]
  games_sha_actual <- digest::digest(file = games_path, algo = "sha256", serialize = FALSE)
  add_chr("I1. SHA-256 snapshot games.csv", games_entry$sha256[1], games_sha_actual,
          "snapshot:manifest.json", category = "integrity_validation")
  add_chr("I2. Стан життєвого циклу bundle", expected_lifecycle, an_mf$lifecycle_state,
          "analysis_manifest.json", category = "integrity_validation")
  if (!isTRUE(identical(games_sha_actual, games_entry$sha256[1]))) {
    stop("Порушено контрольну суму games.csv у snapshot!", call. = FALSE)
  }

  # Завантаження незалежних експортованих артефактів основного аналізу
  games <- readr::read_csv(games_path, show_col_types = FALSE)
  kr <- jsonlite::fromJSON(file.path(run_dir, "metadata", "key_results.json"), simplifyVector = TRUE)
  exp_rep   <- readr::read_csv(file.path(run_dir, "tables", "replication_table4.csv"), show_col_types = FALSE)
  exp_reg   <- readr::read_csv(file.path(run_dir, "tables", "regression_models.csv"), show_col_types = FALSE)
  exp_loss  <- readr::read_csv(file.path(run_dir, "tables", "regression_sample_loss.csv"), show_col_types = FALSE)
  exp_pc    <- readr::read_csv(file.path(run_dir, "tables", "price_contrasts.csv"), show_col_types = FALSE)
  exp_h3    <- readr::read_csv(file.path(run_dir, "tables", "heterogeneity_h3.csv"), show_col_types = FALSE)
  exp_rob   <- readr::read_csv(file.path(run_dir, "tables", "robustness_checks.csv"), show_col_types = FALSE)
  exp_ver   <- readr::read_csv(file.path(run_dir, "tables", "hypotheses_verdicts.csv"), show_col_types = FALSE)
  exp_diag  <- readr::read_csv(file.path(run_dir, "tables", "diagnostics_summary.csv"), show_col_types = FALSE)
  exp_gvif  <- readr::read_csv(file.path(run_dir, "tables", "diagnostics_gvif.csv"), show_col_types = FALSE)
  exp_cl    <- readr::read_csv(file.path(run_dir, "tables", "posthoc_cluster_summary.csv"), show_col_types = FALSE)
  exp_infl  <- readr::read_csv(file.path(run_dir, "tables", "posthoc_influential_games.csv"), show_col_types = FALSE)
  exp_spec  <- readr::read_csv(file.path(run_dir, "tables", "posthoc_spec_tests.csv"), show_col_types = FALSE)
  exp_f2p   <- readr::read_csv(file.path(run_dir, "tables", "posthoc_f2p_breakdown.csv"), show_col_types = FALSE)

  # Перевірка SHA-256 усіх posthoc CSV у analysis_manifest.json
  mf_paths <- vapply(an_mf$files, function(f) as.character(f$path), character(1))
  mf_shas  <- vapply(an_mf$files, function(f) as.character(f$sha256), character(1))
  for (rel_ph in c("tables/posthoc_spec_tests.csv", "tables/posthoc_price_curve.csv",
                   "tables/posthoc_cluster_summary.csv", "tables/posthoc_influential_games.csv",
                   "tables/posthoc_f2p_breakdown.csv")) {
    idx <- match(rel_ph, mf_paths)
    exp_h <- if (!is.na(idx)) mf_shas[idx] else NA_character_
    fp_ph <- file.path(run_dir, rel_ph)
    act_h <- if (file.exists(fp_ph)) digest::digest(file = fp_ph, algo = "sha256", serialize = FALSE) else NA_character_
    add_chr(paste("I3. SHA-256", basename(rel_ph)), exp_h, act_h, "analysis_manifest.json", category = "integrity_validation")
  }

  # II. Описові показники бази аналізу — порівняння з key_results.json$descriptive_summary (без self-check чи хардкоду!)
  ds <- kr$descriptive_summary
  base <- games[games$in_analysis_base %in% TRUE, , drop = FALSE]
  n_paid_b <- sum(base$price_status %in% "paid" & is.finite(base$price_usd) & base$price_usd > 0)
  n_free_b <- sum(base$is_free %in% TRUE)
  n_no_p_b <- sum(!(base$is_free %in% TRUE) & (!is.finite(base$price_usd) | base$price_usd <= 0))
  med_p_b  <- stats::median(base$price_usd[base$price_status %in% "paid" & base$price_usd > 0])
  med_r_b  <- stats::median(base$total_reviews)
  zero_r_b <- sum(base$total_reviews == 0)
  max_r_b  <- max(base$total_reviews)
  rv_sorted <- sort(base$total_reviews)
  n_rv <- length(rv_sorted)
  top1_rank_share <- sum(rv_sorted[seq(floor(n_rv * 0.99) + 1L, n_rv)]) / sum(rv_sorted)
  q99_val <- stats::quantile(base$total_reviews, 0.99, names = FALSE)
  top1_q99_share <- sum(base$total_reviews[base$total_reviews >= q99_val]) / sum(base$total_reviews)

  add_num("1. N бази аналізу", kr$n_analysis_base, nrow(base), "key_results.json:n_analysis_base", tol = 0)
  add_bool("2. Унікальність AppID у базі (nrow == unique)", nrow(base) == length(unique(base$appid)), "snapshot:games.csv")
  add_num("3a. Платні з відомою ціною (>0)", ds$n_paid_base, n_paid_b, "key_results.json:descriptive_summary", tol = 0)
  add_num("3b. Безкоштовні (is_free)", ds$n_free_base, n_free_b, "key_results.json:descriptive_summary", tol = 0)
  add_num("3c. Платні без ціни", ds$n_paid_no_price, n_no_p_b, "key_results.json:descriptive_summary", tol = 0)
  add_num("4. Медіана ціни платних (USD)", ds$median_price_paid_usd, med_p_b, "key_results.json:descriptive_summary")
  add_num("5. Медіана total_reviews у базі", ds$median_reviews_base, med_r_b, "key_results.json:descriptive_summary")
  add_num("6. Кількість ігор із 0 відгуків", ds$zero_reviews_count, zero_r_b, "key_results.json:descriptive_summary", tol = 0)
  add_num("6b. Максимум total_reviews у базі", ds$max_reviews_base, max_r_b, "key_results.json:descriptive_summary", tol = 0)
  add_num("7a. Частка відгуків верхнього 1% ігор (exact rank)", ds$top1_rank_share, top1_rank_share, "key_results.json:descriptive_summary")
  add_bool("7b. Внутрішня узгодженість top 1% (>= Q99 vs exact rank)", abs(top1_q99_share - top1_rank_share) <= 1e-4, "internal_property:games.csv")

  # III. Реплікація Table 4 + post-hoc F2P розкладка
  fisher_ci <- function(r, n, spearman = FALSE) {
    se <- if (spearman) sqrt((1 + r^2 / 2) / (n - 3)) else 1 / sqrt(n - 3)
    z <- stats::qnorm(0.975)
    c(low = tanh(atanh(r) - z * se), high = tanh(atanh(r) + z * se))
  }
  groups_meta <- expand.grid(
    indie_label = c("Indie", "Non-Indie"),
    mode_group  = c("single", "multi", "both"),
    stringsAsFactors = FALSE
  )
  for (variant in c("A_all", "B_paid")) {
    sub_ok <- (games$in_analysis_base %in% TRUE) &
              is.finite(games$price_usd) & is.finite(games$total_reviews) &
              !is.na(games$genre_indie) & (games$mode_group %in% c("single", "multi", "both"))
    if (variant == "B_paid") sub_ok <- sub_ok & (games$price_usd > 0)
    sub <- games[sub_ok, , drop = FALSE]
    sub$indie_label <- ifelse(sub$genre_indie, "Indie", "Non-Indie")
    p_raw <- numeric(nrow(groups_meta))
    for (i in seq_len(nrow(groups_meta))) {
      il <- groups_meta$indie_label[i]; mg <- groups_meta$mode_group[i]
      g <- sub[sub$indie_label == il & sub$mode_group == mg, , drop = FALSE]
      ex <- exp_rep[exp_rep$sample_variant == variant & exp_rep$indie_label == il & exp_rep$mode_group == mg, , drop = FALSE]
      sp <- suppressWarnings(stats::cor.test(g$price_usd, g$total_reviews, method = "spearman", exact = FALSE))
      pe <- stats::cor.test(g$price_usd, g$total_reviews, method = "pearson")
      pe_log <- stats::cor.test(log1p(g$price_usd), log1p(g$total_reviews), method = "pearson")
      sp_fin <- suppressWarnings(stats::cor.test(g$price_final_usd, g$total_reviews, method = "spearman", exact = FALSE))
      ci_sp <- fisher_ci(unname(sp$estimate), nrow(g), spearman = TRUE)
      p_raw[i] <- sp$p.value

      tag <- paste(variant, il, mg, sep = ":")
      add_num(paste("8. N групи", tag), ex$n[1], nrow(g), "replication_table4.csv", tol = 0)
      add_num(paste("9a. Spearman V1", tag), ex$v1_spearman[1], unname(sp$estimate), "replication_table4.csv")
      add_num(paste("9b. Spearman CI low", tag), ex$v1_ci_low[1], unname(ci_sp[["low"]]), "replication_table4.csv")
      add_num(paste("9c. Pearson V2", tag), ex$v2_pearson[1], unname(pe$estimate), "replication_table4.csv")
      add_num(paste("9d. Pearson log V3", tag), ex$v3_pearson_log[1], unname(pe_log$estimate), "replication_table4.csv")
      add_num(paste("9e. Spearman discount V4", tag), ex$v4_spearman_final[1], unname(sp_fin$estimate), "replication_table4.csv")

      if (variant == "A_all") {
        f2p_ex <- exp_f2p[exp_f2p$indie_label == il & exp_f2p$mode_group == mg, , drop = FALSE]
        g_f2p <- g[g$price_usd == 0, , drop = FALSE]
        g_pd  <- g[g$price_usd > 0, , drop = FALSE]
        add_num(paste("9f. F2P частка", il, mg), f2p_ex$share_f2p[1], nrow(g_f2p) / nrow(g), "posthoc_f2p_breakdown.csv")
        add_num(paste("9g. F2P медіана відгуків", il, mg), f2p_ex$median_reviews_f2p[1], stats::median(g_f2p$total_reviews), "posthoc_f2p_breakdown.csv")
        add_num(paste("9h. Paid медіана відгуків", il, mg), f2p_ex$median_reviews_paid[1], stats::median(g_pd$total_reviews), "posthoc_f2p_breakdown.csv")
      }
    }
    p_holm <- stats::p.adjust(p_raw, method = "holm")
    for (i in seq_len(nrow(groups_meta))) {
      il <- groups_meta$indie_label[i]; mg <- groups_meta$mode_group[i]
      ex <- exp_rep[exp_rep$sample_variant == variant & exp_rep$indie_label == il & exp_rep$mode_group == mg, , drop = FALSE]
      add_num(paste("10. Holm p-value", variant, il, mg), ex$v1_p_holm[1], p_holm[i], "replication_table4.csv")
    }
  }

  # IV. Незалежна побудова вибірок M1–M3 та M3F і оцінювання моделей
  genre_cols <- c("genre_action", "genre_adventure", "genre_casual", "genre_rpg",
                  "genre_simulation", "genre_strategy", "genre_sports", "genre_racing",
                  "genre_mmo", "genre_early_access")
  active_genres_fn <- function(d) genre_cols[vapply(genre_cols, function(c) length(unique(d[[c]])) > 1L, logical(1))]

  reg_ok <- (games$in_analysis_base %in% TRUE) &
            (games$price_status %in% "paid") & is.finite(games$price_usd) & (games$price_usd > 0) &
            is.finite(games$total_reviews) & (games$total_reviews >= 0) &
            is.finite(games$age_years) & !is.na(games$genre_indie) &
            (games$mode_group %in% c("single", "multi", "both")) & !is.na(games$n_platforms)
  for (gc in genre_cols) reg_ok <- reg_ok & !is.na(games[[gc]])

  df <- games[reg_ok, , drop = FALSE]
  df$Y <- log1p(df$total_reviews)
  df$P <- log1p(df$price_usd)
  df$P_final <- log1p(df$price_final_usd)
  df$indie <- as.integer(df$genre_indie)
  df$mode_group <- factor(df$mode_group, levels = intersect(c("single", "multi", "both"), unique(df$mode_group)))
  df$dev_cl <- ifelse(is.na(df$developer_main) | !nzchar(df$developer_main), paste0("NA_APP_", df$appid), df$developer_main)

  m3f_ok <- (games$in_analysis_base %in% TRUE) &
            (games$price_status %in% c("paid", "free")) & !is.na(games$is_free) &
            is.finite(games$price_usd) & is.finite(games$total_reviews) & (games$total_reviews >= 0) &
            is.finite(games$age_years) & !is.na(games$genre_indie) &
            (games$mode_group %in% c("single", "multi", "both")) & !is.na(games$n_platforms)
  for (gc in genre_cols) m3f_ok <- m3f_ok & !is.na(games[[gc]])
  df_all <- games[m3f_ok, , drop = FALSE]
  df_all$Y <- log1p(df_all$total_reviews)
  df_all$P <- log1p(df_all$price_usd)
  df_all$indie <- as.integer(df_all$genre_indie)
  df_all$is_free_num <- as.integer(df_all$is_free %in% TRUE)
  df_all$mode_group <- factor(df_all$mode_group, levels = intersect(c("single", "multi", "both"), unique(df_all$mode_group)))

  g_m3 <- active_genres_fn(df)
  f_m1 <- Y ~ P
  f_m2 <- Y ~ P + splines::ns(age_years, df = 3) + indie + mode_group
  f_m3 <- stats::reformulate(c("P", "splines::ns(age_years, df = 3)", "indie", "mode_group", g_m3, "n_platforms"), response = "Y")
  f_m3f <- stats::reformulate(c("P", "is_free_num", "splines::ns(age_years, df = 3)", "indie", "mode_group", active_genres_fn(df_all), "n_platforms"), response = "Y")

  fit_m1  <- stats::lm(f_m1, data = df)
  fit_m2  <- stats::lm(f_m2, data = df)
  fit_m3  <- stats::lm(f_m3, data = df)
  fit_m3f <- stats::lm(f_m3f, data = df_all)

  z95 <- stats::qnorm(0.975)
  check_ols_model <- function(fit, mdl_name, vcov_mat, se_label, term = "P") {
    ex <- exp_reg[exp_reg$model == mdl_name & exp_reg$term == term, , drop = FALSE]
    ct <- lmtest::coeftest(fit, vcov. = vcov_mat)
    est <- unname(ct[term, "Estimate"])
    se  <- unname(ct[term, "Std. Error"])
    sm  <- summary(fit)
    add_num(paste("11a. N моделі", mdl_name, term), ex$n[1], stats::nobs(fit), "regression_models.csv", tol = 0)
    add_num(paste("11b. Коефіцієнт", mdl_name, term), ex$estimate[1], est, "regression_models.csv")
    add_num(paste("12a. SE", se_label, mdl_name, term), ex$std_error[1], se, "regression_models.csv")
    add_num(paste("12b. CI low", mdl_name, term), ex$ci_low[1], est - z95 * se, "regression_models.csv")
    add_num(paste("12c. CI high", mdl_name, term), ex$ci_high[1], est + z95 * se, "regression_models.csv")
    add_num(paste("13a. R2", mdl_name, term), ex$r2[1], sm$r.squared, "regression_models.csv")
    add_num(paste("13b. Adj R2", mdl_name, term), ex$adj_r2[1], sm$adj.r.squared, "regression_models.csv")
  }

  v_m1  <- sandwich::vcovHC(fit_m1, type = "HC3")
  v_m2  <- sandwich::vcovHC(fit_m2, type = "HC3")
  v_m3  <- sandwich::vcovHC(fit_m3, type = "HC3")
  v_m3f <- sandwich::vcovHC(fit_m3f, type = "HC3")
  v_cl  <- sandwich::vcovCL(fit_m3, cluster = df$dev_cl, type = "HC1")

  check_ols_model(fit_m1, "M1", v_m1, "HC3")
  check_ols_model(fit_m2, "M2", v_m2, "HC3")
  check_ols_model(fit_m3, "M3", v_m3, "HC3")
  check_ols_model(fit_m3, "M3_CL", v_cl, "Cluster")
  check_ols_model(fit_m3f, "M3F", v_m3f, "HC3", term = "P")
  check_ols_model(fit_m3f, "M3F", v_m3f, "HC3", term = "is_free_num")

  # Кластери, Cook's D, GVIF — порівняння з експортованими posthoc / diagnostics таблицями
  n_na_dev <- sum(is.na(df$developer_main) | !nzchar(df$developer_main))
  n_named_dev <- length(unique(df$developer_main[!is.na(df$developer_main) & nzchar(df$developer_main)]))
  cl_tab <- table(df$dev_cl)
  add_num("14a. Унікальних кластерів developer_cluster у M3", exp_cl$n_clusters[1], length(cl_tab), "posthoc_cluster_summary.csv", tol = 0)
  add_num("14b. Іменованих унікальних розробників у M3", exp_cl$n_named_developers[1], n_named_dev, "posthoc_cluster_summary.csv", tol = 0)
  add_num("14c. Одиночних кластерів NA_APP_* у M3", exp_cl$n_na_developer_apps[1], n_na_dev, "posthoc_cluster_summary.csv", tol = 0)

  ck <- stats::cooks.distance(fit_m3)
  cook_row <- exp_diag[grepl("^Cook", exp_diag$check), , drop = FALSE]
  add_num("14d. Кількість спостережень Cook's D > 4/n", cook_row$statistic[1], sum(ck > 4 / nrow(df)), "diagnostics_summary.csv", tol = 0)
  add_num("14e. Максимальний Cook's D у M3", exp_infl$cooks_d[1], max(ck), "posthoc_influential_games.csv")

  # V. Цінові контрасти M3
  for (k in seq_len(nrow(exp_pc))) {
    a <- exp_pc$price_a[k]; b <- exp_pc$price_b[k]
    dp <- log1p(b) - log1p(a)
    dY <- unname(stats::coef(fit_m3)[["P"]] * dp)
    seY <- sqrt(v_m3["P", "P"]) * abs(dp)
    add_num(sprintf("15a. delta_Y ($%.2f->$%.2f)", a, b), exp_pc$delta_Y[k], dY, "price_contrasts.csv")
    add_num(sprintf("15b. ratio_1p ($%.2f->$%.2f)", a, b), exp_pc$ratio_1p[k], exp(dY), "price_contrasts.csv")
    add_num(sprintf("15c. ratio_ci_low ($%.2f->$%.2f)", a, b), exp_pc$ratio_ci_low[k], exp(dY - z95 * seY), "price_contrasts.csv")
    add_num(sprintf("15d. ratio_ci_high ($%.2f->$%.2f)", a, b), exp_pc$ratio_ci_high[k], exp(dY + z95 * seY), "price_contrasts.csv")
  }

  # VI. H3 контраст взаємодії (M2 + P*indie, HC3)
  fit_h3 <- stats::lm(Y ~ P * indie + splines::ns(age_years, df = 3) + mode_group, data = df)
  v_h3 <- sandwich::vcovHC(fit_h3, type = "HC3")
  ct_h3 <- lmtest::coeftest(fit_h3, vcov. = v_h3)
  b_non <- unname(stats::coef(fit_h3)[["P"]])
  b_diff <- unname(stats::coef(fit_h3)[["P:indie"]])
  se_diff <- sqrt(v_h3["P:indie", "P:indie"])
  b_ind <- b_non + b_diff
  p_diff <- unname(ct_h3["P:indie", "Pr(>|t|)"])

  add_num("16a. H3 Non-Indie slope", exp_h3$estimate[exp_h3$group == "Non-Indie slope"], b_non, "heterogeneity_h3.csv")
  add_num("16b. H3 Indie slope", exp_h3$estimate[exp_h3$group == "Indie slope"], b_ind, "heterogeneity_h3.csv")
  add_num("16c. H3 Contrast (Indie - Non-Indie)", exp_h3$estimate[exp_h3$group == "Contrast (Indie - Non-Indie)"], b_diff, "heterogeneity_h3.csv")
  add_num("16d. H3 Contrast SE", exp_h3$std_error[exp_h3$group == "Contrast (Indie - Non-Indie)"], se_diff, "heterogeneity_h3.csv")
  add_num("16e. H3 Contrast p-value", exp_h3$p_value[exp_h3$group == "Contrast (Indie - Non-Indie)"], p_diff, "heterogeneity_h3.csv")

  # VII. Повна незалежна переоцінка УСІХ 10 обов'язкових перевірок стійкості H2 (J2)
  mand_ids <- c("R1", "R3", "R4a", "R4b", "R4c", "R5a", "R5b", "R5c", "R6", "R9")
  add_bool("17_set. Унікальність spec_id у robustness_checks.csv", anyDuplicated(exp_rob$spec_id) == 0L, "robustness_checks.csv")
  mand_sub <- exp_rob[exp_rob$spec_id %in% mand_ids, , drop = FALSE]
  add_bool("17_exact. Повна множина 10 унікальних H2 spec_id (setequal)",
           identical(sort(unique(mand_sub$spec_id)), sort(mand_ids)) && nrow(mand_sub) == 10L,
           "robustness_checks.csv")
  add_bool("17_scale. R6 scale_comparable_ols == FALSE; інші 9 == TRUE",
           identical(mand_sub$scale_comparable_ols[mand_sub$spec_id == "R6"], FALSE) &&
           all(mand_sub$scale_comparable_ols[mand_sub$spec_id != "R6"] %in% TRUE),
           "robustness_checks.csv")

  check_rob_indep <- function(spec_id, fit, vcov_mat, term = "P", tol = 1e-10) {
    ex <- exp_rob[exp_rob$spec_id == spec_id, , drop = FALSE]
    est <- unname(stats::coef(fit)[[term]])
    se  <- sqrt(vcov_mat[term, term])
    add_num(paste0("17_", spec_id, " N"), ex$n[1], stats::nobs(fit), "robustness_checks.csv", tol = 0)
    add_num(paste0("17_", spec_id, " estimate"), ex$estimate[1], est, "robustness_checks.csv", tol = tol)
    add_num(paste0("17_", spec_id, " SE"), ex$std_error[1], se, "robustness_checks.csv", tol = tol)
    add_num(paste0("17_", spec_id, " CI low"), ex$ci_low[1], est - z95 * se, "robustness_checks.csv", tol = tol)
    add_num(paste0("17_", spec_id, " CI high"), ex$ci_high[1], est + z95 * se, "robustness_checks.csv", tol = tol)
    add_chr(paste0("17_", spec_id, " exec_status"), ex$exec_status[1], "SUCCESS", "robustness_checks.csv")
  }

  # R1 (price_final_usd > 0)
  df_r1 <- df[!is.na(df$P_final) & is.finite(df$P_final), , drop = FALSE]
  f_r1 <- stats::reformulate(c("P_final", "splines::ns(age_years, df = 3)", "indie", "mode_group", active_genres_fn(df_r1), "n_platforms"), response = "Y")
  fit_r1 <- stats::lm(f_r1, data = df_r1)
  check_rob_indep("R1", fit_r1, sandwich::vcovHC(fit_r1, type = "HC3"), term = "P_final")

  # R3 (без топ-1% total_reviews)
  df_r3 <- df[df$total_reviews <= stats::quantile(df$total_reviews, 0.99, na.rm = TRUE), , drop = FALSE]
  f_r3 <- stats::reformulate(c("P", "splines::ns(age_years, df = 3)", "indie", "mode_group", active_genres_fn(df_r3), "n_platforms"), response = "Y")
  fit_r3 <- stats::lm(f_r3, data = df_r3)
  check_rob_indep("R3", fit_r3, sandwich::vcovHC(fit_r3, type = "HC3"))

  # R4a (лінійний вік)
  f_r4a <- stats::reformulate(c("P", "age_years", "indie", "mode_group", g_m3, "n_platforms"), response = "Y")
  fit_r4a <- stats::lm(f_r4a, data = df)
  check_rob_indep("R4a", fit_r4a, sandwich::vcovHC(fit_r4a, type = "HC3"))

  # R4b (фіксовані ефекти року релізу)
  df_r4b <- df[!is.na(df$release_date), , drop = FALSE]
  yrs <- format(df_r4b$release_date, "%Y")
  yr_tab <- table(yrs)
  rare_yrs <- names(yr_tab[yr_tab < 10])
  if (length(rare_yrs) > 0 && length(unique(yrs)) > length(rare_yrs) + 1L) yrs[yrs %in% rare_yrs] <- "other"
  df_r4b$release_year_f <- factor(yrs)
  f_r4b <- stats::reformulate(c("P", "release_year_f", "indie", "mode_group", active_genres_fn(df_r4b), "n_platforms"), response = "Y")
  fit_r4b <- stats::lm(f_r4b, data = df_r4b)
  check_rob_indep("R4b", fit_r4b, sandwich::vcovHC(fit_r4b, type = "HC3"))

  # R4c (release_precision == 'day')
  df_r4c <- df[df$release_precision == "day", , drop = FALSE]
  f_r4c <- stats::reformulate(c("P", "splines::ns(age_years, df = 3)", "indie", "mode_group", active_genres_fn(df_r4c), "n_platforms"), response = "Y")
  fit_r4c <- stats::lm(f_r4c, data = df_r4c)
  check_rob_indep("R4c", fit_r4c, sandwich::vcovHC(fit_r4c, type = "HC3"))

  # R5a, R5b, R5c
  fit_r5a <- stats::lm(Y ~ P + splines::ns(age_years, df = 3), data = df)
  check_rob_indep("R5a", fit_r5a, sandwich::vcovHC(fit_r5a, type = "HC3"))

  fit_r5b <- stats::lm(Y ~ P + splines::ns(age_years, df = 3) + indie, data = df)
  check_rob_indep("R5b", fit_r5b, sandwich::vcovHC(fit_r5b, type = "HC3"))

  check_rob_indep("R5c", fit_m2, v_m2)

  # R6 (Negative Binomial + Cluster SE)
  f_nb <- stats::reformulate(c("P", "splines::ns(age_years, df = 3)", "indie", "mode_group", g_m3, "n_platforms"), response = "total_reviews")
  fit_nb <- MASS::glm.nb(f_nb, data = df, control = stats::glm.control(maxit = 100))
  v_nb <- sandwich::vcovCL(fit_nb, cluster = df$dev_cl, type = "HC1")
  check_rob_indep("R6", fit_nb, v_nb, tol = 1e-8)

  # R9 (M3 + Cluster SE)
  check_rob_indep("R9", fit_m3, v_cl)

  # VIII. Повна незалежна перевірка вердиктів H1–H3 (J3)
  rep_a_indep <- exp_rep[exp_rep$sample_variant == "A_all", , drop = FALSE]
  h1_indep <- eval_h1_independent(rep_a_indep, min_n = 200L)
  m2_r <- exp_reg[exp_reg$model == "M2" & exp_reg$term == "P", , drop = FALSE]
  m3_r <- exp_reg[exp_reg$model == "M3" & exp_reg$term == "P", , drop = FALSE]
  h2_indep <- eval_h2_independent(m2_r, m3_r, exp_rob, mand_ids = mand_ids)
  h3_indep <- eval_h3_independent(b_diff, b_diff - z95 * se_diff, b_diff + z95 * se_diff, status = kr$h3_status, reason = kr$h3_reason)

  add_chr("18a. Вердикт H1 (повна матриця рішень v1.0.2)", exp_ver$verdict[exp_ver$hypothesis == "H1"], h1_indep, "hypotheses_verdicts.csv")
  add_chr("18b. Вердикт H2 (повна матриця рішень v1.0.2)", exp_ver$verdict[exp_ver$hypothesis == "H2"], h2_indep, "hypotheses_verdicts.csv")
  add_chr("18c. Вердикт H3 (повна матриця рішень v1.0.2)", exp_ver$verdict[exp_ver$hypothesis == "H3"], h3_indep, "hypotheses_verdicts.csv")

  # IX. Між-артефактна узгодженість (cross_artifact_parity)
  loss_m3_n  <- exp_loss$n_remaining[grepl("M1–M3", exp_loss$step)][1]
  loss_m3f_n <- exp_loss$n_remaining[grepl("M3F", exp_loss$step)][1]
  add_num("19a. Parity n_paid_regression (key_results vs M3 & loss)", loss_m3_n, kr$n_paid_regression,
          "cross_artifact:key_results/loss", category = "cross_artifact_parity", tol = 0)
  add_num("19b. Parity n_all_m3f (key_results vs M3F & loss)", loss_m3f_n, kr$n_all_m3f,
          "cross_artifact:key_results/loss", category = "cross_artifact_parity", tol = 0)
  add_num("19c. Parity M3 estimate (key_results vs regression_models)", m3_r$estimate[1], kr$m3_price$estimate,
          "cross_artifact:key_results/regression_models", category = "cross_artifact_parity")
  add_chr("19d. Parity H1 verdict (key_results vs verdicts CSV)", exp_ver$verdict[exp_ver$hypothesis == "H1"],
          kr$verdicts$verdict[kr$verdicts$hypothesis == "H1"], "cross_artifact", category = "cross_artifact_parity")
  add_chr("19e. Parity H2 verdict (key_results vs verdicts CSV)", exp_ver$verdict[exp_ver$hypothesis == "H2"],
          kr$verdicts$verdict[kr$verdicts$hypothesis == "H2"], "cross_artifact", category = "cross_artifact_parity")
  add_bool("19f. Повнота реєстру post-hoc spec_tests (5 очікуваних перевірок)",
           nrow(exp_spec) == 5L && all(exp_spec$status == "SUCCESS"),
           "posthoc_spec_tests.csv", category = "structural_validation")

  res <- do.call(rbind, rows)
  if (isTRUE(write_csv)) {
    if (is.null(out_path)) {
      out_dir <- file.path(root, "outputs", "metadata")
      if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
      out_path <- file.path(out_dir, "independent_verification.csv")
    }
    readr::write_csv(res, out_path, na = "")
  }

  n_tot <- nrow(res)
  n_pass <- sum(res$status == "PASS")
  n_fail <- sum(res$status != "PASS")
  num_rows <- res$status == "PASS" & res$check_category == "independent_numerical"
  num_diffs <- suppressWarnings(as.numeric(res$difference[num_rows]))
  num_diffs <- num_diffs[is.finite(num_diffs)]
  max_diff <- if (length(num_diffs)) max(num_diffs) else 0

  list(
    results = res,
    total = n_tot,
    passed = n_pass,
    failed = n_fail,
    max_num_diff = max_diff,
    by_category = as.list(table(res$check_category)),
    out_path = out_path
  )
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  root_arg <- grep("^--root=", args, value = TRUE)
  root_val <- if (length(root_arg) > 0L) sub("^--root=", "", root_arg[1]) else "."
  adir_arg <- grep("^--analysis-dir=", args, value = TRUE)
  adir_val <- if (length(adir_arg) > 0L) sub("^--analysis-dir=", "", adir_arg[1]) else NULL
  out <- run_independent_verification(root = root_val, analysis_dir = adir_val, write_csv = TRUE)
  cats <- paste(names(out$by_category), unlist(out$by_category), sep = "=", collapse = ", ")
  cat(sprintf("INDEPENDENT_VERIFICATION: total=%d | PASS=%d | FAIL=%d | max_num_diff=%.4e | [%s] -> %s\n",
              out$total, out$passed, out$failed, out$max_num_diff, cats, out$out_path))
  if (out$failed > 0L) {
    print(out$results[out$results$status != "PASS", ])
    stop("Виявлено розбіжності під час незалежного перерахунку!", call. = FALSE)
  }
}
