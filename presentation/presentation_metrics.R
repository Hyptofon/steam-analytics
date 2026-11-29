# Модуль метрик, закріпленого завантаження та provenance для презентації STEAM ANALYTICS V2.
# Завантажує рівно один перевірений research bundle, виключає хардкод емпіричних чисел,
# будує presentation_sources.csv та presentation_manifest.json і перевіряє узгодженість артефактів.

collect_presentation_metrics <- function(root = project_root(),
                                         analysis_dir = NULL,
                                         expected_snapshot_id = NULL,
                                         expected_run_id = NULL,
                                         source_mode = "published") {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  env_ad <- Sys.getenv("STEAM_ANALYSIS_DIR", "")
  if (is.null(analysis_dir) && nzchar(env_ad)) {
    analysis_dir <- env_ad
    source_mode <- if (identical(Sys.getenv("STEAM_TEST_MODE", ""), "1")) "test" else "candidate"
  }

  an <- load_published_analysis(
    root = root,
    snapshot_id = expected_snapshot_id,
    analysis_dir = analysis_dir,
    source_mode = source_mode,
    verify_snapshot_chain = TRUE,
    require_notebooks = !identical(source_mode, "test"),
    require_posthoc = TRUE
  )
  vb <- verify_analysis_bundle(
    analysis_dir = an$analysis_dir,
    root = root,
    expected_snapshot_id = expected_snapshot_id,
    expected_run_id = expected_run_id,
    expected_mode = if (identical(source_mode, "test")) "test" else "research",
    require_notebooks = !identical(source_mode, "test"),
    require_report = !identical(source_mode, "test"),
    verify_snapshot_chain = TRUE,
    require_posthoc = TRUE
  )
  if (!isTRUE(vb$ok)) {
    stop("Презентацію заблоковано — analysis bundle не пройшов фінальну перевірку: ", vb$reason, call. = FALSE)
  }

  kr <- an$key_results
  if (!is.null(expected_run_id) && !identical(as.character(kr$analysis_run_id), as.character(expected_run_id))) {
    stop(sprintf("Невідповідність analysis_run_id: очікувалось '%s', фактично '%s'", expected_run_id, kr$analysis_run_id), call. = FALSE)
  }

  snap_dir <- resolve_snapshot_for_bundle(an$manifest, root = root)
  ctx <- load_research_context(
    root = root,
    snapshot_dir = snap_dir,
    mode = if (identical(source_mode, "test")) "test" else "research",
    require_protocol = !identical(source_mode, "test"),
    verify = TRUE
  )
  games <- ctx$games
  base  <- games[games$in_analysis_base %in% TRUE, , drop = FALSE]
  paid  <- prepare_regression_sample(games, include_free = FALSE)
  paid_base <- base[base$price_status %in% "paid" & is.finite(base$price_usd) & base$price_usd > 0, , drop = FALSE]
  free_base <- base[base$is_free %in% TRUE, , drop = FALSE]

  fmt_sp_int <- function(x) format(round(as.numeric(x)), big.mark = " ", scientific = FALSE, trim = TRUE)
  fmt_p_uk   <- function(p) if (is.na(p)) "—" else if (p < 0.0001) "< 0.0001" else sprintf("%.4f", p)

  # 1. Воронка та монетизація
  catalog_n      <- as.integer(ctx$manifest$catalog_size %||% kr$descriptive_summary$n_catalog_apps)
  prefix_n       <- nrow(games)
  excluded_nodat <- sum(games$details_status != "ok", na.rm = TRUE)
  excluded_cs    <- sum(games$details_status == "ok" & (games$coming_soon %in% TRUE), na.rm = TRUE)
  n_base         <- nrow(base)
  n_paid_b       <- nrow(paid_base)
  n_free_b       <- nrow(free_base)
  n_noprice_b    <- sum(!(base$is_free %in% TRUE) & (!is.finite(base$price_usd) | base$price_usd <= 0))
  n_players_ok   <- sum(base$players_status == "ok", na.rm = TRUE)

  # 2. Розподіли відгуків і цін у базі
  rev_vals <- sort(base$total_reviews[is.finite(base$total_reviews)])
  n_rv     <- length(rev_vals)
  n_top1   <- n_rv - floor(n_rv * 0.99)
  top1_share <- sum(rev_vals[seq(floor(n_rv * 0.99) + 1L, n_rv)]) / sum(rev_vals)
  med_rev  <- stats::median(rev_vals)
  q25_rev  <- unname(stats::quantile(rev_vals, 0.25))
  q75_rev  <- unname(stats::quantile(rev_vals, 0.75))
  q90_rev  <- unname(stats::quantile(rev_vals, 0.90))
  q99_rev  <- unname(stats::quantile(rev_vals, 0.99))
  max_rev  <- max(rev_vals)
  zero_rev <- sum(rev_vals == 0)

  med_price <- stats::median(paid_base$price_usd)
  q25_price <- unname(stats::quantile(paid_base$price_usd, 0.25))
  q75_price <- unname(stats::quantile(paid_base$price_usd, 0.75))
  q90_price <- unname(stats::quantile(paid_base$price_usd, 0.90))
  max_price <- max(paid_base$price_usd)
  pct_disc  <- mean(paid_base$discount_percent > 0, na.rm = TRUE)

  # Медіани відгуків за ціновими діапазонами (серед спільної регресійної вибірки платних)
  p_cuts <- cut(paid$price_usd,
                breaks = c(0, 2.99, 5.99, 9.99, 19.99, 39.99, Inf),
                labels = c("<$3", "$3–$5.99", "$6–$9.99", "$10–$19.99", "$20–$39.99", "$40+"),
                right = TRUE)
  price_band_df <- do.call(rbind, lapply(levels(p_cuts), function(lv) {
    sub <- paid[p_cuts == lv & !is.na(p_cuts), , drop = FALSE]
    data.frame(
      band = lv,
      n = nrow(sub),
      median_price = if (nrow(sub)) stats::median(sub$price_usd) else NA_real_,
      median_reviews = if (nrow(sub)) stats::median(sub$total_reviews) else NA_real_,
      q75_reviews = if (nrow(sub)) unname(stats::quantile(sub$total_reviews, 0.75)) else NA_real_,
      stringsAsFactors = FALSE
    )
  }))

  # 3. Реальна гра із snapshot для слайду 04 (Distance, appid = 233610)
  ex_row <- base[base$appid == 233610L, , drop = FALSE]
  if (nrow(ex_row) != 1L) ex_row <- base[which(is.finite(base$price_usd) & base$price_usd >= 9.99 & base$total_reviews >= 1000 & !is.na(base$genres))[1], , drop = FALSE]
  ex_game <- list(
    appid = as.integer(ex_row$appid[1]),
    name = as.character(ex_row$name[1]),
    developer = as.character(ex_row$developer_main[1]),
    price_usd = as.numeric(ex_row$price_usd[1]),
    age_years = as.numeric(ex_row$age_years[1]),
    total_reviews = as.numeric(ex_row$total_reviews[1]),
    positive_share = as.numeric(ex_row$positive_share[1]),
    genre_indie = isTRUE(ex_row$genre_indie[1]),
    genres_text = gsub(";", " · ", as.character(ex_row$genres[1])),
    mode_group = as.character(ex_row$mode_group[1]),
    n_platforms = as.integer(ex_row$n_platforms[1]),
    platforms_text = paste(c(
      if (isTRUE(ex_row$platform_windows[1])) "Windows",
      if (isTRUE(ex_row$platform_mac[1])) "macOS",
      if (isTRUE(ex_row$platform_linux[1])) "Linux"
    ), collapse = " / ")
  )

  # 4. Ключові рядки реплікації та F2P за ключами (без позиційних припущень)
  get_rep <- function(var, il, mg) {
    r <- an$replication[an$replication$sample_variant == var & an$replication$indie_label == il & an$replication$mode_group == mg, , drop = FALSE]
    if (nrow(r) != 1L) stop(sprintf("Відсутній рядок реплікації %s:%s:%s", var, il, mg), call. = FALSE)
    r[1, , drop = FALSE]
  }
  get_f2p <- function(il, mg) {
    r <- an$posthoc_f2p_breakdown[an$posthoc_f2p_breakdown$indie_label == il & an$posthoc_f2p_breakdown$mode_group == mg, , drop = FALSE]
    if (nrow(r) != 1L) stop(sprintf("Відсутній рядок posthoc_f2p_breakdown %s:%s", il, mg), call. = FALSE)
    r[1, , drop = FALSE]
  }
  rep_a_ind_m  <- get_rep("A_all",  "Indie",     "multi")
  rep_a_non_m  <- get_rep("A_all",  "Non-Indie", "multi")
  rep_b_ind_m  <- get_rep("B_paid", "Indie",     "multi")
  rep_b_non_m  <- get_rep("B_paid", "Non-Indie", "multi")
  f2p_ind_m    <- get_f2p("Indie",     "multi")
  f2p_non_m    <- get_f2p("Non-Indie", "multi")
  rep_b_all    <- an$replication[an$replication$sample_variant == "B_paid", , drop = FALSE]

  # 5. Регресія за ключами моделі й терма
  get_reg <- function(mdl, trm = "P") {
    r <- an$regression[an$regression$model == mdl & an$regression$term == trm, , drop = FALSE]
    if (nrow(r) != 1L) stop(sprintf("Відсутній рядок regression %s:%s", mdl, trm), call. = FALSE)
    r[1, , drop = FALSE]
  }
  m1_r    <- get_reg("M1", "P")
  m2_r    <- get_reg("M2", "P")
  m3_r    <- get_reg("M3", "P")
  m3_cl_r <- get_reg("M3_CL", "P")
  m3f_p_r <- get_reg("M3F", "P")
  m3f_f_r <- get_reg("M3F", "is_free_num")
  n_m3f_free <- as.integer(kr$n_all_m3f - kr$n_paid_regression)

  # 6. H3 контраст строго за ключем group (J6)
  get_h3 <- function(grp) {
    r <- an$h3_contrast[an$h3_contrast$group == grp, , drop = FALSE]
    if (nrow(r) != 1L) stop(sprintf("Відсутній рядок H3 '%s'", grp), call. = FALSE)
    r[1, , drop = FALSE]
  }
  h3_non  <- get_h3("Non-Indie slope")
  h3_ind  <- get_h3("Indie slope")
  h3_diff <- get_h3("Contrast (Indie - Non-Indie)")

  # Модельні криві H3 для S14 (реальна оцінка fit_h3 на спільному діапазоні даних, фіксований профіль age=median, mode=single)
  fit_h3 <- stats::lm(Y ~ P * indie + splines::ns(age_years, df = 3) + mode_group, data = paid)
  vc_h3  <- safe_vcov_hc3(fit_h3)
  p_hi_common <- min(
    stats::quantile(paid$price_usd[paid$indie == 1L], 0.99, na.rm = TRUE),
    stats::quantile(paid$price_usd[paid$indie == 0L], 0.99, na.rm = TRUE)
  )
  p_grid_h3 <- expm1(seq(log1p(min(paid$price_usd)), log1p(p_hi_common), length.out = 60L))
  mk_h3_grid <- function(ind_val, label) {
    nd <- paid[rep(1L, length(p_grid_h3)), , drop = FALSE]
    nd$price_usd <- p_grid_h3
    nd$P <- log1p(p_grid_h3)
    nd$indie <- as.integer(ind_val)
    nd$age_years <- stats::median(paid$age_years, na.rm = TRUE)
    nd$mode_group <- factor("single", levels = levels(paid$mode_group))
    X <- stats::model.matrix(stats::delete.response(stats::terms(fit_h3)), nd)
    y <- as.numeric(stats::predict(fit_h3, newdata = nd))
    se <- sqrt(pmax(0, diag(X %*% vc_h3 %*% t(X))))
    data.frame(
      segment = label,
      price_usd = p_grid_h3,
      P = nd$P,
      y = y,
      ci_low = y - 1.96 * se,
      ci_high = y + 1.96 * se,
      stringsAsFactors = FALSE
    )
  }
  h3_curve_df <- rbind(
    mk_h3_grid(0L, "Ігри без тегу Indie"),
    mk_h3_grid(1L, "Ігри з тегом Indie")
  )

  # 7. Контрасти, стійкість, кластери, Cook, post-hoc
  pc <- an$price_contrasts
  pc_main <- pc[abs(pc$price_a - 9.99) < 0.05 & abs(pc$price_b - 19.99) < 0.05, , drop = FALSE]
  if (nrow(pc_main) != 1L) pc_main <- pc[min(2L, nrow(pc)), , drop = FALSE]

  get_rob <- function(sid) {
    r <- an$robustness[an$robustness$spec_id == sid, , drop = FALSE]
    if (nrow(r) != 1L) stop(sprintf("Відсутній рядок robustness '%s'", sid), call. = FALSE)
    r[1, , drop = FALSE]
  }
  rob_mand <- an$robustness[an$robustness$h2_mandatory %in% TRUE, , drop = FALSE]
  r1_r <- get_rob("R1"); r3_r <- get_rob("R3"); r6_r <- get_rob("R6"); r9_r <- get_rob("R9")

  cs <- an$posthoc_cluster_summary[1, , drop = FALSE]
  sp <- an$posthoc_spec_tests
  sp_p_hc3 <- sp[grepl("Price nonlinearity", sp$check) & sp$se_type == "HC3", , drop = FALSE]
  sp_p_cl  <- sp[grepl("Price nonlinearity", sp$check) & sp$se_type == "Cluster(developer)", , drop = FALSE]
  sp_rst   <- sp[grepl("Heteroskedastic-robust RESET", sp$check), , drop = FALSE]
  rd <- an$diagnostics_residuals
  cooks_gt_4n  <- sum(rd$cooks_d > 4 / nrow(rd), na.rm = TRUE)
  cooks_gt_2pn <- sum(rd$leverage > (2 * length(stats::coef(fit_h3)) / nrow(rd)), na.rm = TRUE)
  max_gvif     <- max(an$diagnostics_gvif$gvif_scaled, na.rm = TRUE)
  top1_infl    <- an$posthoc_influential[1, , drop = FALSE]

  # Орієнтир для майбутнього стратифікованого збору (S15 / B08)
  est_37k <- round(200 / (rep_b_non_m$n[1] / n_base), -3)

  # Покриття даних (B09) і додатковий EDA (B12a, B12b)
  lang_med <- stats::median(base$supported_languages_n, na.rm = TRUE)
  age_med  <- stats::median(base$age_years, na.rm = TRUE)
  pos_med  <- stats::median(base$positive_share, na.rm = TRUE)

  genre_cols <- names(base)[grepl("^genre_", names(base))]
  genre_lbls <- c(
    genre_indie = "Indie", genre_action = "Action", genre_adventure = "Adventure",
    genre_casual = "Casual", genre_simulation = "Simulation", genre_strategy = "Strategy",
    genre_rpg = "RPG", genre_free_to_play = "Free to Play", genre_early_access = "Early Access",
    genre_sports = "Sports", genre_racing = "Racing", genre_mmo = "MMO"
  )
  eda_genres_df <- do.call(rbind, lapply(intersect(names(genre_lbls), genre_cols), function(gc) {
    sub <- base[base[[gc]] %in% TRUE, , drop = FALSE]
    data.frame(
      genre = unname(genre_lbls[[gc]]),
      n = nrow(sub),
      share = nrow(sub) / n_base,
      median_reviews = if (nrow(sub)) stats::median(sub$total_reviews) else NA_real_,
      stringsAsFactors = FALSE
    )
  }))
  eda_genres_df <- eda_genres_df[order(-eda_genres_df$n), , drop = FALSE]

  # Вік та локалізація у B12b
  age_grp <- cut(base$age_years, breaks = c(-Inf, 1, 3, 6, 10, Inf),
                 labels = c("< 1 року", "1–3 роки", "3–6 років", "6–10 років", "10+ років"))
  eda_age_df <- do.call(rbind, lapply(levels(age_grp), function(lv) {
    sub <- base[age_grp == lv & !is.na(age_grp), , drop = FALSE]
    data.frame(cohort = lv, n = nrow(sub), median_reviews = stats::median(sub$total_reviews), stringsAsFactors = FALSE)
  }))
  lang_grp <- cut(base$supported_languages_n, breaks = c(0, 1, 3, 7, 12, Inf),
                  labels = c("1 мова", "2–3 мови", "4–7 мов", "8–12 мов", "13+ мов"))
  eda_lang_df <- do.call(rbind, lapply(levels(lang_grp), function(lv) {
    sub <- base[lang_grp == lv & !is.na(lang_grp), , drop = FALSE]
    data.frame(bucket = lv, n = nrow(sub), median_reviews = stats::median(sub$total_reviews), stringsAsFactors = FALSE)
  }))

  # Література (B10) — із перевіреної таблиці literature_review.csv (за наявності в outputs/tables або docs)
  lit_path <- file.path(root, "outputs", "tables", "literature_review.csv")
  lit_df <- if (file.exists(lit_path)) readr::read_csv(lit_path, show_col_types = FALSE) else data.frame()

  # Реєстр усіх чисел (presentation_sources.csv — без жодних захардкоджених значень!)
  src_rows <- list()
  sid <- kr$snapshot_id
  rid <- kr$analysis_run_id
  add_src <- function(slide_id, metric, raw_val, disp_val, src_file, src_key) {
    src_rows[[length(src_rows) + 1L]] <<- data.frame(
      slide_id = as.character(slide_id),
      metric = as.character(metric),
      raw_value = as.character(raw_val),
      displayed_value = as.character(disp_val),
      source_file = as.character(src_file),
      source_key = as.character(src_key),
      snapshot_id = sid,
      analysis_run_id = rid,
      stringsAsFactors = FALSE
    )
  }

  # S01
  add_src("S01", "top_1pct_reviews_share", round(top1_share, 6), sprintf("%.1f%%", 100 * top1_share), "snapshot:games.csv", "top_1pct_sum / total_reviews_sum")
  add_src("S01", "n_top1_games", n_top1, fmt_sp_int(n_top1), "snapshot:games.csv", "n_top1_rank")
  add_src("S01", "n_analysis_base", n_base, fmt_sp_int(n_base), "metadata/key_results.json", "n_analysis_base")
  # S02
  add_src("S02", "n_paid_base", n_paid_b, fmt_sp_int(n_paid_b), "snapshot:games.csv", "price_status=='paid'")
  add_src("S02", "n_free_base", n_free_b, fmt_sp_int(n_free_b), "snapshot:games.csv", "is_free==TRUE")
  # S03
  add_src("S03", "catalog_total_appid", catalog_n, fmt_sp_int(catalog_n), "snapshot:manifest.json", "catalog_size")
  add_src("S03", "prefix_ranks", prefix_n, fmt_sp_int(prefix_n), "metadata/key_results.json", "n_snapshot_rows")
  add_src("S03", "excluded_no_data", excluded_nodat, fmt_sp_int(excluded_nodat), "tables/sample_funnel.csv", "details_no_data")
  add_src("S03", "excluded_coming_soon", excluded_cs, fmt_sp_int(excluded_cs), "tables/sample_funnel.csv", "coming_soon")
  # S04
  add_src("S04", "example_game_appid", ex_game$appid, as.character(ex_game$appid), "snapshot:games.csv", "appid==233610")
  add_src("S04", "example_game_price_usd", round(ex_game$price_usd, 2), sprintf("$%.2f", ex_game$price_usd), "snapshot:games.csv", "233610:price_usd")
  add_src("S04", "example_game_reviews", ex_game$total_reviews, fmt_sp_int(ex_game$total_reviews), "snapshot:games.csv", "233610:total_reviews")
  add_src("S04", "example_game_age_years", round(ex_game$age_years, 1), sprintf("%.1f р.", ex_game$age_years), "snapshot:games.csv", "233610:age_years")
  add_src("S04", "example_game_pos_share", round(ex_game$positive_share, 4), sprintf("%.1f%%", 100 * ex_game$positive_share), "snapshot:games.csv", "233610:positive_share")
  # S05
  add_src("S05", "median_reviews_base", med_rev, fmt_sp_int(med_rev), "snapshot:games.csv", "median(total_reviews)")
  add_src("S05", "zero_reviews_count", zero_rev, fmt_sp_int(zero_rev), "snapshot:games.csv", "sum(total_reviews==0)")
  add_src("S05", "q90_reviews_base", q90_rev, fmt_sp_int(q90_rev), "snapshot:games.csv", "quantile(total_reviews, 0.90)")
  add_src("S05", "max_reviews_base", max_rev, fmt_sp_int(max_rev), "snapshot:games.csv", "max(total_reviews)")
  # S06
  add_src("S06", "median_price_paid_usd", round(med_price, 2), sprintf("$%.2f", med_price), "snapshot:games.csv", "median(price_usd|paid)")
  add_src("S06", "q75_price_paid_usd", round(q75_price, 2), sprintf("$%.2f", q75_price), "snapshot:games.csv", "q75(price_usd|paid)")
  add_src("S06", "n_paid_no_price", n_noprice_b, fmt_sp_int(n_noprice_b), "snapshot:games.csv", "paid_without_price")
  add_src("S06", "pct_discount_paid", round(pct_disc, 4), sprintf("%.1f%%", 100 * pct_disc), "snapshot:games.csv", "mean(discount_percent>0)")
  # S07
  add_src("S07", "n_paid_regression", kr$n_paid_regression, fmt_sp_int(kr$n_paid_regression), "metadata/key_results.json", "n_paid_regression")
  # S08
  add_src("S08", "rizani_min_r", min(an$original_vs_us$original_r), sprintf("%.2f", min(an$original_vs_us$original_r)), "tables/original_vs_us.csv", "min(original_r)")
  add_src("S08", "rizani_max_r", max(an$original_vs_us$original_r), sprintf("%.2f", max(an$original_vs_us$original_r)), "tables/original_vs_us.csv", "max(original_r)")
  # S09
  add_src("S09", "h1_overall_verdict", kr$replication_A$overall_verdict, kr$replication_A$overall_verdict, "tables/hypotheses_verdicts.csv", "H1:verdict")
  add_src("S09", "h1_confirmed_a", kr$replication_A$n_confirmed, sprintf("%d / 6", kr$replication_A$n_confirmed), "metadata/key_results.json", "replication_A:n_confirmed")
  add_src("S09", "a_indie_multi_spearman", round(rep_a_ind_m$v1_spearman, 6), sprintf("%.3f", rep_a_ind_m$v1_spearman), "tables/replication_table4.csv", "A_all:Indie:multi:v1_spearman")
  add_src("S09", "a_indie_multi_p_holm", rep_a_ind_m$v1_p_holm, fmt_p_uk(rep_a_ind_m$v1_p_holm), "tables/replication_table4.csv", "A_all:Indie:multi:v1_p_holm")
  add_src("S09", "a_non_indie_multi_n", rep_a_non_m$n, fmt_sp_int(rep_a_non_m$n), "tables/replication_table4.csv", "A_all:Non-Indie:multi:n")
  # S10
  add_src("S10", "f2p_share_indie_multi", round(f2p_ind_m$share_f2p, 4), sprintf("%.1f%%", 100 * f2p_ind_m$share_f2p), "tables/posthoc_f2p_breakdown.csv", "Indie:multi:share_f2p")
  add_src("S10", "f2p_med_indie_multi", f2p_ind_m$median_reviews_f2p, fmt_sp_int(f2p_ind_m$median_reviews_f2p), "tables/posthoc_f2p_breakdown.csv", "Indie:multi:median_reviews_f2p")
  add_src("S10", "paid_med_indie_multi", f2p_ind_m$median_reviews_paid, fmt_sp_int(f2p_ind_m$median_reviews_paid), "tables/posthoc_f2p_breakdown.csv", "Indie:multi:median_reviews_paid")
  add_src("S10", "b_indie_multi_spearman", round(rep_b_ind_m$v1_spearman, 6), sprintf("%.3f", rep_b_ind_m$v1_spearman), "tables/replication_table4.csv", "B_paid:Indie:multi:v1_spearman")
  add_src("S10", "b_paid_min_spearman", round(min(rep_b_all$v1_spearman), 6), sprintf("%.3f", min(rep_b_all$v1_spearman)), "tables/replication_table4.csv", "B_paid:min(v1_spearman)")
  add_src("S10", "b_paid_max_spearman", round(max(rep_b_all$v1_spearman), 6), sprintf("%.3f", max(rep_b_all$v1_spearman)), "tables/replication_table4.csv", "B_paid:max(v1_spearman)")
  # S11
  add_src("S11", "m1_p_est", round(m1_r$estimate, 6), sprintf("%.4f", m1_r$estimate), "tables/regression_models.csv", "M1:P:estimate")
  add_src("S11", "m1_r2", round(m1_r$r2, 6), sprintf("%.1f%%", 100 * m1_r$r2), "tables/regression_models.csv", "M1:r2")
  add_src("S11", "m2_p_est", round(m2_r$estimate, 6), sprintf("%.4f", m2_r$estimate), "tables/regression_models.csv", "M2:P:estimate")
  add_src("S11", "m2_r2", round(m2_r$r2, 6), sprintf("%.1f%%", 100 * m2_r$r2), "tables/regression_models.csv", "M2:r2")
  add_src("S11", "m3_p_est", round(m3_r$estimate, 6), sprintf("%.4f", m3_r$estimate), "tables/regression_models.csv", "M3:P:estimate")
  add_src("S11", "m3_p_ci_low", round(m3_r$ci_low, 6), sprintf("%.4f", m3_r$ci_low), "tables/regression_models.csv", "M3:P:ci_low")
  add_src("S11", "m3_p_ci_high", round(m3_r$ci_high, 6), sprintf("%.4f", m3_r$ci_high), "tables/regression_models.csv", "M3:P:ci_high")
  add_src("S11", "m3_r2", round(m3_r$r2, 6), sprintf("%.2f%%", 100 * m3_r$r2), "tables/regression_models.csv", "M3:r2")
  # S12
  for (i in seq_len(nrow(pc))) {
    add_src("S12", sprintf("ratio_1p_%.2f_to_%.2f", pc$price_a[i], pc$price_b[i]),
            round(pc$ratio_1p[i], 6), sprintf("%.3f×", pc$ratio_1p[i]),
            "tables/price_contrasts.csv", sprintf("%.2f->%.2f:ratio_1p", pc$price_a[i], pc$price_b[i]))
  }
  # S13
  n_mand_pass <- sum(rob_mand$exec_status == "SUCCESS" & rob_mand$ci_low > 0)
  add_src("S13", "h2_mandatory_passed", n_mand_pass, sprintf("%d / %d", n_mand_pass, nrow(rob_mand)), "tables/robustness_checks.csv", "h2_mandatory:passed")
  add_src("S13", "r1_est", round(r1_r$estimate, 6), sprintf("%.4f", r1_r$estimate), "tables/robustness_checks.csv", "R1:estimate")
  add_src("S13", "r3_est", round(r3_r$estimate, 6), sprintf("%.4f", r3_r$estimate), "tables/robustness_checks.csv", "R3:estimate")
  add_src("S13", "r6_nb_est", round(r6_r$estimate, 6), sprintf("%.4f", r6_r$estimate), "tables/robustness_checks.csv", "R6:estimate")
  add_src("S13", "r9_cl_se", round(r9_r$std_error, 6), sprintf("%.4f", r9_r$std_error), "tables/robustness_checks.csv", "R9:std_error")
  add_src("S13", "placebo_p", round(kr$placebo$empirical_p, 6), sprintf("%.4f", kr$placebo$empirical_p), "metadata/key_results.json", "placebo:empirical_p")
  # S14
  add_src("S14", "h3_non_indie_slope", round(h3_non$estimate, 6), sprintf("%.4f", h3_non$estimate), "tables/heterogeneity_h3.csv", "Non-Indie slope:estimate")
  add_src("S14", "h3_indie_slope", round(h3_ind$estimate, 6), sprintf("%.4f", h3_ind$estimate), "tables/heterogeneity_h3.csv", "Indie slope:estimate")
  add_src("S14", "h3_contrast", round(h3_diff$estimate, 6), sprintf("%.4f", h3_diff$estimate), "tables/heterogeneity_h3.csv", "Contrast (Indie - Non-Indie):estimate")
  add_src("S14", "h3_contrast_ci_low", round(h3_diff$ci_low, 6), sprintf("%.4f", h3_diff$ci_low), "tables/heterogeneity_h3.csv", "Contrast:ci_low")
  add_src("S14", "h3_contrast_ci_high", round(h3_diff$ci_high, 6), sprintf("%.4f", h3_diff$ci_high), "tables/heterogeneity_h3.csv", "Contrast:ci_high")
  # S15
  add_src("S15", "min_subgroup_protocol", 200L, "200", "protocol:v1.0.2", "replication_min_n")
  add_src("S15", "a_indie_multi_n", rep_a_ind_m$n, fmt_sp_int(rep_a_ind_m$n), "tables/replication_table4.csv", "A_all:Indie:multi:n")
  add_src("S15", "b_indie_multi_n", rep_b_ind_m$n, fmt_sp_int(rep_b_ind_m$n), "tables/replication_table4.csv", "B_paid:Indie:multi:n")
  add_src("S15", "b_non_indie_multi_n", rep_b_non_m$n, fmt_sp_int(rep_b_non_m$n), "tables/replication_table4.csv", "B_paid:Non-Indie:multi:n")
  add_src("S15", "planning_37k_heuristic", est_37k, fmt_sp_int(est_37k), "computed:b_non_indie_multi_freq", "round(200/(54/10000),-3)")
  # S16
  h1_v <- kr$verdicts$verdict[kr$verdicts$hypothesis == "H1"][1]
  h2_v <- kr$verdicts$verdict[kr$verdicts$hypothesis == "H2"][1]
  h3_v <- kr$verdicts$verdict[kr$verdicts$hypothesis == "H3"][1]
  add_src("S16", "h1_verdict", h1_v, h1_v, "tables/hypotheses_verdicts.csv", "H1:verdict")
  add_src("S16", "h2_verdict", h2_v, h2_v, "tables/hypotheses_verdicts.csv", "H2:verdict")
  add_src("S16", "h3_verdict", h3_v, h3_v, "tables/hypotheses_verdicts.csv", "H3:verdict")
  # B03–B07
  add_src("B03", "m3f_n", kr$n_all_m3f, fmt_sp_int(kr$n_all_m3f), "tables/regression_models.csv", "M3F:n")
  add_src("B03", "m3f_p_est", round(m3f_p_r$estimate, 6), sprintf("%.4f", m3f_p_r$estimate), "tables/regression_models.csv", "M3F:P:estimate")
  add_src("B03", "m3f_is_free_est", round(m3f_f_r$estimate, 6), sprintf("%.4f", m3f_f_r$estimate), "tables/regression_models.csv", "M3F:is_free_num:estimate")
  add_src("B05", "placebo_obs_beta", round(kr$placebo$observed_beta, 6), sprintf("%.4f", kr$placebo$observed_beta), "metadata/key_results.json", "placebo:observed_beta")
  add_src("B06", "hc3_price_spline_f", round(sp_p_hc3$f_stat[1], 4), sprintf("%.2f", sp_p_hc3$f_stat[1]), "tables/posthoc_spec_tests.csv", "Price nonlinearity HC3:f_stat")
  add_src("B06", "cl_price_spline_f", round(sp_p_cl$f_stat[1], 4), sprintf("%.2f", sp_p_cl$f_stat[1]), "tables/posthoc_spec_tests.csv", "Price nonlinearity Cluster:f_stat")
  add_src("B06", "hc3_reset_f", round(sp_rst$f_stat[1], 4), sprintf("%.2f", sp_rst$f_stat[1]), "tables/posthoc_spec_tests.csv", "RESET HC3:f_stat")
  add_src("B07", "n_developer_clusters", cs$n_clusters, fmt_sp_int(cs$n_clusters), "tables/posthoc_cluster_summary.csv", "n_clusters")
  add_src("B07", "n_named_developers", cs$n_named_developers, fmt_sp_int(cs$n_named_developers), "tables/posthoc_cluster_summary.csv", "n_named_developers")
  add_src("B07", "n_na_developer_apps", cs$n_na_developer_apps, fmt_sp_int(cs$n_na_developer_apps), "tables/posthoc_cluster_summary.csv", "n_na_developer_apps")
  add_src("B07", "cooks_gt_4n", cooks_gt_4n, fmt_sp_int(cooks_gt_4n), "tables/diagnostics_summary.csv", "Cook's D > 4/n")
  add_src("B07", "max_cooks_d", round(top1_infl$cooks_d[1], 6), sprintf("%.5f", top1_infl$cooks_d[1]), "tables/posthoc_influential_games.csv", "row1:cooks_d")
  add_src("B07", "max_cooks_ratio_4n", round(top1_infl$ratio_to_4n[1], 2), sprintf("%.1f×", top1_infl$ratio_to_4n[1]), "tables/posthoc_influential_games.csv", "row1:ratio_to_4n")
  add_src("B07", "max_gvif_scaled", round(max_gvif, 4), sprintf("%.3f", max_gvif), "tables/diagnostics_gvif.csv", "max(gvif_scaled)")

  sources_df <- do.call(rbind, src_rows)

  list(
    root = root,
    analysis = an,
    manifest = vb$manifest,
    key_results = kr,
    base = base,
    paid = paid,
    paid_base = paid_base,
    free_base = free_base,
    price_bands = price_band_df,
    ex_game = ex_game,
    funnel = list(
      catalog_n = catalog_n, prefix_n = prefix_n,
      excluded_nodat = excluded_nodat, excluded_cs = excluded_cs,
      n_base = n_base, n_paid_b = n_paid_b, n_free_b = n_free_b,
      n_noprice_b = n_noprice_b, n_players_ok = n_players_ok,
      n_paid_reg = kr$n_paid_regression, n_m3f = kr$n_all_m3f,
      n_m3f_free = n_m3f_free
    ),
    eda = list(
      n_top1 = n_top1, top1_share = top1_share,
      med_rev = med_rev, q25_rev = q25_rev, q75_rev = q75_rev, q90_rev = q90_rev, q99_rev = q99_rev, max_rev = max_rev, zero_rev = zero_rev,
      med_price = med_price, q25_price = q25_price, q75_price = q75_price, q90_price = q90_price, max_price = max_price, pct_disc = pct_disc,
      lang_med = lang_med, age_med = age_med, pos_med = pos_med,
      genres_df = eda_genres_df, age_df = eda_age_df, lang_df = eda_lang_df
    ),
    h1 = list(
      rep_a_ind_m = rep_a_ind_m, rep_a_non_m = rep_a_non_m,
      rep_b_ind_m = rep_b_ind_m, rep_b_non_m = rep_b_non_m,
      f2p_ind_m = f2p_ind_m, f2p_non_m = f2p_non_m,
      rep_b_min = min(rep_b_all$v1_spearman), rep_b_max = max(rep_b_all$v1_spearman)
    ),
    reg = list(
      m1 = m1_r, m2 = m2_r, m3 = m3_r, m3_cl = m3_cl_r,
      m3f_p = m3f_p_r, m3f_f = m3f_f_r,
      pc = pc, pc_main = pc_main,
      h3_non = h3_non, h3_ind = h3_ind, h3_diff = h3_diff,
      h3_curve = h3_curve_df,
      r1 = r1_r, r3 = r3_r, r6 = r6_r, r9 = r9_r,
      n_mand_pass = n_mand_pass, n_mand_total = nrow(rob_mand),
      clusters = cs, spec_tests = sp, sp_p_hc3 = sp_p_hc3, sp_p_cl = sp_p_cl, sp_rst = sp_rst,
      cooks_gt_4n = cooks_gt_4n, cooks_gt_2pn = cooks_gt_2pn, max_gvif = max_gvif, top1_infl = top1_infl,
      est_37k = est_37k
    ),
    verdicts = list(H1 = h1_v, H2 = h2_v, H3 = h3_v),
    literature = lit_df,
    sources_df = sources_df,
    fmt_int = fmt_sp_int,
    fmt_pval = fmt_p_uk
  )
}

write_presentation_provenance <- function(metrics, out_dir = NULL) {
  out_dir <- out_dir %||% file.path(metrics$root, "outputs", "metadata")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  src_path <- file.path(out_dir, "presentation_sources.csv")
  readr::write_csv(metrics$sources_df, src_path, na = "")

  mf <- metrics$manifest
  kr <- metrics$key_results
  pm <- list(
    generated_utc = utc_iso(),
    snapshot_id = kr$snapshot_id,
    analysis_run_id = kr$analysis_run_id,
    analysis_manifest_sha256 = sha256_file(file.path(metrics$analysis$analysis_dir, "analysis_manifest.json")),
    snapshot_manifest_sha256 = mf$snapshot_manifest_sha256,
    protocol_version = kr$protocol_version,
    protocol_sha256 = kr$protocol_sha256,
    analysis_code_commit = mf$code_commit,
    presentation_commit = git_commit_or_unknown(metrics$root),
    git_dirty = git_is_dirty(metrics$root),
    sources_csv = "outputs/metadata/presentation_sources.csv",
    sources_sha256 = sha256_file(src_path),
    sources_rows = nrow(metrics$sources_df)
  )
  mf_path <- file.path(out_dir, "presentation_manifest.json")
  atomic_write_text(to_json(pm, pretty = TRUE), mf_path, keep_backup = FALSE)
  list(sources_path = src_path, manifest_path = mf_path, manifest = pm)
}

verify_presentation_provenance <- function(metrics, sources_path, manifest_path, html_path = NULL, notes_path = NULL) {
  if (!file.exists(sources_path) || !file.exists(manifest_path)) {
    stop("Відсутній presentation_sources.csv або presentation_manifest.json.", call. = FALSE)
  }
  src <- readr::read_csv(sources_path, show_col_types = FALSE)
  pm  <- jsonlite::fromJSON(manifest_path, simplifyVector = TRUE)
  if (!identical(as.character(pm$snapshot_id), as.character(metrics$key_results$snapshot_id)) ||
      !identical(as.character(pm$analysis_run_id), as.character(metrics$key_results$analysis_run_id))) {
    stop("presentation_manifest.json не відповідає активному analysis_run_id!", call. = FALSE)
  }
  if (!identical(as.character(pm$sources_sha256), sha256_file(sources_path))) {
    stop("Порушено контрольну суму presentation_sources.csv!", call. = FALSE)
  }
  if (nrow(src) < 40L || any(!nzchar(src$displayed_value))) {
    stop("presentation_sources.csv неповний або містить порожні displayed_value.", call. = FALSE)
  }
  if (!is.null(html_path) && file.exists(html_path)) {
    html_txt <- paste(readLines(html_path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    vis_only <- gsub("(?s)<aside class=\"notes\">.*?</aside>", "", html_txt, perl = TRUE)
    vis_only <- gsub("(?s)<script[^>]*>.*?</script>", "", vis_only, perl = TRUE)
    vis_only <- gsub("(?s)<style[^>]*>.*?</style>", "", vis_only, perl = TRUE)
    vis_text <- gsub("<[^>]+>", " ", vis_only)
    forbidden <- c(metrics$key_results$snapshot_id, metrics$key_results$analysis_run_id,
                   "outputs/metadata", "independent_verification", "presentation_sources.csv",
                   "posthoc_", "analysis_manifest.json")
    hits <- forbidden[vapply(forbidden, function(f) grepl(f, vis_text, fixed = TRUE), logical(1))]
    if (length(hits) > 0L) {
      stop("Виявлено заборонені технічні метадані на видимих слайдах (Etap D): ", paste(hits, collapse = ", "), call. = FALSE)
    }
  }
  if (!is.null(notes_path) && !file.exists(notes_path)) {
    stop("Відсутній presentation/defense_notes.md.", call. = FALSE)
  }
  TRUE
}
