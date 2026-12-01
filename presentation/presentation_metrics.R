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
  top10_share <- sum(utils::tail(rev_vals, min(10L, n_rv))) / sum(rev_vals)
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
  rep_a_all    <- an$replication[an$replication$sample_variant == "A_all", , drop = FALSE]
  rep_b_all    <- an$replication[an$replication$sample_variant == "B_paid", , drop = FALSE]

  n_rep_a <- sum(rep_a_all$n)
  n_rep_b <- sum(rep_b_all$n)
  n_genre_missing <- sum(is.na(base$genre_indie))
  genre_coverage <- 100 * (n_base - n_genre_missing) / n_base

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
  r1_r <- get_rob("R1"); r3_r <- get_rob("R3"); r4a_r <- get_rob("R4a"); r4b_r <- get_rob("R4b"); r4c_r <- get_rob("R4c")
  r5a_r <- get_rob("R5a"); r5b_r <- get_rob("R5b"); r5c_r <- get_rob("R5c"); r5e_r <- get_rob("R5e")
  m3_r5e_r <- if ("M3_on_R5e_sample" %in% an$robustness$spec_id) get_rob("M3_on_R5e_sample") else m3_r
  r6_r <- get_rob("R6"); r9_r <- get_rob("R9")
  r10_r <- get_rob("R10")
  mde_mult <- stats::qnorm(0.975) + stats::qnorm(0.80)
  mde_m3 <- mde_mult * m3_r$std_error
  mde_h3 <- mde_mult * h3_diff$std_error
  n_legacy_details <- if ("boolean_types_legacy_unverified" %in% names(games)) {
    sum(games$boolean_types_legacy_unverified %in% TRUE, na.rm = TRUE)
  } else {
    0L
  }
  if (n_legacy_details == 0L) n_legacy_details <- sum(games$details_status == "ok", na.rm = TRUE)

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

  # Література (S03 та B08) — із перевіреної таблиці literature_review.csv (за наявності в outputs/tables)
  lit_path <- file.path(root, "outputs", "tables", "literature_review.csv")
  lit_df <- if (file.exists(lit_path)) readr::read_csv(lit_path, show_col_types = FALSE) else data.frame()
  lit_compact <- if (nrow(lit_df) >= 9L) {
    data.frame(
      study = c(
        "Rizani et al. (2023) · Оригінал",
        "Anaya Rios & Ortigoza (2023)",
        "Liu (2026) · Forward [18]",
        "Yang & Xiao; Madanamootoo (2026) · Препринти",
        "Lin et al. (2018; 2019); De Luisa (2021)"
      ),
      finding = c(
        sprintf("Кореляція ціни й оцінок %.2f–%.2f (6 груп)", min(an$original_vs_us$original_r), max(an$original_vs_us$original_r)),
        "NB із контролем ціни; Table 4 не перевіряє",
        "Знижки важливіші за прайс; 1 000 placebo",
        "Мовні відмінності; концентрація часу гри",
        "Early Access, відгуки й ранній онлайн"
      ),
      role = c(
        "База наближеної реплікації H1",
        "Цитує оригінал; мотивує лічильну R6",
        "Цитує оригінал; мотивує R1 і плацебо",
        "Цитують оригінал; відгуки всіма мовами",
        "Контекст до 2023: контролі та обмеження"
      ),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(study = character(), finding = character(), role = character(), stringsAsFactors = FALSE)
  }

  # Реєстр усіх чисел (presentation_sources.csv — без жодних захардкоджених значень, AUD-12!)
  src_rows <- list()
  sid <- kr$snapshot_id
  rid <- kr$analysis_run_id
  add_src <- function(slide_id, metric, raw_val, disp_val, rounding_fmt, src_file, src_key,
                      n_val = NA_integer_, model_or_group = "", unit = "") {
    src_rows[[length(src_rows) + 1L]] <<- data.frame(
      slide_id = as.character(slide_id),
      metric = as.character(metric),
      raw_value = as.character(raw_val),
      displayed_value = as.character(disp_val),
      rounding_format = as.character(rounding_fmt),
      source_file = as.character(src_file),
      source_key = as.character(src_key),
      n = suppressWarnings(as.integer(n_val)),
      model_or_group = as.character(model_or_group),
      unit = as.character(unit),
      snapshot_id = sid,
      analysis_run_id = rid,
      stringsAsFactors = FALSE
    )
  }

  # S01
  add_src("S01", "top_1pct_reviews_share", round(top1_share, 6), sprintf("%.1f%%", 100 * top1_share), "%.1f%%", "snapshot:games.csv", "top_1pct_sum / total_reviews_sum", n_base, "analysis_base", "%")
  add_src("S01", "n_top1_games", n_top1, fmt_sp_int(n_top1), "int", "snapshot:games.csv", "n_top1_rank", n_base, "analysis_base", "games")
  add_src("S01", "n_analysis_base", n_base, fmt_sp_int(n_base), "int", "metadata/key_results.json", "n_analysis_base", n_base, "analysis_base", "games")
  # S02
  add_src("S02", "n_paid_base", n_paid_b, fmt_sp_int(n_paid_b), "int", "snapshot:games.csv", "price_status=='paid'", n_paid_b, "paid_base", "games")
  add_src("S02", "n_free_base", n_free_b, fmt_sp_int(n_free_b), "int", "snapshot:games.csv", "is_free==TRUE", n_free_b, "free_base", "games")
  # S03 (Огляд реплікації та літератури)
  add_src("S03", "rizani_min_r", min(an$original_vs_us$original_r), sprintf("%.2f", min(an$original_vs_us$original_r)), "%.2f", "tables/original_vs_us.csv", "min(original_r)", NA_integer_, "Rizani2023_Table4", "corr")
  add_src("S03", "rizani_max_r", max(an$original_vs_us$original_r), sprintf("%.2f", max(an$original_vs_us$original_r)), "%.2f", "tables/original_vs_us.csv", "max(original_r)", NA_integer_, "Rizani2023_Table4", "corr")
  add_src("S03", "n_literature_verified", nrow(lit_df), as.character(nrow(lit_df)), "int", "outputs/tables/literature_review.csv", "nrow(literature_review)", nrow(lit_df), "literature", "sources")
  # S04 (Воронка відбору + приклад характеристик)
  add_src("S04", "catalog_total_appid", catalog_n, fmt_sp_int(catalog_n), "int", "snapshot:manifest.json", "catalog_size", catalog_n, "selection_frame", "appid")
  add_src("S04", "prefix_ranks", prefix_n, fmt_sp_int(prefix_n), "int", "metadata/key_results.json", "n_snapshot_rows", prefix_n, "prefix", "appid")
  add_src("S04", "excluded_no_data", excluded_nodat, fmt_sp_int(excluded_nodat), "int", "tables/sample_funnel.csv", "details_no_data", excluded_nodat, "excluded", "appid")
  add_src("S04", "excluded_coming_soon", excluded_cs, fmt_sp_int(excluded_cs), "int", "tables/sample_funnel.csv", "coming_soon", excluded_cs, "excluded", "appid")
  add_src("S04", "n_paid_regression", kr$n_paid_regression, fmt_sp_int(kr$n_paid_regression), "int", "metadata/key_results.json", "n_paid_regression", kr$n_paid_regression, "M1_M3_paid", "games")
  # S05 (EDA: відгуки і базова ціна)
  add_src("S05", "median_reviews_base", med_rev, fmt_sp_int(med_rev), "int", "snapshot:games.csv", "median(total_reviews)", n_base, "analysis_base", "reviews")
  add_src("S05", "zero_reviews_count", zero_rev, fmt_sp_int(zero_rev), "int", "snapshot:games.csv", "sum(total_reviews==0)", n_base, "analysis_base", "games")
  add_src("S05", "q90_reviews_base", q90_rev, fmt_sp_int(q90_rev), "int", "snapshot:games.csv", "quantile(total_reviews, 0.90)", n_base, "analysis_base", "reviews")
  add_src("S05", "max_reviews_base", max_rev, fmt_sp_int(max_rev), "int", "snapshot:games.csv", "max(total_reviews)", n_base, "analysis_base", "reviews")
  add_src("S05", "median_price_paid_usd", round(med_price, 2), sprintf("$%.2f", med_price), "$%.2f", "snapshot:games.csv", "median(price_usd|paid)", n_paid_b, "paid_base", "USD")
  add_src("S05", "n_paid_no_price", n_noprice_b, fmt_sp_int(n_noprice_b), "int", "snapshot:games.csv", "paid_without_price", n_base, "analysis_base", "games")
  # S06 (Методологія та рівняння)
  add_src("S06", "n_paid_regression_m", kr$n_paid_regression, fmt_sp_int(kr$n_paid_regression), "int", "metadata/key_results.json", "n_paid_regression", kr$n_paid_regression, "M1_M3", "games")
  add_src("S06", "n_m3f", kr$n_all_m3f, fmt_sp_int(kr$n_all_m3f), "int", "tables/regression_models.csv", "M3F:n", kr$n_all_m3f, "M3F", "games")
  # S07 (Реплікація H1)
  add_src("S07", "h1_overall_verdict", kr$replication_A$overall_verdict, kr$replication_A$overall_verdict, "text", "tables/hypotheses_verdicts.csv", "H1:verdict", n_base, "H1_A_all", "verdict")
  add_src("S07", "h1_confirmed_a", kr$replication_A$n_confirmed, sprintf("%d / 6", kr$replication_A$n_confirmed), "int/6", "metadata/key_results.json", "replication_A:n_confirmed", n_base, "H1_A_all", "groups")
  add_src("S07", "a_indie_multi_spearman", round(rep_a_ind_m$v1_spearman, 6), sprintf("%.3f", rep_a_ind_m$v1_spearman), "%.3f", "tables/replication_table4.csv", "A_all:Indie:multi:v1_spearman", rep_a_ind_m$n, "A_all:Indie:multi", "spearman_rho")
  add_src("S07", "a_indie_multi_p_holm", rep_a_ind_m$v1_p_holm, fmt_p_uk(rep_a_ind_m$v1_p_holm), "p_val", "tables/replication_table4.csv", "A_all:Indie:multi:v1_p_holm", rep_a_ind_m$n, "A_all:Indie:multi", "p_value")
  add_src("S07", "a_non_indie_multi_n", rep_a_non_m$n, fmt_sp_int(rep_a_non_m$n), "int", "tables/replication_table4.csv", "A_all:Non-Indie:multi:n", rep_a_non_m$n, "A_all:Non-Indie:multi", "games")
  add_src("S07", "b_paid_min_spearman", round(min(rep_b_all$v1_spearman), 6), sprintf("%.3f", min(rep_b_all$v1_spearman)), "%.3f", "tables/replication_table4.csv", "B_paid:min(v1_spearman)", sum(rep_b_all$n), "B_paid", "spearman_rho")
  add_src("S07", "b_paid_max_spearman", round(max(rep_b_all$v1_spearman), 6), sprintf("%.3f", max(rep_b_all$v1_spearman)), "%.3f", "tables/replication_table4.csv", "B_paid:max(v1_spearman)", sum(rep_b_all$n), "B_paid", "spearman_rho")
  # S08 (Роль F2P)
  for (slide in c("S07", "B01")) {
    add_src(slide, "n_replication_a", n_rep_a, fmt_sp_int(n_rep_a), "int", "tables/replication_table4.csv", "A_all:sum(n)", n_rep_a, "A_all", "games")
    add_src(slide, "n_replication_b", n_rep_b, fmt_sp_int(n_rep_b), "int", "tables/replication_table4.csv", "B_paid:sum(n)", n_rep_b, "B_paid", "games")
  }
  add_src("S08", "f2p_share_indie_multi", round(f2p_ind_m$share_f2p, 4), sprintf("%.1f%%", 100 * f2p_ind_m$share_f2p), "%.1f%%", "tables/posthoc_f2p_breakdown.csv", "Indie:multi:share_f2p", f2p_ind_m$n_all, "Indie:multi", "%")
  add_src("S08", "f2p_med_indie_multi", f2p_ind_m$median_reviews_f2p, fmt_sp_int(f2p_ind_m$median_reviews_f2p), "int", "tables/posthoc_f2p_breakdown.csv", "Indie:multi:median_reviews_f2p", f2p_ind_m$n_f2p, "Indie:multi:F2P", "reviews")
  add_src("S08", "paid_med_indie_multi", f2p_ind_m$median_reviews_paid, fmt_sp_int(f2p_ind_m$median_reviews_paid), "int", "tables/posthoc_f2p_breakdown.csv", "Indie:multi:median_reviews_paid", f2p_ind_m$n_paid, "Indie:multi:paid", "reviews")
  add_src("S08", "f2p_share_non_indie_multi", round(f2p_non_m$share_f2p, 4), sprintf("%.1f%%", 100 * f2p_non_m$share_f2p), "%.1f%%", "tables/posthoc_f2p_breakdown.csv", "Non-Indie:multi:share_f2p", f2p_non_m$n_all, "Non-Indie:multi", "%")
  add_src("S08", "b_indie_multi_spearman", round(rep_b_ind_m$v1_spearman, 6), sprintf("%.3f", rep_b_ind_m$v1_spearman), "%.3f", "tables/replication_table4.csv", "B_paid:Indie:multi:v1_spearman", rep_b_ind_m$n, "B_paid:Indie:multi", "spearman_rho")
  add_src("S08", "b_indie_multi_n", rep_b_ind_m$n, fmt_sp_int(rep_b_ind_m$n), "int", "tables/replication_table4.csv", "B_paid:Indie:multi:n", rep_b_ind_m$n, "B_paid:Indie:multi", "games")
  add_src("S08", "b_non_indie_multi_n", rep_b_non_m$n, fmt_sp_int(rep_b_non_m$n), "int", "tables/replication_table4.csv", "B_paid:Non-Indie:multi:n", rep_b_non_m$n, "B_paid:Non-Indie:multi", "games")
  # S09 (Регресія M1-M3, H2)
  add_src("S09", "m1_p_est", round(m1_r$estimate, 6), sprintf("%.4f", m1_r$estimate), "%.4f", "tables/regression_models.csv", "M1:P:estimate", m1_r$n, "M1", "log1p_slope")
  add_src("S09", "m1_r2", round(m1_r$r2, 6), sprintf("%.1f%%", 100 * m1_r$r2), "%.1f%%", "tables/regression_models.csv", "M1:r2", m1_r$n, "M1", "%")
  add_src("S09", "m2_p_est", round(m2_r$estimate, 6), sprintf("%.4f", m2_r$estimate), "%.4f", "tables/regression_models.csv", "M2:P:estimate", m2_r$n, "M2", "log1p_slope")
  add_src("S09", "m2_r2", round(m2_r$r2, 6), sprintf("%.1f%%", 100 * m2_r$r2), "%.1f%%", "tables/regression_models.csv", "M2:r2", m2_r$n, "M2", "%")
  add_src("S09", "m3_p_est", round(m3_r$estimate, 6), sprintf("%.4f", m3_r$estimate), "%.4f", "tables/regression_models.csv", "M3:P:estimate", m3_r$n, "M3_HC3", "log1p_slope")
  add_src("S09", "m3_p_ci_low", round(m3_r$ci_low, 6), sprintf("%.4f", m3_r$ci_low), "%.4f", "tables/regression_models.csv", "M3:P:ci_low", m3_r$n, "M3_HC3", "log1p_slope")
  add_src("S09", "m3_p_ci_high", round(m3_r$ci_high, 6), sprintf("%.4f", m3_r$ci_high), "%.4f", "tables/regression_models.csv", "M3:P:ci_high", m3_r$n, "M3_HC3", "log1p_slope")
  add_src("S09", "m3_r2", round(m3_r$r2, 6), sprintf("%.2f%%", 100 * m3_r$r2), "%.2f%%", "tables/regression_models.csv", "M3:r2", m3_r$n, "M3_HC3", "%")
  # S10 (Цінові контрасти)
  for (i in seq_len(nrow(pc))) {
    add_src("S10", sprintf("ratio_1p_%.2f_to_%.2f", pc$price_a[i], pc$price_b[i]),
            round(pc$ratio_1p[i], 6), sprintf("%.3f×", pc$ratio_1p[i]), "%.3fx",
            "tables/price_contrasts.csv", sprintf("%.2f->%.2f:ratio_1p", pc$price_a[i], pc$price_b[i]), m3_r$n, "M3_HC3", "geom_ratio")
    add_src("S10", sprintf("ratio_ci_%.2f_to_%.2f", pc$price_a[i], pc$price_b[i]),
            sprintf("%.3f;%.3f", pc$ratio_ci_low[i], pc$ratio_ci_high[i]),
            sprintf("[%.2f; %.2f]", pc$ratio_ci_low[i], pc$ratio_ci_high[i]), "[%.2f; %.2f]",
            "tables/price_contrasts.csv", sprintf("%.2f->%.2f:ratio_ci", pc$price_a[i], pc$price_b[i]), m3_r$n, "M3_HC3", "geom_ratio")
  }
  # S11 (10 перевірок стійкості H2 + NB)
  n_mand_pass <- sum(rob_mand$exec_status == "SUCCESS" & rob_mand$ci_low > 0)
  add_src("S11", "h2_mandatory_passed", n_mand_pass, sprintf("%d / %d", n_mand_pass, nrow(rob_mand)), "int/10", "tables/robustness_checks.csv", "h2_mandatory:passed", m3_r$n, "H2_mandatory", "specs")
  add_src("S11", "r1_est", round(r1_r$estimate, 6), sprintf("%.4f", r1_r$estimate), "%.4f", "tables/robustness_checks.csv", "R1:estimate", r1_r$n, "R1", "log1p_slope")
  add_src("S11", "r3_est", round(r3_r$estimate, 6), sprintf("%.4f", r3_r$estimate), "%.4f", "tables/robustness_checks.csv", "R3:estimate", r3_r$n, "R3", "log1p_slope")
  add_src("S11", "r6_nb_est", round(r6_r$estimate, 6), sprintf("%.4f", r6_r$estimate), "%.4f", "tables/robustness_checks.csv", "R6:estimate", r6_r$n, "R6_NB", "nb_log_mean")
  add_src("S11", "r6_nb_ci", sprintf("%.4f;%.4f", r6_r$ci_low, r6_r$ci_high), sprintf("[%.2f; %.2f]", r6_r$ci_low, r6_r$ci_high), "[%.2f; %.2f]", "tables/robustness_checks.csv", "R6:ci", r6_r$n, "R6_NB", "nb_log_mean")
  add_src("S11", "r9_cl_se", round(r9_r$std_error, 6), sprintf("%.4f", r9_r$std_error), "%.4f", "tables/robustness_checks.csv", "R9:std_error", r9_r$n, "R9_CL", "se")
  # S12 (Окремий слайд плацебо)
  add_src("S12", "placebo_obs_beta", round(kr$placebo$observed_beta, 6), sprintf("%.4f", kr$placebo$observed_beta), "%.4f", "metadata/key_results.json", "placebo:observed_beta", m2_r$n, "M2_placebo", "log1p_slope")
  add_src("S12", "placebo_perm_mean", round(kr$placebo$perm_mean, 6), sprintf("%.4f", kr$placebo$perm_mean), "%.4f", "metadata/key_results.json", "placebo:perm_mean", kr$placebo$n_valid_iters, "M2_placebo", "log1p_slope")
  add_src("S12", "placebo_n_iter", kr$placebo$n_valid_iters, fmt_sp_int(kr$placebo$n_valid_iters), "int", "metadata/key_results.json", "placebo:n_valid_iters", kr$placebo$n_valid_iters, "M2_placebo", "iterations")
  add_src("S12", "placebo_p", round(kr$placebo$empirical_p, 6), sprintf("%.4f", kr$placebo$empirical_p), "%.4f", "metadata/key_results.json", "placebo:empirical_p", kr$placebo$n_valid_iters, "M2_placebo", "p_value")
  # S13 (H3 взаємодія)
  add_src("S13", "h3_non_indie_slope", round(h3_non$estimate, 6), sprintf("%.4f", h3_non$estimate), "%.4f", "tables/heterogeneity_h3.csv", "Non-Indie slope:estimate", h3_non$n, "H3:Non-Indie", "log1p_slope")
  add_src("S13", "h3_indie_slope", round(h3_ind$estimate, 6), sprintf("%.4f", h3_ind$estimate), "%.4f", "tables/heterogeneity_h3.csv", "Indie slope:estimate", h3_ind$n, "H3:Indie", "log1p_slope")
  add_src("S13", "h3_contrast", round(h3_diff$estimate, 6), sprintf("%.4f", h3_diff$estimate), "%.4f", "tables/heterogeneity_h3.csv", "Contrast (Indie - Non-Indie):estimate", h3_diff$n, "H3:Contrast", "log1p_diff")
  add_src("S13", "h3_contrast_ci_low", round(h3_diff$ci_low, 6), sprintf("%.4f", h3_diff$ci_low), "%.4f", "tables/heterogeneity_h3.csv", "Contrast:ci_low", h3_diff$n, "H3:Contrast", "log1p_diff")
  add_src("S13", "h3_contrast_ci_high", round(h3_diff$ci_high, 6), sprintf("%.4f", h3_diff$ci_high), "%.4f", "tables/heterogeneity_h3.csv", "Contrast:ci_high", h3_diff$n, "H3:Contrast", "log1p_diff")
  # S14 (Висновки та обмеження)
  h1_v <- kr$verdicts$verdict[kr$verdicts$hypothesis == "H1"][1]
  h2_v <- kr$verdicts$verdict[kr$verdicts$hypothesis == "H2"][1]
  h3_v <- kr$verdicts$verdict[kr$verdicts$hypothesis == "H3"][1]
  add_src("S14", "h1_verdict", h1_v, h1_v, "text", "tables/hypotheses_verdicts.csv", "H1:verdict", n_base, "H1", "verdict")
  add_src("S14", "h2_verdict", h2_v, h2_v, "text", "tables/hypotheses_verdicts.csv", "H2:verdict", m3_r$n, "H2", "verdict")
  add_src("S14", "h3_verdict", h3_v, h3_v, "text", "tables/hypotheses_verdicts.csv", "H3:verdict", h3_diff$n, "H3", "verdict")
  add_src("S14", "min_subgroup_protocol", 200L, "200", "int", "protocol:v1.0.2", "replication_min_n", 200L, "H1_protocol", "games")
  add_src("S14", "planning_37k_heuristic", est_37k, fmt_sp_int(est_37k), "round(-3)", "computed:b_non_indie_multi_freq", "round(200/(n_b_non_m/n_base),-3)", n_base, "planning", "games")
  # B01-B08
  add_src("B01", "b01_n_groups", 12L, "6×2", "int", "tables/replication_table4.csv", "A_all+B_paid:6_groups", n_base, "H1", "groups")
  add_src("B02", "b02_f2p_non_indie_med", f2p_non_m$median_reviews_f2p, fmt_sp_int(f2p_non_m$median_reviews_f2p), "int", "tables/posthoc_f2p_breakdown.csv", "Non-Indie:multi:median_reviews_f2p", f2p_non_m$n_f2p, "Non-Indie:multi:F2P", "reviews")
  add_src("B03", "m3f_n", kr$n_all_m3f, fmt_sp_int(kr$n_all_m3f), "int", "tables/regression_models.csv", "M3F:n", kr$n_all_m3f, "M3F", "games")
  add_src("B03", "m3f_p_est", round(m3f_p_r$estimate, 6), sprintf("%.4f", m3f_p_r$estimate), "%.4f", "tables/regression_models.csv", "M3F:P:estimate", m3f_p_r$n, "M3F", "log1p_slope")
  add_src("B03", "m3f_is_free_est", round(m3f_f_r$estimate, 6), sprintf("%.4f", m3f_f_r$estimate), "%.4f", "tables/regression_models.csv", "M3F:is_free_num:estimate", m3f_f_r$n, "M3F", "log1p_shift")
  b04_sizes <- an$robustness[an$robustness$exec_status == "SUCCESS" & an$robustness$scale_comparable_ols %in% TRUE & an$robustness$n != m3_r$n, ]
  for (i in seq_len(nrow(b04_sizes))) {
    spec <- b04_sizes$spec_id[i]
    n <- b04_sizes$n[i]
    add_src("B04", paste0("n_", spec), n, fmt_sp_int(n), "int", "tables/robustness_checks.csv", paste0(spec, ":n"), n, spec, "games")
  }
  add_src("B04", "r5e_est", round(r5e_r$estimate, 6), sprintf("%.4f", r5e_r$estimate), "%.4f", "tables/robustness_checks.csv", "R5e:estimate", r5e_r$n, "R5e", "log1p_slope")
  add_src("B04", "m3_on_r5e_est", round(m3_r5e_r$estimate, 6), sprintf("%.4f", m3_r5e_r$estimate), "%.4f", "tables/robustness_checks.csv", "M3_on_R5e_sample:estimate", m3_r5e_r$n, "M3_on_R5e", "log1p_slope")
  add_src("B05", "max_gvif_scaled", round(max_gvif, 4), sprintf("%.3f", max_gvif), "%.3f", "tables/diagnostics_gvif.csv", "max(gvif_scaled)", m3_r$n, "M3", "gvif")
  add_src("B05", "cooks_gt_4n", cooks_gt_4n, fmt_sp_int(cooks_gt_4n), "int", "tables/diagnostics_summary.csv", "Cook's D > 4/n", m3_r$n, "M3", "games")
  add_src("B06", "hc3_price_spline_f", round(sp_p_hc3$f_stat[1], 4), sprintf("%.2f", sp_p_hc3$f_stat[1]), "%.2f", "tables/posthoc_spec_tests.csv", "Price nonlinearity HC3:f_stat", m3_r$n, "M3_spline", "F_stat")
  add_src("B06", "hc3_reset_f", round(sp_rst$f_stat[1], 4), sprintf("%.2f", sp_rst$f_stat[1]), "%.2f", "tables/posthoc_spec_tests.csv", "RESET HC3:f_stat", m3_r$n, "M3_RESET", "F_stat")
  add_src("B06", "max_cooks_d", round(top1_infl$cooks_d[1], 6), sprintf("%.5f", top1_infl$cooks_d[1]), "%.5f", "tables/posthoc_influential_games.csv", "row1:cooks_d", m3_r$n, "M3_Cook", "cooks_d")
  add_src("B06", "max_cooks_ratio_4n", round(top1_infl$ratio_to_4n[1], 2), sprintf("%.1f×", top1_infl$ratio_to_4n[1]), "%.1fx", "tables/posthoc_influential_games.csv", "row1:ratio_to_4n", m3_r$n, "M3_Cook", "ratio")
  add_src("B07", "n_genre_missing", n_genre_missing, fmt_sp_int(n_genre_missing), "int", "snapshot:games.csv", "sum(is.na(genre_indie))", n_base, "analysis_base", "games")
  add_src("B07", "genre_coverage", genre_coverage, sprintf("%.1f%%", genre_coverage), "%.1f%%", "snapshot:games.csv", "100 * mean(!is.na(genre_indie))", n_base, "analysis_base", "%")
  add_src("B07", "n_developer_clusters", cs$n_clusters, fmt_sp_int(cs$n_clusters), "int", "tables/posthoc_cluster_summary.csv", "n_clusters", m3_r$n, "M3_CL", "clusters")
  add_src("B07", "n_named_developers", cs$n_named_developers, fmt_sp_int(cs$n_named_developers), "int", "tables/posthoc_cluster_summary.csv", "n_named_developers", m3_r$n, "M3_CL", "developers")
  add_src("B07", "n_na_developer_apps", cs$n_na_developer_apps, fmt_sp_int(cs$n_na_developer_apps), "int", "tables/posthoc_cluster_summary.csv", "n_na_developer_apps", m3_r$n, "M3_CL", "games")
  add_src("B07", "mde_m3_80pct", round(mde_m3, 4), sprintf("±%.3f", mde_m3), "%.3f", "metadata/key_results.json", "mde_80pct(M3:std_error)", m3_r$n, "M3_HC3", "log1p_slope")
  add_src("B07", "n_players_ok", n_players_ok, fmt_sp_int(n_players_ok), "int", "snapshot:games.csv", "players_status=='ok'", n_base, "analysis_base", "games")
  add_src("B07", "n_legacy_details", n_legacy_details, fmt_sp_int(n_legacy_details), "int", "snapshot:games.csv", "boolean_types_legacy_unverified", prefix_n, "legacy", "records")
  add_src("B08", "n_lit_total", nrow(lit_df), as.character(nrow(lit_df)), "int", "outputs/tables/literature_review.csv", "nrow(literature_review)", nrow(lit_df), "literature", "sources")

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
      n_top1 = n_top1, top1_share = top1_share, top10_share = top10_share,
      med_rev = med_rev, q25_rev = q25_rev, q75_rev = q75_rev, q90_rev = q90_rev, q99_rev = q99_rev, max_rev = max_rev, zero_rev = zero_rev,
      med_price = med_price, q25_price = q25_price, q75_price = q75_price, q90_price = q90_price, max_price = max_price, pct_disc = pct_disc,
      lang_med = lang_med, age_med = age_med, pos_med = pos_med, n_legacy_details = n_legacy_details,
      n_genre_missing = n_genre_missing, genre_coverage = genre_coverage,
      genres_df = eda_genres_df, age_df = eda_age_df, lang_df = eda_lang_df
    ),
    h1 = list(
      n_a = n_rep_a, n_b = n_rep_b, n_confirmed = kr$replication_A$n_confirmed,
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
      r1 = r1_r, r3 = r3_r, r4a = r4a_r, r4b = r4b_r, r4c = r4c_r,
      r5a = r5a_r, r5b = r5b_r, r5c = r5c_r, r5e = r5e_r, m3_r5e = m3_r5e_r,
      r6 = r6_r, r9 = r9_r, r10 = r10_r,
      n_mand_pass = n_mand_pass, n_mand_total = nrow(rob_mand),
      clusters = cs, spec_tests = sp, sp_p_hc3 = sp_p_hc3, sp_p_cl = sp_p_cl, sp_rst = sp_rst,
      cooks_gt_4n = cooks_gt_4n, cooks_gt_2pn = cooks_gt_2pn, max_gvif = max_gvif, top1_infl = top1_infl,
      mde_m3 = mde_m3, mde_h3 = mde_h3, est_37k = est_37k
    ),
    verdicts = list(H1 = h1_v, H2 = h2_v, H3 = h3_v),
    literature = lit_df,
    literature_compact = lit_compact,
    sources_df = sources_df,
    fmt_int = fmt_sp_int,
    fmt_pval = fmt_p_uk
  )
}

write_presentation_provenance <- function(metrics, out_dir = NULL, source_git_state = NULL) {
  git_state <- source_git_state %||% capture_git_state(metrics$root)
  out_dir <- out_dir %||% file.path(metrics$root, "outputs", "metadata")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  src_path <- file.path(out_dir, "presentation_sources.csv")
  readr::write_csv(metrics$sources_df, src_path, na = "")

  mf <- metrics$manifest
  kr <- metrics$key_results
  src_commit <- as.character(git_state$commit %||% "unknown")
  pm <- list(
    generated_utc = utc_iso(),
    snapshot_id = kr$snapshot_id,
    analysis_run_id = kr$analysis_run_id,
    analysis_manifest_sha256 = sha256_file(file.path(metrics$analysis$analysis_dir, "analysis_manifest.json")),
    snapshot_manifest_sha256 = mf$snapshot_manifest_sha256,
    protocol_version = kr$protocol_version,
    protocol_sha256 = kr$protocol_sha256,
    analysis_code_commit = mf$code_commit,
    source_commit = src_commit,
    presentation_commit = src_commit,
    git_dirty = git_state$dirty,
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
  src <- readr::read_csv(
    sources_path,
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE
  )
  pm  <- jsonlite::fromJSON(manifest_path, simplifyVector = TRUE)
  if (!identical(as.character(pm$snapshot_id), as.character(metrics$key_results$snapshot_id)) ||
      !identical(as.character(pm$analysis_run_id), as.character(metrics$key_results$analysis_run_id))) {
    stop("presentation_manifest.json не відповідає активному analysis_run_id!", call. = FALSE)
  }
  if (!identical(as.character(pm$sources_sha256), sha256_file(sources_path))) {
    stop("Порушено контрольну суму presentation_sources.csv!", call. = FALSE)
  }
  req_cols <- c("slide_id", "metric", "raw_value", "displayed_value", "rounding_format",
                "source_file", "source_key", "n", "model_or_group", "unit", "snapshot_id", "analysis_run_id")
  miss_cols <- setdiff(req_cols, names(src))
  if (length(miss_cols) > 0L) {
    stop("presentation_sources.csv неповний — бракує колонок: ", paste(miss_cols, collapse = ", "), call. = FALSE)
  }
  req_slides <- c("S01", "S02", "S03", "S04", "S05", "S06", "S07", "S08", "S09", "S10", "S11", "S12", "S13", "S14",
                  "B01", "B02", "B03", "B04", "B05", "B06", "B07", "B08")
  miss_slides <- setdiff(req_slides, unique(as.character(src$slide_id)))
  if (length(miss_slides) > 0L) {
    stop("presentation_sources.csv не покриває всі слайди презентації: ", paste(miss_slides, collapse = ", "), call. = FALSE)
  }
  if (any(is.na(src$displayed_value) | !nzchar(src$displayed_value)) ||
      any(is.na(src$source_file) | !nzchar(src$source_file)) ||
      any(is.na(src$unit) | !nzchar(src$unit))) {
    stop("presentation_sources.csv містить порожні displayed_value, source_file або unit.", call. = FALSE)
  }

  # Повна звірка пар slide_id + metric та значень проти об'єкта metrics$sources_df (FIX-01)
  exp <- metrics$sources_df
  src_keys <- paste(as.character(src$slide_id), as.character(src$metric), sep = "::")
  exp_keys <- paste(as.character(exp$slide_id), as.character(exp$metric), sep = "::")
  if (anyDuplicated(src_keys) > 0L) {
    dups <- unique(src_keys[duplicated(src_keys)])
    stop("presentation_sources.csv містить дубльовані ключі slide_id+metric: ", paste(dups, collapse = ", "), call. = FALSE)
  }
  miss_keys <- setdiff(exp_keys, src_keys)
  if (length(miss_keys) > 0L) {
    stop("presentation_sources.csv неповний — відсутні очікувані метрики: ", paste(miss_keys, collapse = ", "), call. = FALSE)
  }
  extra_keys <- setdiff(src_keys, exp_keys)
  if (length(extra_keys) > 0L) {
    stop("presentation_sources.csv містить неочікувані метрики: ", paste(extra_keys, collapse = ", "), call. = FALSE)
  }
  if (!is.null(pm$sources_rows) && !identical(as.integer(pm$sources_rows), as.integer(nrow(src)))) {
    stop(sprintf("sources_rows у manifest (%s) не відповідає кількості рядків CSV (%d).",
                 as.character(pm$sources_rows), nrow(src)), call. = FALSE)
  }

  src_ord <- src[match(exp_keys, src_keys), , drop = FALSE]
  norm_chr <- function(v) {
    x <- as.character(v)
    x[is.na(x)] <- ""
    x
  }
  for (col in c("displayed_value", "rounding_format", "source_file", "source_key",
                "model_or_group", "unit", "snapshot_id", "analysis_run_id")) {
    a <- norm_chr(src_ord[[col]])
    b <- norm_chr(exp[[col]])
    bad <- which(a != b)
    if (length(bad) > 0L) {
      i1 <- bad[1L]
      stop(sprintf("Невідповідність provenance '%s' для %s: очікувалось '%s', фактично '%s'",
                   col, exp_keys[i1], b[i1], a[i1]), call. = FALSE)
    }
  }
  a_n <- suppressWarnings(as.integer(src_ord$n))
  b_n <- suppressWarnings(as.integer(exp$n))
  bad_n <- which((is.na(a_n) != is.na(b_n)) | (!is.na(a_n) & a_n != b_n))
  if (length(bad_n) > 0L) {
    i1 <- bad_n[1L]
    stop(sprintf("Невідповідність provenance 'n' для %s: очікувалось '%s', фактично '%s'",
                 exp_keys[i1], as.character(b_n[i1]), as.character(a_n[i1])), call. = FALSE)
  }
  a_raw <- norm_chr(src_ord$raw_value)
  b_raw <- norm_chr(exp$raw_value)
  for (i in seq_along(exp_keys)) {
    if (identical(a_raw[i], b_raw[i])) next
    an <- suppressWarnings(as.numeric(a_raw[i]))
    bn <- suppressWarnings(as.numeric(b_raw[i]))
    if (is.finite(an) && is.finite(bn) && abs(an - bn) <= 1e-6) next
    stop(sprintf("Невідповідність provenance 'raw_value' для %s: очікувалось '%s', фактично '%s'",
                 exp_keys[i], b_raw[i], a_raw[i]), call. = FALSE)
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
