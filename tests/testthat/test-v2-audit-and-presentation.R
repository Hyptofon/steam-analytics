# Юніт- та контрактні тести для виправлень аудиту (J1-J11) і provenance презентації V2.

resolve_test_root <- function() {
  cand <- c(".", "../..", "..")
  for (p in cand) {
    if (file.exists(file.path(p, "R", "load_all.R"))) {
      return(normalizePath(p, winslash = "/", mustWork = TRUE))
    }
  }
  stop("Не знайдено корінь проєкту для тестів.", call. = FALSE)
}

load_verify_env_clean <- function(root) {
  suppressPackageStartupMessages(suppressWarnings({
    library(sandwich)
    library(lmtest)
    library(zoo)
    library(MASS)
    library(splines)
  }))
  env_v <- new.env(parent = globalenv())
  sys.source(file.path(root, "scripts", "verify_empirical_results.R"), envir = env_v)
  env_v
}

make_v2_synth_games <- function(n = 420L, seed = 707L) {
  with_local_seed(seed, {
    indie <- stats::rbinom(n, 1, 0.55) == 1
    mode_group <- sample(c("single", "multi", "both"), n, replace = TRUE, prob = c(0.45, 0.25, 0.30))
    is_free <- stats::rbinom(n, 1, 0.20) == 1
    price_usd <- ifelse(is_free, 0, round(stats::runif(n, 1.99, 49.99), 2))
    price_final_usd <- ifelse(is_free, 0, round(price_usd * sample(c(1, 0.75), n, replace = TRUE), 2))
    age_years <- stats::runif(n, 0.3, 10.0)
    n_plat <- sample(1:3, n, replace = TRUE)
    act <- stats::rbinom(n, 1, 0.4) == 1
    adv <- stats::rbinom(n, 1, 0.3) == 1
    rpg <- stats::rbinom(n, 1, 0.25) == 1
    ea  <- stats::rbinom(n, 1, 0.12) == 1
    dev <- paste0("Dev_", sample(1:90, n, replace = TRUE))
    mu <- 2.1 + 0.75 * log1p(price_usd) + 0.18 * log1p(age_years) -
          0.30 * as.numeric(indie) - 0.25 * log1p(price_usd) * as.numeric(indie) +
          stats::rnorm(n, 0, 0.7)
    total_reviews <- pmax(0L, as.integer(round(expm1(pmax(0, mu)))))
    is_free[1] <- FALSE; price_usd[1] <- 24.99; price_final_usd[1] <- 24.99; total_reviews[1] <- 3500L
    data.frame(
      appid = seq_len(n) + 1000L,
      steam_appid = seq_len(n) + 1000L,
      name = paste("SynthGame", seq_len(n)),
      type = "game",
      in_analysis_base = TRUE,
      details_status = "ok",
      coming_soon = FALSE,
      players_status = "ok",
      price_status = ifelse(is_free, "free", "paid"),
      is_free = is_free,
      price_usd = price_usd,
      price_final_usd = price_final_usd,
      discount_percent = ifelse(!is_free & price_final_usd < price_usd, 25L, 0L),
      release_date_raw = format(as.Date("2026-06-01") - as.integer(round(age_years * 365.25)), "%b %d, %Y"),
      release_date = as.Date("2026-06-01") - as.integer(round(age_years * 365.25)),
      release_precision = rep("day", n),
      age_years = age_years,
      developer_main = dev,
      publisher_main = paste0("Pub_", sample(1:40, n, replace = TRUE)),
      platform_windows = rep(TRUE, n),
      platform_mac = n_plat >= 2L,
      platform_linux = n_plat >= 3L,
      n_platforms = n_plat,
      mode_group = mode_group,
      supported_languages_n = sample(1:12, n, replace = TRUE),
      total_reviews = total_reviews,
      positive_share = stats::runif(n, 0.55, 0.96),
      genres = ifelse(indie, "Action;Indie", "Action"),
      genre_indie = indie,
      genre_action = act,
      genre_adventure = adv,
      genre_casual = rep(FALSE, n),
      genre_rpg = rpg,
      genre_simulation = rep(FALSE, n),
      genre_strategy = rep(FALSE, n),
      genre_sports = rep(FALSE, n),
      genre_racing = rep(FALSE, n),
      genre_mmo = rep(FALSE, n),
      genre_free_to_play = is_free,
      genre_early_access = ea,
      stringsAsFactors = FALSE
    )
  })
}

make_v2_bundle <- function(root_dir, run_id = "20261128T000001Z_test01") {
  src_root <- resolve_test_root()
  snap_id <- "snapshot_test_v2"
  snap_rel <- paste0("data/snapshots/", snap_id)
  snap_dir <- file.path(root_dir, "data", "snapshots", snap_id)
  res_rel <- paste0("outputs/research/", snap_id, "/", run_id)
  adir <- file.path(root_dir, res_rel)
  dir.create(file.path(root_dir, "config"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(root_dir, "docs"), recursive = TRUE, showWarnings = FALSE)
  dir.create(snap_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(adir, "tables"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(adir, "metadata"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(adir, "notebooks"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(adir, "report"), recursive = TRUE, showWarnings = FALSE)

  cfg_tmp <- yaml::read_yaml(file.path(src_root, "config", "collection.yml"))
  cfg_tmp$sampling$target_valid_games <- 420L
  cfg_tmp$sampling$pilot_size <- 40L
  yaml::write_yaml(cfg_tmp, file.path(root_dir, "config", "collection.yml"))
  dir.create(file.path(root_dir, "outputs", "tables"), recursive = TRUE, showWarnings = FALSE)
  file.copy(file.path(src_root, "outputs", "tables", "literature_review.csv"),
            file.path(root_dir, "outputs", "tables", "literature_review.csv"), overwrite = TRUE)
  file.copy(file.path(src_root, "config", "protocol_lock.json"),
            file.path(root_dir, "config", "protocol_lock.json"), overwrite = TRUE)
  file.copy(file.path(src_root, "docs", "REPLICATION_PROTOCOL.md"),
            file.path(root_dir, "docs", "REPLICATION_PROTOCOL.md"), overwrite = TRUE)

  cfg <- load_config(file.path(root_dir, "config", "collection.yml"))
  proto <- protocol_metadata(root_dir)
  proto_ver <- as.character(proto$version)
  proto_sha <- as.character(proto$sha256)

  g <- make_v2_synth_games(420L, seed = 808L)
  dir.create(file.path(snap_dir, "raw"), recursive = TRUE, showWarnings = FALSE)
  games_csv <- file.path(snap_dir, "games.csv")
  readr::write_csv(g, games_csv, na = "")
  readr::write_csv(data.frame(col = "ok"), file.path(snap_dir, "missingness.csv"), na = "")
  readr::write_csv(data.frame(step = "base", n = nrow(g)), file.path(snap_dir, "sample_funnel.csv"), na = "")
  readr::write_csv(data.frame(appid = g$appid), file.path(snap_dir, "sample_order_prefix.csv"), na = "")
  readr::write_csv(data.frame(check = "ok", status = "PASS"), file.path(snap_dir, "validation_checks.csv"), na = "")
  readr::write_csv(data.frame(appid = g$appid), file.path(snap_dir, "raw", "catalog.csv"), na = "")
  readr::write_csv(data.frame(appid = g$appid), file.path(snap_dir, "raw", "sample_order.csv"), na = "")
  for (gz in c("details.jsonl.gz", "players.jsonl.gz", "reviews.jsonl.gz")) {
    con <- gzfile(file.path(snap_dir, "raw", gz), "wt")
    writeLines("{}", con)
    close(con)
  }
  writeLines(paste0("sealed=", utc_iso()), file.path(snap_dir, "SEALED.txt"))

  snap_rels <- c(
    "games.csv", "missingness.csv", "raw/catalog.csv", "raw/details.jsonl.gz",
    "raw/players.jsonl.gz", "raw/reviews.jsonl.gz", "raw/sample_order.csv",
    "sample_funnel.csv", "sample_order_prefix.csv", "validation_checks.csv"
  )
  snap_files_entries <- lapply(snap_rels, function(rel) {
    fp <- file.path(snap_dir, rel)
    list(path = rel, sha256 = sha256_file(fp), bytes = as.integer(file.info(fp)$size))
  })
  snap_mf <- list(
    snapshot_id = snap_id,
    created_utc = utc_iso(),
    schema_version = as.character(cfg$schema_version),
    ledger_schema_version = as.character(LEDGER_SCHEMA_VERSION),
    snapshot_kind = "complete",
    is_research_ready = TRUE,
    catalog_size = nrow(g),
    total_apps = nrow(g),
    analysis_base_n = sum(g$in_analysis_base),
    seed = as.integer(cfg$seed),
    semantic_config_sha256 = sha256_text(to_json(semantic_config(cfg), pretty = FALSE)),
    protocol_version = proto_ver,
    protocol_sha256 = proto_sha,
    catalog_sha256 = sha256_file(file.path(snap_dir, "raw", "catalog.csv")),
    sample_order_sha256 = sha256_file(file.path(snap_dir, "raw", "sample_order.csv")),
    sample = list(
      prefix_ranks = nrow(g),
      valid_details = nrow(g),
      valid_games = nrow(g),
      target_valid_games = as.integer(cfg$sampling$target_valid_games),
      target_reached = TRUE,
      stopped_incomplete = FALSE,
      n_rows = nrow(g),
      n_analysis_base = sum(g$in_analysis_base),
      n_documented_missing_reviews = 0L
    ),
    sources_policy = list(
      mandatory_sources = c("details", "reviews"),
      optional_sources = "players",
      players_required = FALSE,
      players_ok_in_base = sum(g$players_status == "ok"),
      players_optional_status = "complete"
    ),
    config = list(seed = as.integer(cfg$seed), sample_target = 10000L),
    files = snap_files_entries
  )
  atomic_write_text(to_json(snap_mf, pretty = TRUE), file.path(snap_dir, "manifest.json"), keep_backup = FALSE)
  snap_sha <- sha256_file(file.path(snap_dir, "manifest.json"))

  rep_a <- compute_replication_table4(g, "A_all", min_n = 200L)
  rep_b <- compute_replication_table4(g, "B_paid", min_n = 200L)
  rep_both <- rbind(rep_a, rep_b)
  orig_cmp <- data.frame(
    group = paste(rep_a$indie_label, "/", rep_a$mode_group),
    original_r = rep_a$orig_r,
    our_n = rep_a$n,
    our_spearman = rep_a$v1_spearman,
    our_ci_95 = "[0.0; 0.5]",
    our_pearson = rep_a$v2_pearson,
    magnitude_match = rep_a$magnitude_verdict,
    group_verdict = rep_a$group_verdict,
    equivalence_proven = rep_a$equivalence_proven,
    stringsAsFactors = FALSE
  )

  core  <- fit_core_models(g)
  diag  <- run_m3_diagnostics(core$models$M3, core$df)
  ph    <- run_posthoc_exploratory_diagnostics(core, diag)
  rob   <- run_robustness_suite(g, core)
  pl    <- run_placebo_permutation(core$df, seed = 20261126L, n_iter = 20L)
  ver   <- build_hypothesis_verdicts(rep_a, summarize_replication_verdict(rep_a), core, rob, pl)
  pl_df <- data.frame(iter = seq_along(pl$perm_betas), beta = pl$perm_betas, stringsAsFactors = FALSE)

  readr::write_csv(rep_both, file.path(adir, "tables", "replication_table4.csv"), na = "")
  readr::write_csv(orig_cmp, file.path(adir, "tables", "original_vs_us.csv"), na = "")
  readr::write_csv(data.frame(step = "base", n = nrow(g)), file.path(adir, "tables", "sample_funnel.csv"), na = "")
  readr::write_csv(data.frame(col = "ok"), file.path(adir, "tables", "missingness.csv"), na = "")
  readr::write_csv(core$table, file.path(adir, "tables", "regression_models.csv"), na = "")
  readr::write_csv(core$loss_table, file.path(adir, "tables", "regression_sample_loss.csv"), na = "")
  readr::write_csv(core$price_contrasts, file.path(adir, "tables", "price_contrasts.csv"), na = "")
  readr::write_csv(core$h3_contrast, file.path(adir, "tables", "heterogeneity_h3.csv"), na = "")
  readr::write_csv(diag$summary, file.path(adir, "tables", "diagnostics_summary.csv"), na = "")
  readr::write_csv(diag$gvif, file.path(adir, "tables", "diagnostics_gvif.csv"), na = "")
  readr::write_csv(diag$residuals, file.path(adir, "tables", "diagnostics_residuals.csv"), na = "")
  f2p_rows <- expand.grid(
    indie_label = c("Indie", "Non-Indie"),
    mode_group = c("single", "multi", "both"),
    stringsAsFactors = FALSE
  )
  f2p_df <- do.call(rbind, lapply(seq_len(nrow(f2p_rows)), function(i) {
    il <- f2p_rows$indie_label[i]; mg <- f2p_rows$mode_group[i]
    sub <- g[ifelse(g$genre_indie, "Indie", "Non-Indie") == il & g$mode_group == mg, , drop = FALSE]
    sf <- sub[sub$is_free, , drop = FALSE]; sp <- sub[!sub$is_free, , drop = FALSE]
    data.frame(
      indie_label = il, mode_group = mg, n_all = nrow(sub),
      n_f2p = nrow(sf), share_f2p = if (nrow(sub)) nrow(sf) / nrow(sub) else NA_real_,
      median_reviews_f2p = if (nrow(sf)) stats::median(sf$total_reviews) else NA_real_,
      q75_reviews_f2p = if (nrow(sf)) unname(stats::quantile(sf$total_reviews, 0.75)) else NA_real_,
      n_paid = nrow(sp), share_paid = if (nrow(sub)) nrow(sp) / nrow(sub) else NA_real_,
      median_reviews_paid = if (nrow(sp)) stats::median(sp$total_reviews) else NA_real_,
      q75_reviews_paid = if (nrow(sp)) unname(stats::quantile(sp$total_reviews, 0.75)) else NA_real_,
      stringsAsFactors = FALSE
    )
  }))

  readr::write_csv(ph$spec_tests, file.path(adir, "tables", "posthoc_spec_tests.csv"), na = "")
  readr::write_csv(ph$price_curve, file.path(adir, "tables", "posthoc_price_curve.csv"), na = "")
  readr::write_csv(ph$cluster_summary, file.path(adir, "tables", "posthoc_cluster_summary.csv"), na = "")
  readr::write_csv(ph$top_influential, file.path(adir, "tables", "posthoc_influential_games.csv"), na = "")
  readr::write_csv(f2p_df, file.path(adir, "tables", "posthoc_f2p_breakdown.csv"), na = "")
  readr::write_csv(rob, file.path(adir, "tables", "robustness_checks.csv"), na = "")
  readr::write_csv(pl_df, file.path(adir, "tables", "placebo_permutations.csv"), na = "")
  readr::write_csv(ver, file.path(adir, "tables", "hypotheses_verdicts.csv"), na = "")

  rv_sorted <- sort(g$total_reviews)
  n_rv <- length(rv_sorted)
  top1_rank_s <- sum(rv_sorted[seq(floor(n_rv * 0.99) + 1L, n_rv)]) / sum(rv_sorted)
  q99_val <- stats::quantile(g$total_reviews, 0.99, names = FALSE)
  top1_q99_s <- sum(g$total_reviews[g$total_reviews >= q99_val]) / sum(g$total_reviews)

  kr <- list(
    generated_utc = utc_iso(),
    analysis_run_id = run_id,
    is_test_mode = FALSE,
    snapshot_id = snap_id,
    snapshot_kind = "complete",
    reference_date = "2026-11-28",
    protocol_version = proto_ver,
    protocol_sha256 = proto_sha,
    n_snapshot_rows = nrow(g),
    n_analysis_base = sum(g$in_analysis_base),
    n_base = sum(g$in_analysis_base),
    n_paid_regression = stats::nobs(core$models$M3),
    n_all_m3f = stats::nobs(core$models$M3F),
    h3_status = core$h3_status,
    h3_reason = core$h3_reason,
    m3_price = as.list(core$table[core$table$model == "M3" & core$table$term == "P", ][1, ]),
    placebo = list(
      status = pl$status,
      method = pl$method,
      observed_beta = pl$observed_beta,
      n_iter = pl$n_iter,
      n_valid_iters = pl$n_valid_iters,
      n_strata = pl$n_strata,
      perm_mean = pl$perm_mean %||% mean(pl$perm_betas),
      perm_q025 = pl$perm_q025 %||% unname(stats::quantile(pl$perm_betas, 0.025)),
      perm_q975 = pl$perm_q975 %||% unname(stats::quantile(pl$perm_betas, 0.975)),
      empirical_p = pl$empirical_p
    ),
    price_contrasts = core$price_contrasts,
    replication_A = summarize_replication_verdict(rep_a),
    replication_B = summarize_replication_verdict(rep_b),
    verdicts = ver,
    descriptive_summary = list(
      n_catalog_apps = nrow(g),
      n_snapshot_rows = nrow(g),
      n_details_no_data = 0L,
      n_coming_soon = 0L,
      n_analysis_base = sum(g$in_analysis_base),
      n_paid_base = sum(g$price_status == "paid" & g$price_usd > 0),
      n_free_base = sum(g$is_free),
      n_paid_no_price = 0L,
      median_price_paid_usd = stats::median(g$price_usd[!g$is_free & g$price_usd > 0]),
      median_reviews_base = stats::median(g$total_reviews),
      zero_reviews_count = sum(g$total_reviews == 0L),
      max_reviews_base = max(g$total_reviews),
      top1_rank_share = top1_rank_s,
      top1_q99_share = top1_q99_s,
      n_players_ok = sum(g$players_status == "ok")
    ),
    posthoc_summary = ph$cluster_summary[1, , drop = FALSE]
  )
  atomic_write_text(to_json(kr, pretty = TRUE), file.path(adir, "metadata", "key_results.json"), keep_backup = FALSE)
  rpt_fp <- file.path(adir, "report", "Report.html")
  writeLines("<html><body>test report</body></html>", rpt_fp)
  atomic_write_text(to_json(list(
    file = "Report.html",
    rel_path = "report/Report.html",
    sha256 = sha256_file(rpt_fp),
    bytes = as.integer(file.info(rpt_fp)$size),
    rendered_utc = utc_iso()
  ), pretty = TRUE), file.path(adir, "report", "report_meta.json"), keep_backup = FALSE)
  nb_rels <- c(
    "notebooks/00_data_collection.ipynb", "notebooks/01_data_quality.ipynb",
    "notebooks/02_eda.ipynb", "notebooks/03_replication.ipynb",
    "notebooks/04_regression.ipynb", "notebooks/05_robustness.ipynb"
  )
  for (nb in nb_rels) {
    writeLines("{\"cells\": [], \"nbformat\": 4, \"nbformat_minor\": 5}", file.path(adir, nb))
  }

  req_rel <- c(
    ANALYSIS_REQUIRED_TABLES, ANALYSIS_POSTHOC_TABLES,
    "report/Report.html", "report/report_meta.json", nb_rels
  )
  files_entries <- lapply(req_rel, function(rel) {
    fp <- file.path(adir, rel)
    list(path = rel, sha256 = sha256_file(fp), bytes = as.integer(file.info(fp)$size))
  })
  mf <- list(
    analysis_run_id = run_id,
    mode = "research",
    is_test_mode = FALSE,
    lifecycle_state = "PUBLISHED",
    snapshot_id = snap_id,
    snapshot_dir = normalizePath(snap_dir, winslash = "/", mustWork = TRUE),
    snapshot_rel_dir = snap_rel,
    snapshot_manifest_sha256 = snap_sha,
    schema_version = as.character(cfg$schema_version),
    protocol_version = proto_ver,
    protocol_sha256 = proto_sha,
    seed = as.integer(cfg$seed),
    code_commit = "testcommit",
    git_dirty = FALSE,
    started_utc = utc_iso(),
    finished_utc = utc_iso(),
    notebooks_utc = utc_iso(),
    report_file = "report/Report.html",
    report_utc = utc_iso(),
    published_utc = utc_iso(),
    stage_status = list(snapshot_verified = "PASSED", stats = "PASSED", posthoc = "PASSED",
                        notebooks = "PASSED", report = "PASSED", published = "PASSED"),
    files = files_entries
  )
  atomic_write_text(to_json(mf, pretty = TRUE), file.path(adir, "analysis_manifest.json"), keep_backup = FALSE)
  ptr <- list(
    published_utc = utc_iso(),
    snapshot_id = snap_id,
    snapshot_manifest_sha256 = snap_sha,
    analysis_run_id = run_id,
    research_dir = res_rel,
    report_file = "report/Report.html",
    protocol_version = proto_ver,
    protocol_sha256 = proto_sha,
    schema_version = as.character(cfg$schema_version),
    lifecycle_state = "PUBLISHED",
    analysis_manifest_sha256 = sha256_file(file.path(adir, "analysis_manifest.json"))
  )
  atomic_write_text(to_json(ptr, pretty = TRUE), file.path(root_dir, "outputs", "published_research.json"), keep_backup = FALSE)
  list(root = root_dir, snapshot_dir = snap_dir, analysis_dir = adir, games = g, core = core, posthoc = ph)
}

test_that("незалежні eval_h1/h2/h3_independent точно відтворюють протокольні таблиці рішень (J3)", {
  root <- resolve_test_root()
  env_v <- load_verify_env_clean(root)

  mk_rep <- function(rhos, ns = rep(300L, 6L), ci_lows = rhos - 0.1, ps = rep(0.001, 6L)) {
    data.frame(
      indie_label = rep(c("Indie", "Non-Indie"), each = 3L),
      mode_group  = rep(c("single", "multi", "both"), times = 2L),
      n = ns,
      v1_spearman = rhos,
      v1_ci_low = ci_lows,
      v1_ci_high = rhos + 0.1,
      v1_p_holm = ps,
      v2_pearson = rhos,
      v2_ci_low = ci_lows,
      v3_pearson_log = rhos,
      v3_ci_low = ci_lows,
      v4_spearman_final = rhos,
      v4_ci_low = ci_lows,
      stringsAsFactors = FALSE
    )
  }
  expect_equal(env_v$eval_h1_independent(mk_rep(rep(0.3, 6L))), "Повне підтвердження")
  expect_equal(env_v$eval_h1_independent(mk_rep(c(0.3, 0.3, 0.3, 0.3, 0.1, 0.1), ci_lows = c(0.2, 0.2, 0.2, 0.2, -0.02, -0.02))),
               "Часткове підтвердження")
  expect_equal(env_v$eval_h1_independent(mk_rep(c(0.3, 0.3, 0.3, 0.3, 0.2, 0.2), ns = c(300L, 300L, 300L, 300L, 123L, 300L))),
               "Невизначене")
  expect_error(env_v$eval_h1_independent(rbind(mk_rep(rep(0.3, 6L)), mk_rep(rep(0.3, 6L))[1, ])))

  ok_m <- data.frame(model_status = "SUCCESS", estimate = 0.9, ci_low = 0.7, ci_high = 1.1, stringsAsFactors = FALSE)
  mand_ids <- c("R1", "R3", "R4a", "R4b", "R4c", "R5a", "R5b", "R5c", "R6", "R9")
  ok_rob <- data.frame(spec_id = mand_ids, exec_status = "SUCCESS", estimate = 0.8, ci_low = 0.6, ci_high = 1.0, stringsAsFactors = FALSE)
  expect_equal(env_v$eval_h2_independent(ok_m, ok_m, ok_rob), "Підтверджена")
  expect_equal(env_v$eval_h2_independent(ok_m, ok_m, ok_rob[ok_rob$spec_id != "R4b", ]),
               "Недостатньо доказів (неповний набір обов'язкових перевірок)")
  bad_rob <- ok_rob; bad_rob$exec_status[bad_rob$spec_id == "R4b"] <- "FAILED"
  expect_equal(env_v$eval_h2_independent(ok_m, ok_m, bad_rob),
               "Недостатньо доказів (технічний збій обов'язкових перевірок)")
  part_rob <- ok_rob; part_rob$ci_low[part_rob$spec_id == "R9"] <- -0.05
  expect_equal(env_v$eval_h2_independent(ok_m, ok_m, part_rob), "Частково підтверджена")
  expect_error(env_v$eval_h2_independent(ok_m, ok_m, rbind(ok_rob, ok_rob[1, ])))

  expect_equal(env_v$eval_h3_independent(-0.31, -0.45, -0.16, "SUCCESS"), "Підтверджена (неоднорідність виявлена)")
  expect_equal(env_v$eval_h3_independent(-0.05, -0.20, 0.10, "SUCCESS"), "Не підтверджена (ДІ контрасту охоплює 0)")
  expect_true(grepl("^Не оцінено", env_v$eval_h3_independent(NA_real_, NA_real_, NA_real_, "INSUFFICIENT_DATA", "малі групи")))
})

test_that("posthoc діагностика має явний реєстр перевірок і не мовчить при проблемах (J8, J9)", {
  g <- make_v2_synth_games(420L, seed = 505L)
  core <- fit_core_models(g)
  diag <- run_m3_diagnostics(core$models$M3, core$df)
  ph <- run_posthoc_exploratory_diagnostics(core, diag)

  expect_equal(nrow(ph$spec_tests), 5L)
  expect_setequal(ph$spec_tests$check_id, c("price_nl_hc3", "price_nl_cl", "age_nl_hc3", "reset_hc3", "reset_cl"))
  expect_true(all(ph$spec_tests$status %in% c("SUCCESS", "FAILED", "NOT_APPLICABLE")))

  # Якщо у ціни лише 2 унікальні значення (< 6), price_nl_* має явно фіксувати NOT_APPLICABLE
  g_few <- g
  g_few$price_usd <- ifelse(g_few$is_free, 0, ifelse(seq_len(nrow(g_few)) %% 2L == 0L, 9.99, 19.99))
  g_few$price_final_usd <- g_few$price_usd
  core_few <- fit_core_models(g_few)
  diag_few <- suppressWarnings(run_m3_diagnostics(core_few$models$M3, core_few$df))
  ph_few <- run_posthoc_exploratory_diagnostics(core_few, diag_few)
  expect_equal(nrow(ph_few$spec_tests), 5L)
  expect_true(all(ph_few$spec_tests$status[grepl("^price_nl_", ph_few$spec_tests$check_id)] == "NOT_APPLICABLE"))

  # J9: чисельна точність референсного прогнозу сплайна
  expect_gt(nrow(ph$price_curve), 10L)
  expect_true(all(is.finite(ph$price_curve$y_spline)))
})

test_that("verify_analysis_bundle та verify_posthoc_artifacts блокують відсутній або змінений post-hoc файл (J6)", {
  tmp <- tempfile("v2_posthoc_")
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  b <- make_v2_bundle(tmp)

  vb_ok <- verify_analysis_bundle(b$analysis_dir, root = b$root, require_notebooks = FALSE, require_posthoc = TRUE)
  expect_true(vb_ok$ok, info = vb_ok$reason %||% "")

  writeLines("corrupted", file.path(b$analysis_dir, "tables", "posthoc_spec_tests.csv"))
  vb_tamper <- verify_analysis_bundle(b$analysis_dir, root = b$root, require_notebooks = FALSE, require_posthoc = TRUE)
  expect_false(vb_tamper$ok)

  unlink(file.path(b$analysis_dir, "tables", "posthoc_f2p_breakdown.csv"))
  vb_missing <- verify_analysis_bundle(b$analysis_dir, root = b$root, require_notebooks = FALSE, require_posthoc = TRUE)
  expect_false(vb_missing$ok)
})

test_that("run_independent_verification виявляє підміну regression_models.csv та відсутню R4b (J1, J2)", {
  root <- resolve_test_root()
  env_v <- load_verify_env_clean(root)

  tmp <- tempfile("v2_indep_")
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  b <- make_v2_bundle(tmp)

  rm_path <- file.path(b$analysis_dir, "tables", "regression_models.csv")
  rm_df <- readr::read_csv(rm_path, show_col_types = FALSE)
  rm_df$estimate[rm_df$model == "M3" & rm_df$term == "P"] <- 9.9999
  readr::write_csv(rm_df, rm_path, na = "")

  res_bad <- env_v$run_independent_verification(root = b$root, analysis_dir = b$analysis_dir, write_csv = FALSE)
  expect_gt(res_bad$failed, 0L)

  rob_path <- file.path(b$analysis_dir, "tables", "robustness_checks.csv")
  rob_df <- readr::read_csv(rob_path, show_col_types = FALSE)
  readr::write_csv(rob_df[rob_df$spec_id != "R4b", , drop = FALSE], rob_path, na = "")
  res_miss <- env_v$run_independent_verification(root = b$root, analysis_dir = b$analysis_dir, write_csv = FALSE)
  expect_gt(res_miss$failed, 0L)
})

test_that("presentation_metrics і verify_presentation_provenance стійкі до порядку рядків і виявляють витік ID", {
  root <- resolve_test_root()
  source(file.path(root, "presentation", "presentation_metrics.R"), local = TRUE)

  tmp <- tempfile("v2_pres_")
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  b <- make_v2_bundle(tmp)

  m1 <- collect_presentation_metrics(root = b$root, analysis_dir = b$analysis_dir, source_mode = "published")
  prov <- write_presentation_provenance(m1, out_dir = file.path(b$root, "outputs", "metadata"))

  clean_html <- file.path(tmp, "clean.html")
  notes_md   <- file.path(tmp, "defense_notes.md")
  writeLines("<html><body><section><h2>Ціна і популярність</h2></section><aside class=\"notes\">\nposthoc_spec\n</aside></body></html>", clean_html)
  writeLines("# Нотатки", notes_md)
  expect_true(verify_presentation_provenance(m1, prov$sources_path, prov$manifest_path, clean_html, notes_md))

  src_df <- readr::read_csv(prov$sources_path, show_col_types = FALSE)
  req_cols <- c("slide_id", "metric", "raw_value", "displayed_value", "rounding_format",
                "source_file", "source_key", "n", "model_or_group", "unit", "snapshot_id", "analysis_run_id")
  expect_true(all(req_cols %in% names(src_df)))
  expect_true(all(c(sprintf("S%02d", 1:14), sprintf("B%02d", 1:8)) %in% unique(src_df$slide_id)))

  bad_src_df <- src_df[src_df$slide_id != "B08", , drop = FALSE]
  bad_src_path <- file.path(tmp, "bad_sources.csv")
  readr::write_csv(bad_src_df, bad_src_path, na = "")
  bad_mf <- jsonlite::fromJSON(prov$manifest_path, simplifyVector = TRUE)
  bad_mf$sources_sha256 <- sha256_file(bad_src_path)
  bad_mf_path <- file.path(tmp, "bad_manifest.json")
  atomic_write_text(to_json(bad_mf, pretty = TRUE), bad_mf_path, keep_backup = FALSE)
  expect_error(verify_presentation_provenance(m1, bad_src_path, bad_mf_path, clean_html, notes_md),
               "не покриває всі слайди")

  write_tampered <- function(df_mod, tag) {
    sp_t <- file.path(tmp, paste0("tamper_", tag, ".csv"))
    mp_t <- file.path(tmp, paste0("tamper_", tag, ".json"))
    readr::write_csv(df_mod, sp_t, na = "")
    mf_t <- jsonlite::fromJSON(prov$manifest_path, simplifyVector = TRUE)
    mf_t$sources_sha256 <- sha256_file(sp_t)
    mf_t$sources_rows <- nrow(df_mod)
    atomic_write_text(to_json(mf_t, pretty = TRUE), mp_t, keep_backup = FALSE)
    list(s = sp_t, m = mp_t)
  }

  # FIX-01 негативний тест 1: видалення однієї метрики зі слайда, який усе ще присутній у CSV (S01)
  t_drop_one <- write_tampered(src_df[!(src_df$slide_id == "S01" & src_df$metric == "n_top1_games"), , drop = FALSE], "drop1")
  expect_error(verify_presentation_provenance(m1, t_drop_one$s, t_drop_one$m, clean_html, notes_md),
               "відсутні очікувані метрики")

  # FIX-01 негативний тест 2: підміна числового значення з оновленням SHA-256
  df_num <- src_df
  idx_m3 <- which(df_num$slide_id == "S09" & df_num$metric == "m3_p_est")
  df_num$raw_value[idx_m3] <- as.character(round(as.numeric(df_num$raw_value[idx_m3]) + 0.1234, 6))
  t_num <- write_tampered(df_num, "num")
  expect_error(verify_presentation_provenance(m1, t_num$s, t_num$m, clean_html, notes_md),
               "raw_value")

  # FIX-01 негативний тест 3: дублювання ключа метрики
  df_dup <- rbind(src_df, src_df[1L, , drop = FALSE])
  t_dup <- write_tampered(df_dup, "dup")
  expect_error(verify_presentation_provenance(m1, t_dup$s, t_dup$m, clean_html, notes_md),
               "дубльовані ключі")

  # FIX-03: переданий source_git_state фіксується до запису вихідних файлів
  prov_git <- write_presentation_provenance(
    m1,
    out_dir = file.path(tmp, "git_state_out"),
    source_git_state = list(commit = "deadbeef01", dirty = FALSE)
  )
  expect_identical(prov_git$manifest$source_commit, "deadbeef01")
  expect_identical(prov_git$manifest$presentation_commit, "deadbeef01")
  expect_false(isTRUE(prov_git$manifest$git_dirty))

  dirty_html <- file.path(tmp, "dirty.html")
  writeLines(paste0("<html><body><section><p>", m1$key_results$snapshot_id, "</p></section></body></html>"), dirty_html)
  expect_error(verify_presentation_provenance(m1, prov$sources_path, prov$manifest_path, dirty_html, notes_md))

  dirty_posthoc <- file.path(tmp, "dirty_posthoc.html")
  writeLines("<html><body><section><p>posthoc_spec_tests.csv</p></section></body></html>", dirty_posthoc)
  expect_error(verify_presentation_provenance(m1, prov$sources_path, prov$manifest_path, dirty_posthoc, notes_md))

  h3_p <- file.path(b$analysis_dir, "tables", "heterogeneity_h3.csv")
  h3_df <- readr::read_csv(h3_p, show_col_types = FALSE)
  readr::write_csv(h3_df[rev(seq_len(nrow(h3_df))), , drop = FALSE], h3_p, na = "")
  mf <- jsonlite::fromJSON(file.path(b$analysis_dir, "analysis_manifest.json"), simplifyVector = TRUE)
  idx_h3 <- which(mf$files$path == "tables/heterogeneity_h3.csv")
  mf$files$sha256[idx_h3] <- sha256_file(h3_p)
  mf$files$bytes[idx_h3]  <- as.integer(file.info(h3_p)$size)
  atomic_write_text(to_json(mf, pretty = TRUE), file.path(b$analysis_dir, "analysis_manifest.json"), keep_backup = FALSE)
  ptr_p <- file.path(b$root, "outputs", "published_research.json")
  ptr <- jsonlite::fromJSON(ptr_p, simplifyVector = TRUE)
  ptr$analysis_manifest_sha256 <- sha256_file(file.path(b$analysis_dir, "analysis_manifest.json"))
  atomic_write_text(to_json(ptr, pretty = TRUE), ptr_p, keep_backup = FALSE)

  m2 <- collect_presentation_metrics(root = b$root, analysis_dir = b$analysis_dir, source_mode = "published")
  expect_equal(m2$reg$h3_non$estimate, m1$reg$h3_non$estimate)
  expect_equal(m2$reg$h3_ind$estimate, m1$reg$h3_ind$estimate)
  expect_equal(m2$reg$h3_diff$estimate, m1$reg$h3_diff$estimate)
})

test_that("презентація зберігає контракт 14 основних + 8 резервних слайдів і бар'єр переходу в JS", {
  root <- resolve_test_root()
  qmd <- readLines(file.path(root, "presentation", "presentation.qmd"), encoding = "UTF-8", warn = FALSE)
  js  <- paste(readLines(file.path(root, "presentation", "presentation.js"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  mot <- paste(readLines(file.path(root, "presentation", "motion.css"), encoding = "UTF-8", warn = FALSE), collapse = "\n")

  expect_equal(sum(grepl('data-slide-role="main"', qmd, fixed = TRUE)), 14L)
  expect_equal(sum(grepl('data-slide-role="backup"', qmd, fixed = TRUE)), 8L)
  expect_equal(sum(grepl('<h2>', qmd, fixed = TRUE)), 0L)
  expect_true(grepl('data-slide-role', js, fixed = TRUE))
  expect_true(grepl('main-end-locked', js, fixed = TRUE))
  expect_true(grepl('data-jump-id', js, fixed = TRUE))
  expect_false(grepl('\\.reveal \\.slides section[^{]*\\{[^}]*transform:\\s*none', mot))
})

test_that("validate_notebook_out_dir блокує запис у sealed/канонічні шляхи в --read-only-bundle і зберігає candidate (FIX-02)", {
  tmp <- tempfile("v2_nb_guard_")
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  b <- make_v2_bundle(tmp)
  cand_run <- file.path(b$root, "outputs", "research", "snapshot_test_v2", "20261128T000002Z_cand01")
  dir.create(cand_run, recursive = TRUE, showWarnings = FALSE)

  expect_error(validate_notebook_out_dir(file.path(b$root, "outputs", "research", "new_nonexistent"),
                                         root = b$root, analysis_dir = b$analysis_dir, read_only_bundle = TRUE),
               "outputs/research")
  expect_error(validate_notebook_out_dir(file.path(b$analysis_dir, "executed_notebooks"),
                                         root = b$root, analysis_dir = b$analysis_dir, read_only_bundle = TRUE),
               "outputs/research")
  expect_error(validate_notebook_out_dir(file.path(b$root, "outputs", "delivery", "..", "research", "sub"),
                                         root = b$root, analysis_dir = b$analysis_dir, read_only_bundle = TRUE),
               "\\.\\.")
  expect_error(validate_notebook_out_dir(file.path(b$root, "notebooks"),
                                         root = b$root, analysis_dir = b$analysis_dir, read_only_bundle = TRUE),
               "notebooks")
  expect_error(validate_notebook_out_dir(file.path(b$root, "data", "snapshots", "snapshot_test_v2", "sub"),
                                         root = b$root, analysis_dir = b$analysis_dir, read_only_bundle = TRUE),
               "data/")
  expect_error(validate_notebook_out_dir(file.path(b$analysis_dir, "executed_notebooks"),
                                         root = b$root, analysis_dir = b$analysis_dir, read_only_bundle = FALSE),
               "PUBLISHED")

  cand_out <- file.path(cand_run, "executed_notebooks")
  expect_silent(validate_notebook_out_dir(cand_out, root = b$root, analysis_dir = cand_run, read_only_bundle = FALSE))

  deliv_out <- file.path(b$root, "outputs", "delivery", "run_20261129")
  expect_silent(validate_notebook_out_dir(deliv_out, root = b$root, analysis_dir = b$analysis_dir, read_only_bundle = TRUE))

  if (.Platform$OS.type == "windows") {
    junc_alias <- file.path(b$root, "outputs", "research_alias_junc")
    on.exit(unlink(junc_alias, recursive = FALSE), add = TRUE)
    st <- system2("cmd", c("/c", "mklink", "/J",
                           shQuote(gsub("/", "\\\\", junc_alias)),
                           shQuote(gsub("/", "\\\\", file.path(b$root, "outputs", "research")))),
                  stdout = FALSE, stderr = FALSE)
    if (identical(st, 0L) && dir.exists(junc_alias)) {
      expect_error(validate_notebook_out_dir(file.path(junc_alias, "nonexistent_leaf"),
                                             root = b$root, analysis_dir = b$analysis_dir, read_only_bundle = TRUE),
                   "outputs/research")
      unlink(junc_alias, recursive = FALSE)
    }
  }
})
