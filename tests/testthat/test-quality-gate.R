# Регресійні та негативні тести PRE-DATA QUALITY GATE (§22).
# Усі дані синтетичні та працюють у тимчасових ізольованих каталогах.

proc <- webfakes::local_app_process(mock_steam_app(), start = TRUE, .local_envir = teardown_env())

make_reg_df <- function(n = 240L, seed = 77L) {
  with_local_seed(seed, {
    indie <- stats::rbinom(n, 1, 0.5) == 1
    mode_group <- sample(c("single", "multi", "both"), n, replace = TRUE)
    is_free <- stats::rbinom(n, 1, 0.2) == 1
    age_years <- stats::runif(n, 0.5, 10)
    price_usd <- ifelse(is_free, 0, round(stats::runif(n, 2.99, 49.99), 2))
    price_final_usd <- ifelse(is_free, 0, round(price_usd * 0.8, 2))
    total_reviews <- pmax(0L, as.integer(round(expm1(2 + 0.55 * log1p(price_usd) + 0.15 * age_years + stats::rnorm(n, 0, 0.7)))))
    data.frame(
      appid = seq_len(n), steam_appid = seq_len(n), name = paste("G", seq_len(n)), type = "game",
      in_analysis_base = TRUE, details_status = "ok", reviews_status = "ok", players_status = "ok",
      coming_soon = FALSE, boolean_types_valid = TRUE,
      price_status = ifelse(is_free, "free", "paid"), is_free = is_free,
      price_usd = price_usd, price_final_usd = price_final_usd, discount_percent = ifelse(is_free, NA_real_, 20),
      release_date = as.Date("2026-06-01") - as.integer(round(age_years * 365.25)),
      release_precision = rep("day", n), age_years = age_years,
      developer_main = paste0("Dev_", sample(1:40, n, replace = TRUE)),
      platform_windows = TRUE, platform_mac = TRUE, platform_linux = FALSE, n_platforms = 2L,
      mode_group = mode_group, supported_languages_n = sample(1:10, n, replace = TRUE),
      total_reviews = total_reviews, total_positive = total_reviews, total_negative = 0L,
      positive_share = ifelse(total_reviews > 0, 1, NA_real_), reviews_consistent = TRUE,
      current_players = sample(0:50, n, replace = TRUE),
      collected_details_utc = "2026-06-01T00:00:00Z",
      collected_reviews_utc = "2026-06-01T00:00:00Z",
      collected_players_utc = "2026-06-01T00:00:00Z",
      genre_indie = indie,
      genre_action = stats::rbinom(n, 1, 0.4) == 1,
      genre_adventure = stats::rbinom(n, 1, 0.3) == 1,
      genre_casual = rep(FALSE, n), genre_rpg = stats::rbinom(n, 1, 0.25) == 1,
      genre_simulation = rep(FALSE, n), genre_strategy = rep(FALSE, n),
      genre_sports = rep(FALSE, n), genre_racing = rep(FALSE, n),
      genre_mmo = rep(FALSE, n), genre_early_access = rep(FALSE, n),
      stringsAsFactors = FALSE
    )
  })
}

# --- 1. Статистика --------------------------------------------------------------------------------

test_that("H2 не підтверджується при відсутній, NA, Inf, негативній чи дубльованій перевірці", {
  g <- make_reg_df(320L, seed = 88L)
  core <- fit_core_models(g)
  rob <- run_robustness_suite(g, core)
  rep_a <- compute_replication_table4(g, "A_all", min_n = 10L)
  rep_s <- summarize_replication_verdict(rep_a)
  pl <- run_placebo_permutation(core$df, seed = 11L, n_iter = 30L)

  expect_equal(build_hypothesis_verdicts(rep_a, rep_s, core, rob, pl)$verdict[2], "Підтверджена")

  # Відсутня одна обов'язкова перевірка (R3) -> НЕ підтверджена
  rob_miss <- rob[rob$spec_id != "R3", , drop = FALSE]
  v_miss <- build_hypothesis_verdicts(rep_a, rep_s, core, rob_miss, pl)$verdict[2]
  expect_false(identical(v_miss, "Підтверджена"))
  expect_match(v_miss, "Недостатньо доказів")

  # Відсутні всі обов'язкові перевірки
  rob_none <- rob[!rob$spec_id %in% H2_MANDATORY_SPECS, , drop = FALSE]
  expect_match(build_hypothesis_verdicts(rep_a, rep_s, core, rob_none, pl)$verdict[2], "Недостатньо доказів")

  # Перевірка повернула NA / Inf -> НЕ підтверджена
  rob_na <- rob; rob_na$estimate[rob_na$spec_id == "R4a"] <- NA_real_
  expect_match(build_hypothesis_verdicts(rep_a, rep_s, core, rob_na, pl)$verdict[2], "Недостатньо доказів")
  rob_inf <- rob; rob_inf$ci_high[rob_inf$spec_id == "R4a"] <- Inf
  expect_match(build_hypothesis_verdicts(rep_a, rep_s, core, rob_inf, pl)$verdict[2], "Недостатньо доказів")

  # Коефіцієнт негативний -> Частково підтверджена
  rob_neg <- rob; rob_neg$estimate[rob_neg$spec_id == "R4a"] <- -0.1
  expect_equal(build_hypothesis_verdicts(rep_a, rep_s, core, rob_neg, pl)$verdict[2], "Частково підтверджена")

  # Коефіцієнт > 0, але ДІ охоплює 0 -> Частково підтверджена (правило all_ci_pos)
  rob_ci0 <- rob; rob_ci0$ci_low[rob_ci0$spec_id == "R4a"] <- -0.02
  expect_equal(build_hypothesis_verdicts(rep_a, rep_s, core, rob_ci0, pl)$verdict[2], "Частково підтверджена")

  # R6 не зійшлася -> НЕ підтверджена
  rob_r6 <- rob; rob_r6$exec_status[rob_r6$spec_id == "R6"] <- "FAILED"
  expect_match(build_hypothesis_verdicts(rep_a, rep_s, core, rob_r6, pl)$verdict[2], "Недостатньо доказів")

  # Дублікат spec_id -> явна помилка
  expect_error(build_hypothesis_verdicts(rep_a, rep_s, core, rbind(rob, rob[1, ]), pl), "продубльовані")
})

test_that("H1 блокує повне підтвердження при відсутній або виродженій групі, H3 при відсутній групі Indie", {
  g <- make_reg_df(260L, seed = 99L)
  rep_a <- compute_replication_table4(g, "A_all", min_n = 5L)
  # Відсутня одна група у таблиці
  s_drop <- summarize_replication_verdict(rep_a[-1, ])
  expect_equal(s_drop$overall_verdict, "Невизначене")
  expect_false(s_drop$completeness_ok)
  expect_error(summarize_replication_verdict(rbind(rep_a, rep_a[1, ])), "дубльовані")

  # H3 з однією групою Indie -> статус INSUFFICIENT_DATA, не падає
  g_indie_only <- g; g_indie_only$genre_indie <- TRUE
  core_i <- fit_core_models(g_indie_only)
  expect_equal(core_i$h3_status, "INSUFFICIENT_DATA")
  rob_i <- run_robustness_suite(g_indie_only, core_i)
  ver_i <- build_hypothesis_verdicts(rep_a, summarize_replication_verdict(rep_a), core_i, rob_i,
                                     run_placebo_permutation(core_i$df, seed = 1L, n_iter = 20L))
  expect_match(ver_i$verdict[ver_i$hypothesis == "H3"], "Не оцінено")
})

test_that("вироджена регресія, мультиколінеарність, нульові відгуки, малі групи, NB і контрасти", {
  g <- make_reg_df(200L, seed = 55L)
  # Мультиколінеарність (ідентичні предиктори в lm) -> identifiability detect
  df <- prepare_regression_sample(g, include_free = FALSE)
  df$dup_P <- df$P
  fit_col <- stats::lm(Y ~ P + dup_P + indie, data = df)
  chk <- check_model_identifiability(fit_col, df, focus_terms = "P")
  expect_false(chk$ok)
  expect_match(chk$reason, "неповний ранг")

  # Константна ціна або нульові відгуки
  g_const <- g; g_const$price_usd <- ifelse(g_const$is_free, 0, 9.99)
  expect_error(fit_core_models(g_const), "константою")
  g_zero <- g; g_zero$total_reviews <- 0L; g_zero$total_positive <- 0L
  expect_error(fit_core_models(g_zero), "константою")

  # NB без варіації / з 1 кластером -> INSUFFICIENT_DATA, ніколи не хибний Cluster SE
  reg_row <- planned_robustness_registry()
  r6_row <- reg_row[reg_row$spec_id == "R6", , drop = FALSE]
  df_1cl <- df; df_1cl$developer_cluster <- "SameDev"
  nb_1cl <- fit_nb_robustness(r6_row, df_1cl, build_m3_terms(df_1cl))
  expect_equal(nb_1cl$exec_status, "INSUFFICIENT_DATA")

  # Діагностика на виродженому fit повертає FAILED замість порожньої таблиці
  diag_bad <- run_m3_diagnostics(fit_col, df)
  expect_equal(diag_bad$status, "FAILED")
  expect_true(nrow(diag_bad$summary) >= 1L)
  expect_equal(diag_bad$gvif$status[1], "FAILED")

  # Парна підмножина R1 з NA у price_final_usd породжує M3_on_R1_sample
  g_sub <- g
  paid_idx <- which(g_sub$price_status == "paid")
  g_sub$price_final_usd[paid_idx[1:25]] <- NA_real_
  core_s <- fit_core_models(g_sub)
  rob_s <- run_robustness_suite(g_sub, core_s)
  expect_true("M3_on_R1_sample" %in% rob_s$spec_id)
  expect_equal(rob_s$n[rob_s$spec_id == "M3_on_R1_sample"], rob_s$n[rob_s$spec_id == "R1"])

  # Контраст ціни та позадіапазонна екстраполяція
  pc_in <- interpret_price_contrast(core_s$models$M3, core_s$vcovs$M3, 5, 15, data = core_s$df)
  pc_out <- interpret_price_contrast(core_s$models$M3, core_s$vcovs$M3, 5, 500, data = core_s$df)
  expect_true(pc_in$in_data_range)
  expect_false(pc_out$in_data_range)
  expect_equal(pc_in$delta_P, log1p(15) - log1p(5))
})

# --- 2. Дані та Валідація -------------------------------------------------------------------------

test_that("суворі логічні типи, невідповідність AppID, погані лічильники і пошкоджені мітки часу", {
  # Mock 900013 (invalid boolean strings) і 900014 (partial platforms)
  ctx <- virtual_context(test_config(proc$url()))
  r13 <- fetch_appdetails(ctx, 900013L)
  expect_false(r13$payload$boolean_types_valid)
  expect_true(is.na(r13$payload$is_free))

  g <- make_reg_df(10L, seed = 1L)
  g$steam_appid[1] <- 999999L
  g$total_positive[2] <- -1
  g$current_players[3] <- 2.5
  g$collected_reviews_utc[4] <- "2099-01-01T00:00:00Z"
  g$n_platforms[5] <- 1L; g$platform_linux[5] <- NA
  g$positive_share[6] <- 0; g$total_reviews[6] <- 0L; g$total_positive[6] <- 0L
  v <- validate_games(g, test_config(proc$url()), as.Date("2026-06-01"), now_time = as.POSIXct("2026-06-02 00:00:00", tz = "UTC"))
  bad_err <- v$check[!v$passed & v$severity == "error"]
  bad_wrn <- v$check[!v$passed & v$severity == "warning"]
  expect_true("appid_match_steam" %in% bad_wrn)
  expect_true(all(c("reviews_nonneg_integer", "current_players_nonneg_int",
                    "timestamps_reviews_valid", "platforms_range_consistent",
                    "positive_share_zero_reviews_na") %in% bad_err))
})

# --- 3. Конвеєр, Ізоляція, Протокол, Кирилиця та Пробіли ------------------------------------------

test_that("блокування технічного snapshot, ізоляція результатів, замок протоколу і шляхи з пробілами/кирилицею", {
  # Шлях із кирилицею та пробілами
  cyr_root <- file.path(tempdir(), paste0("тест пробіл ", Sys.getpid()))
  dir.create(file.path(cyr_root, "config"), recursive = TRUE)
  dir.create(file.path(cyr_root, "docs"), recursive = TRUE)
  on.exit(unlink(cyr_root, recursive = TRUE, force = TRUE), add = TRUE)

  file.copy(file.path(project_root(), "config", "collection.yml"), file.path(cyr_root, "config", "collection.yml"))
  file.copy(file.path(project_root(), "docs", "REPLICATION_PROTOCOL.md"), file.path(cyr_root, "docs", "REPLICATION_PROTOCOL.md"))
  file.copy(file.path(project_root(), "config", "protocol_lock.json"), file.path(cyr_root, "config", "protocol_lock.json"))

  expect_true(verify_protocol_lock(cyr_root)$ok)
  # Модифікація протоколу без оновлення замка -> lock_ok FALSE
  writeLines(c(readLines(file.path(cyr_root, "docs", "REPLICATION_PROTOCOL.md"), warn = FALSE), "tampered"),
             file.path(cyr_root, "docs", "REPLICATION_PROTOCOL.md"))
  expect_false(verify_protocol_lock(cyr_root)$ok)

  # Тест технічного snapshot у Research Mode vs Test Mode
  cfg <- test_config(proc$url()); cfg$sampling$target_valid_games <- 50L; cfg$sampling$pilot_size <- 10L
  paths <- collection_paths(cyr_root, "t"); ensure_dir(paths$dir)
  cat_apps <- data.frame(appid = 101:110, name = paste("G", 101:110), last_modified = 1, price_change_number = 1)
  utils::write.csv(cat_apps, paths$catalog, row.names = FALSE)
  ord <- make_sample_order(cat_apps, cfg$seed); utils::write.csv(ord, paths$order, row.names = FALSE)
  write_meta(paths$meta, list(collection_id = "t", seed = cfg$seed, catalog_size = nrow(cat_apps),
                              catalog_sha256 = catalog_fingerprint(cat_apps), order_sha256 = sha256_file(paths$order),
                              semantic_config = semantic_config(cfg), semantic_config_sha256 = semantic_config_sha256(cfg), runs = list()))
  collect_games(virtual_context(cfg), cfg, paths, ord, "pilot", "r1", with_players = FALSE)
  s_tech <- create_snapshot(cyr_root, "t", cfg, allow_incomplete = TRUE, require_players = FALSE)
  expect_equal(s_tech$manifest$snapshot_kind, "incomplete_technical")
  expect_equal(s_tech$manifest$sources_policy$players_optional_status, "unavailable")

  expect_error(load_research_context(root = project_root(), snapshot_dir = s_tech$dir, mode = "research"), "заборонений")
  ctx_test <- load_research_context(root = project_root(), snapshot_dir = s_tech$dir, mode = "test")
  expect_true(ctx_test$is_test_mode)

  # Тест staging + ізоляція + перевірка повного контракту bundle та невідповідності snapshot_id
  st_dir <- file.path(cyr_root, "st")
  fin_dir <- file.path(cyr_root, "fin")
  ensure_dir(file.path(st_dir, "tables")); ensure_dir(file.path(st_dir, "metadata"))
  expect_error(publish_analysis_staging(st_dir, fin_dir, list(snapshot_id = "A", analysis_run_id = "1"),
                                        required_rel_paths = "tables/missing.csv", root = cyr_root, test_mode = TRUE),
               "бракує обов'язкових")
  for (rel in ANALYSIS_REQUIRED_TABLES) {
    p_rel <- file.path(st_dir, rel)
    ensure_dir(dirname(p_rel))
    if (grepl("\\.json$", rel)) {
      writeLines(to_json(list(analysis_run_id = "R1", snapshot_id = s_tech$manifest$snapshot_id), pretty = TRUE), p_rel)
    } else {
      writeLines("a,b\n1,2", p_rel)
    }
  }
  meta_b <- list(
    analysis_run_id = "R1",
    mode = "test",
    is_test_mode = TRUE,
    snapshot_id = s_tech$manifest$snapshot_id,
    snapshot_dir = s_tech$dir,
    snapshot_manifest_sha256 = sha256_file(file.path(s_tech$dir, "manifest.json")),
    schema_version = cfg$schema_version,
    protocol_version = "1.0.1",
    protocol_sha256 = "test_sha",
    code_commit = "test_commit",
    lifecycle_state = "STATS_COMPLETED",
    stage_status = list(snapshot_verified = "PASSED", stats = "PASSED", notebooks = "PENDING", report = "PENDING")
  )
  publish_analysis_staging(st_dir, fin_dir, meta_b,
                           required_rel_paths = ANALYSIS_REQUIRED_TABLES, root = cyr_root, test_mode = TRUE)
  expect_false(file.exists(file.path(cyr_root, "outputs", "published_research.json")))
  expect_true(verify_analysis_bundle(fin_dir, root = cyr_root, expected_snapshot_id = s_tech$manifest$snapshot_id,
                                     expected_mode = "test", verify_snapshot_chain = TRUE)$ok)
  expect_false(verify_analysis_bundle(fin_dir, root = cyr_root, expected_snapshot_id = "SNAP_OTHER",
                                      expected_mode = "test", verify_snapshot_chain = TRUE)$ok)

  # Пошкодження опублікованого файлу
  writeLines("tampered", file.path(fin_dir, "tables", "regression_models.csv"))
  expect_false(verify_analysis_bundle(fin_dir, root = cyr_root, expected_snapshot_id = s_tech$manifest$snapshot_id)$ok)
})

# --- 4. Збір даних: блокування процесів, rolling 24h, пошкоджений http_state, retry_exhausted -----

test_that("lockfile, rolling 24h на межі вікна, захист від пошкодженого http_state і retry_exhausted", {
  # Lockfile з поточним живим PID чи мертвим PID
  lp <- tempfile(fileext = ".lock")
  writeLines('{"pid":9999999,"stage":"main"}', lp)
  res_lk <- acquire_collection_lock(lp, "main", "t")
  expect_true(file.exists(res_lk))
  release_collection_lock(res_lk)
  expect_false(file.exists(res_lk))

  # Пошкоджений http_state.json НЕ скидає бюджет тихо
  hs <- tempfile(fileext = ".json")
  writeLines("{corrupt_json", hs)
  expect_error(new_http_context(test_config(proc$url()), state_path = hs), "пошкоджено")
  expect_true(length(list.files(dirname(hs), pattern = "\\.corrupt\\.")) >= 1L)

  # Rolling 24h на межі вікна
  cfg <- test_config(proc$url()); cfg$budgets$max_requests_per_day <- 4L
  t0 <- 1780272000
  hs2 <- tempfile(fileext = ".json")
  ctx <- new_http_context(cfg, clock = function() t0, sleep = function(s) { t0 <<- t0 + s },
                          now_time = function() as.POSIXct(t0, origin = "1970-01-01", tz = "UTC"), state_path = hs2)
  record_daily_request(ctx, t0); record_daily_request(ctx, t0)
  t0 <- t0 + 80000
  record_daily_request(ctx, t0); record_daily_request(ctx, t0)
  save_http_state(ctx)
  # У вікні 86400с сумарно 4 запити -> бюджет вичерпано
  expect_equal(check_budgets(ctx), "daily_budget")
  # Зсув ще на 7000с (87000с від перших 2 запитів): перші 2 випадають, лишається 2
  t0 <- t0 + 7000
  expect_null(check_budgets(ctx))
  expect_equal(ctx$daily_requests_made, 2L)

  # retry_exhausted окремо від permanent not_found
  ld <- tempfile(fileext = ".jsonl")
  ledger_append(ld, list(appid = 1L, source = "appdetails", status = "server_error", http_status = 500L, attempts = 1L, collected_at_utc = "2026-06-01T00:00:00Z", reason = "500", payload = NULL), "r1")
  ledger_append(ld, list(appid = 1L, source = "appdetails", status = "server_error", http_status = 500L, attempts = 1L, collected_at_utc = "2026-06-01T00:01:00Z", reason = "500", payload = NULL), "r2")
  ledger_append(ld, list(appid = 1L, source = "appdetails", status = "server_error", http_status = 500L, attempts = 1L, collected_at_utc = "2026-06-01T00:02:00Z", reason = "500", payload = NULL), "r3")
  ledger_append(ld, list(appid = 2L, source = "appdetails", status = "not_found", http_status = 404L, attempts = 1L, collected_at_utc = "2026-06-01T00:02:00Z", reason = "404", payload = NULL), "r3")
  ls_df <- ledger_state(ld, max_failed_attempts = 3L)
  expect_equal(ls_df$terminal_reason[ls_df$appid == 1L], "retry_exhausted")
  expect_equal(ls_df$terminal_reason[ls_df$appid == 2L], "permanent_not_found")
})

# --- 5. Dashboard Helpers -------------------------------------------------------------------------

test_that("Dashboard: не підмішує NA ціни та ізолює Research Context (без Live Mode)", {
  source(file.path(project_root(), "dashboard", "R", "helpers.R"), encoding = "UTF-8")
  g <- make_reg_df(10L, seed = 3L)
  g$release_year <- 2020L
  g$price_usd[1] <- NA_real_
  f_no_na <- dashboard_filter_games(g, price_range = c(0, 100), year_range = c(2000, 2026), include_na = FALSE)
  expect_false(1L %in% f_no_na$appid)
  f_with_na <- dashboard_filter_games(g, price_range = c(0, 100), year_range = c(2000, 2026), include_na = TRUE)
  expect_true(1L %in% f_with_na$appid)
  expect_false(dashboard_load_published_context(tempfile("missing_root_"))$ok)
  expect_false(exists("dashboard_load_matched_research", inherits = FALSE))
})
