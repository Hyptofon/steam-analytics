# Розширена матриця приймальних тестів (Етапи B–K):
# Provenance, Candidate vs Published Lifecycle, Crash Recovery, OS Locks (2 R-процеси),
# Conservative HTTP Budget, Legacy 11c261b Compatibility, H2 Decision Matrix, Full >4000 Diagnostics.

proc <- webfakes::local_app_process(mock_steam_app(), start = TRUE, .local_envir = teardown_env())

make_acceptance_project <- function(ids = 101:145, target = 15L, seed_val = 20261126L) {
  root <- tempfile("acc_proj_")
  dir.create(file.path(root, "config"), recursive = TRUE)
  dir.create(file.path(root, "docs"), recursive = TRUE)
  file.copy(file.path(project_root(), "config", "collection.yml"), file.path(root, "config", "collection.yml"))
  file.copy(file.path(project_root(), "docs", "REPLICATION_PROTOCOL.md"), file.path(root, "docs", "REPLICATION_PROTOCOL.md"))
  file.copy(file.path(project_root(), "config", "protocol_lock.json"), file.path(root, "config", "protocol_lock.json"))

  cfg <- test_config(proc$url())
  cfg$seed <- seed_val
  cfg$sampling$target_valid_games <- as.integer(target)
  cfg$sampling$pilot_size <- as.integer(length(ids))
  cfg$sampling$max_ranks <- as.integer(length(ids))
  for (s in names(cfg$rate_limits)) cfg$rate_limits[[s]]$min_interval_seconds <- 0.01
  # Записуємо модифікований YAML, щоб semantic_config_sha256 збігався
  yaml::write_yaml(cfg, file.path(root, "config", "collection.yml"))
  cfg <- load_config(file.path(root, "config", "collection.yml"))

  paths <- collection_paths(root, "main")
  ensure_dir(paths$dir)
  cat_apps <- data.frame(appid = as.integer(ids), name = paste("G", ids), last_modified = 1, price_change_number = 1)
  utils::write.csv(cat_apps, paths$catalog, row.names = FALSE)
  ord <- make_sample_order(cat_apps, cfg$seed)
  utils::write.csv(ord, paths$order, row.names = FALSE)
  write_meta(paths$meta, list(
    collection_id = "main", created_utc = "2026-06-01T00:00:00Z",
    schema_version = cfg$schema_version, seed = cfg$seed,
    catalog_size = nrow(cat_apps), catalog_sha256 = catalog_fingerprint(cat_apps),
    order_sha256 = sha256_file(paths$order),
    semantic_config = semantic_config(cfg), semantic_config_sha256 = semantic_config_sha256(cfg),
    runs = list()
  ))
  list(root = root, cfg = cfg, paths = paths, order = ord)
}

make_valid_bundle <- function(root, snap_dir, snap_mf, cfg, run_id, mode = "research",
                              notebooks_st = "PASSED", report_st = "PASSED") {
  out_base <- if (mode == "test") file.path(root, "outputs", "test") else file.path(root, "outputs", "research")
  st <- file.path(out_base, snap_mf$snapshot_id, paste0(".staging_", run_id))
  fin <- file.path(out_base, snap_mf$snapshot_id, run_id)
  ensure_dir(file.path(st, "tables")); ensure_dir(file.path(st, "metadata"))
  for (rel in ANALYSIS_REQUIRED_TABLES) {
    p <- file.path(st, rel)
    if (grepl("\\.json$", rel)) {
      writeLines(to_json(list(analysis_run_id = run_id, snapshot_id = snap_mf$snapshot_id), pretty = TRUE), p)
    } else {
      writeLines("col_a,col_b\n1,2", p)
    }
  }
  proto <- verify_protocol_lock(root)
  meta <- list(
    analysis_run_id = run_id,
    mode = mode,
    is_test_mode = identical(mode, "test"),
    snapshot_id = snap_mf$snapshot_id,
    snapshot_dir = snap_dir,
    snapshot_rel_dir = paste0("data/snapshots/", snap_mf$snapshot_id),
    snapshot_manifest_sha256 = sha256_file(file.path(snap_dir, "manifest.json")),
    schema_version = cfg$schema_version,
    protocol_version = proto$version,
    protocol_sha256 = proto$sha256,
    code_commit = "testcommit",
    lifecycle_state = "STATS_COMPLETED",
    stage_status = list(snapshot_verified = "PASSED", stats = "PASSED",
                        notebooks = "PENDING", report = "PENDING")
  )
  publish_analysis_staging(st, fin, meta, ANALYSIS_REQUIRED_TABLES, root = root,
                           publish_pointer = FALSE, test_mode = identical(mode, "test"))
  if (identical(notebooks_st, "PASSED")) {
    nb_src <- file.path(root, ".nb_stubs", run_id)
    ensure_dir(nb_src)
    nb_paths <- file.path(nb_src, EXPECTED_CANONICAL_NOTEBOOKS)
    for (np in nb_paths) writeLines('{"cells":[],"metadata":{},"nbformat":4,"nbformat_minor":5}', np)
    record_notebooks_completion(fin, nb_paths, status = "PASSED", root = root)
  }
  if (identical(report_st, "PASSED")) {
    rep_src <- file.path(root, paste0(".rep_stub_", run_id, ".html"))
    writeLines("<html><body><h1>Research Report</h1></body></html>", rep_src)
    record_report_completion(fin, report_path = rep_src, status = "PASSED", root = root)
    unlink(rep_src)
  }
  fin
}

test_that("B1-B3: повний ланцюг походження snapshot і заборона неявного вибору запуску", {
  p <- make_acceptance_project(ids = 101:145, target = 15L)
  on.exit(unlink(p$root, recursive = TRUE, force = TRUE), add = TRUE)

  res <- collect_games(virtual_context(p$cfg), p$cfg, p$paths, p$order, "main", "r1", with_players = FALSE)
  expect_equal(res$stop_reason, "target_reached")
  snap <- create_snapshot(p$root, "main", p$cfg, snapshot_id = "snap_ok")
  expect_true(snap$manifest$is_research_ready)

  # Helper для створення зіпсованого snapshot
  clone_snap_mf <- function(tag, mod_fn) {
    d <- file.path(p$root, "data", "snapshots", tag)
    ensure_dir(file.path(d, "raw"))
    for (f in list.files(snap$dir, recursive = TRUE)) {
      src <- file.path(snap$dir, f); dst <- file.path(d, f)
      ensure_dir(dirname(dst)); file.copy(src, dst, overwrite = TRUE)
    }
    for (f in list.files(d, recursive = TRUE, full.names = TRUE)) Sys.chmod(f, "0644")
    mf <- jsonlite::fromJSON(file.path(d, "manifest.json"), simplifyVector = FALSE)
    mf <- mod_fn(mf, d)
    writeLines(to_json(mf, pretty = TRUE), file.path(d, "manifest.json"), useBytes = TRUE)
    d
  }

  # 1. Невідповідний protocol_sha256 / protocol_version / відсутні метадані / фальшивий is_research_ready / target
  d_bad_sha <- clone_snap_mf("bad_sha", function(m, d) { m$protocol_sha256 <- "0000deadbeef"; m })
  expect_error(load_research_context(p$root, d_bad_sha, mode = "research"), "protocol_sha256")

  d_bad_ver <- clone_snap_mf("bad_ver", function(m, d) { m$protocol_version <- "9.9.9"; m })
  expect_error(load_research_context(p$root, d_bad_ver, mode = "research"), "protocol_version")

  d_miss_meta <- clone_snap_mf("miss_meta", function(m, d) { m$sources_policy <- NULL; m })
  expect_error(load_research_context(p$root, d_miss_meta, mode = "research"), "обов'язкові метадані")

  d_fake_ready <- clone_snap_mf("fake_ready", function(m, d) { m$sample$target_reached <- FALSE; m$is_research_ready <- TRUE; m })
  expect_error(load_research_context(p$root, d_fake_ready, mode = "research"), "target_reached=FALSE")

  d_low_n <- clone_snap_mf("low_n", function(m, d) { m$sample$target_valid_games <- 9999L; m })
  expect_error(load_research_context(p$root, d_low_n, mode = "research"), "target_valid_games")

  # 2. Path traversal та порожній/пошкоджений список файлів
  d_trav <- clone_snap_mf("bad_trav", function(m, d) {
    m$files[[1]]$path <- "../escape.txt"
    m
  })
  expect_false(all(verify_snapshot(d_trav)$ok))
  expect_true(any(verify_snapshot(d_trav)$detail == "unsafe_path_traversal"))

  d_empty_f <- clone_snap_mf("empty_files", function(m, d) { m$files <- list(); m })
  expect_false(all(verify_snapshot(d_empty_f)$ok))

  # 3. Заборона неявного вибору останнього запуску без published_research.json та помилка в nb_init
  run1 <- make_valid_bundle(p$root, snap$dir, snap$manifest, p$cfg, "run_001", mode = "research", notebooks_st = "PASSED")
  run2 <- make_valid_bundle(p$root, snap$dir, snap$manifest, p$cfg, "run_002", mode = "research", notebooks_st = "PASSED")
  # Без published_research.json published режим НЕ повинен підбирати run_002
  expect_null(resolve_analysis_dir(p$root, snapshot_id = "snap_ok", source_mode = "published"))
  expect_error(load_published_analysis(p$root, snapshot_id = "snap_ok", source_mode = "published"), "Не знайдено")

  # Змішування двох run або підміна snapshot_manifest_sha256
  expect_false(verify_analysis_bundle(run1, root = p$root, expected_run_id = "run_002")$ok)
  mf1 <- jsonlite::fromJSON(file.path(run1, "analysis_manifest.json"), simplifyVector = FALSE)
  mf1$snapshot_manifest_sha256 <- "wrong_hash"
  writeLines(to_json(mf1, pretty = TRUE), file.path(run1, "analysis_manifest.json"), useBytes = TRUE)
  expect_false(verify_analysis_bundle(run1, root = p$root)$ok)

  # nb_init() навіть з require_analysis=FALSE НЕ маскує пошкоджений bundle під NULL, якщо STEAM_ANALYSIS_DIR передано
  file.copy(file.path(project_root(), "R"), p$root, recursive = TRUE)
  dir.create(file.path(p$root, "notebooks"), showWarnings = FALSE)
  old_wd <- getwd(); on.exit(setwd(old_wd), add = TRUE)
  setwd(file.path(p$root, "notebooks"))
  source(file.path(p$root, "R", "notebook_helpers.R"), encoding = "UTF-8")
  Sys.setenv(STEAM_ANALYSIS_DIR = run1)
  on.exit(Sys.unsetenv("STEAM_ANALYSIS_DIR"), add = TRUE)
  expect_error(nb_init(mode = "research", snapshot_dir = snap$dir, require_analysis = FALSE), "snapshot_manifest_sha256")
})

test_that("C1-C3: життєвий цикл публікації, only-stats, crash recovery та конкурентна серіалізація", {
  p <- make_acceptance_project(ids = 101:145, target = 15L)
  on.exit(unlink(p$root, recursive = TRUE, force = TRUE), add = TRUE)
  collect_games(virtual_context(p$cfg), p$cfg, p$paths, p$order, "main", "r1", with_players = FALSE)
  snap <- create_snapshot(p$root, "main", p$cfg, snapshot_id = "snap_pub")

  # only-stats (notebooks=PENDING) блокується при публікації
  run_stats <- make_valid_bundle(p$root, snap$dir, snap$manifest, p$cfg, "run_stats_only", mode = "research",
                                 notebooks_st = "PENDING", report_st = "PENDING")
  expect_error(promote_published_research(p$root, run_stats, require_notebooks = TRUE, require_report = TRUE), "Notebook")
  expect_false(file.exists(file.path(p$root, "outputs", "published_research.json")))

  # B1: Заборона публікації без готового HTML-звіту, навіть якщо caller передає require_report=FALSE
  run_no_rep <- make_valid_bundle(p$root, snap$dir, snap$manifest, p$cfg, "run_no_report", mode = "research",
                                  notebooks_st = "PASSED", report_st = "PENDING")
  expect_error(promote_published_research(p$root, run_no_rep, require_notebooks = TRUE, require_report = FALSE), "HTML-звіту")
  expect_error(promote_published_research(p$root, run_no_rep, require_notebooks = TRUE, require_report = TRUE), "Quarto-звіту")
  expect_false(file.exists(file.path(p$root, "outputs", "published_research.json")))

  # B3: Зміна попередньої таблиці між етапами блокує record_report_completion та record_notebooks_completion (не перехешовує!)
  writeLines("tampered,col\n99,0", file.path(run_no_rep, "tables", "regression_models.csv"))
  rep_stub <- file.path(p$root, ".bad_rep.html"); writeLines("<html>tamper</html>", rep_stub)
  expect_error(record_report_completion(run_no_rep, report_path = rep_stub, status = "PASSED", root = p$root), "пошкоджено або змінено")
  unlink(rep_stub)

  writeLines("tampered,col\n99,0", file.path(run_stats, "tables", "regression_models.csv"))
  nb_stub <- file.path(p$root, ".nb_stubs", "t"); ensure_dir(nb_stub)
  nbs_t <- file.path(nb_stub, EXPECTED_CANONICAL_NOTEBOOKS)
  for (np in nbs_t) writeLines('{"cells":[]}', np)
  expect_error(record_notebooks_completion(run_stats, nbs_t, status = "PASSED", root = p$root), "пошкоджено або змінено")

  # B4: Технічний збій статистики (stats=FAILED) блокує публікацію
  run_bad_stat <- make_valid_bundle(p$root, snap$dir, snap$manifest, p$cfg, "run_bad_stat", mode = "research",
                                    notebooks_st = "PASSED", report_st = "PASSED")
  mf_bs <- jsonlite::fromJSON(file.path(run_bad_stat, "analysis_manifest.json"), simplifyVector = FALSE)
  mf_bs$stage_status$stats <- "FAILED"
  writeLines(to_json(mf_bs, pretty = TRUE), file.path(run_bad_stat, "analysis_manifest.json"), useBytes = TRUE)
  expect_error(promote_published_research(p$root, run_bad_stat), "FAILED|PASSED")

  # test_mode не можна опублікувати
  run_test <- make_valid_bundle(p$root, snap$dir, snap$manifest, p$cfg, "run_t", mode = "test",
                                notebooks_st = "PASSED", report_st = "PASSED")
  expect_error(promote_published_research(p$root, run_test), "Research Mode|режиму")

  # B2/B3: Коректний run (STATS -> NOTEBOOKS -> REPORT -> PUBLISHED) публікується і не може бути змінений після PUBLISHED
  run_ok <- make_valid_bundle(p$root, snap$dir, snap$manifest, p$cfg, "run_full_1", mode = "research",
                              notebooks_st = "PASSED", report_st = "PASSED")
  ptr1 <- promote_published_research(p$root, run_ok)
  expect_equal(ptr1$lifecycle_state, "PUBLISHED")
  expect_true(file.exists(file.path(run_ok, ptr1$report_file)))
  expect_error(record_report_completion(run_ok, report_path = file.path(run_ok, ptr1$report_file), status = "PASSED", root = p$root),
               "вже опублікований")
  expect_error(promote_published_research(p$root, run_ok), "вже опублікований")

  run_ok2 <- make_valid_bundle(p$root, snap$dir, snap$manifest, p$cfg, "run_full_2", mode = "research",
                               notebooks_st = "PASSED", report_st = "PASSED")
  ptr2 <- promote_published_research(p$root, run_ok2)
  expect_equal(ptr2$analysis_run_id, "run_full_2")
  expect_true(file.exists(file.path(p$root, "outputs", "published_research.json.bak")))

  # Crash recovery: видалення основного покажчика не руйнує валідну публікацію (відновлюється з .bak)
  ptr_p <- file.path(p$root, "outputs", "published_research.json")
  unlink(ptr_p)
  rec_ptr <- find_published_research(p$root)
  expect_false(is.null(rec_ptr))
  expect_equal(rec_ptr$analysis_run_id, "run_full_1")

  # Обидві невалідні -> чітка помилка
  writeLines("{corrupt", ptr_p)
  writeLines("{corrupt_bak", paste0(ptr_p, ".bak"))
  expect_error(find_published_research(p$root), "пошкоджено")
})

test_that("D1-D3: міжпроцесне блокування 2 паралельних R-процесів, rolling 24h, зсув годинника і опційний players", {
  # 1. Реальні 2 паралельні R-процеси для OS-атомарного lock
  lk_file <- tempfile("mp_lock_", fileext = ".lock")
  on.exit(unlink(c(lk_file, paste0(lk_file, ".dir")), recursive = TRUE, force = TRUE), add = TRUE)
  res_dir <- tempfile("mp_res_"); dir.create(res_dir)
  on.exit(unlink(res_dir, recursive = TRUE, force = TRUE), add = TRUE)

  w_script <- tempfile(fileext = ".R")
  on.exit(unlink(w_script), add = TRUE)
  utils_path <- normalizePath(file.path(project_root(), "R", "utils.R"), winslash = "/")
  col_path <- normalizePath(file.path(project_root(), "R", "collection.R"), winslash = "/")
  writeLines(c(
    sprintf('source("%s", encoding = "UTF-8")', utils_path),
    sprintf('source("%s", encoding = "UTF-8")', col_path),
    'args <- commandArgs(trailingOnly = TRUE)',
    'tag <- args[1]; lk <- args[2]; out_f <- args[3]; hold <- as.numeric(args[4])',
    'ok <- tryCatch({',
    '  h <- acquire_collection_lock(lk, "main", "mp")',
    '  Sys.sleep(hold)',
    '  release_collection_lock(h)',
    '  "WIN"',
    '}, error = function(e) paste0("BLOCKED:", conditionMessage(e)))',
    'writeLines(ok, out_f)'
  ), w_script)

  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  o1 <- file.path(res_dir, "p1.txt"); o2 <- file.path(res_dir, "p2.txt")
  system2(rscript, c(shQuote(w_script), "p1", shQuote(lk_file), shQuote(o1), "2.0"), wait = FALSE)
  system2(rscript, c(shQuote(w_script), "p2", shQuote(lk_file), shQuote(o2), "2.0"), wait = FALSE)
  for (i in 1:60) {
    if (file.exists(o1) && file.exists(o2)) break
    Sys.sleep(0.2)
  }
  expect_true(file.exists(o1) && file.exists(o2))
  s1 <- paste(readLines(o1, warn = FALSE), collapse = " ")
  s2 <- paste(readLines(o2, warn = FALSE), collapse = " ")
  expect_equal(sum(c(s1, s2) == "WIN"), 1L)
  expect_equal(sum(grepl("^BLOCKED:", c(s1, s2))), 1L)

  # 2. Передчасне випадання хвилинного бакета і зсув системного годинника назад
  cfg <- test_config(proc$url()); cfg$budgets$max_requests_per_day <- 2L
  t0 <- 1780272020 # 20с після початку хвилини 1780272000
  hs <- tempfile(fileext = ".json"); on.exit(unlink(c(hs, paste0(hs, ".bak"))), add = TRUE)
  ctx <- new_http_context(cfg, clock = function() t0, sleep = function(s) { t0 <<- t0 + s },
                          now_time = function() as.POSIXct(t0, origin = "1970-01-01", tz = "UTC"), state_path = hs)
  r1 <- steam_get(ctx, "appdetails", steam_url(cfg, "store", "/api/appdetails"), list(appids = 101))
  expect_equal(r1$status, "ok")
  # Одразу перевіряємо, що 1 запит вже збережено в http_state.json без очікування 10 запитів
  saved_now <- jsonlite::fromJSON(hs, simplifyVector = FALSE)
  expect_equal(saved_now$daily_requests_made, 1L)

  # Зсув на 86400с (рівно 24г): запит був зроблений о t0=20, бакет ще не протух (+40с запасу!)
  t0 <- t0 + 86400
  prune_daily_buckets(ctx, t0)
  expect_equal(ctx$daily_requests_made, 1L)

  # Зворотний стрибок годинника на 2 години назад -> НЕ скидає бюджет і зберігає 1L!
  t0 <- t0 - 7200
  prune_daily_buckets(ctx, t0)
  expect_equal(ctx$daily_requests_made, 1L)

  # 3. Спільний бюджет двох колекцій у спільній data/raw
  raw_shared <- tempfile("raw_shared_")
  dir.create(file.path(raw_shared, "raw", "c1"), recursive = TRUE)
  dir.create(file.path(raw_shared, "raw", "c2"), recursive = TRUE)
  on.exit(unlink(raw_shared, recursive = TRUE, force = TRUE), add = TRUE)
  hs_c1 <- file.path(raw_shared, "raw", "c1", "http_state.json")
  hs_c2 <- file.path(raw_shared, "raw", "c2", "http_state.json")
  t_sh <- 1780275000
  c1 <- new_http_context(cfg, clock = function() t_sh, sleep = function(s) { t_sh <<- t_sh + s }, state_path = hs_c1)
  steam_get(c1, "appdetails", steam_url(cfg, "store", "/api/appdetails"), list(appids = 101))
  c2 <- new_http_context(cfg, clock = function() t_sh, sleep = function(s) { t_sh <<- t_sh + s }, state_path = hs_c2)
  steam_get(c2, "appdetails", steam_url(cfg, "store", "/api/appdetails"), list(appids = 102))
  expect_equal(check_budgets(c1), "daily_budget")
  expect_equal(check_budgets(c2), "daily_budget")

  # 4. Опційність players: частковий або відсутній players не блокує main snapshot
  p_opt <- make_acceptance_project(ids = 101:135, target = 15L)
  on.exit(unlink(p_opt$root, recursive = TRUE, force = TRUE), add = TRUE)
  collect_games(virtual_context(p_opt$cfg), p_opt$cfg, p_opt$paths, p_opt$order, "main", "r1", with_players = FALSE)
  # Дописуємо лише 1 запис players (частковий ledger) -> snapshot усе одно complete!
  ledger_append(p_opt$paths$players, list(
    appid = p_opt$order$appid[1], source = "players", http_status = 200L, attempts = 1L,
    collected_at_utc = "2026-06-01T00:00:00Z", status = "ok", reason = NA_character_,
    endpoint_kind = "current_players", payload = list(player_count = 0L)
  ), "partial_p")
  snap_opt <- create_snapshot(p_opt$root, "main", p_opt$cfg, snapshot_id = "snap_partial_ply")
  expect_true(snap_opt$manifest$is_research_ready)
  expect_equal(snap_opt$manifest$sources_policy$players_optional_status, "partial")
})

test_that("E/F/G: legacy 11c261b без boolean_types_valid, матриця H2 та >4000 діагностика зі збереженням викидів", {
  # Legacy payload (11c261b без boolean_types_valid) -> NA у cleaning.R та окремий info-check
  d_tmp <- tempfile("leg_"); ensure_dir(d_tmp); on.exit(unlink(d_tmp, recursive = TRUE, force = TRUE), add = TRUE)
  paths <- list(dir = d_tmp, details = file.path(d_tmp, "details.jsonl"),
                reviews = file.path(d_tmp, "reviews.jsonl"), players = file.path(d_tmp, "players.jsonl"))
  rec_d <- list(appid = 500L, source = "appdetails", http_status = 200L, attempts = 1L,
                collected_at_utc = "2026-06-01T00:00:00Z", status = "ok", reason = NA_character_,
                payload = list(type = "game", name = "Legacy", steam_appid = 500L, is_free = FALSE,
                               release_date = list(coming_soon = FALSE, date = "Jan 1, 2020"),
                               platforms = list(windows = TRUE, mac = FALSE, linux = FALSE),
                               price_overview = list(currency = "USD", initial = 999, final = 999, discount_percent = 0)))
  rec_r <- list(appid = 500L, source = "reviews", http_status = 200L, attempts = 1L,
                collected_at_utc = "2026-06-01T00:00:00Z", status = "ok", reason = NA_character_,
                payload = list(total_reviews = 10L, total_positive = 8L, total_negative = 2L, consistent = TRUE))
  ledger_append(paths$details, rec_d, "legacy_r")
  ledger_append(paths$reviews, rec_r, "legacy_r")
  g_leg <- build_games_table(paths, 500L, test_config(proc$url()), as.Date("2026-06-02"))
  expect_true(is.na(g_leg$boolean_types_valid[1]))
  chk_leg <- validate_games(g_leg, test_config(proc$url()), as.Date("2026-06-02"), now_time = as.POSIXct("2026-06-03 00:00:00", tz = "UTC"))
  expect_equal(chk_leg$n_violations[chk_leg$check == "boolean_types_valid"], 0L)
  expect_equal(chk_leg$n_violations[chk_leg$check == "boolean_types_legacy_unverified"], 1L)

  # Матриця рішень H2 (усі крайові випадки v1.0.2)
  expect_equal(evaluate_h2_decision(FALSE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE), "Не оцінено (помилка базових моделей M2/M3)")
  expect_equal(evaluate_h2_decision(FALSE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, m2_failed = FALSE, m3_failed = FALSE),
               "Недостатньо доказів (M2/M3 науково не оцінювані)")
  expect_equal(evaluate_h2_decision(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, TRUE),
               "Недостатньо доказів (неповний набір обов'язкових перевірок)")
  expect_equal(evaluate_h2_decision(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, TRUE, any_req_failed = TRUE),
               "Недостатньо доказів (технічний збій обов'язкових перевірок)")
  expect_equal(evaluate_h2_decision(TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, FALSE), "Обернений зв'язок")
  expect_equal(evaluate_h2_decision(TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE), "Підтверджена")
  expect_equal(evaluate_h2_decision(TRUE, TRUE, FALSE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE), "Частково підтверджена")
  expect_equal(evaluate_h2_decision(TRUE, TRUE, FALSE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, m2_sig_neg = TRUE), "Частково підтверджена")
  expect_equal(evaluate_h2_decision(TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, TRUE), "Частково підтверджена")
  expect_equal(evaluate_h2_decision(TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, TRUE), "Частково підтверджена")
  expect_equal(evaluate_h2_decision(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE, FALSE, FALSE), "Не підтверджена")
  expect_equal(evaluate_h2_decision(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, m2_sig_neg = TRUE), "Не підтверджена")

  # Понад 4 000 спостережень у діагностиці: найвпливовіше спостереження (index 4500) не втрачається
  with_local_seed(42L, {
    n_big <- 4500L
    df_b <- data.frame(
      appid = seq_len(n_big),
      P = stats::runif(n_big, 0.5, 4.0),
      age_years = stats::runif(n_big, 0.2, 12.0),
      indie = stats::rbinom(n_big, 1L, 0.6),
      mode_group = factor(sample(c("single", "multi", "both"), n_big, replace = TRUE)),
      n_platforms = sample(1:3, n_big, replace = TRUE),
      developer_cluster = paste0("D", seq_len(n_big) %% 500)
    )
    df_b$Y <- 2 + 0.4 * df_b$P + stats::rnorm(n_big, 0, 0.5)
    df_b$P[n_big] <- 8.5; df_b$Y[n_big] <- -4.0 # Потужний впливовий викид у самому хвості
    fit_b <- stats::lm(Y ~ P + splines::ns(age_years, df = 3) + indie + mode_group + n_platforms, data = df_b)
    diag_b <- run_m3_diagnostics(fit_b, df_b)
    expect_equal(nrow(diag_b$residuals), n_big)
    top1_id <- diag_b$residuals$appid[which.max(diag_b$residuals$cooks_d)]
    expect_equal(top1_id, n_big)
  })
})

test_that("B5-B8: fail-closed порожній lockdir, глобальне блокування збору, стійкість до збоїв players і --out-dir", {
  # B5: Директорія блокування без owner.json НЕ видаляється автоматично (fail-closed)
  bad_lk <- tempfile("no_own_lock_")
  dir.create(bad_lk, recursive = TRUE)
  on.exit(unlink(c(bad_lk, paste0(bad_lk, ".reclaim")), recursive = TRUE, force = TRUE), add = TRUE)
  expect_error(acquire_dir_lock(bad_lk, wait_owner_ms = 50L), "fail-closed|owner\\.json")

  # B6: Глобальне блокування не дозволяє двом різним колекціям у спільній data/raw запускатися одночасно
  p_raw <- tempfile("proj_raw_")
  d_c1 <- file.path(p_raw, "raw", "c1"); d_c2 <- file.path(p_raw, "raw", "c2")
  ensure_dir(d_c1); ensure_dir(d_c2)
  on.exit(unlink(p_raw, recursive = TRUE, force = TRUE), add = TRUE)
  lk1 <- acquire_collection_lock(file.path(d_c1, "collection.lock"), "main", "c1")
  expect_error(acquire_collection_lock(file.path(d_c2, "collection.lock"), "main", "c2"), "заблоковано активним процесом")
  release_collection_lock(lk1)

  # B6: Втрата http_state.json + shared budget при непустих сирих журналах -> fail closed
  writeLines('{"appid":1}', file.path(d_c1, "details.jsonl"))
  expect_error(new_http_context(test_config(proc$url()), state_path = file.path(d_c1, "http_state.json")),
               "захист від обнулення")

  # B7: circuit_open на players НЕ зупиняє обов'язковий збір details/reviews і не робить зайвих запитів
  p_ply <- make_acceptance_project(ids = 101:130, target = 10L)
  on.exit(unlink(p_ply$root, recursive = TRUE, force = TRUE), add = TRUE)
  ctx_p <- virtual_context(p_ply$cfg)
  st_ply <- source_state(ctx_p, "players")
  st_ply$open <- TRUE
  st_ply$halt_reason <- "mock_players_down"
  res_p <- collect_games(ctx_p, p_ply$cfg, p_ply$paths, p_ply$order, "main", "r_ply_down", with_players = TRUE)
  expect_equal(res_p$stop_reason, "target_reached")
  expect_equal(res_p$valid_games_in_prefix, 10L)

  # B8: execute_notebooks.R блокує --out-dir=notebooks та --stage=publish без звіту
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  snap_p <- create_snapshot(p_ply$root, "main", p_ply$cfg, snapshot_id = "snap_cli_chk")
  st_nb_bad <- suppressWarnings(system2(rscript, c(
    "scripts/execute_notebooks.R",
    paste0("--snapshot=", shQuote(snap_p$dir)),
    "--test-mode",
    paste0("--out-dir=", shQuote(file.path(project_root(), "notebooks")))
  ), stdout = TRUE, stderr = TRUE))
  expect_false(identical(attr(st_nb_bad, "status") %||% 0L, 0L))

  run_no_rep <- make_valid_bundle(p_ply$root, snap_p$dir, snap_p$manifest, p_ply$cfg, "r_norep", mode = "research",
                                  notebooks_st = "PASSED", report_st = "PENDING")
  st_pub_bad <- suppressWarnings(system2(rscript, c(
    "scripts/steam_analytics.R", "--stage=publish",
    paste0("--analysis-dir=", shQuote(run_no_rep))
  ), stdout = TRUE, stderr = TRUE))
  expect_false(identical(attr(st_pub_bad, "status") %||% 0L, 0L))

  # B7: 5x schema_error на players НЕ зупиняє збір details/reviews; наявні terminal players не перезапитуються
  p_sch <- make_acceptance_project(ids = 101:130, target = 10L)
  on.exit(unlink(p_sch$root, recursive = TRUE, force = TRUE), add = TRUE)
  ctx_s <- virtual_context(p_sch$cfg)
  bad_players_fn <- function(ctx, appid) {
    list(appid = as.integer(appid), source = "players", http_status = 200L, attempts = 1L,
         collected_at_utc = "2026-06-01T00:00:00Z", status = "schema_error",
         reason = "missing_response", endpoint_kind = "current_players", payload = NULL)
  }
  env_c <- environment(collect_games)
  old_fcp <- get("fetch_current_players", envir = env_c)
  assign("fetch_current_players", bad_players_fn, envir = env_c)
  on.exit(assign("fetch_current_players", old_fcp, envir = env_c), add = TRUE)
  res_s <- collect_games(ctx_s, p_sch$cfg, p_sch$paths, p_sch$order, "main", "r_sch", with_players = TRUE)
  assign("fetch_current_players", old_fcp, envir = env_c)
  expect_equal(res_s$stop_reason, "target_reached")
  expect_equal(res_s$valid_games_in_prefix, 10L)
  # Окремий проект з уже зібраними 10 валідними записами (разом із players) -> 0 зайвих запитів
  p_done <- make_acceptance_project(ids = 101:130, target = 10L)
  on.exit(unlink(p_done$root, recursive = TRUE, force = TRUE), add = TRUE)
  res_full <- collect_games(virtual_context(p_done$cfg), p_done$cfg, p_done$paths, p_done$order, "main", "r_f1", with_players = TRUE)
  expect_equal(res_full$stop_reason, "target_reached")
  res_res <- collect_games(virtual_context(p_done$cfg), p_done$cfg, p_done$paths, p_done$order, "main", "r_f2", with_players = TRUE)
  expect_equal(res_res$requests_made, 0L)

  # B6: Значний стрибок годинника вперед логується як WARN без збою
  t_clk <- 1780272000
  ctx_clk <- new_http_context(p_sch$cfg, clock = function() t_clk)
  t_clk <- t_clk + 50000
  expect_no_error(prune_daily_buckets(ctx_clk, t_clk))

  # B2/D: Невдалий рендер нового candidate run (в т.ч. без Quarto/з пошкодженим QMD) не змінює попередньої публікації
  p_pub <- make_acceptance_project(ids = 101:140, target = 15L)
  on.exit(unlink(p_pub$root, recursive = TRUE, force = TRUE), add = TRUE)
  collect_games(virtual_context(p_pub$cfg), p_pub$cfg, p_pub$paths, p_pub$order, "main", "r1", with_players = FALSE)
  snap_pub <- create_snapshot(p_pub$root, "main", p_pub$cfg, snapshot_id = "snap_imm")
  r_good <- make_valid_bundle(p_pub$root, snap_pub$dir, snap_pub$manifest, p_pub$cfg, "r_good", mode = "research",
                              notebooks_st = "PASSED", report_st = "PASSED")
  promote_published_research(p_pub$root, r_good)
  ptr_before <- sha256_file(file.path(p_pub$root, "outputs", "published_research.json"))
  r_cand <- make_valid_bundle(p_pub$root, snap_pub$dir, snap_pub$manifest, p_pub$cfg, "r_cand", mode = "research",
                              notebooks_st = "PASSED", report_st = "PENDING")
  expect_error(record_report_completion(r_cand, report_path = file.path(p_pub$root, "nonexistent.html"), status = "PASSED", root = p_pub$root))
  expect_equal(sha256_file(file.path(p_pub$root, "outputs", "published_research.json")), ptr_before)
})
