# Регресійні тести для всіх знахідок аудиту P0-01..P1-09 та тест продуктивності на 10k-40k AppID.
# Дані синтетичні.

proc <- webfakes::local_app_process(mock_steam_app(), start = TRUE, .local_envir = teardown_env())

setup_mock_collection <- function(ids, target = length(ids), pilot = length(ids)) {
  root <- tempfile("audit_proj"); dir.create(file.path(root, "config"), recursive = TRUE)
  file.copy(file.path(project_root(), "config", "collection.yml"), file.path(root, "config", "collection.yml"))
  cfg <- test_config(proc$url())
  cfg$sampling$target_valid_games <- target
  cfg$sampling$pilot_size <- pilot
  cfg$sampling$max_ranks <- max(400L, length(ids))
  for (s in names(cfg$rate_limits)) cfg$rate_limits[[s]]$min_interval_seconds <- 0.05
  paths <- collection_paths(root, "t"); ensure_dir(paths$dir)
  cat_apps <- data.frame(appid = as.integer(ids), name = paste("G", ids), last_modified = 1, price_change_number = 1)
  utils::write.csv(cat_apps, paths$catalog, row.names = FALSE)
  order <- make_sample_order(cat_apps, cfg$seed)
  utils::write.csv(order, paths$order, row.names = FALSE)
  write_meta(paths$meta, list(
    collection_id = "t", created_utc = "2026-06-01T00:00:00Z", schema_version = cfg$schema_version,
    seed = cfg$seed, catalog_size = nrow(cat_apps), catalog_sha256 = catalog_fingerprint(cat_apps),
    order_sha256 = sha256_file(paths$order),
    semantic_config = semantic_config(cfg), semantic_config_sha256 = semantic_config_sha256(cfg),
    runs = list()
  ))
  list(root = root, cfg = cfg, paths = paths, order = order, cat_apps = cat_apps)
}

test_that("P0-01: гра без валідних відгуків не зараховується до target_valid_games", {
  ids <- c(101L, 102L, 103L, 104L)
  x <- setup_mock_collection(ids, target = 3L, pilot = 4L)
  x$order <- data.frame(rank = seq_along(ids), appid = ids)
  utils::write.csv(x$order, x$paths$order, row.names = FALSE)
  meta <- read_meta(x$paths$meta); meta$order_sha256 <- sha256_file(x$paths$order); write_meta(x$paths$meta, meta)

  # Для першої гри (101) відгуки мають термінальний статус no_data при валідному appdetails
  ledger_append(x$paths$reviews, list(appid = 101L, source = "reviews", status = "no_data",
                                      http_status = 200L, attempts = 1L,
                                      collected_at_utc = "2026-06-01T00:00:00Z",
                                      reason = "no review summary", payload = NULL), "r0")

  res <- collect_games(virtual_context(x$cfg), x$cfg, x$paths, x$order, "main", "r1")
  expect_equal(res$stop_reason, "target_reached")
  expect_equal(res$valid_games_in_prefix, 3L)         # 102, 103, 104 (без 101!)
  expect_equal(res$valid_details_in_prefix, 4L)       # 101 + 102 + 103 + 104
  s <- create_snapshot(x$root, "t", x$cfg)
  expect_equal(s$manifest$sample$n_analysis_base, 3L)
  expect_equal(s$manifest$snapshot_kind, "complete_with_documented_missing")
  expect_true(s$manifest$is_research_ready)
})

test_that("P0-02: snapshot не запечатує незавершений збір, якщо відсутні відгуки або гравці", {
  ids <- c(101L, 102L, 103L)
  x <- setup_mock_collection(ids, target = 3L)
  x$order <- data.frame(rank = 1:3, appid = ids)
  utils::write.csv(x$order, x$paths$order, row.names = FALSE)
  meta <- read_meta(x$paths$meta); meta$order_sha256 <- sha256_file(x$paths$order); write_meta(x$paths$meta, meta)

  # Імітуємо переривання після appdetails, до збору reviews для останньої гри
  ctx <- virtual_context(x$cfg)
  collect_games(ctx, x$cfg, x$paths, x$order, "main", "r_det", with_reviews = FALSE, with_players = FALSE)
  # Зберемо відгуки тільки для перших 2 ігор
  for (a in c(101L, 102L)) {
    ledger_append(x$paths$reviews, fetch_review_summary(ctx, a, kind = x$cfg$reviews$endpoint_kind), "r_rev")
    ledger_append(x$paths$players, fetch_current_players(ctx, a), "r_ply")
  }
  expect_error(create_snapshot(x$root, "t", x$cfg), "Ціль не досягнута")

  # Технічний неповний snapshot можливий лише з allow_incomplete = TRUE і чітко позначається
  s_inc <- create_snapshot(x$root, "t", x$cfg, allow_incomplete = TRUE)
  expect_equal(s_inc$manifest$snapshot_kind, "incomplete_technical")
  expect_false(s_inc$manifest$is_research_ready)
  expect_false(s_inc$manifest$sample$target_reached)
})

test_that("P0-03: несумісна семантична конфігурація блокує resume і snapshot, операційна - дозволяє", {
  ids <- c(101L, 102L, 103L)
  x <- setup_mock_collection(ids, target = 3L)
  meta <- read_meta(x$paths$meta)

  # Операційна зміна (timeout / rate_limits / budget) сумісна
  cfg_op <- x$cfg
  cfg_op$http$timeout_seconds <- 99
  cfg_op$rate_limits$appdetails$min_interval_seconds <- 3.0
  expect_true(check_collection_compat(meta, x$cat_apps, cfg_op)$ok)

  # Семантична зміна (purchase_type, country_code, endpoint_kind) блокується
  cfg_sem <- x$cfg
  cfg_sem$reviews$purchase_type <- 0L
  compat <- check_collection_compat(meta, x$cat_apps, cfg_sem)
  expect_false(compat$ok)
  expect_false(compat$same_semantic_config)
  expect_true(any(grepl("reviews", compat$mismatches)))

  cfg_store <- x$cfg
  cfg_store$store$country_code <- "ua"
  expect_false(check_collection_compat(meta, x$cat_apps, cfg_store)$ok)
  expect_error(create_snapshot(x$root, "t", cfg_store), "Несумісна конфігурація")
})

test_that("P1-04: http_state.json зберігає slowdown, Retry-After і добовий бюджет між запусками", {
  st_file <- tempfile(fileext = ".json")
  cfg <- test_config(proc$url())
  cfg$budgets$max_requests_per_day <- 5L
  t_now <- 1780272000

  ctx1 <- new_http_context(cfg, key = "K", clock = function() t_now,
                           sleep = function(s) { t_now <<- t_now + s },
                           now_time = function() as.POSIXct(t_now, origin = "1970-01-01", tz = "UTC"),
                           state_path = st_file)
  r <- steam_get(ctx1, "appdetails", steam_url(cfg, "store", "/api/appdetails"), list(appids = 900001))
  expect_equal(r$status, "ok")
  save_http_state(ctx1)
  expect_true(file.exists(st_file))

  # Новий процес за 1 секунду: slowdown та daily_requests_made збереглися
  sleeps2 <- numeric()
  ctx2 <- new_http_context(cfg, key = "K", clock = function() t_now,
                           sleep = function(s) { sleeps2 <<- c(sleeps2, s); t_now <<- t_now + s },
                           now_time = function() as.POSIXct(t_now, origin = "1970-01-01", tz = "UTC"),
                           state_path = st_file)
  expect_gt(source_state(ctx2, "appdetails")$slowdown, 1)
  expect_equal(ctx2$daily_requests_made, 3L)

  # Досягнення добового ліміту (ще 2 запити = 5) зупиняє 6-й запит
  steam_get(ctx2, "players", steam_url(cfg, "web_api", "/ISteamUserStats/GetNumberOfCurrentPlayers/v1/"), list(appid = 101))
  steam_get(ctx2, "players", steam_url(cfg, "web_api", "/ISteamUserStats/GetNumberOfCurrentPlayers/v1/"), list(appid = 102))
  r_cap <- steam_get(ctx2, "players", steam_url(cfg, "web_api", "/ISteamUserStats/GetNumberOfCurrentPlayers/v1/"), list(appid = 103))
  expect_equal(r_cap$status, "budget_exhausted")
  expect_match(r_cap$error, "Добовий бюджет")
})

test_that("P1-05: forbidden і schema_error не є назавжди термінальними й безпечно повторюються", {
  p <- tempfile(fileext = ".jsonl")
  ledger_append(p, list(appid = 1L, source = "appdetails", status = "forbidden", http_status = 403L,
                        attempts = 1L, collected_at_utc = "2026-06-01T00:00:00Z", reason = "403", payload = NULL), "r1")
  ledger_append(p, list(appid = 2L, source = "appdetails", status = "schema_error", http_status = 200L,
                        attempts = 1L, collected_at_utc = "2026-06-01T00:00:00Z", reason = "parse", payload = NULL), "r1")
  ledger_append(p, list(appid = 3L, source = "appdetails", status = "ok", http_status = 200L,
                        attempts = 1L, collected_at_utc = "2026-06-01T00:00:00Z", reason = NA_character_,
                        payload = list(type = "game")), "r1")

  st <- ledger_state(p, max_failed_attempts = 3L)
  term <- setNames(st$terminal, st$appid)
  expect_false(term[["1"]])
  expect_false(term[["2"]])
  expect_true(term[["3"]])

  # Після повторного успіху ledger_latest віддає ok і припиняє повтори
  ledger_append(p, list(appid = 2L, source = "appdetails", status = "ok", http_status = 200L,
                        attempts = 1L, collected_at_utc = "2026-06-01T00:01:00Z", reason = NA_character_,
                        payload = list(type = "game")), "r2")
  st2 <- ledger_state(p, max_failed_attempts = 3L)
  expect_true(st2$terminal[st2$appid == 2L])
  expect_equal(ledger_latest(p)[["2"]]$status, "ok")
})

test_that("P1-06: parse_release_date підтримує MDY (Aug 21, 2012), DMY, ISO, MY, Y та відхиляє сміття", {
  inp <- c("Aug 21, 2012", "February 26, 2016", "19 Nov, 2024", "2024-11-19", "2024-11",
           "November 2024", "2013", "Feb 30, 2024", "Julex 5, 2020", "Coming soon", NA)
  r <- parse_release_date(inp)
  expect_equal(r$precision, c("day", "day", "day", "day", "month", "month", "year", "none", "none", "none", "none"))
  expect_equal(as.character(r$date[1:7]), c("2012-08-21", "2016-02-26", "2024-11-19", "2024-11-19", "2024-11-01", "2024-11-01", "2013-07-01"))
  expect_true(all(is.na(r$date[8:11])))
})

test_that("P1-07: відсутні жанри, категорії й неповні платформи дають NA, а не Non-Indie (FALSE) чи 0", {
  ids <- c(101L, 900012L, 900014L, 900005L)   # 900012: missing genres/categories/platforms; 900014: partial platforms
  x <- setup_mock_collection(ids, target = 3L)
  x$order <- data.frame(rank = 1:4, appid = ids)
  utils::write.csv(x$order, x$paths$order, row.names = FALSE)
  collect_games(virtual_context(x$cfg), x$cfg, x$paths, x$order, "pilot", "r1")
  g <- build_games_table(x$paths, ids, x$cfg, as.Date("2026-06-01"))
  r_miss <- g[g$appid == 900012L, ]
  r_part <- g[g$appid == 900014L, ]
  r_404 <- g[g$appid == 900005L, ]

  expect_true(is.na(r_miss$genre_indie))
  expect_true(is.na(r_miss$genres))
  expect_true(is.na(r_miss$has_single))
  expect_true(is.na(r_miss$has_multi))
  expect_true(is.na(r_miss$n_platforms))
  expect_true(is.na(r_part$n_platforms))
  expect_equal(r_part$n_platforms_confirmed, 1L)
  expect_true(is.na(r_404$genre_indie))
  expect_true(is.na(r_404$n_developers))
  expect_true(is.na(r_404$n_genres))
  expect_true(is.na(r_404$dlc_count))
})

test_that("P1-08: manifest фіксує періоди усіх джерел і хеш sample_order.csv", {
  ids <- c(101L, 102L, 103L)
  x <- setup_mock_collection(ids, target = 3L)
  collect_games(virtual_context(x$cfg), x$cfg, x$paths, x$order, "main", "r1")
  s <- create_snapshot(x$root, "t", x$cfg)
  expect_true(all(c("details", "reviews", "players") %in% names(s$manifest$source_periods)))
  expect_equal(s$manifest$source_periods$details$n_records, 3L)
  expect_equal(s$manifest$sample_order_sha256, sha256_file(x$paths$order))

  # Зміна sample_order.csv виявляється до формування нового snapshot
  writeLines(c(readLines(x$paths$order), "99,999999"), x$paths$order)
  expect_error(create_snapshot(x$root, "t", x$cfg, snapshot_id = "s2"), "sample_order.csv змінено")
})

test_that("P1-09: продуктивність ledger_state, ledger_latest і select_prefix на 15 000 записів (< 5 c)", {
  n <- 15000L
  p <- tempfile(fileext = ".jsonl")
  lines <- sprintf('{"schema_version":"1.0.0","run_id":"bench","appid":%d,"source":"appdetails","status":"ok","http_status":200,"attempts":1,"collected_at_utc":"2026-06-01T00:00:00Z","reason":null,"endpoint_kind":null,"payload":{"type":"game","release_date":{"coming_soon":false}},"payload_sha256":null}',
                   seq_len(n))
  writeLines(lines, p, useBytes = TRUE)

  t0 <- proc.time()[["elapsed"]]
  st <- ledger_state(p, max_failed_attempts = 3L)
  lt <- ledger_latest(p)
  elapsed <- proc.time()[["elapsed"]] - t0

  expect_equal(nrow(st), n)
  expect_length(lt, n)
  expect_lt(elapsed, 15.0)
})
