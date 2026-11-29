# Юніт- та регресійні тести Dashboard V2 (STEAM INTELLIGENCE PLATFORM).
# Повністю детерміновані та офлайн-безпечні (без живих мережевих викликів і без запуску Shiny UI).

load_intel_for_tests <- function() {
  root <- project_root()
  if (file.exists(file.path(root, "R", "chart_theme.R"))) {
    source(file.path(root, "R", "chart_theme.R"), encoding = "UTF-8")
  }
  source(file.path(root, "dashboard", "R", "helpers.R"), encoding = "UTF-8")
  for (sd in c("storage", "providers", "live_analytics")) {
    fs <- sort(list.files(file.path(root, "R", sd), pattern = "\\.R$", full.names = TRUE))
    for (f in fs) source(f, encoding = "UTF-8")
  }
  invisible(root)
}

test_that("Dashboard V2: parse_steam_query, validate_intel_url та redact_header_secrets працюють безпечно", {
  load_intel_for_tests()

  expect_equal(parse_steam_query("")$kind, "empty")
  expect_equal(parse_steam_query("https://store.steampowered.com/app/377160/Fallout_4/")$appid, 377160L)
  expect_equal(parse_steam_query("https://steamidx.com/app/730")$appid, 730L)
  expect_equal(parse_steam_query("  233610  ")$appid, 233610L)
  p_txt <- parse_steam_query("Fallout 4")
  expect_equal(p_txt$kind, "text")
  expect_equal(p_txt$text, "Fallout 4")

  expect_true(validate_intel_url("https://public-api.steamidx.com/v1/usage"))
  expect_true(validate_intel_url("https://api.steampowered.com/ISteamUserStats/GetNumberOfCurrentPlayers/v1/"))
  expect_true(validate_intel_url("https://store.steampowered.com/api/appdetails"))
  expect_error(validate_intel_url("http://public-api.steamidx.com/v1/usage"))
  expect_error(validate_intel_url("https://evil.example.com/steal"))
  expect_error(validate_intel_url(""))

  old_k <- Sys.getenv("STEAM_INDEX_API_KEY", unset = NA_character_)
  on.exit({
    if (is.na(old_k)) Sys.unsetenv("STEAM_INDEX_API_KEY") else Sys.setenv(STEAM_INDEX_API_KEY = old_k)
  }, add = TRUE)
  Sys.setenv(STEAM_INDEX_API_KEY = "sk_test_secret_12345")
  expect_equal(redact_header_secrets("Authorization: Bearer sk_test_secret_12345 ok"), "Authorization: Bearer [REDACTED] ok")

  expect_equal(sanitize_text_plain("<b>Hello</b> &amp; &quot;Steam&quot;"), 'Hello & "Steam"')
})

test_that("Dashboard V2: нормалізація Steam Index (minor units, price_state, PICS-події)", {
  load_intel_for_tests()

  expect_equal(minor_to_major(1999), 19.99)
  expect_equal(minor_to_major(0), 0)
  expect_true(is.na(minor_to_major(NA)))

  expect_equal(classify_price_state(TRUE, 0, 0, 0), "free_to_play")
  expect_equal(classify_price_state(FALSE, 1999, 0, 100), "temporarily_free")
  expect_equal(classify_price_state(FALSE, 1999, 999, 50), "paid")
  expect_equal(classify_price_state(FALSE, NA, NA, 0), "missing_price")

  ts <- parse_iso_utc(c("2026-11-29T04:04:56.906Z", "2026-11-29T05:00:00Z"))
  expect_s3_class(ts, "POSIXct")
  expect_equal(length(ts), 2L)
  expect_true(all(!is.na(ts)))

  ph_mock <- list(
    ok = TRUE, currency = "USD", status = "ok", lowest_price = 4.99, lowest_at = "2026-10-01T00:00:00Z",
    fetched_utc = "2026-11-29T10:00:00Z", is_stale = FALSE,
    df = data.frame(
      at_utc = as.POSIXct(c("2026-10-01 00:00:00", "2026-11-01 00:00:00"), tz = "UTC"),
      at_iso = c("2026-10-01T00:00:00Z", "2026-11-01T00:00:00Z"),
      initial_price = c(19.99, 19.99),
      final_price = c(4.99, 19.99),
      discount_percent = c(75L, 0L),
      currency = c("USD", "USD"),
      stringsAsFactors = FALSE
    )
  )
  pr_sum <- summarize_price_analytics(ph_mock, NULL, "USD")
  expect_true(pr_sum$available)
  expect_equal(pr_sum$n_sales, 1L)
  expect_equal(pr_sum$hist_min, 4.99)

  ch_mock <- list(
    ok = TRUE,
    df = data.frame(
      change_number = c(101L, 102L),
      at_utc = as.POSIXct(c("2026-11-10 00:00:00", "2026-11-12 00:00:00"), tz = "UTC"),
      at_iso = c("2026-11-10T00:00:00Z", "2026-11-12T00:00:00Z"),
      path = c("depots.101.manifests.public", "common.store_tags.1"),
      event_kind = c("build_or_depot", "metadata_or_store"),
      stringsAsFactors = FALSE
    )
  )
  ev <- build_game_timeline_events(ph_mock, ch_mock)
  expect_equal(nrow(ev), 4L)
  expect_true(any(grepl("PICS", ev$category)))
  expect_true(any(grepl("метаданих", ev$category)))
  expect_true(any(grepl("білду", ev$category)))

  rh_mock <- list(
    ok = TRUE, fetched_utc = "2026-11-29T10:00:00Z", is_stale = FALSE,
    df = data.frame(
      at_utc = as.POSIXct(c("2026-11-01 00:00:00", "2026-11-28 00:00:00"), tz = "UTC"),
      at_iso = c("2026-11-01T00:00:00Z", "2026-11-28T00:00:00Z"),
      total_reviews = c(1000, 1250),
      positive = c(850, 1100),
      negative = c(150, 150),
      positive_share = c(0.85, 0.88),
      stringsAsFactors = FALSE
    )
  )
  rv_sum <- summarize_review_analytics(rh_mock, list(total_reviews = 1250, positive_reviews = 1100, negative_reviews = 150, positive_percent = 88))
  expect_equal(rv_sum$net_change_total, 250)
  expect_equal(round(rv_sum$pct_delta_pos_share, 2), 3)
})

test_that("Dashboard V2: атомарний TTL кеш підтримує hit, expiry та stale fallback без запису в snapshot", {
  load_intel_for_tests()

  cdir <- tempfile("intel_cache_")
  on.exit(unlink(cdir, recursive = TRUE, force = TRUE), add = TRUE)

  k <- intel_cache_key("steamidx", "/v1/apps/730", list(currency = "USD"))
  expect_true(intel_cache_set(k, list(x = 42), provider = "steamidx", endpoint = "/v1/apps/730", cache_dir = cdir))

  h1 <- intel_cache_get(k, cache_dir = cdir, ttl_seconds = 3600, allow_stale = FALSE)
  expect_true(h1$hit)
  expect_true(h1$fresh)
  expect_false(h1$stale)
  expect_equal(h1$data$x, 42)

  # Примусово зістарюємо запис
  fp <- intel_cache_path(cdir, k)
  rec <- readRDS(fp)
  rec$fetched_epoch <- as.numeric(Sys.time()) - 7200
  saveRDS(rec, fp)

  h_strict <- intel_cache_get(k, cache_dir = cdir, ttl_seconds = 60, allow_stale = FALSE)
  expect_false(h_strict$hit)

  h_stale <- intel_cache_get(k, cache_dir = cdir, ttl_seconds = 60, allow_stale = TRUE)
  expect_true(h_stale$hit)
  expect_false(h_stale$fresh)
  expect_true(h_stale$stale)

  stats <- intel_cache_stats(cdir)
  expect_equal(stats$n_files, 1L)
  expect_true(is.finite(stats$total_mb))
  expect_false(is.na(stats$last_utc))
})

test_that("Dashboard V2: comparison_engine вирівнює ряди та індексує базу=100 без заповнення пропусків нулями", {
  load_intel_for_tests()

  d1 <- data.frame(
    at_utc = as.POSIXct(c("2026-11-20 00:00:00", "2026-11-21 00:00:00", "2026-11-22 00:00:00"), tz = "UTC"),
    players = c(100, 150, 200)
  )
  d2 <- data.frame(
    at_utc = as.POSIXct(c("2026-11-21 00:00:00", "2026-11-22 00:00:00"), tz = "UTC"),
    players = c(500, 250)
  )

  al_idx <- align_comparison_series(list("10" = d1, "20" = d2), "players", normalize_base100 = TRUE)
  expect_true(al_idx$ok)
  expect_true(al_idx$can_normalize)
  expect_equal(al_idx$base_date, as.Date("2026-11-21"))
  # Перевіряємо, що 2026-11-20 відсіяно при базовій даті 2026-11-21 і обидві гри мають 100 на базову дату
  g1 <- al_idx$df[al_idx$df$appid == 10L, ]
  g2 <- al_idx$df[al_idx$df$appid == 20L, ]
  expect_equal(g1$plot_value[g1$day == as.Date("2026-11-21")], 100)
  expect_equal(round(g1$plot_value[g1$day == as.Date("2026-11-22")], 2), round(100 * 200 / 150, 2))
  expect_equal(g2$plot_value[g2$day == as.Date("2026-11-21")], 100)
  expect_equal(g2$plot_value[g2$day == as.Date("2026-11-22")], 50)

  # Несумісні дати -> не можемо нормалізувати в індекс 100
  d3 <- data.frame(at_utc = as.POSIXct("2026-11-25 00:00:00", tz = "UTC"), players = 300)
  al_no <- align_comparison_series(list("10" = d1, "30" = d3), "players", normalize_base100 = TRUE)
  expect_false(al_no$can_normalize)

  # Детерміноване резюме
  mock_bundle <- list(
    ok = TRUE,
    app_ids = c(10L, 20L),
    currency = "USD",
    current_df = data.frame(
      appid = c(10L, 20L),
      name = c("Alpha", "Beta"),
      current_players = c(200, 50),
      final_price = c(9.99, 19.99),
      currency = c("USD", "USD"),
      is_free = c(FALSE, FALSE),
      price_state = c("paid", "paid"),
      positive_percent = c(90, 75),
      total_reviews = c(1000, 500),
      stringsAsFactors = FALSE
    ),
    players_map = list("10" = d1, "20" = d2)
  )
  bullets <- build_comparison_summary(mock_bundle)
  expect_true(any(grepl("Alpha", bullets)))
  expect_true(any(grepl("9.99", bullets)))
})

test_that("Dashboard V2: market_benchmark коректно рахує перцентилі, ties, NA та порівняння зі snapshot", {
  load_intel_for_tests()

  expect_equal(compute_percentile_rank(c(10, 20, 20, 30), 20), 50)
  expect_true(is.na(compute_percentile_rank(c(10, 20), NA_real_)))
  expect_true(is.na(compute_percentile_rank(numeric(0), 10)))

  snap_df <- data.frame(
    appid = 1:6,
    name = paste("Game", 1:6),
    in_analysis_base = rep(TRUE, 6),
    price_status = c("paid", "paid", "paid", "paid", "free", "paid"),
    is_free = c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE),
    price_usd = c(5, 10, 15, 20, 0, 25),
    total_reviews = c(100, 200, 500, 1000, 5000, 50),
    positive_share = c(0.6, 0.7, 0.8, 0.9, 0.95, 0.5),
    age_years = c(1, 3, 4, 6, 8, 12),
    current_players = c(10, 20, 50, 100, 1000, 5),
    genre_indie = c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE),
    mode_group = c("Singleplayer", "Singleplayer", "Multiplayer", "Multiplayer", "Multiplayer", "Singleplayer"),
    genres = c("Indie", "Indie", "Action", "Action", "Indie;Action", "RPG"),
    stringsAsFactors = FALSE
  )

  prof <- list(
    appid = 1L, name = "Game 1", is_free = FALSE, release_date = "2023-01-01",
    total_reviews = 600, positive_percent = 85, current_players = 60, genres = c("Indie")
  )
  pr <- data.frame(currency = "USD", initial_price = 12, stringsAsFactors = FALSE)
  bm <- benchmark_game_against_sample(
    profile = prof,
    prices_df = pr,
    snapshot_games = snap_df,
    snapshot_row = snap_df[1, , drop = FALSE],
    peer_filters = list(indie = "indie")
  )

  expect_equal(bm$sample_total_n, 6L)
  expect_equal(bm$peer_total_n, 3L)
  expect_equal(nrow(bm$table), 5L)
  expect_true(!is.null(bm$snapshot_comparison))
  expect_equal(names(bm$snapshot_comparison), c("indicator", "snapshot_2026_11_28", "current_observed"))
  expect_match(bm$disclaimer, "не рейтинг усього каталогу Steam")
})

test_that("Dashboard V2: Research Context ізольований від живих API і не містить старого Live Mode", {
  root <- load_intel_for_tests()

  # Перевірка реального опублікованого bundle (read-only)
  ctx <- dashboard_load_published_context(root)
  expect_true(ctx$ok)
  expect_equal(ctx$snapshot_id, "snapshot_20261128_a7799fb0")
  expect_equal(nrow(ctx$games), 10000L)

  # Перевірка відсутності старого перемикача Live Mode / Research Mode та видаленої вкладки Research Lab
  dash_files <- list.files(file.path(root, "dashboard"), pattern = "\\.R$", recursive = TRUE, full.names = TRUE)
  all_code <- unlist(lapply(dash_files, readLines, warn = FALSE, encoding = "UTF-8"))
  expect_false(any(grepl("\\bapp_mode\\b|\\blive_status\\b|\\brefresh_snapshots\\b|research_lab", all_code)))
  expect_false(file.exists(file.path(root, "dashboard", "modules", "research_lab.R")))

  # Перевірка глобального фіксу випадаючих списків (dropdownParent="body" + overflow:visible у CSS)
  sel_html <- as.character(si_select_input("test_sel", "Валюта:", choices = c("USD", "UAH"), selected = "USD"))
  expect_true(grepl('"dropdownParent":"body"', sel_html, fixed = TRUE))
  mod_files <- list.files(file.path(root, "dashboard", "modules"), pattern = "\\.R$", full.names = TRUE)
  mod_code <- unlist(lapply(mod_files, readLines, warn = FALSE, encoding = "UTF-8"))
  expect_false(any(grepl("\\bselectInput\\s*\\(", mod_code)))
  css_txt <- paste(readLines(file.path(root, "dashboard", "www", "css", "intelligence.css"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_true(grepl("overflow:\\s*visible\\s*!important", css_txt))
  expect_true(grepl("\\.selectize-dropdown", css_txt))

  # Перевірка роботи Контексту "Лише поза вибіркою" (порожній та текстовий запит, без мережі)
  old_k2 <- Sys.getenv("STEAM_INDEX_API_KEY", unset = NA_character_)
  on.exit({
    if (is.na(old_k2)) Sys.unsetenv("STEAM_INDEX_API_KEY") else Sys.setenv(STEAM_INDEX_API_KEY = old_k2)
  }, add = TRUE)
  Sys.unsetenv("STEAM_INDEX_API_KEY")
  rt_off <- new_intel_runtime(root, cache_dir = tempfile("off_search_"))
  on.exit(unlink(rt_off$cache_dir, recursive = TRUE, force = TRUE), add = TRUE)

  snap_mini <- data.frame(
    appid = c(10L, 20L), name = c("Sample Alpha", "Sample Beta"),
    type = c("game", "game"), developer_main = c("DevA", "DevB"),
    release_date = as.Date(c("2020-01-01", "2021-01-01")),
    current_players = c(100, 50), price_usd = c(9.99, 0), price_final_usd = c(9.99, 0),
    discount_percent = c(0L, 0L), is_free = c(FALSE, TRUE), total_reviews = c(500, 200),
    stringsAsFactors = FALSE
  )
  cat_mini <- data.frame(
    appid = c(10L, 20L, 377160L, 730L),
    name = c("Sample Alpha", "Sample Beta", "Fallout 4", "Counter-Strike 2"),
    in_research_sample = c(TRUE, TRUE, FALSE, FALSE),
    stringsAsFactors = FALSE
  )
  res_out_empty <- search_steam_catalog(rt_off, "", snapshot_games = snap_mini, catalog_df = cat_mini, scope_filter = "outside_only")
  expect_equal(res_out_empty$total_matches, 2L)
  expect_true(all(!res_out_empty$items$in_research_sample))
  expect_setequal(res_out_empty$items$appid, c(377160L, 730L))

  res_out_txt <- search_steam_catalog(rt_off, "Fallout", snapshot_games = snap_mini, catalog_df = cat_mini, scope_filter = "outside_only")
  expect_equal(res_out_txt$total_matches, 1L)
  expect_equal(res_out_txt$items$appid[1], 377160L)

  # Перевірка збагачення сторінки local_catalog через кешований batch + вимкнений авто-сорт AppID у DT
  b_key <- intel_cache_key("steamidx", "/v1/apps", list(ids = "377160,730", currency = "USD", include = "peak24h"))
  intel_cache_set(b_key, list(data = list(
    list(appId = 377160L, name = "Fallout 4", type = "game", isFree = FALSE,
         players = list(current = 12000), price = list(currency = "USD", initialPrice = 1999, finalPrice = 1999, discountPercent = 0)),
    list(appId = 730L, name = "Counter-Strike 2", type = "game", isFree = TRUE,
         players = list(current = 900000), price = list(currency = "USD", initialPrice = 0, finalPrice = 0, discountPercent = 0))
  )), provider = "steamidx", endpoint = "/v1/apps", cache_dir = rt_off$cache_dir)
  det_key <- intel_cache_key("steamidx", "/v1/apps/377160", list())
  intel_cache_set(det_key, list(data = list(
    appId = 377160L, developers = list("Bethesda Game Studios"), releaseDate = "2015-11-10"
  )), provider = "steamidx", endpoint = "/v1/apps/377160", cache_dir = rt_off$cache_dir)

  res_enriched <- search_steam_catalog(rt_off, "", snapshot_games = snap_mini, catalog_df = cat_mini, scope_filter = "outside_only")
  expect_true(all(res_enriched$items$type == "game"))
  expect_true(all(res_enriched$items$source == "steamidx"))
  expect_true(all(is.finite(res_enriched$items$current_players)))
  f4_row <- res_enriched$items[res_enriched$items$appid == 377160L, , drop = FALSE]
  expect_equal(f4_row$developer, "Bethesda Game Studios")
  expect_equal(f4_row$release_year, 2015L)

  # Перевірка, що немає штучного ліміту 100/120 при перегляді вибірки чи зовнішнього каталогу
  res_r_only <- search_steam_catalog(rt_off, "", snapshot_games = snap_mini, catalog_df = cat_mini, scope_filter = "research_only")
  expect_equal(res_r_only$total_matches, 2L)
  res_all_cnt <- search_steam_catalog(rt_off, "", snapshot_games = snap_mini, catalog_df = cat_mini, scope_filter = "all")
  expect_equal(res_all_cnt$total_matches, 4L)

  ge_txt <- paste(readLines(file.path(root, "dashboard", "modules", "game_explorer.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_true(grepl("order = list()", ge_txt, fixed = TRUE))

  # Перевірка динамічного приховування порожніх колонок Розробник / Рік та підтримки DLC/Demo/Tool
  source(file.path(root, "dashboard", "modules", "game_explorer.R"), encoding = "UTF-8")
  df_no_meta <- data.frame(
    appid = 1L, name = "DemoApp", type = "game", in_research_sample = FALSE,
    developer = "", release_year = NA_integer_, currency = "USD",
    final_price = 9.99, discount_percent = 0L, price_state = "paid",
    current_players = 500, source = "steamidx", stringsAsFactors = FALSE
  )
  t_hide <- format_explorer_table_df(df_no_meta)
  expect_false("Розробник" %in% names(t_hide))
  expect_false("Рік" %in% names(t_hide))

  df_sparse <- rbind(df_no_meta, df_no_meta, df_no_meta)
  df_sparse$developer[1] <- "Valve"
  df_sparse$release_year[1] <- 2012L
  t_sparse <- format_explorer_table_df(df_sparse)
  expect_false("Розробник" %in% names(t_sparse))
  expect_false("Рік" %in% names(t_sparse))

  # Перевірка фільтрів Market Overview на реальному зрізі 10 000 ігор
  expect_equal(nrow(dashboard_filter_games(ctx$games, price_range = c(0, 200), year_range = c(2006, 2026), include_na = TRUE)), 10000L)
  expect_equal(nrow(dashboard_filter_games(ctx$games, genre = "genre_rpg", price_range = c(0, 200), year_range = c(2006, 2026), include_na = TRUE)), 1867L)
  expect_equal(nrow(dashboard_filter_games(ctx$games, biz = "free", price_range = c(0, 200), year_range = c(2006, 2026), include_na = TRUE)), 1358L)
  expect_equal(nrow(dashboard_filter_games(ctx$games, biz = "paid", price_range = c(100.01, 200), year_range = c(2006, 2026), include_na = FALSE)), 25L)
  expect_equal(nrow(dashboard_filter_games(ctx$games, plat = "linux", price_range = c(0, 200), year_range = c(2006, 2026), include_na = TRUE)), 1454L)
  expect_equal(nrow(dashboard_filter_games(ctx$games, mode = "multi", price_range = c(0, 200), year_range = c(2006, 2026), include_na = TRUE)), 405L)

  df_with_meta <- df_no_meta
  df_with_meta$developer <- "Valve"
  df_with_meta$release_year <- 2023L
  t_show <- format_explorer_table_df(df_with_meta)
  expect_true("Розробник" %in% names(t_show))
  expect_true("Рік" %in% names(t_show))

  dlc_k <- intel_cache_key("steamidx", "/v1/search", list(q = "Soundtrack", currency = "USD", limit = 40L))
  intel_cache_set(dlc_k, list(data = list(
    list(appId = 99001L, name = "Game OST Soundtrack", type = "dlc", developer = "StudioX",
         releaseYear = 2024L, currentPlayers = 10, price = list(currency = "USD", initialPrice = 999, finalPrice = 499, discountPercent = 50))
  )), provider = "steamidx", endpoint = "/v1/search", cache_dir = rt_off$cache_dir)
  res_dlc <- search_steam_catalog(rt_off, "", snapshot_games = snap_mini, catalog_df = cat_mini, type_filter = "dlc", scope_filter = "all")
  expect_equal(res_dlc$total_matches, 1L)
  expect_equal(res_dlc$items$type[1], "dlc")
  expect_equal(res_dlc$items$developer[1], "StudioX")
})
