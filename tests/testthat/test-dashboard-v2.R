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
  expect_false(pr_sum$current_available)
  expect_equal(pr_sum$discounted_events, 1L)
  expect_equal(pr_sum$hist_min, 4.99)
  expect_true(is.na(pr_sum$current_final))
  # FIX-04: заборона підміни валюти іншим регіоном
  usd_only <- data.frame(currency = "USD", initial_price = 19.99, final_price = 19.99,
                         discount_percent = 0L, price_state = "paid", fetched_utc = "2026-11-29T10:00:00Z", stringsAsFactors = FALSE)
  pr_uah <- summarize_price_analytics(ph_mock, usd_only, "UAH")
  expect_false(pr_uah$current_available)
  expect_equal(pr_uah$price_state, "unavailable_currency")
  expect_true(is.na(pr_uah$current_final))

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

  # Перевірка очищення за max_bytes навіть при малій кількості файлів (<=10)
  k2 <- intel_cache_key("steamidx", "/v1/apps/731", list())
  expect_true(intel_cache_set(k2, list(big = paste(rep("A", 5000), collapse = "")), cache_dir = cdir, max_files = 500L, max_bytes = 500))
  expect_true(length(list.files(cdir, pattern = "\\.rds$")) <= 1L)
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

  # FIX-03: ціна $60 -> $20 протягом одного дня НЕ усереднюється в $40, береться останнє значення ($20)
  p_day <- data.frame(
    at_utc = as.POSIXct(c("2026-11-28 08:00:00", "2026-11-28 18:00:00"), tz = "UTC"),
    final_price = c(60, 20)
  )
  al_pr <- align_comparison_series(list("10" = p_day), "final_price", metric_type = "price")
  expect_equal(al_pr$df$value[1], 20)
  expect_equal(al_pr$agg_method, "step_last")

  # FIX-03: накопичені відгуки за день -> останнє значення, а не середнє; розрив > 3 днів -> NA break
  rv_gap <- data.frame(
    at_utc = as.POSIXct(c("2026-11-10 08:00:00", "2026-11-10 20:00:00", "2026-11-20 12:00:00"), tz = "UTC"),
    total_reviews = c(100, 120, 200)
  )
  al_rv <- align_comparison_series(list("10" = rv_gap), "total_reviews", metric_type = "reviews")
  expect_equal(al_rv$df$value[1], 120)
  expect_true(any(is.na(al_rv$df$value)))

  # FIX-02: range_days обмежує вікно; pre-window carry-forward для цін працює
  p_old <- data.frame(
    at_utc = as.POSIXct(c("2026-10-01 00:00:00", "2026-11-26 00:00:00"), tz = "UTC"),
    final_price = c(50, 25)
  )
  al_win <- align_comparison_series(list("10" = p_old), "final_price", range_days = 7L,
                                    metric_type = "price", carry_forward_price = TRUE,
                                    ref_end_date = as.Date("2026-11-29"))
  expect_true(al_win$df$day[1] == as.Date("2026-11-22"))
  expect_equal(al_win$df$value[1], 50)
  expect_equal(al_win$df$value[al_win$df$day == as.Date("2026-11-26")], 25)

  # FIX-09: стабільні кольори при перестановці та видаленні
  cmap0 <- assign_comparison_colors(c(10L, 20L, 30L))
  cmap1 <- assign_comparison_colors(c(30L, 10L), existing_map = cmap0)
  expect_equal(cmap1[["10"]], cmap0[["10"]])
  expect_equal(cmap1[["30"]], cmap0[["30"]])

  # FIX-01: різне покриття дат -> не порівнює різні періоди; без перетину дат -> немає рейтингу динаміки
  mock_diff <- list(
    ok = TRUE, app_ids = c(10L, 30L), currency = "USD", range = "all",
    current_df = data.frame(appid = c(10L, 30L), name = c("Alpha", "Gamma"),
                            current_players = c(200, 300), final_price = c(9.99, 14.99),
                            currency = c("USD", "USD"), is_free = c(FALSE, FALSE), price_state = c("paid", "paid"),
                            positive_percent = c(90, 80), total_reviews = c(1000, 800), stringsAsFactors = FALSE),
    coverage_summary = data.frame(appid = c(10L, 30L), name = c("Alpha", "Gamma"), players_n = c(3L, 1L),
                                  is_stale = c(FALSE, FALSE), stringsAsFactors = FALSE),
    players_map = list("10" = d1, "30" = d3)
  )
  b_no_common <- build_comparison_summary(mock_diff)
  expect_true(any(grepl("Немає спільного перетину дат", b_no_common)))
  expect_true(any(grepl("Неповне покриття", b_no_common)))

  # Детерміноване резюме зі спільним періодом (2026-11-21 -> 2026-11-22)
  mock_bundle <- list(
    ok = TRUE,
    app_ids = c(10L, 20L),
    currency = "USD",
    range = "all",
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
    coverage_summary = data.frame(appid = c(10L, 20L), name = c("Alpha", "Beta"), players_n = c(3L, 2L),
                                  is_stale = c(FALSE, FALSE), stringsAsFactors = FALSE),
    players_map = list("10" = d1, "20" = d2)
  )
  bullets <- build_comparison_summary(mock_bundle)
  expect_true(any(grepl("Alpha", bullets)))
  expect_true(any(grepl("9.99", bullets)))
  expect_true(any(grepl("2026-11-21 → 2026-11-22", bullets)))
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
    appid = 1L, name = "Game 1", type = "game", is_free = FALSE, release_date = "2023-01-01",
    total_reviews = 600, positive_percent = 85, current_players = 60, genres = c("Indie")
  )
  pr <- data.frame(currency = "USD", initial_price = 12, stringsAsFactors = FALSE)
  bm <- benchmark_game_against_sample(
    profile = prof,
    prices_df = pr,
    snapshot_games = snap_df,
    snapshot_row = snap_df[1, , drop = FALSE],
    snapshot_date = "2026-11-28",
    peer_filters = list(indie = "indie")
  )

  expect_equal(bm$sample_total_n, 6L)
  expect_equal(bm$peer_total_n, 3L)
  expect_equal(nrow(bm$table), 5L)
  expect_true(bm$type_compatible)
  expect_true(!is.null(bm$snapshot_comparison))
  expect_equal(names(bm$snapshot_comparison), c("indicator", "snapshot_value", "current_observed"))
  expect_equal(bm$snapshot_date, "2026-11-28")
  expect_match(bm$disclaimer, "усього каталогу Steam")

  # FIX-10: несумісний тип DLC не отримує хибного перцентилю вибірки ігор
  prof_dlc <- prof; prof_dlc$type <- "dlc"
  bm_dlc <- benchmark_game_against_sample(prof_dlc, pr, snap_df)
  expect_false(bm_dlc$type_compatible)
  expect_true(!is.null(bm_dlc$type_warning))
  expect_true(all(bm_dlc$table$sample_percentile == "Н/Д (інший тип)"))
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

  # FIX-05 + FIX-06: відсутність захардкоджених списків/евристик пошуку, чесне обмеження каталогу, безпека спецсимволів regex
  gs_txt <- paste(readLines(file.path(root, "R", "live_analytics", "game_search.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_false(grepl("featured_ids|Soundtrack|Dedicated Server", gs_txt))

  cat_regex <- data.frame(
    appid = c(10L, 20L, 50001L, 50002L),
    name = c("Sample Alpha", "Sample Beta", "Game (Deluxe) [2024]+", "Other Game"),
    in_research_sample = c(TRUE, TRUE, FALSE, FALSE),
    stringsAsFactors = FALSE
  )
  res_special <- search_steam_catalog(rt_off, "(Deluxe) [2024]+", snapshot_games = snap_mini, catalog_df = cat_regex, scope_filter = "outside_only")
  expect_equal(res_special$total_matches, 1L)
  expect_equal(res_special$items$appid[1], 50001L)

  res_dlc_honest <- search_steam_catalog(rt_off, "", snapshot_games = snap_mini, catalog_df = cat_mini, type_filter = "dlc", scope_filter = "outside_only")
  expect_equal(res_dlc_honest$total_matches, 0L)
  expect_false(is.null(res_dlc_honest$api$coverage_note))

  # FIX-08: HTTP transport відмовляє без мережевого виклику при вичерпаному бюджеті квоти
  # та відновлюється після завершення exhausted_until (скидає remaining == 0)
  rt_lim <- new_intel_runtime(root, cache_dir = tempfile("lim_cache_"))
  on.exit(unlink(rt_lim$cache_dir, recursive = TRUE, force = TRUE), add = TRUE)
  rt_lim$rate$steamidx$remaining <- 0L
  rt_lim$rate$steamidx$exhausted_until <- Sys.time() + 120
  rt_lim$rate$steamidx$exhausted_kind <- "daily"
  r_lim <- intel_http_get_json(rt_lim, "steamidx", "https://public-api.steamidx.com/v1/usage")
  expect_false(r_lim$ok)
  expect_equal(r_lim$status, "rate_limit_budget_exhausted")

  rt_lim$rate$steamidx$exhausted_until <- Sys.time() - 5
  b_reset <- steamidx_check_and_reserve_budget(rt_lim)
  expect_true(b_reset$allowed)
  expect_true(is.na(rt_lim$rate$steamidx$remaining))
  expect_null(rt_lim$rate$steamidx$exhausted_until)

  # FIX-02 (SMALL): пошукова сесія НЕ стає initialized=TRUE після помилки й відновлюється при успіху
  old_k3 <- Sys.getenv("STEAM_INDEX_API_KEY", unset = NA_character_)
  on.exit({
    if (is.na(old_k3)) Sys.unsetenv("STEAM_INDEX_API_KEY") else Sys.setenv(STEAM_INDEX_API_KEY = old_k3)
  }, add = TRUE)
  Sys.unsetenv("STEAM_INDEX_API_KEY")
  rt_rec <- new_intel_runtime(root, cache_dir = tempfile("rec_search_"))
  on.exit(unlink(rt_rec$cache_dir, recursive = TRUE, force = TRUE), add = TRUE)
  s_fail <- fetch_remote_search_pages(rt_rec, "Portal", currency = "USD")
  expect_false(s_fail$initialized)
  # Підкладаємо кеш-відповідь (імітація відновлення мережі/ключа) і повторюємо без перезапуску runtime
  sk_cache <- intel_cache_key("steamidx", "/v1/search", list(q = "Portal", currency = "USD", limit = 50L))
  intel_cache_set(sk_cache, list(
    data = list(list(appId = 400L, name = "Portal", type = "game", developer = "Valve", releaseYear = 2007L)),
    meta = list(nextCursor = NULL)
  ), provider = "steamidx", endpoint = "/v1/search", cache_dir = rt_rec$cache_dir)
  s_ok <- fetch_remote_search_pages(rt_rec, "Portal", currency = "USD")
  expect_true(s_ok$initialized)
  expect_equal(nrow(s_ok$items), 1L)
  expect_equal(s_ok$items$appid[1], 400L)

  # FIX-03 (SMALL): list_cached_outside_by_type знаходить кешовані поза-вибіркові DLC незалежно від позиції у каталозі (>500)
  dlc_cache_k <- intel_cache_key("steamidx", "/v1/apps/999001", list())
  intel_cache_set(dlc_cache_k, list(data = list(appId = 999001L, name = "Far Out DLC", type = "dlc", isFree = FALSE)),
                  provider = "steamidx", endpoint = "/v1/apps/999001", cache_dir = rt_rec$cache_dir)
  far_cat <- data.frame(
    appid = c(seq_len(600L) + 1000L, 999001L),
    name = c(paste("App", seq_len(600L)), "Far Out DLC"),
    in_research_sample = rep(FALSE, 601L),
    stringsAsFactors = FALSE
  )
  res_far <- search_steam_catalog(rt_rec, "", snapshot_games = snap_mini, catalog_df = far_cat, type_filter = "dlc", scope_filter = "outside_only")
  expect_equal(res_far$total_matches, 1L)
  expect_equal(res_far$items$appid[1], 999001L)

  # FIX-04 (SMALL): невалідна дата релізу і 0 відгуків не ламають Benchmark; ціна не переноситься на майбутнє без даних; 1 гра не дає база=100 для >1 вибраних
  prof_edge <- list(appid = 777L, name = "Coming App", type = "game", is_free = TRUE,
                    release_date = "Coming Soon", total_reviews = 0, positive_percent = 0)
  vals_edge <- derive_game_benchmark_values(prof_edge)
  expect_true(is.na(vals_edge$age_years))
  expect_true(is.na(vals_edge$positive_share))
  expect_error(benchmark_game_against_sample(prof_edge, data.frame(), snap_mini), NA)

  al_one_of_two <- align_comparison_series(
    list("10" = data.frame(at_utc = as.POSIXct(c("2026-11-20", "2026-11-21"), tz = "UTC"), players = c(100, 120)),
         "20" = data.frame()),
    value_col = "players", normalize_base100 = TRUE, metric_type = "players"
  )
  expect_false(al_one_of_two$can_normalize)

  # Перевірка, що застаріла ціна (10 днів тому) не отримує штучну точку на сьогодні (ref_end_date)
  p_pre_only <- data.frame(at_utc = as.POSIXct("2026-11-01 00:00:00", tz = "UTC"), final_price = 40)
  al_pre <- align_comparison_series(list("10" = p_pre_only), "final_price", range_days = 7L,
                                    metric_type = "price", carry_forward_price = TRUE,
                                    ref_end_date = as.Date("2026-11-29"))
  expect_false(as.Date("2026-11-29") %in% al_pre$df$day)
})

test_that("Dashboard V2 FIX-A: cursor retry", {
  load_intel_for_tests()
  old_k <- Sys.getenv("STEAM_INDEX_API_KEY", unset = NA_character_)
  on.exit({
    if (is.na(old_k)) Sys.unsetenv("STEAM_INDEX_API_KEY") else Sys.setenv(STEAM_INDEX_API_KEY = old_k)
  }, add = TRUE)
  Sys.unsetenv("STEAM_INDEX_API_KEY")

  root <- project_root()
  rt <- new_intel_runtime(root, cache_dir = tempfile("fix_a_"))
  on.exit(unlink(rt$cache_dir, recursive = TRUE, force = TRUE), add = TRUE)

  # FIX-A: курсор c2 НЕ потрапляє в seen_cursors після тимчасової помилки сторінки 2, і повторюється успішно
  k1 <- intel_cache_key("steamidx", "/v1/search", list(q = "CursorRetryTest", currency = "USD", limit = 50L))
  intel_cache_set(k1, list(
    data = list(list(
      appId = 900001L, name = "Alpha", type = "game", developer = "DevA", releaseYear = 2022L,
      currentPlayers = 100, price = list(currency = "USD", initialPrice = 0L, finalPrice = 0L, discountPercent = 0L)
    )),
    meta = list(nextCursor = "c2")
  ), provider = "steamidx", endpoint = "/v1/search", cache_dir = rt$cache_dir)

  r1 <- fetch_remote_search_pages(rt, "CursorRetryTest", currency = "USD", target_min_items = 2L)
  expect_equal(nrow(r1$items), 1L)
  expect_equal(r1$next_cursor, "c2")
  expect_false("c2" %in% r1$seen_cursors)

  k2 <- intel_cache_key("steamidx", "/v1/search", list(q = "CursorRetryTest", currency = "USD", limit = 50L, cursor = "c2"))
  intel_cache_set(k2, list(
    data = list(list(
      appId = 900002L, name = "Beta", type = "game", developer = "DevB", releaseYear = 2023L,
      currentPlayers = 200, price = list(currency = "USD", initialPrice = 999L, finalPrice = 999L, discountPercent = 0L)
    )),
    meta = list(nextCursor = "c2")
  ), provider = "steamidx", endpoint = "/v1/search", cache_dir = rt$cache_dir)

  r2 <- fetch_remote_search_pages(rt, "CursorRetryTest", currency = "USD", target_min_items = 2L)
  expect_equal(nrow(r2$items), 2L)
  expect_true("c2" %in% r2$seen_cursors)
  expect_null(r2$next_cursor)
})

test_that("Dashboard V2 FIX-B: cache freshness", {
  load_intel_for_tests()
  root <- project_root()
  rt <- new_intel_runtime(root, cache_dir = tempfile("fix_b_"))
  on.exit(unlink(rt$cache_dir, recursive = TRUE, force = TRUE), add = TRUE)

  # FIX-B: list_cached_outside_by_type обчислює is_stale за fetched_epoch та INTEL_CACHE_TTLS[['app']]
  k_fresh <- intel_cache_key("steamidx", "/v1/apps/990001", list())
  intel_cache_set(k_fresh, list(data = list(
    appId = 990001L, name = "Fresh DLC", type = "dlc", isFree = TRUE, players = list(current = 50)
  )), provider = "steamidx", endpoint = "/v1/apps/990001", cache_dir = rt$cache_dir)

  k_stale <- intel_cache_key("steamidx", "/v1/apps/990002", list())
  intel_cache_set(k_stale, list(data = list(
    appId = 990002L, name = "Stale DLC", type = "dlc", isFree = TRUE, players = list(current = 10)
  )), provider = "steamidx", endpoint = "/v1/apps/990002", cache_dir = rt$cache_dir)

  for (fp in list.files(rt$cache_dir, pattern = "\\.rds$", full.names = TRUE)) {
    rec <- readRDS(fp)
    if (identical(rec$endpoint, "/v1/apps/990002")) {
      rec$fetched_epoch <- as.numeric(Sys.time()) - 86400
      saveRDS(rec, fp)
    }
  }

  out_df <- list_cached_outside_by_type(rt, base_ids = integer(), type_filter = "dlc", currency = "USD")
  expect_false(out_df$is_stale[out_df$appid == 990001L])
  expect_true(out_df$is_stale[out_df$appid == 990002L])
})
