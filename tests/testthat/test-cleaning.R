# Очищення та перевірки якості. Дані синтетичні.

test_that("дата випуску: формати, точність, неіснуючі дати, незалежність від локалі", {
  r <- parse_release_date(c("12 Jul, 2013", "Jul 2013", "2013", "31 Feb, 2020", "Coming soon", "5 Sep 2018", NA, "Q3 2023", "9 Foo, 2019"))
  expect_equal(r$precision, c("day", "month", "year", "none", "none", "day", "none", "none", "none"))
  expect_equal(as.character(r$date[1]), "2013-07-12")
  expect_equal(as.character(r$date[2]), "2013-07-01")
  expect_equal(as.character(r$date[3]), "2013-07-01")
  expect_equal(as.character(r$date[6]), "2018-09-05")
  expect_true(all(is.na(r$date[c(4, 5, 7, 8, 9)])))
  old <- Sys.getlocale("LC_TIME"); on.exit(Sys.setlocale("LC_TIME", old))
  Sys.setlocale("LC_TIME", "C")
  expect_equal(as.character(parse_release_date("12 Jul, 2013")$date), "2013-07-12")
})

test_that("режими: single / multi / both / невизначено", {
  cat_of <- function(...) lapply(c(...), function(d) list(id = 1, description = d))
  expect_equal(classify_modes(cat_of("Single-player"))$mode_group, "single")
  expect_equal(classify_modes(cat_of("Multi-player", "Steam Achievements"))$mode_group, "multi")
  expect_equal(classify_modes(cat_of("Single-player", "Online Co-op"))$mode_group, "both")
  expect_true(is.na(classify_modes(cat_of("Steam Cloud"))$mode_group))
  expect_true(is.na(classify_modes(list())$mode_group))
})

test_that("кількість мов і назви жанрів не падають на порожніх даних", {
  expect_equal(genre_names(list()), character())
  expect_equal(genre_names(list(list(id = "1", description = "Action"))), "Action")
})

# --- таблиця ігор на спеціальних appid -------------------------------------------------------------
proc <- webfakes::local_app_process(mock_steam_app(), start = TRUE, .local_envir = teardown_env())

collect_special <- function(ids, runs = 1L) {
  root <- tempfile("proj"); dir.create(file.path(root, "config"), recursive = TRUE)
  cfg <- test_config(proc$url()); cfg$sampling$pilot_size <- length(ids)
  paths <- collection_paths(root, "t"); ensure_dir(paths$dir)
  order <- data.frame(rank = seq_along(ids), appid = as.integer(ids))
  for (k in seq_len(runs)) {
    ctx <- virtual_context(cfg)
    res <- collect_games(ctx, cfg, paths, order, "pilot", paste0("run", k))
  }
  list(paths = paths, cfg = cfg, order = order, res = res)
}

test_that("таблиця ігор: статуси, причини виключення, ціна, режими, прапорці жанрів", {
  ids <- c(101, 100, 900007, 900010, 900011, 900009, 900012, 900005, 102)
  x <- collect_special(ids)
  g <- build_games_table(x$paths, x$order$appid, x$cfg, as.Date("2026-06-01"))
  row <- function(a) g[g$appid == a, ]
  expect_equal(nrow(g), length(ids)); expect_false(anyDuplicated(g$appid) > 0)
  expect_equal(row(101)$price_status, "paid"); expect_gt(row(101)$price_usd, 0)
  expect_equal(row(100)$price_status, "free"); expect_equal(row(100)$price_usd, 0)      # 0 — лише за is_free
  expect_equal(row(900007)$exclusion_reason, "no_details")
  expect_equal(row(900005)$exclusion_reason, "no_details")
  expect_equal(row(900010)$exclusion_reason, "not_game")
  expect_equal(row(900011)$exclusion_reason, "coming_soon")
  expect_equal(row(900009)$exclusion_reason, "unknown_release_status")                 # coming_soon=NA виключається за протоколом §7
  expect_true(is.na(row(900012)$exclusion_reason))                                      # підтверджене coming_soon=FALSE при відсутніх опційних полях
  expect_true(is.na(row(900012)$release_date)); expect_equal(row(900012)$release_precision, "none")
  expect_true(is.na(row(900012)$mode_group))
  expect_true(all(c("genre_indie", "genre_action", "genre_early_access") %in% names(g)))
  base <- g[g$in_analysis_base, ]
  expect_true(all(base$type == "game"))
  expect_true(all(base$total_reviews >= 0)); expect_true(all(base$reviews_consistent))
  # DLC і «ще не вийшла» / невідомий статус релізу не отримали запитів відгуків/гравців
  expect_equal(row(900010)$reviews_status, NA_character_); expect_equal(row(900011)$players_status, NA_character_)
  expect_equal(row(900009)$reviews_status, NA_character_)
})

test_that("валідні ігри з нулем відгуків лишаються (нуль ≠ пропуск), частка позитивних для них NA", {
  x <- collect_special(1:60 * 7)
  g <- build_games_table(x$paths, x$order$appid, x$cfg, as.Date("2026-06-01"))
  z <- g[g$total_reviews %in% 0, ]
  expect_gt(nrow(z), 0)
  expect_true(all(z$in_analysis_base)); expect_true(all(is.na(z$positive_share)))
})

test_that("тимчасові збої повторюються при кожному запуску й стають остаточними після 3 спроб", {
  x <- collect_special(c(900003, 900004, 101), runs = 3)
  st <- ledger_state(x$paths$details, 3L)
  term <- setNames(st$terminal, st$appid)
  expect_true(term[["900003"]]); expect_true(term[["900004"]]); expect_true(term[["101"]])
  expect_equal(st$n_records[st$appid == 900003], 3L)
  g <- build_games_table(x$paths, x$order$appid, x$cfg, as.Date("2026-06-01"))
  expect_equal(g$exclusion_reason[g$appid == 900003], "no_details")
  # четвертий запуск не робить нічого для остаточних appid
  ctx <- virtual_context(x$cfg)
  r <- collect_games(ctx, x$cfg, x$paths, x$order, "pilot", "run4")
  expect_equal(r$requests_made, 0L)
})

test_that("серія 403 на різних іграх зупиняє збір breaker-ом; записане збережено", {
  ids <- c(101, 102, 900020:900025, 103)                  # 6 різних 403 поспіль > порога 5
  x <- collect_special(ids)
  expect_equal(x$res$stop_reason, "circuit_open")
  expect_true(ledger_verify(x$paths$details)$ok)
  recs <- ledger_read(x$paths$details)$records
  seen <- vapply(recs, function(r) r$appid, numeric(1))
  expect_true(all(c(101, 102) %in% seen)); expect_false(103 %in% seen)   # після зупинки далі не йдемо
})

test_that("перевірки якості ловлять порушення", {
  x <- collect_special(c(101, 102, 103, 104))
  g <- build_games_table(x$paths, x$order$appid, x$cfg, as.Date("2026-06-01"))
  ok <- validate_games(g, x$cfg, as.Date("2026-06-01"))
  expect_true(all(ok$passed[ok$severity == "error"]))
  bad <- g
  bad$appid[2] <- bad$appid[1]
  bad$total_positive[3] <- bad$total_reviews[3] + 5; bad$reviews_consistent[3] <- FALSE
  bad$price_usd[4] <- -1
  v <- validate_games(bad, x$cfg, as.Date("2026-06-01"))
  failed <- v$check[!v$passed & v$severity == "error"]
  expect_true(all(c("appid_unique", "reviews_sum", "price_nonneg") %in% failed))
})

test_that("воронка відбору складається з кроків, що сумуються до загальної кількості", {
  ids <- c(101, 102, 900007, 900010, 900011, 103)
  x <- collect_special(ids)
  g <- build_games_table(x$paths, x$order$appid, x$cfg, as.Date("2026-06-01"))
  f <- sample_funnel(g)
  expect_equal(f$n_remaining[1], length(ids))
  expect_equal(f$n_remaining[nrow(f)], sum(g$in_analysis_base))
  expect_equal(sum(f$n_excluded), length(ids) - sum(g$in_analysis_base))
})

test_that("технічний огляд пілоту не містить жодної статистики зв'язку ціни й відгуків", {
  ids <- c(101, 100, 102, 103, 900007, 900010)
  x <- collect_special(ids)
  r <- pilot_review(x$paths, x$cfg, x$order, reference_date = as.Date("2026-06-01"))
  expect_true(all(c("section", "metric", "value", "n_games") %in% names(r)))
  expect_false(any(grepl("кореляц|correlation|spearman|pearson|regress|регрес", r$metric, ignore.case = TRUE)))
  expect_true(all(r$value[r$section == "наявність полів (валідні ігри)"] >= 0 & r$value[r$section == "наявність полів (валідні ігри)"] <= 1))
})
