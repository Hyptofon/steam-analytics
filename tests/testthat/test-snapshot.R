# Snapshot: запечатування, контрольні суми, префікс вибірки. Дані синтетичні.

proc <- webfakes::local_app_process(mock_steam_app(), start = TRUE, .local_envir = teardown_env())

make_collection <- function(target = 30L, pilot = 30L, stage = "main", ids = NULL) {
  root <- tempfile("proj"); dir.create(file.path(root, "config"), recursive = TRUE)
  file.copy(file.path(project_root(), "config", "collection.yml"), file.path(root, "config", "collection.yml"))
  cfg <- test_config(proc$url()); cfg$sampling$target_valid_games <- target; cfg$sampling$pilot_size <- pilot; cfg$sampling$max_ranks <- 400L
  for (s in names(cfg$rate_limits)) cfg$rate_limits[[s]]$min_interval_seconds <- 0.2
  ctx <- virtual_context(cfg)
  paths <- collection_paths(root, "t"); ensure_dir(paths$dir)
  cat_apps <- if (is.null(ids)) fetch_catalog(ctx)$apps else data.frame(appid = ids, name = "x", last_modified = 1, price_change_number = 1)
  utils::write.csv(cat_apps, paths$catalog, row.names = FALSE)
  order <- make_sample_order(cat_apps, cfg$seed); utils::write.csv(order, paths$order, row.names = FALSE)
  write_meta(paths$meta, list(seed = cfg$seed, catalog_size = nrow(cat_apps), catalog_sha256 = catalog_fingerprint(cat_apps), runs = list()))
  res <- collect_games(virtual_context(cfg), cfg, paths, order, stage, "run1")
  list(root = root, cfg = cfg, paths = paths, order = order, res = res)
}

test_that("main-збір зупиняється, коли набрано цільову кількість валідних ігор", {
  x <- make_collection(target = 25L)
  expect_equal(x$res$stop_reason, "target_reached")
  expect_equal(x$res$valid_games_in_prefix, 25L)
})

test_that("snapshot: файли, manifest, контрольні суми збігаються, права лише на читання", {
  x <- make_collection(target = 25L)
  s <- create_snapshot(x$root, "t", x$cfg)
  expect_true(dir.exists(s$dir)); expect_true(file.exists(file.path(s$dir, "SEALED.txt")))
  expect_true(all(c("games.csv", "manifest.json", "sample_funnel.csv", "validation_checks.csv", "missingness.csv",
                    "raw/details.jsonl.gz", "raw/catalog.csv") %in% list.files(s$dir, recursive = TRUE)))
  expect_true(all(verify_snapshot(s$dir)$ok))
  expect_equal(s$manifest$sample$valid_games, 25L); expect_true(s$manifest$sample$target_reached)
  expect_equal(s$manifest$validation$errors, 0L)
  expect_equal(s$manifest$collection_period$reference_date, as.character(as.Date(s$manifest$collection_period$last_utc)))
  expect_equal(format(file.info(file.path(s$dir, "games.csv"))$mode), "444")
  expect_match(s$id, "^snapshot_[0-9]{8}_[0-9a-f]{8}$")
})

test_that("snapshot: префікс — найкоротший із потрібною кількістю валідних ігор", {
  x <- make_collection(target = 20L, pilot = 60L, stage = "pilot")    # зібрано більше, ніж потрібно
  s <- create_snapshot(x$root, "t", x$cfg)
  expect_equal(s$manifest$sample$valid_games, 20L)
  expect_equal(nrow(s$games), s$manifest$sample$prefix_ranks)
  expect_true(identical(s$games$appid, x$order$appid[seq_len(nrow(s$games))]))   # саме префікс, без пропусків
  last <- s$games[nrow(s$games), ]; expect_true(last$in_analysis_base)            # остання гра — та, що дала ціль
})

test_that("snapshot: зміна файлу виявляється, читання з перевіркою відмовляє", {
  x <- make_collection(target = 15L)
  s <- create_snapshot(x$root, "t", x$cfg)
  f <- file.path(s$dir, "games.csv"); Sys.chmod(f, "0644")
  writeLines(c(readLines(f), "tampered"), f)
  v <- verify_snapshot(s$dir)
  expect_false(all(v$ok)); expect_false(v$ok[v$path == "games.csv"])
  expect_error(read_snapshot_games(s$dir), "змінено")
  # без перевірки файл читається, але readr чесно попереджає про зіпсований рядок
  expect_warning(g <- read_snapshot_games(s$dir, verify = FALSE), "parsing issues")
  expect_s3_class(g, "data.frame")
})

test_that("snapshot: повторне створення з тим самим id відмовляє; типи колонок при читанні правильні", {
  x <- make_collection(target = 15L)
  s <- create_snapshot(x$root, "t", x$cfg, snapshot_id = "snap_fixed")
  expect_error(create_snapshot(x$root, "t", x$cfg, snapshot_id = "snap_fixed"), "уже існує")
  g <- read_snapshot_games(s$dir)
  expect_type(g$appid, "integer"); expect_s3_class(g$release_date, "Date")
  expect_type(g$price_usd, "double"); expect_type(g$is_free, "logical")
  expect_equal(nrow(g), nrow(s$games))
  expect_equal(g$total_reviews, s$games$total_reviews)
})

test_that("snapshot: ціль не досягнута -> помилка, а з allow_incomplete — запис із прапорцем", {
  x <- make_collection(target = 15L, pilot = 15L, stage = "pilot")
  cfg2 <- x$cfg; cfg2$sampling$target_valid_games <- 500L
  expect_error(create_snapshot(x$root, "t", cfg2), "Ціль не досягнута")
  s <- create_snapshot(x$root, "t", cfg2, allow_incomplete = TRUE)
  expect_false(s$manifest$sample$target_reached)
})

test_that("snapshot: пошкоджений ledger блокує створення", {
  x <- make_collection(target = 15L)
  cat("{broken\n", file = x$paths$reviews, append = TRUE)
  expect_error(create_snapshot(x$root, "t", x$cfg), "пошкоджений")
})

test_that("snapshot не містить ключа, описів і текстів відгуків", {
  x <- make_collection(target = 15L)
  s <- create_snapshot(x$root, "t", x$cfg)
  txt <- paste(readLines(file.path(s$dir, "manifest.json")), collapse = "\n")
  expect_false(grepl("TESTKEY", txt)); expect_false(grepl("key=", txt))
  hdr <- names(utils::read.csv(file.path(s$dir, "games.csv"), nrows = 1))
  expect_false(any(grepl("description|review_text|steamid|author", hdr)))
})
