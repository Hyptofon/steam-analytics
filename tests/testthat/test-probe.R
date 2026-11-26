# Probe проти mock-сервера: перевіряє СКРИПТ (структуру виходів, стійкість, відсутність секретів),
# а не Steam. Результат позначається mock = true.

proc <- webfakes::local_app_process(mock_steam_app(), start = TRUE, .local_envir = teardown_env())

test_that("probe на mock пише три файли, позначає mock і не містить ключа", {
  key <- "TESTKEY-0123456789"
  cfg <- test_config(proc$url())
  cfg$probe$anchors <- c(101L, 102L, 100L, 103L)
  ctx <- virtual_context(cfg, key = key)
  out <- file.path(tempdir(), "probe_out"); unlink(out, recursive = TRUE)
  res <- run_probe(ctx, cfg, out, quick = TRUE)
  expect_true(all(file.exists(file.path(out, c("probe_summary.json", "probe_fields.csv", "probe_structure.json")))))
  expect_true(res$mock)
  expect_false(res$official_steam_hosts)
  expect_equal(res$verdicts$catalog$verdict, "WORKING")
  expect_equal(res$verdicts$appdetails$verdict, "WORKING")
  expect_equal(res$verdicts$reviews_service$verdict, "WORKING")
  expect_equal(res$verdicts$reviews_legacy$verdict, "WORKING")
  expect_equal(res$reviews_endpoint_comparison$share_match, 1)
  expect_equal(res$recommendations$reviews_endpoint_kind, "service")
  all_text <- paste(vapply(file.path(out, c("probe_summary.json", "probe_fields.csv", "probe_structure.json")),
                           function(f) paste(readLines(f, warn = FALSE), collapse = "\n"), character(1)), collapse = "\n")
  expect_false(grepl(key, all_text, fixed = TRUE))
  expect_false(grepl("Synthetic Game", all_text, fixed = TRUE))             # жодного вмісту — лише структура й агрегати
  fields <- utils::read.csv(file.path(out, "probe_fields.csv"), encoding = "UTF-8")
  expect_true(all(c("source", "field", "n_records", "n_present", "share_present") %in% names(fields)))
  struct <- jsonlite::fromJSON(file.path(out, "probe_structure.json"), simplifyVector = FALSE)
  expect_true(all(c("appdetails", "reviews_service", "players", "catalog") %in% names(struct)))
})

test_that("probe без ключа пропускає каталог, але перевіряє решту", {
  cfg <- test_config(proc$url()); cfg$probe$anchors <- c(101L, 102L, 103L)
  ctx <- virtual_context(cfg, key = "")
  out <- file.path(tempdir(), "probe_nokey"); unlink(out, recursive = TRUE)
  res <- run_probe(ctx, cfg, out, quick = TRUE)
  expect_equal(res$verdicts$catalog$verdict, "SKIPPED_NO_KEY")
  expect_equal(res$sample$n_random, 0)
  expect_equal(res$verdicts$appdetails$verdict, "WORKING")
  expect_false(res$key_present)
})

test_that("вердикт джерела залежить від частки успішних відповідей", {
  th <- list(working_ok_share = 0.9, limited_ok_share = 0.5)
  mk <- function(st) lapply(st, function(s) list(status = s))
  expect_equal(source_verdict(mk(rep("ok", 10)), th)$verdict, "WORKING")
  expect_equal(source_verdict(mk(c(rep("ok", 6), rep("server_error", 4))), th)$verdict, "LIMITED")
  expect_equal(source_verdict(mk(rep("network_error", 10)), th)$verdict, "UNAVAILABLE")
  expect_equal(source_verdict(mk(c(rep("ok", 8), rep("schema_error", 2))), th)$verdict, "LIMITED")
  expect_equal(source_verdict(list(), th)$verdict, "NOT_TESTED")
})

test_that("структура відповіді містить типи, а не значення", {
  s <- structure_of(list(a = "secret", b = list(c = 1L, d = list(list(x = TRUE))), e = 2.5))
  expect_equal(s$a, "string"); expect_equal(s$b$c, "integer"); expect_equal(s$e, "number")
  expect_equal(s$b$d$`_array_of`$x, "boolean")
})

test_that("випадкова вибірка probe відтворювана і не зсуває глобальний RNG", {
  cfg <- test_config(proc$url())
  apps <- data.frame(appid = seq(10L, 5000L, by = 10L))
  set.seed(7); before <- runif(1)
  set.seed(7); a <- select_probe_appids(cfg, apps, 20, c(730L)); after <- runif(1)
  b <- select_probe_appids(cfg, apps, 20, c(730L))
  expect_equal(a, b); expect_equal(before, after)
})

test_that("каталог переходить на альтернативний хост, якщо основний недоступний", {
  cfg <- test_config(proc$url()); cfg$probe$anchors <- c(101L, 102L)
  cfg$hosts$web_api <- "http://127.0.0.1:1"            # основний хост «не працює»
  cfg$hosts$web_api_alt <- proc$url()
  cfg$http$max_retries <- 1L
  ctx <- virtual_context(cfg, key = "TESTKEY-0123456789")
  out <- file.path(tempdir(), "probe_alt"); unlink(out, recursive = TRUE)
  res <- run_probe(ctx, cfg, out, quick = TRUE)
  expect_equal(res$verdicts$catalog$verdict, "WORKING")
  expect_equal(res$verdicts$catalog$host_working, proc$url())
})
