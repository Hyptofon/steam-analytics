# Ledger, відновлення, вибірка. Дані синтетичні.

new_rec <- function(appid, status = "ok", source = "details", payload = list(type = "game", n = 1.5)) {
  list(appid = appid, source = source, status = status, http_status = 200L, attempts = 1L,
       collected_at_utc = "2026-06-01T00:00:00Z", reason = NA_character_, payload = if (status == "ok") payload else NULL)
}

test_that("ledger: запис, читання, хеш навантаження, цілісність", {
  p <- tempfile(fileext = ".jsonl")
  for (i in 1:5) ledger_append(p, new_rec(i), "r1")
  rd <- ledger_read(p)
  expect_length(rd$records, 5); expect_equal(rd$n_bad, 0L)
  expect_true(ledger_verify(p)$ok)
  expect_equal(rd$records[[1]]$schema_version, LEDGER_SCHEMA_VERSION)
})

test_that("ledger: підміна навантаження виявляється за sha256", {
  p <- tempfile(fileext = ".jsonl")
  ledger_append(p, new_rec(1, payload = list(type = "game", price = 10)), "r1")
  txt <- readLines(p); writeLines(sub("\"price\":10", "\"price\":99", txt, fixed = TRUE), p)
  v <- ledger_verify(p)
  expect_false(v$ok); expect_equal(v$n_hash_mismatch, 1L)
})

test_that("ledger: обірваний рядок відсікається, попередні записи цілі", {
  p <- tempfile(fileext = ".jsonl")
  for (i in 1:3) ledger_append(p, new_rec(i), "r1")
  cat("{\"schema_version\":\"1.0.0\",\"appid\":4,\"sour", file = p, append = TRUE)    # обрив
  expect_gt(ledger_repair(p), 0)
  ledger_append(p, new_rec(4), "r2")
  rd <- ledger_read(p)
  expect_equal(rd$n_bad, 0L); expect_length(rd$records, 4)
  expect_equal(vapply(rd$records, function(r) r$appid, numeric(1)), 1:4)
})

test_that("ledger: ledger_state — термінальні та тимчасові збої; після max_failed_attempts запис остаточний", {
  p <- tempfile(fileext = ".jsonl")
  ledger_append(p, new_rec(1, "ok"), "r"); ledger_append(p, new_rec(2, "no_data"), "r")
  ledger_append(p, new_rec(3, "server_error"), "r")
  for (k in 1:3) ledger_append(p, new_rec(4, "network_error"), "r")
  st <- ledger_state(p, max_failed_attempts = 3L)
  term <- setNames(st$terminal, st$appid)
  expect_true(term[["1"]]); expect_true(term[["2"]]); expect_false(term[["3"]]); expect_true(term[["4"]])
})

test_that("ledger_latest віддає термінальний запис, а не пізнішу тимчасову помилку", {
  p <- tempfile(fileext = ".jsonl")
  ledger_append(p, new_rec(1, "server_error"), "r"); ledger_append(p, new_rec(1, "ok"), "r")
  expect_equal(ledger_latest(p)[["1"]]$status, "ok")
})

test_that("порожній або відсутній ledger читається без помилки", {
  expect_length(ledger_read(tempfile())$records, 0)
  expect_equal(nrow(ledger_state(tempfile())), 0)
})

test_that("вибірка: перестановка відтворювана, повна, залежить від seed і не зсуває RNG", {
  apps <- data.frame(appid = c(50L, 10L, 30L, 20L, 40L, 60L, 70L, 80L, 90L, 100L))
  set.seed(5); a0 <- runif(1)
  set.seed(5); o1 <- make_sample_order(apps, 123); a1 <- runif(1)
  o2 <- make_sample_order(apps, 123); o3 <- make_sample_order(apps, 124)
  expect_equal(a0, a1)                                    # глобальний RNG не змінено
  expect_equal(o1, o2)
  expect_false(identical(o1$appid, o3$appid))
  expect_equal(sort(o1$appid), sort(apps$appid)); expect_equal(o1$rank, 1:10)
  # порядок не залежить від порядку рядків у каталозі
  expect_equal(make_sample_order(apps[sample(nrow(apps)), , drop = FALSE], 123), o1)
})

test_that("вибірка: префікс, відбиток каталогу й перевірка сумісності при продовженні", {
  apps <- data.frame(appid = seq(10L, 100L, 10L))
  o <- make_sample_order(apps, 1)
  expect_equal(sample_prefix(o, 3), o$appid[1:3]); expect_length(sample_prefix(o, 1000), 10)
  meta <- list(seed = 1, catalog_sha256 = catalog_fingerprint(apps))
  expect_true(all(unlist(check_order_compat(meta, apps, 1))))
  expect_false(check_order_compat(meta, apps, 2)$same_seed)
  expect_false(check_order_compat(meta, rbind(apps, data.frame(appid = 110L)), 1)$same_catalog)
})

test_that("порожній каталог — зрозуміла помилка", {
  expect_error(make_sample_order(data.frame(appid = integer()), 1), "порожній")
})
