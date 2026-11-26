# Тести HTTP-клієнта проти локального mock-сервера (синтетичні відповіді) з віртуальним годинником.
# Реальні запити до Steam не виконуються.

proc <- webfakes::local_app_process(mock_steam_app(), start = TRUE, .local_envir = teardown_env())

details <- function(ctx, appid) {
  steam_get(ctx, "appdetails", steam_url(ctx$cfg, "store", "/api/appdetails"),
            list(appids = appid, cc = "us", l = "english"), salt = appid)
}
server_hits <- function(key) {
  jsonlite::fromJSON(rawToChar(httr2::resp_body_raw(httr2::req_perform(
    httr2::request(paste0(proc$url(), "/__hits/", key)))))) $n
}
new_ctx <- function(...) virtual_context(test_config(proc$url(), ...))

test_that("нормальна відповідь розбирається, спроба одна", {
  ctx <- new_ctx()
  r <- details(ctx, 101)
  expect_equal(r$status, "ok")
  expect_equal(r$attempts, 1L)
  expect_true(r$json[["101"]]$success)
  expect_equal(r$json[["101"]]$data$steam_appid, 101)
})

test_that("HTTP 429 з Retry-After: чекаємо вказаний час, сповільнюємось, потім успіх", {
  ctx <- new_ctx()
  r <- details(ctx, 900001)
  expect_equal(r$status, "ok")
  expect_equal(r$attempts, 3L)
  expect_equal(server_hits("details_900001"), 3L)
  expect_equal(sum(ctx$vstate$sleeps == 3), 2L)          # пауза = Retry-After двічі
  st <- source_state(ctx, "appdetails")
  expect_equal(st$counts[["rate_limited"]], 2)
  expect_gt(st$slowdown, 1)                                # адаптивне сповільнення
})

test_that("HTTP 5xx: повтор з exponential backoff, потім успіх", {
  ctx <- new_ctx()
  r <- details(ctx, 900002)
  expect_equal(r$status, "ok")
  expect_equal(r$attempts, 3L)
  waits <- ctx$vstate$sleeps[ctx$vstate$sleeps > 1.4]    # паузи backoff (інтервал ліміту = 1 с)
  expect_length(waits, 2)
  expect_true(waits[1] >= 2 * 0.75 && waits[1] <= 2 * 1.25)
  expect_true(waits[2] >= 4 * 0.75 && waits[2] <= 4 * 1.25)
})

test_that("постійний 5xx: рівно 1 + max_retries спроб, статус server_error", {
  ctx <- new_ctx()
  r <- details(ctx, 900003)
  expect_equal(r$status, "server_error")
  expect_equal(r$attempts, 1L + ctx$cfg$http$max_retries)
  expect_equal(server_hits("details_900003"), 1L + ctx$cfg$http$max_retries)
})

test_that("пошкоджений JSON: повтори й статус invalid_json із безпечним фрагментом", {
  ctx <- new_ctx()
  r <- details(ctx, 900004)
  expect_equal(r$status, "invalid_json")
  expect_equal(r$attempts, 1L + ctx$cfg$http$max_retries)
  expect_match(r$snippet, "not json")
})

test_that("HTTP 404 термінальний: без повторів", {
  ctx <- new_ctx()
  r <- details(ctx, 900005)
  expect_equal(r$status, "not_found")
  expect_equal(r$attempts, 1L)
})

test_that("HTTP 403 термінальний, серія 403 відкриває circuit breaker і запити припиняються", {
  ctx <- new_ctx()
  n <- ctx$cfg$http$breaker$forbidden_consecutive
  for (i in seq_len(n)) expect_equal(details(ctx, 900006)$status, "forbidden")
  expect_true(source_state(ctx, "appdetails")$open)
  before <- server_hits("details_900006")
  r <- details(ctx, 102)
  expect_equal(r$status, "circuit_open")
  expect_equal(server_hits("details_900006"), before)    # нових запитів немає
})

test_that("Retry-After більший за дозволений зупиняє джерело, а не чекає годинами", {
  ctx <- new_ctx()
  r <- details(ctx, 900008)
  expect_equal(r$status, "rate_limited")
  expect_true(source_state(ctx, "appdetails")$open)
  expect_true(all(ctx$vstate$sleeps < 100))   # жодної паузи на «години»
})

test_that("rate limiter: між запитами до одного джерела не менше мінімального інтервалу", {
  ctx <- new_ctx()
  times <- numeric()
  for (i in 1:5) { details(ctx, 200 + i); times <- c(times, ctx$clock()) }
  expect_true(all(diff(times) >= 1 - 1e-9))
  # різні джерела не блокують одне одного
  t0 <- ctx$clock()
  steam_get(ctx, "players", steam_url(ctx$cfg, "web_api", "/ISteamUserStats/GetNumberOfCurrentPlayers/v1/"), list(appid = 5))
  expect_lt(ctx$clock() - t0, 1)
})

test_that("бюджет запитів: після вичерпання нових запитів немає", {
  cfg <- test_config(proc$url()); cfg$budgets$max_requests_per_run <- 3L
  ctx <- virtual_context(cfg)
  res <- vapply(300:304, function(a) details(ctx, a)$status, character(1))
  expect_equal(res, c("ok", "ok", "ok", "budget_exhausted", "budget_exhausted"))
  expect_equal(ctx$requests_made, 3L)
})

test_that("мережева помилка: повтори й статус network_error", {
  cfg <- test_config("http://127.0.0.1:1"); cfg$http$max_retries <- 2L
  ctx <- virtual_context(cfg)
  r <- details(ctx, 1)
  expect_equal(r$status, "network_error")
  expect_equal(r$attempts, 3L)
})

test_that("ключ не потрапляє в лог, навіть якщо з'являється в тексті помилки чи URL", {
  key <- "TESTKEY-0123456789"
  logfile <- tempfile(fileext = ".log")
  log_init(file = logfile, secrets = key, quiet = TRUE)
  withr::defer(log_init(file = NULL, secrets = character(), quiet = FALSE))
  log_info("запит https://api.steampowered.com/x?key=", key, "&appid=1")
  log_warn("помилка з ", key, " усередині")
  log_info("encoded ", utils::URLencode(key, reserved = TRUE))
  txt <- paste(readLines(logfile, warn = FALSE), collapse = "\n")
  expect_false(grepl(key, txt, fixed = TRUE))
  expect_match(txt, "key=<redacted>")
  expect_equal(redact_secrets("{\"key\":\"abc\"}", character()), "{\"key\":\"<redacted>\"}")
})

test_that("джитер backoff детермінований і не зачіпає глобальний RNG", {
  http <- test_config(proc$url())$http
  set.seed(42); a <- runif(1)
  set.seed(42); d1 <- backoff_delay(2, http, "x"); d2 <- backoff_delay(2, http, "x"); b <- runif(1)
  expect_equal(d1, d2)
  expect_equal(a, b)
  expect_gt(backoff_delay(3, http, "x"), backoff_delay(1, http, "x") * 1.2)
})

test_that("Retry-After розбирається як секунди й ігнорує сміття", {
  expect_equal(parse_retry_after("7"), 7)
  expect_true(is.na(parse_retry_after("later")))
  expect_true(is.na(parse_retry_after(NULL)))
})
