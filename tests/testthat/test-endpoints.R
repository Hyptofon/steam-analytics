# Побудова запитів, розбір відповідей і проєкція полів. Дані — синтетичні (mock).

proc <- webfakes::local_app_process(mock_steam_app(), start = TRUE, .local_envir = teardown_env())
new_ctx <- function(...) virtual_context(test_config(proc$url(), ...))

test_that("запит відгуків (service): фільтри задані явно, languages — масив, ключа в URL немає", {
  cfg <- test_config(proc$url())
  rq <- reviews_request(cfg, 730, kind = "service")
  input <- jsonlite::fromJSON(rq$query$input_json, simplifyVector = FALSE)
  expect_equal(input$appid, 730)
  expect_equal(input$languages, list("all"))             # не рядок "all", а масив
  expect_equal(input$purchase_type, 1)
  expect_equal(input$review_type, 0)
  expect_true(input$filter_offtopic_activity)
  expect_equal(input$num_per_page, 0)
  expect_false("key" %in% names(rq$query))
  expect_match(rq$url, "IUserReviewsService/GetAppReviews/v1/$")
})

test_that("запит відгуків (legacy): коди переведено в рядкові значення", {
  cfg <- test_config(proc$url())
  rq <- reviews_request(cfg, 730, kind = "legacy")
  expect_match(rq$url, "/appreviews/730$")
  expect_equal(rq$query$purchase_type, "all")
  expect_equal(rq$query$language, "all")
  expect_equal(rq$query$review_type, "all")
  expect_equal(rq$query$filter, "recent")
})

test_that("варіант чутливості змінює лише вказані параметри", {
  cfg <- test_config(proc$url())
  v <- reviews_request(cfg, 1, variant = list(purchase_type = 0, filter_offtopic_activity = FALSE), kind = "service")
  input <- jsonlite::fromJSON(v$query$input_json)
  expect_equal(input$purchase_type, 0)
  expect_false(input$filter_offtopic_activity)
  expect_equal(input$review_type, 0)
})

test_that("розбір відгуків: нуль відгуків — справжній нуль, а не пропуск", {
  json <- list(response = list(query_summary = list(total_positive = 0, total_negative = 0, total_reviews = 0,
                                                    review_score = 0, review_score_desc = "No user reviews"), reviews = list()))
  p <- parse_review_summary(json, "service")
  expect_equal(p$state, "ok")
  expect_equal(p$summary$total_reviews, 0)
  expect_true(p$summary$consistent)
})

test_that("розбір відгуків: відсутні або від'ємні лічильники -> schema_error", {
  expect_equal(parse_review_summary(list(response = list(query_summary = list(total_positive = 3))), "service")$state, "schema_error")
  bad <- list(response = list(query_summary = list(total_positive = -1, total_negative = 2, total_reviews = 1)))
  expect_equal(parse_review_summary(bad, "service")$state, "schema_error")
  expect_equal(parse_review_summary(list(response = list()), "service")$state, "schema_error")
})

test_that("розбір відгуків: неузгоджена сума позначається, а не мовчки виправляється", {
  json <- list(response = list(query_summary = list(total_positive = 5, total_negative = 2, total_reviews = 9)))
  p <- parse_review_summary(json, "service")
  expect_equal(p$state, "ok")
  expect_false(p$summary$consistent)
})

test_that("гравці: result != 1 -> no_data (не нуль); відсутні поля -> schema_error", {
  expect_equal(parse_players(list(response = list(player_count = 5, result = 1)))$summary$player_count, 5)
  expect_equal(parse_players(list(response = list(result = 42)))$state, "no_data")
  expect_equal(parse_players(list(response = list(result = 1)))$state, "schema_error")
  expect_equal(parse_players(list(foo = 1))$state, "schema_error")
})

test_that("проєкція appdetails: безкоштовна гра без price_overview, платна — з ціною у центах", {
  free <- project_appdetails(synthetic_appdetails(100))     # 100 %% 5 == 0 -> безкоштовна
  paid <- project_appdetails(synthetic_appdetails(101))
  expect_true(free$is_free); expect_null(free$price_overview)
  expect_false(paid$is_free); expect_equal(paid$price_overview$currency, "USD")
  expect_true(paid$price_overview$initial >= paid$price_overview$final)
  expect_true(all(c("type", "name", "genres", "categories") %in% unlist(paid$fields_present)))
  # білий список: жодних описів чи медіа
  expect_false(any(c("detailed_description", "about_the_game", "screenshots", "movies", "header_image") %in% names(paid)))
})

test_that("кількість мов рахується без HTML і зірочок", {
  expect_equal(count_supported_languages("English<strong>*</strong>, French<strong>*</strong>, German<br><strong>*</strong>languages with full audio support"), 3L)
  expect_true(is.na(count_supported_languages(NULL)))
})

test_that("fetch_appdetails: нормальна гра, success=false, DLC, відсутні поля", {
  ctx <- new_ctx()
  ok <- fetch_appdetails(ctx, 101)
  expect_equal(ok$status, "ok"); expect_equal(ok$payload$type, "game"); expect_equal(ok$collected_at_utc, utc_iso(ctx$now_time()))
  nd <- fetch_appdetails(ctx, 900007)
  expect_equal(nd$status, "no_data"); expect_null(nd$payload)
  dlc <- fetch_appdetails(ctx, 900010)
  expect_equal(dlc$status, "ok"); expect_equal(dlc$payload$type, "dlc")       # відбір «лише ігри» — пізніше, в очищенні
  miss <- fetch_appdetails(ctx, 900009)
  expect_equal(miss$status, "ok"); expect_length(miss$payload$genres, 0); expect_null(miss$payload$release_date)
  nf <- fetch_appdetails(ctx, 900005)
  expect_equal(nf$status, "not_found")
})

test_that("fetch_appdetails: невідома структура -> schema_error", {
  expect_equal(parse_appdetails(list(`1` = list(foo = 1)), 1)$state, "schema_error")
  expect_equal(parse_appdetails(list(), 1)$state, "schema_error")
  expect_equal(parse_appdetails(list(`1` = list(success = TRUE, data = list(name = "x"))), 1)$state, "schema_error")
})

test_that("fetch_review_summary: обидва варіанти ендпоінта повертають однакові підсумки", {
  ctx <- new_ctx()
  a <- fetch_review_summary(ctx, 777, kind = "service")
  b <- fetch_review_summary(ctx, 777, kind = "legacy", source = "reviews_legacy")
  expect_equal(a$status, "ok"); expect_equal(b$status, "ok")
  expect_equal(a$payload$total_reviews, b$payload$total_reviews)
  expect_equal(a$payload$reviews_objects_returned, 0)
  expect_true(a$payload$consistent)
})

test_that("fetch_current_players: час спостереження записується, result=42 -> no_data", {
  ctx <- new_ctx()
  recs <- lapply(1:60, function(i) fetch_current_players(ctx, i * 7))
  st <- vapply(recs, function(r) r$status, character(1))
  expect_true(all(st %in% c("ok", "no_data")))
  expect_true(any(st == "ok"))
  expect_true(all(vapply(recs, function(r) nzchar(r$collected_at_utc), logical(1))))
})

test_that("каталог: сторінки за last_appid, унікальні впорядковані AppID, ключ обов'язковий", {
  ctx <- new_ctx()
  cat <- fetch_catalog(ctx, max_results = 200)
  expect_true(cat$complete)
  expect_gt(cat$pages, 1)
  expect_equal(nrow(cat$apps), 500)
  expect_false(is.unsorted(cat$apps$appid))
  expect_false(anyDuplicated(cat$apps$appid) > 0)
  ctx_nokey <- virtual_context(test_config(proc$url()), key = "")
  expect_error(fetch_catalog(ctx_nokey), "STEAM_API_KEY")
})

test_that("каталог без просування last_appid зупиняється, а не зациклюється", {
  ctx <- new_ctx()
  original <- parse_catalog_page
  assign("parse_catalog_page", function(json) {
    list(state = "ok", apps = data.frame(appid = 1L, name = "x", last_modified = 1, price_change_number = 1),
         have_more = TRUE, last_appid = 1)
  }, envir = globalenv())
  withr::defer(assign("parse_catalog_page", original, envir = globalenv()))
  expect_error(fetch_catalog(ctx, max_pages = 5), "не просувається")
})
