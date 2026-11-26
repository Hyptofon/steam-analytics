# Відгуки: лише агрегати рівня гри (query_summary). Тексти відгуків, ідентифікатори авторів
# та історії гравців НЕ зберігаються: відповідь розбирається в пам'яті й відкидається.
#
# Пріоритет — IUserReviewsService/GetAppReviews (параметри в input_json).
# Застарілий store.steampowered.com/appreviews/<appid> лишається як контрольний варіант.
# Значення за замовчуванням цього API (лише англійська, лише Steam-покупки, фільтр off-topic)
# змінюють підрахунок, тому всі фільтри задаються явно (config/collection.yml, розділ reviews).

legacy_codes <- list(
  purchase_type = c(`0` = "steam", `1` = "all", `2` = "non_steam_purchase"),
  review_type = c(`0` = "all", `1` = "positive", `2` = "negative"),
  filter = c(`0` = "all", `1` = "recent", `2` = "updated", `3` = "funny")
)

reviews_settings <- function(cfg, variant = list(), kind = cfg$reviews$endpoint_kind) {
  base <- cfg$reviews[c("languages", "purchase_type", "filter_offtopic_activity", "review_type", "filter", "num_per_page")]
  for (nm in names(variant)) base[[nm]] <- variant[[nm]]
  base$kind <- kind
  base
}

reviews_request <- function(cfg, appid, variant = list(), kind = cfg$reviews$endpoint_kind) {
  s <- reviews_settings(cfg, variant, kind)
  if (identical(kind, "service")) {
    input <- list(appid = as.integer(appid), filter = as.integer(s$filter), languages = as.list(s$languages),
                  review_type = as.integer(s$review_type), purchase_type = as.integer(s$purchase_type),
                  num_per_page = as.integer(s$num_per_page), cursor = "*",
                  filter_offtopic_activity = isTRUE(s$filter_offtopic_activity))
    list(url = steam_url(cfg, "web_api", cfg$reviews$service_endpoint),
         query = list(input_json = to_json(input)))
  } else {
    list(url = paste0(steam_url(cfg, "store", cfg$reviews$legacy_endpoint), as.integer(appid)),
         query = list(json = 1, filter = legacy_codes$filter[[as.character(s$filter)]],
                      language = paste(s$languages, collapse = ","),
                      review_type = legacy_codes$review_type[[as.character(s$review_type)]],
                      purchase_type = legacy_codes$purchase_type[[as.character(s$purchase_type)]],
                      num_per_page = as.integer(s$num_per_page),
                      filter_offtopic_activity = if (isTRUE(s$filter_offtopic_activity)) 1L else 0L))
  }
}

as_count <- function(x) {
  if (is.null(x)) return(NA_real_)
  v <- suppressWarnings(as.numeric(x))
  if (length(v) != 1L || is.na(v) || v < 0 || v != floor(v)) NA_real_ else v
}

# Розбір відповіді обох варіантів. Підсумкові поля обов'язкові; 0 відгуків — справжній нуль.
parse_review_summary <- function(json, kind) {
  body <- if (identical(kind, "service")) json$response else json
  if (identical(kind, "legacy") && !is.null(json$success) && !identical(as.integer(json$success), 1L)) {
    return(list(state = "no_data", reason = "success != 1"))
  }
  qs <- body$query_summary
  if (is.null(qs) || !is.list(qs)) return(list(state = "schema_error", reason = "немає query_summary"))
  pos <- as_count(qs$total_positive); neg <- as_count(qs$total_negative); tot <- as_count(qs$total_reviews)
  if (is.na(pos) || is.na(neg) || is.na(tot)) {
    return(list(state = "schema_error", reason = "відсутні або некоректні total_positive/total_negative/total_reviews"))
  }
  list(state = "ok",
       summary = list(total_positive = pos, total_negative = neg, total_reviews = tot,
                      consistent = isTRUE(all.equal(pos + neg, tot)),
                      review_score = as_count(qs$review_score),
                      review_score_desc = qs$review_score_desc %||% NA_character_,
                      total_matching = as_count(body$total_matching),
                      reviews_objects_returned = length(body$reviews %||% list())))
}

fetch_review_summary <- function(ctx, appid, variant = list(), kind = ctx$cfg$reviews$endpoint_kind,
                                 source = "reviews") {
  rq <- reviews_request(ctx$cfg, appid, variant, kind)
  r <- steam_get(ctx, source, rq$url, rq$query, salt = as.character(appid))
  at <- utc_iso(ctx$now_time())
  rec <- list(appid = as.integer(appid), source = source, http_status = r$http_status, attempts = r$attempts,
              collected_at_utc = at, status = r$status, reason = NA_character_, payload = NULL,
              endpoint_kind = kind)
  if (r$status != "ok") { rec$reason <- r$error; return(rec) }
  p <- parse_review_summary(r$json, kind)
  rec$status <- p$state
  if (p$state == "ok") rec$payload <- p$summary else rec$reason <- p$reason
  rec
}
