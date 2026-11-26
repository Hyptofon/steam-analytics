# Глобальні відсотки досягнень — НЕОБОВ'ЯЗКОВЕ джерело (§7.5): у головному зборі вимкнене
# (config: achievements.collect_in_main_run = false). Використовується probe для оцінки доступності.
# Зберігаємо лише кількість досягнень і підсумок розподілу, не назви.

achievements_request <- function(cfg, appid) {
  list(url = steam_url(cfg, "web_api", cfg$achievements$endpoint), query = list(gameid = as.integer(appid)))
}

parse_achievements <- function(json) {
  ap <- json$achievementpercentages
  if (is.null(ap) || !is.list(ap)) return(list(state = "schema_error", reason = "немає achievementpercentages"))
  items <- ap$achievements %||% list()
  pct <- suppressWarnings(as.numeric(vapply(items, function(a) as.character(a$percent %||% NA), character(1))))
  list(state = "ok", summary = list(n_achievements = length(items),
                                    median_percent = if (length(pct)) stats::median(pct, na.rm = TRUE) else NA_real_))
}

fetch_achievements <- function(ctx, appid) {
  rq <- achievements_request(ctx$cfg, appid)
  r <- steam_get(ctx, "achievements", rq$url, rq$query, salt = as.character(appid))
  rec <- list(appid = as.integer(appid), source = "achievements", http_status = r$http_status, attempts = r$attempts,
              collected_at_utc = utc_iso(ctx$now_time()), status = r$status, reason = NA_character_, payload = NULL)
  if (r$status != "ok") { rec$reason <- r$error; return(rec) }
  p <- parse_achievements(r$json)
  rec$status <- p$state
  if (p$state == "ok") rec$payload <- p$summary else rec$reason <- p$reason
  rec
}
