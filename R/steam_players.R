# Поточна кількість гравців: ISteamUserStats/GetNumberOfCurrentPlayers.
# Це МОМЕНТАЛЬНИЙ показник на час запиту (collected_at_utc), а не загальна кількість гравців,
# не піковий онлайн, не середній онлайн і не кількість проданих копій.

players_request <- function(cfg, appid) {
  list(url = steam_url(cfg, "web_api", cfg$players$endpoint), query = list(appid = as.integer(appid)))
}

# result == 1 — успіх; інший код (напр. немає статистики) — "no_data", а не нуль гравців.
parse_players <- function(json) {
  resp <- json$response
  if (is.null(resp) || !is.list(resp) || is.null(resp$result)) {
    return(list(state = "schema_error", reason = "немає response$result"))
  }
  if (!identical(as.integer(resp$result), 1L)) {
    return(list(state = "no_data", reason = paste0("result=", resp$result)))
  }
  n <- as_count(resp$player_count)
  if (is.na(n)) return(list(state = "schema_error", reason = "result=1, але player_count відсутній або некоректний"))
  list(state = "ok", summary = list(player_count = n))
}

fetch_current_players <- function(ctx, appid) {
  rq <- players_request(ctx$cfg, appid)
  r <- steam_get(ctx, "players", rq$url, rq$query, salt = as.character(appid))
  at <- utc_iso(ctx$now_time())
  rec <- list(appid = as.integer(appid), source = "players", http_status = r$http_status, attempts = r$attempts,
              collected_at_utc = at, status = r$status, reason = NA_character_, payload = NULL)
  if (r$status != "ok") { rec$reason <- r$error; return(rec) }
  p <- parse_players(r$json)
  rec$status <- p$state
  if (p$state == "ok") rec$payload <- p$summary else rec$reason <- p$reason
  rec
}
