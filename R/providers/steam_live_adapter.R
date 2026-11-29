# Резервний адаптер офіційних інтерфейсів Steam Web API / Storefront API для поточних показників
# і санітизації зовнішніх текстових полів. Повторно використовує parse_appdetails, parse_players, parse_review_summary.

sanitize_text_plain <- function(x, max_chars = 600L) {
  if (is.null(x) || is.na(x) || !nzchar(as.character(x))) return("")
  s <- as.character(x)[1]
  s <- gsub("<[^>]+>", " ", s)
  s <- gsub("&amp;", "&", s, fixed = TRUE)
  s <- gsub("&lt;", "<", s, fixed = TRUE)
  s <- gsub("&gt;", ">", s, fixed = TRUE)
  s <- gsub("&quot;", "\"", s, fixed = TRUE)
  s <- gsub("&#39;|&apos;", "'", s)
  s <- trimws(gsub("[[:space:]]+", " ", s))
  if (nchar(s) > max_chars) paste0(substr(s, 1L, max_chars - 1L), "…") else s
}

# Резервне отримання поточних деталей гри напряму з Steam Storefront + Web API (без Steam Index ключа).
steam_live_fetch_profile <- function(runtime, app_id, cfg = NULL) {
  aid <- suppressWarnings(as.integer(app_id))
  if (is.na(aid) || aid <= 0L) return(list(ok = FALSE, status = "invalid_appid", message = "Некоректний AppID"))
  cfg <- cfg %||% load_config(file.path(runtime$root, "config", "collection.yml"))

  det_req <- details_request(cfg, aid)
  det_res <- intel_http_get_json(runtime, "steam_store", det_req$url, query = det_req$query,
                                 ttl_seconds = INTEL_CACHE_TTLS[["app"]], cache_endpoint = "/api/appdetails")
  if (!isTRUE(det_res$ok)) return(det_res)

  parsed_d <- parse_appdetails(det_res$data, aid)
  if (!identical(parsed_d$state, "ok")) {
    return(list(ok = FALSE, status = parsed_d$state, message = parsed_d$reason %||% "Гра недоступна в Steam Store"))
  }
  d <- parsed_d$data
  proj <- project_appdetails(d)

  # Поточний онлайн
  pl_req <- players_request(cfg, aid)
  pl_res <- intel_http_get_json(runtime, "steam_webapi", pl_req$url, query = pl_req$query,
                                ttl_seconds = INTEL_CACHE_TTLS[["players"]], cache_endpoint = "/ISteamUserStats/GetNumberOfCurrentPlayers")
  cur_pl <- NA_real_
  if (isTRUE(pl_res$ok)) {
    p_pl <- parse_players(pl_res$data)
    if (identical(p_pl$state, "ok")) cur_pl <- p_pl$summary$player_count
  }

  # Агрегати відгуків (лише числовий query_summary без завантаження текстів)
  rv_req <- reviews_request(cfg, aid, variant = list(num_per_page = 0L), kind = "legacy")
  rv_res <- intel_http_get_json(runtime, "steam_store_reviews", rv_req$url, query = rv_req$query,
                                ttl_seconds = INTEL_CACHE_TTLS[["app"]], cache_endpoint = paste0("/appreviews/", aid))
  tot_rev <- NA_real_; pos_rev <- NA_real_; neg_rev <- NA_real_; pos_pct <- NA_real_; rev_sum <- NA_character_
  if (isTRUE(rv_res$ok)) {
    p_rv <- parse_review_summary(rv_res$data, kind = "legacy")
    if (identical(p_rv$state, "ok")) {
      pos_rev <- p_rv$summary$total_positive
      neg_rev <- p_rv$summary$total_negative
      tot_rev <- p_rv$summary$total_reviews
      rev_sum <- p_rv$summary$review_score_desc
      if (is.finite(tot_rev) && tot_rev > 0) pos_pct <- round(100 * pos_rev / tot_rev, 2)
    }
  }

  po <- d$price_overview
  po_cur <- if (!is.null(po) && !is.null(po$currency) && nzchar(as.character(po$currency))) toupper(as.character(po$currency)) else NA_character_
  actual_cur <- if (!is.na(po_cur)) po_cur else if (isTRUE(proj$is_free)) "USD" else NA_character_
  ini_m <- if (!is.null(po)) suppressWarnings(as.numeric(po$initial %||% NA_real_)) else if (isTRUE(proj$is_free)) 0 else NA_real_
  fin_m <- if (!is.null(po)) suppressWarnings(as.numeric(po$final %||% NA_real_)) else if (isTRUE(proj$is_free)) 0 else NA_real_
  disc  <- if (!is.null(po)) suppressWarnings(as.integer(po$discount_percent %||% NA_integer_)) else if (isTRUE(proj$is_free)) 0L else NA_integer_

  p_df <- if (!is.na(actual_cur) || isTRUE(proj$is_free)) {
    data.frame(
      appid = aid, currency = actual_cur %||% "USD", is_free = isTRUE(proj$is_free),
      initial_price = minor_to_major(ini_m), final_price = minor_to_major(fin_m),
      discount_percent = disc, price_state = classify_price_state(proj$is_free, ini_m, fin_m, disc),
      discount_ends_at = NA_character_, changed_at = NA_character_,
      source = "steam_api", fetched_utc = det_res$fetched_utc, stringsAsFactors = FALSE
    )
  } else data.frame()

  list(
    ok = TRUE, status = det_res$status, from_cache = det_res$from_cache, is_stale = det_res$is_stale,
    fetched_utc = det_res$fetched_utc, observed_utc = det_res$fetched_utc, source = "steam_api",
    profile = list(
      appid = aid,
      name = as.character(proj$name %||% ""),
      type = as.character(proj$type %||% "game"),
      store_url = sprintf("https://store.steampowered.com/app/%d", aid),
      steamidx_url = sprintf("https://steamidx.com/app/%d", aid),
      header_image = as.character(d$header_image %||% sprintf("https://shared.fastly.steamstatic.com/store_item_assets/steam/apps/%d/header.jpg", aid)),
      release_state = if (isTRUE(proj$release_date$coming_soon)) "coming_soon" else "released",
      release_date = as.character(proj$release_date$date %||% NA_character_),
      coming_soon = isTRUE(proj$release_date$coming_soon),
      is_free = isTRUE(proj$is_free),
      short_description = sanitize_text_plain(d$short_description %||% ""),
      developers = unlist(proj$developers %||% list(), use.names = FALSE),
      publishers = unlist(proj$publishers %||% list(), use.names = FALSE),
      genres = vapply(proj$genres %||% list(), function(g) as.character(g$description %||% ""), character(1)),
      categories = vapply(proj$categories %||% list(), function(c) as.character(c$description %||% ""), character(1)),
      tags = character(0),
      platforms = list(
        windows = isTRUE(proj$platforms$windows),
        mac = isTRUE(proj$platforms$mac),
        linux = isTRUE(proj$platforms$linux)
      ),
      steam_deck = NA_character_,
      controller_support = NA_character_,
      metacritic_score = suppressWarnings(as.integer(d$metacritic$score %||% NA_integer_)),
      current_players = cur_pl,
      all_time_peak_players = NA_real_,
      all_time_peak_at = NA_character_,
      total_reviews = tot_rev,
      positive_reviews = pos_rev,
      negative_reviews = neg_rev,
      positive_percent = pos_pct,
      review_summary = rev_sum,
      last_change_number = NA_integer_,
      updated_at = det_res$fetched_utc
    ),
    prices_df = p_df
  )
}
