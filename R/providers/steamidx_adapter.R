# Адаптер Steam Index API v1 (https://public-api.steamidx.com) та нормалізація до єдиної схеми.
# Авторизація виключно через Sys.getenv("STEAM_INDEX_API_KEY"); ключ не потрапляє в логи/UI/Git.
# Атрибуція провайдера за умовами Steam Index: "Data from Steam Index" (https://steamidx.com).

STEAMIDX_BASE_URL <- "https://public-api.steamidx.com"

steamidx_api_key <- function() {
  trimws(Sys.getenv("STEAM_INDEX_API_KEY", ""))
}

steamidx_has_key <- function() {
  nzchar(steamidx_api_key())
}

steamidx_auth_headers <- function() {
  k <- steamidx_api_key()
  if (!nzchar(k)) return(list())
  list(Authorization = paste("Bearer", k))
}

minor_to_major <- function(minor_val) {
  if (is.null(minor_val) || is.na(minor_val)) return(NA_real_)
  v <- suppressWarnings(as.numeric(minor_val))
  if (!is.finite(v)) NA_real_ else v / 100
}

parse_iso_utc <- function(x) {
  if (is.null(x) || !length(x)) return(as.POSIXct(character(0), tz = "UTC"))
  vals <- as.character(unlist(x))
  vals[!nzchar(vals)] <- NA_character_
  # Стандартизований ISO-8601 UTC ("2026-11-29T04:04:56.906Z")
  clean <- sub("\\.[0-9]+Z$", "Z", vals)
  as.POSIXct(clean, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

classify_price_state <- function(is_free, initial_minor, final_minor, discount_pct) {
  if (isTRUE(is_free)) return("free_to_play")
  if (is.na(initial_minor) && is.na(final_minor)) return("missing_price")
  if (!is.na(initial_minor) && initial_minor > 0 && !is.na(final_minor) && final_minor == 0) return("temporarily_free")
  if (!is.na(final_minor) && final_minor == 0 && (is.na(initial_minor) || initial_minor == 0)) return("free_to_play")
  "paid"
}

steamidx_call <- function(runtime, path, query = list(), ttl_seconds = 3600, bypass_cache = FALSE) {
  if (!steamidx_has_key()) {
    # Якщо ключа немає, дозволяємо лише роботу з раніше закешованих даних (offline/cached mode)
    ckey <- intel_cache_key("steamidx", path, query)
    hit <- intel_cache_get(ckey, cache_dir = runtime$cache_dir, ttl_seconds = ttl_seconds, allow_stale = TRUE)
    if (isTRUE(hit$hit)) {
      return(list(
        ok = TRUE, status = "cached_no_key", source = "steamidx", from_cache = TRUE,
        is_stale = isTRUE(hit$stale), fetched_utc = hit$fetched_utc,
        data = hit$data, error_code = "missing_api_key",
        message = "Ключ STEAM_INDEX_API_KEY не заданий; показано локальний кеш"
      ))
    }
    return(list(
      ok = FALSE, status = "missing_api_key", source = "steamidx", from_cache = FALSE,
      is_stale = FALSE, fetched_utc = NA_character_, data = NULL,
      error_code = "missing_api_key",
      message = "Не задано STEAM_INDEX_API_KEY у локальному .Renviron"
    ))
  }
  url <- paste0(STEAMIDX_BASE_URL, path)
  intel_http_get_json(
    runtime = runtime, provider = "steamidx", url = url,
    query = query, headers = steamidx_auth_headers(),
    ttl_seconds = ttl_seconds, bypass_cache = bypass_cache, cache_endpoint = path
  )
}

steamidx_usage <- function(runtime, bypass_cache = FALSE) {
  res <- steamidx_call(runtime, "/v1/usage", ttl_seconds = INTEL_CACHE_TTLS[["usage"]], bypass_cache = bypass_cache)
  if (!isTRUE(res$ok)) return(res)
  d <- res$data$data
  list(
    ok = TRUE, status = res$status, from_cache = res$from_cache, is_stale = res$is_stale,
    fetched_utc = res$fetched_utc,
    daily_limit = as.integer(d$dailyLimit %||% runtime$rate$steamidx$limit %||% 1440L),
    used = as.integer(d$used %||% NA_integer_),
    remaining = as.integer(d$remaining %||% runtime$rate$steamidx$remaining %||% NA_integer_),
    resets_at = d$resetsAt %||% NA_character_,
    key_label = d$key$name %||% NA_character_
  )
}

steamidx_search <- function(runtime, query_text, currency = "USD", limit = 25L, cursor = NULL) {
  q_clean <- trimws(as.character(query_text %||% ""))
  if (!nzchar(q_clean)) return(list(ok = TRUE, items = data.frame(), next_cursor = NULL, source = "steamidx"))
  qp <- list(q = q_clean, currency = toupper(currency), limit = as.integer(min(50L, max(1L, limit))))
  if (!is.null(cursor) && nzchar(cursor)) qp$cursor <- cursor
  res <- steamidx_call(runtime, "/v1/search", query = qp, ttl_seconds = INTEL_CACHE_TTLS[["search"]])
  if (!isTRUE(res$ok)) return(res)

  raw_items <- res$data$data %||% list()
  rows <- lapply(raw_items, function(it) {
    pr <- it$price %||% list()
    ini <- suppressWarnings(as.numeric(pr$initialPrice %||% NA_real_))
    fin <- suppressWarnings(as.numeric(pr$finalPrice %||% NA_real_))
    disc <- suppressWarnings(as.integer(pr$discountPercent %||% NA_integer_))
    data.frame(
      appid = as.integer(it$appId),
      name = as.character(it$name %||% ""),
      type = as.character(it$type %||% "unknown"),
      developer = as.character(it$developer %||% ""),
      release_year = as.integer(it$releaseYear %||% NA_integer_),
      current_players = as.numeric(it$currentPlayers %||% NA_real_),
      currency = if (!is.null(pr$currency) && nzchar(as.character(pr$currency))) toupper(as.character(pr$currency)) else if (identical(fin, 0) && identical(ini, 0)) toupper(currency) else NA_character_,
      initial_price = minor_to_major(ini),
      final_price = minor_to_major(fin),
      discount_percent = disc,
      price_state = classify_price_state(identical(fin, 0) && identical(ini, 0), ini, fin, disc),
      source = "steamidx",
      fetched_utc = res$fetched_utc,
      stringsAsFactors = FALSE
    )
  })
  df <- if (length(rows)) do.call(rbind, rows) else data.frame()
  list(
    ok = TRUE, status = res$status, from_cache = res$from_cache, is_stale = res$is_stale,
    fetched_utc = res$fetched_utc, source = "steamidx",
    items = df, next_cursor = res$data$meta$nextCursor %||% NULL
  )
}

steamidx_app_details <- function(runtime, app_id, bypass_cache = FALSE) {
  aid <- suppressWarnings(as.integer(app_id))
  if (is.na(aid) || aid <= 0L) return(list(ok = FALSE, status = "invalid_appid", message = "Некоректний AppID"))
  res <- steamidx_call(runtime, sprintf("/v1/apps/%d", aid), ttl_seconds = INTEL_CACHE_TTLS[["app"]], bypass_cache = bypass_cache)
  if (!isTRUE(res$ok)) return(res)
  d <- res$data$data
  if (is.null(d)) return(list(ok = FALSE, status = "no_data", message = "Відсутні дані гри в Steam Index"))

  rev <- d$reviews %||% list()
  pl <- d$players %||% list()
  plat <- d$platforms %||% list()
  meta <- d$metacritic %||% list()
  pos <- suppressWarnings(as.numeric(rev$positive %||% NA_real_))
  neg <- suppressWarnings(as.numeric(rev$negative %||% NA_real_))
  tot <- suppressWarnings(as.numeric(rev$total %||% NA_real_))
  pct <- suppressWarnings(as.numeric(rev$positivePercent %||% NA_real_))
  if (!is.finite(tot) || tot <= 0) {
    pct <- NA_real_
  } else if (is.na(pct) && is.finite(pos)) {
    pct <- round(100 * pos / tot, 2)
  }

  list(
    ok = TRUE, status = res$status, from_cache = res$from_cache, is_stale = res$is_stale,
    fetched_utc = res$fetched_utc, observed_utc = pl$updatedAt %||% d$updatedAt %||% res$fetched_utc,
    source = "steamidx",
    profile = list(
      appid = as.integer(d$appId %||% aid),
      name = as.character(d$name %||% ""),
      type = as.character(d$type %||% "unknown"),
      store_url = as.character(d$storeUrl %||% sprintf("https://store.steampowered.com/app/%d", aid)),
      steamidx_url = as.character(d$url %||% sprintf("https://steamidx.com/app/%d", aid)),
      header_image = as.character(d$headerImage %||% sprintf("https://shared.fastly.steamstatic.com/store_item_assets/steam/apps/%d/header.jpg", aid)),
      release_state = as.character(d$releaseState %||% NA_character_),
      release_date = as.character(d$releaseDate %||% NA_character_),
      coming_soon = isTRUE(d$comingSoon),
      is_free = isTRUE(d$isFree),
      short_description = sanitize_text_plain(d$shortDescription %||% ""),
      developers = unlist(d$developers %||% list(), use.names = FALSE),
      publishers = unlist(d$publishers %||% list(), use.names = FALSE),
      genres = unlist(d$genres %||% list(), use.names = FALSE),
      categories = unlist(d$categories %||% list(), use.names = FALSE),
      tags = vapply(d$tags %||% list(), function(t) as.character(t$name %||% ""), character(1)),
      platforms = list(windows = isTRUE(plat$windows), mac = isTRUE(plat$mac), linux = isTRUE(plat$linux)),
      steam_deck = as.character(d$steamDeck %||% NA_character_),
      controller_support = as.character(d$controllerSupport %||% NA_character_),
      metacritic_score = suppressWarnings(as.integer(meta$score %||% NA_integer_)),
      current_players = suppressWarnings(as.numeric(pl$current %||% NA_real_)),
      all_time_peak_players = suppressWarnings(as.numeric(pl$allTimePeak %||% NA_real_)),
      all_time_peak_at = as.character(pl$allTimePeakAt %||% NA_character_),
      total_reviews = tot,
      positive_reviews = pos,
      negative_reviews = neg,
      positive_percent = pct,
      review_summary = as.character(rev$summary %||% NA_character_),
      last_change_number = suppressWarnings(as.integer(d$lastChangeNumber %||% NA_integer_)),
      updated_at = as.character(d$updatedAt %||% NA_character_)
    )
  )
}

steamidx_current_prices <- function(runtime, app_id, currencies = c("USD", "UAH", "EUR"), bypass_cache = FALSE) {
  aid <- suppressWarnings(as.integer(app_id))
  if (is.na(aid) || aid <= 0L) return(list(ok = FALSE, status = "invalid_appid", df = data.frame()))
  rows <- list()
  statuses <- character()
  fetched <- NA_character_
  for (cur in unique(toupper(currencies))) {
    r <- steamidx_call(runtime, sprintf("/v1/apps/%d/prices", aid), query = list(currency = cur),
                       ttl_seconds = INTEL_CACHE_TTLS[["prices"]], bypass_cache = bypass_cache)
    statuses <- c(statuses, r$status)
    if (isTRUE(r$ok) && !is.null(r$data$data)) {
      fetched <- r$fetched_utc
      d <- r$data$data
      prs <- d$prices %||% list()
      if (length(prs)) {
        p0 <- prs[[1]]
        ini_m <- suppressWarnings(as.numeric(p0$initialPrice %||% NA_real_))
        fin_m <- suppressWarnings(as.numeric(p0$finalPrice %||% NA_real_))
        disc <- suppressWarnings(as.integer(p0$discountPercent %||% NA_integer_))
        rows[[length(rows) + 1L]] <- data.frame(
          appid = aid,
          currency = as.character(p0$currency %||% cur),
          is_free = isTRUE(d$isFree),
          initial_price = minor_to_major(ini_m),
          final_price = minor_to_major(fin_m),
          discount_percent = disc,
          price_state = classify_price_state(d$isFree, ini_m, fin_m, disc),
          discount_ends_at = as.character(p0$discountEndsAt %||% NA_character_),
          changed_at = as.character(p0$changedAt %||% NA_character_),
          source = "steamidx",
          fetched_utc = r$fetched_utc,
          stringsAsFactors = FALSE
        )
      } else if (isTRUE(d$isFree)) {
        rows[[length(rows) + 1L]] <- data.frame(
          appid = aid, currency = cur, is_free = TRUE, initial_price = 0, final_price = 0,
          discount_percent = 0L, price_state = "free_to_play", discount_ends_at = NA_character_,
          changed_at = NA_character_, source = "steamidx", fetched_utc = r$fetched_utc, stringsAsFactors = FALSE
        )
      }
    }
  }
  df <- if (length(rows)) do.call(rbind, rows) else data.frame()
  list(ok = nrow(df) > 0L, status = if (nrow(df) > 0L) "ok" else statuses[1] %||% "no_data",
       fetched_utc = fetched, df = df)
}

steamidx_batch_apps <- function(runtime, app_ids, currency = "USD") {
  ids <- unique(suppressWarnings(as.integer(app_ids)))
  ids <- ids[!is.na(ids) & ids > 0L]
  if (!length(ids)) return(list(ok = FALSE, status = "invalid_appid", df = data.frame()))
  q <- list(ids = paste(ids, collapse = ","), currency = toupper(currency), include = "peak24h")
  res <- steamidx_call(runtime, "/v1/apps", query = q, ttl_seconds = INTEL_CACHE_TTLS[["batch"]])
  if (!isTRUE(res$ok)) return(res)
  raw <- res$data$data %||% list()
  rows <- lapply(raw, function(it) {
    pl <- it$players %||% list()
    rv <- it$reviews %||% list()
    pr <- it$price %||% list()
    ini_m <- suppressWarnings(as.numeric(pr$initialPrice %||% NA_real_))
    fin_m <- suppressWarnings(as.numeric(pr$finalPrice %||% NA_real_))
    disc <- suppressWarnings(as.integer(pr$discountPercent %||% NA_integer_))
    data.frame(
      appid = as.integer(it$appId),
      name = as.character(it$name %||% ""),
      type = as.character(it$type %||% "unknown"),
      is_free = isTRUE(it$isFree),
      current_players = suppressWarnings(as.numeric(pl$current %||% NA_real_)),
      all_time_peak = suppressWarnings(as.numeric(pl$allTimePeak %||% NA_real_)),
      total_reviews = suppressWarnings(as.numeric(rv$total %||% NA_real_)),
      positive_percent = suppressWarnings(as.numeric(rv$positivePercent %||% NA_real_)),
      review_summary = as.character(rv$summary %||% NA_character_),
      currency = if (!is.null(pr$currency) && nzchar(as.character(pr$currency))) toupper(as.character(pr$currency)) else if (isTRUE(it$isFree)) toupper(currency) else NA_character_,
      initial_price = minor_to_major(ini_m),
      final_price = minor_to_major(fin_m),
      discount_percent = disc,
      price_state = classify_price_state(it$isFree, ini_m, fin_m, disc),
      observed_utc = as.character(pl$updatedAt %||% res$fetched_utc),
      fetched_utc = res$fetched_utc,
      source = "steamidx",
      stringsAsFactors = FALSE
    )
  })
  df <- if (length(rows)) do.call(rbind, rows) else data.frame()
  list(ok = TRUE, status = res$status, from_cache = res$from_cache, is_stale = res$is_stale,
       fetched_utc = res$fetched_utc, df = df)
}

steamidx_players_history <- function(runtime, app_id, range = "30d", bypass_cache = FALSE) {
  aid <- suppressWarnings(as.integer(app_id))
  if (is.na(aid) || aid <= 0L) return(list(ok = FALSE, status = "invalid_appid", df = data.frame()))
  req_range <- if (identical(range, "90d")) "1y" else if (range %in% c("24h", "7d", "30d", "1y", "all")) range else "30d"
  res <- steamidx_call(runtime, sprintf("/v1/apps/%d/players", aid), query = list(range = req_range),
                       ttl_seconds = INTEL_CACHE_TTLS[["players"]], bypass_cache = bypass_cache)
  if (!isTRUE(res$ok)) return(res)
  d <- res$data$data
  pts <- d$points %||% list()
  if (!length(pts)) {
    return(list(ok = TRUE, status = "empty_history", from_cache = res$from_cache, is_stale = res$is_stale,
                fetched_utc = res$fetched_utc, resolution = as.character(d$resolution %||% NA_character_),
                requested_range = range, current = d$current %||% NA_real_, peak = d$peak %||% NA_real_,
                all_time_peak = d$allTimePeak %||% NA_real_, df = data.frame()))
  }
  df <- data.frame(
    appid = aid,
    at_utc = parse_iso_utc(vapply(pts, function(p) as.character(p$at %||% NA_character_), character(1))),
    at_iso = vapply(pts, function(p) as.character(p$at %||% NA_character_), character(1)),
    players = vapply(pts, function(p) suppressWarnings(as.numeric(p$players %||% NA_real_)), numeric(1)),
    granularity = as.character(d$resolution %||% NA_character_),
    source = "steamidx",
    fetched_utc = res$fetched_utc,
    stringsAsFactors = FALSE
  )
  df <- df[!is.na(df$at_utc) & is.finite(df$players), , drop = FALSE]
  df <- df[order(df$at_utc), , drop = FALSE]
  if (identical(range, "90d") && nrow(df) > 0L) {
    cutoff <- Sys.time() - 90 * 86400
    df <- df[df$at_utc >= cutoff, , drop = FALSE]
  }
  list(
    ok = TRUE, status = if (nrow(df) > 0L) res$status else "empty_history",
    from_cache = res$from_cache, is_stale = res$is_stale, fetched_utc = res$fetched_utc,
    resolution = as.character(d$resolution %||% NA_character_), requested_range = range,
    current = suppressWarnings(as.numeric(d$current %||% NA_real_)),
    peak = suppressWarnings(as.numeric(d$peak %||% NA_real_)),
    all_time_peak = suppressWarnings(as.numeric(d$allTimePeak %||% NA_real_)),
    df = df
  )
}

steamidx_price_history <- function(runtime, app_id, currency = "USD", limit = 100L, bypass_cache = FALSE) {
  aid <- suppressWarnings(as.integer(app_id))
  if (is.na(aid) || aid <= 0L) return(list(ok = FALSE, status = "invalid_appid", df = data.frame()))
  cur <- toupper(currency)
  res <- steamidx_call(runtime, sprintf("/v1/apps/%d/prices/history", aid),
                       query = list(currency = cur, limit = as.integer(limit)),
                       ttl_seconds = INTEL_CACHE_TTLS[["prices_history"]], bypass_cache = bypass_cache)
  if (!isTRUE(res$ok)) return(res)
  d <- res$data$data
  chs <- d$changes %||% list()
  df <- if (length(chs)) {
    data.frame(
      appid = aid,
      at_utc = parse_iso_utc(vapply(chs, function(c) as.character(c$at %||% NA_character_), character(1))),
      at_iso = vapply(chs, function(c) as.character(c$at %||% NA_character_), character(1)),
      currency = as.character(d$currency %||% cur),
      initial_price = vapply(chs, function(c) minor_to_major(c$initialPrice), numeric(1)),
      final_price = vapply(chs, function(c) minor_to_major(c$finalPrice), numeric(1)),
      discount_percent = vapply(chs, function(c) suppressWarnings(as.integer(c$discountPercent %||% 0L)), integer(1)),
      source = "steamidx",
      fetched_utc = res$fetched_utc,
      stringsAsFactors = FALSE
    )
  } else data.frame()
  if (nrow(df) > 0L) {
    df <- df[!is.na(df$at_utc), , drop = FALSE]
    df <- df[order(df$at_utc), , drop = FALSE]
  }
  low <- d$lowest %||% list()
  list(
    ok = TRUE, status = if (nrow(df) > 0L) res$status else "empty_history",
    from_cache = res$from_cache, is_stale = res$is_stale, fetched_utc = res$fetched_utc,
    currency = as.character(d$currency %||% cur),
    lowest_price = minor_to_major(low$finalPrice),
    lowest_at = as.character(low$at %||% NA_character_),
    df = df
  )
}

steamidx_reviews_history <- function(runtime, app_id, bypass_cache = FALSE) {
  aid <- suppressWarnings(as.integer(app_id))
  if (is.na(aid) || aid <= 0L) return(list(ok = FALSE, status = "invalid_appid", df = data.frame()))
  res <- steamidx_call(runtime, sprintf("/v1/apps/%d/reviews/history", aid),
                       ttl_seconds = INTEL_CACHE_TTLS[["reviews_history"]], bypass_cache = bypass_cache)
  if (!isTRUE(res$ok)) return(res)
  d <- res$data$data
  pts <- d$points %||% list()
  df <- if (length(pts)) {
    pos <- vapply(pts, function(p) suppressWarnings(as.numeric(p$positive %||% NA_real_)), numeric(1))
    neg <- vapply(pts, function(p) suppressWarnings(as.numeric(p$negative %||% NA_real_)), numeric(1))
    tot <- vapply(pts, function(p) suppressWarnings(as.numeric(p$total %||% NA_real_)), numeric(1))
    data.frame(
      appid = aid,
      at_utc = parse_iso_utc(vapply(pts, function(p) as.character(p$at %||% NA_character_), character(1))),
      at_iso = vapply(pts, function(p) as.character(p$at %||% NA_character_), character(1)),
      total_reviews = tot,
      positive = pos,
      negative = neg,
      positive_share = ifelse(is.finite(tot) & tot > 0, pos / tot, NA_real_),
      source = "steamidx",
      fetched_utc = res$fetched_utc,
      stringsAsFactors = FALSE
    )
  } else data.frame()
  if (nrow(df) > 0L) {
    df <- df[!is.na(df$at_utc), , drop = FALSE]
    df <- df[order(df$at_utc), , drop = FALSE]
  }
  list(
    ok = TRUE, status = if (nrow(df) > 0L) res$status else "empty_history",
    from_cache = res$from_cache, is_stale = res$is_stale, fetched_utc = res$fetched_utc,
    df = df
  )
}

steamidx_changes <- function(runtime, app_id, limit = 50L, bypass_cache = FALSE) {
  aid <- suppressWarnings(as.integer(app_id))
  if (is.na(aid) || aid <= 0L) return(list(ok = FALSE, status = "invalid_appid", df = data.frame()))
  res <- steamidx_call(runtime, sprintf("/v1/apps/%d/changes", aid),
                       query = list(limit = as.integer(limit)),
                       ttl_seconds = INTEL_CACHE_TTLS[["changes"]], bypass_cache = bypass_cache)
  if (!isTRUE(res$ok)) return(res)
  chs <- res$data$data %||% list()
  df <- if (length(chs)) {
    paths <- vapply(chs, function(c) as.character(c$path %||% ""), character(1))
    ev_kind <- ifelse(
      grepl("^depots\\.", paths), "build_or_depot",
      ifelse(grepl("store_tags|genres|categories|name|description|deck", paths), "metadata_or_store", "config_or_other")
    )
    data.frame(
      appid = aid,
      change_number = vapply(chs, function(c) suppressWarnings(as.integer(c$changeNumber %||% NA_integer_)), integer(1)),
      at_utc = parse_iso_utc(vapply(chs, function(c) as.character(c$at %||% NA_character_), character(1))),
      at_iso = vapply(chs, function(c) as.character(c$at %||% NA_character_), character(1)),
      action = vapply(chs, function(c) as.character(c$action %||% ""), character(1)),
      path = paths,
      event_kind = ev_kind,
      source = "steamidx",
      fetched_utc = res$fetched_utc,
      stringsAsFactors = FALSE
    )
  } else data.frame()
  if (nrow(df) > 0L) {
    df <- df[!is.na(df$at_utc), , drop = FALSE]
    df <- df[order(df$at_utc, decreasing = TRUE), , drop = FALSE]
  }
  list(
    ok = TRUE, status = if (nrow(df) > 0L) res$status else "empty_history",
    from_cache = res$from_cache, is_stale = res$is_stale, fetched_utc = res$fetched_utc,
    df = df
  )
}
