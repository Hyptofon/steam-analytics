# Профіль довільної гри Steam, аналітика гравців/цін/відгуків і синхронізована часова шкала подій.
# Підтримує ліниве завантаження розділів, сувору відповідність валют та метадані свіжості (provenance).

fetch_game_core <- function(runtime, app_id, snapshot_games = NULL,
                            currencies = c("USD", "UAH", "EUR"),
                            bypass_cache = FALSE) {
  aid <- suppressWarnings(as.integer(app_id))
  if (is.na(aid) || aid <= 0L) {
    return(list(ok = FALSE, status = "invalid_appid", message = "Некоректний ідентифікатор гри (AppID)."))
  }

  snap_row <- NULL
  if (!is.null(snapshot_games) && nrow(snapshot_games) > 0L) {
    m <- snapshot_games[snapshot_games$appid == aid, , drop = FALSE]
    if (nrow(m) > 0L) snap_row <- m[1, , drop = FALSE]
  }

  prof_res <- steamidx_app_details(runtime, aid, bypass_cache = bypass_cache)
  if (!isTRUE(prof_res$ok)) {
    fb <- steam_live_fetch_profile(runtime, aid)
    if (isTRUE(fb$ok)) prof_res <- fb
  }

  if (!isTRUE(prof_res$ok) && !is.null(snap_row)) {
    obs_u <- as.character(snap_row$collected_details_utc %||% NA_character_)
    usd_cur <- if (snap_row$price_status %in% c("paid", "free") || isTRUE(snap_row$is_free)) {
      data.frame(
        appid = aid, currency = "USD", is_free = isTRUE(snap_row$is_free),
        initial_price = suppressWarnings(as.numeric(snap_row$price_usd)),
        final_price = suppressWarnings(as.numeric(snap_row$price_final_usd)),
        discount_percent = suppressWarnings(as.integer(snap_row$discount_percent)),
        price_state = ifelse(isTRUE(snap_row$is_free), "free_to_play",
                             ifelse(is.na(snap_row$price_usd), "missing_price", "paid")),
        discount_ends_at = NA_character_, changed_at = NA_character_,
        source = "research_snapshot", fetched_utc = obs_u, stringsAsFactors = FALSE
      )
    } else data.frame()

    prof_res <- list(
      ok = TRUE, status = "snapshot_offline", from_cache = FALSE, is_stale = FALSE,
      fetched_utc = obs_u, observed_utc = obs_u,
      source = "research_snapshot",
      prices_df = usd_cur,
      profile = list(
        appid = aid,
        name = as.character(snap_row$name),
        type = as.character(snap_row$type %||% "game"),
        store_url = sprintf("https://store.steampowered.com/app/%d", aid),
        steamidx_url = sprintf("https://steamidx.com/app/%d", aid),
        header_image = sprintf("https://shared.fastly.steamstatic.com/store_item_assets/steam/apps/%d/header.jpg", aid),
        release_state = "released",
        release_date = as.character(snap_row$release_date),
        coming_soon = isTRUE(snap_row$coming_soon),
        is_free = isTRUE(snap_row$is_free),
        short_description = "Офлайн-профіль із зафіксованого дослідницького зрізу (не є живим запитом до API).",
        developers = if (!is.na(snap_row$developer_main)) snap_row$developer_main else character(0),
        publishers = if (!is.na(snap_row$publisher_main)) snap_row$publisher_main else character(0),
        genres = if (!is.na(snap_row$genres)) strsplit(snap_row$genres, ";", fixed = TRUE)[[1]] else character(0),
        categories = character(0),
        tags = character(0),
        platforms = list(
          windows = isTRUE(snap_row$platform_windows),
          mac = isTRUE(snap_row$platform_mac),
          linux = isTRUE(snap_row$platform_linux)
        ),
        steam_deck = NA_character_,
        controller_support = NA_character_,
        metacritic_score = NA_integer_,
        current_players = suppressWarnings(as.numeric(snap_row$current_players)),
        all_time_peak_players = NA_real_,
        all_time_peak_at = NA_character_,
        total_reviews = suppressWarnings(as.numeric(snap_row$total_reviews)),
        positive_reviews = suppressWarnings(as.numeric(snap_row$total_positive)),
        negative_reviews = suppressWarnings(as.numeric(snap_row$total_negative)),
        positive_percent = if (is.finite(snap_row$positive_share)) round(100 * snap_row$positive_share, 2) else NA_real_,
        review_summary = NA_character_,
        last_change_number = NA_integer_,
        updated_at = obs_u
      )
    )
  }

  if (!isTRUE(prof_res$ok)) {
    return(list(ok = FALSE, status = prof_res$status, message = prof_res$message %||% "Не вдалося отримати дані гри."))
  }

  cur_prices <- if (identical(prof_res$source, "steamidx")) {
    steamidx_current_prices(runtime, aid, currencies = unique(toupper(currencies)), bypass_cache = bypass_cache)
  } else if (!is.null(prof_res$prices_df) && nrow(prof_res$prices_df) > 0L) {
    list(ok = TRUE, status = prof_res$status, source = prof_res$source,
         fetched_utc = prof_res$fetched_utc, is_stale = isTRUE(prof_res$is_stale), df = prof_res$prices_df)
  } else {
    list(ok = FALSE, status = "unavailable", source = prof_res$source, df = data.frame())
  }

  list(
    ok = TRUE,
    appid = aid,
    in_research_sample = !is.null(snap_row),
    snapshot_row = snap_row,
    profile_res = prof_res,
    profile = prof_res$profile,
    current_prices = cur_prices
  )
}

fetch_game_intelligence_bundle <- function(runtime, app_id, snapshot_games = NULL,
                                           player_range = "30d", price_currency = "USD",
                                           currencies = c("USD", "UAH", "EUR"),
                                           bypass_cache = FALSE,
                                           sections = c("players", "prices", "reviews", "events")) {
  core <- fetch_game_core(
    runtime = runtime, app_id = app_id, snapshot_games = snapshot_games,
    currencies = unique(c(price_currency, currencies)), bypass_cache = bypass_cache
  )
  if (!isTRUE(core$ok)) return(core)

  aid <- core$appid
  sec <- tolower(as.character(sections))
  empty_res <- list(ok = FALSE, status = "not_loaded", df = data.frame())

  core$players_history <- if ("players" %in% sec) steamidx_players_history(runtime, aid, range = player_range, bypass_cache = bypass_cache) else empty_res
  core$price_history   <- if ("prices" %in% sec || "events" %in% sec) steamidx_price_history(runtime, aid, currency = price_currency, limit = 100L, bypass_cache = bypass_cache) else empty_res
  core$reviews_history <- if ("reviews" %in% sec) steamidx_reviews_history(runtime, aid, bypass_cache = bypass_cache) else empty_res
  core$changes_history <- if ("events" %in% sec) steamidx_changes(runtime, aid, limit = 50L, bypass_cache = bypass_cache) else empty_res
  core
}

summarize_player_analytics <- function(pl_res) {
  if (is.null(pl_res) || !isTRUE(pl_res$ok) || is.null(pl_res$df) || nrow(pl_res$df) == 0L) {
    return(list(
      available = FALSE,
      status = pl_res$status %||% "unavailable",
      current = pl_res$current %||% NA_real_,
      peak = pl_res$peak %||% NA_real_,
      all_time_peak = pl_res$all_time_peak %||% NA_real_,
      min_val = NA_real_,
      mean_sampled = NA_real_,
      pct_change = NA_real_,
      n_points = 0L,
      resolution = pl_res$resolution %||% NA_character_,
      fetched_utc = pl_res$fetched_utc %||% NA_character_,
      is_stale = isTRUE(pl_res$is_stale),
      note = "Історичні дані онлайну недоступні (перевірте наявність ключа Steam Index API або локального кешу)."
    ))
  }
  df <- pl_res$df
  vals <- df$players[is.finite(df$players)]
  if (!length(vals)) {
    return(list(available = FALSE, status = "empty_history", current = NA_real_, peak = NA_real_,
                all_time_peak = NA_real_, min_val = NA_real_, mean_sampled = NA_real_, pct_change = NA_real_,
                n_points = 0L, resolution = pl_res$resolution %||% NA_character_,
                fetched_utc = pl_res$fetched_utc %||% NA_character_, is_stale = isTRUE(pl_res$is_stale),
                note = "Немає валідних числових точок онлайну за період."))
  }
  first_v <- vals[1]; last_v <- vals[length(vals)]
  pct_chg <- if (is.finite(first_v) && first_v > 0 && is.finite(last_v)) 100 * (last_v - first_v) / first_v else NA_real_
  list(
    available = TRUE,
    status = pl_res$status,
    current = pl_res$current %||% last_v,
    peak = max(vals),
    all_time_peak = pl_res$all_time_peak %||% NA_real_,
    min_val = min(vals),
    mean_sampled = mean(vals),
    pct_change = pct_chg,
    n_points = length(vals),
    resolution = pl_res$resolution %||% df$granularity[1],
    fetched_utc = pl_res$fetched_utc %||% NA_character_,
    is_stale = isTRUE(pl_res$is_stale),
    note = sprintf("Середнє за %d інтервальними точками (%s · статус: %s · %s). Поточний онлайн не є DAU.",
                   length(vals), pl_res$resolution %||% "API",
                   if (isTRUE(pl_res$is_stale)) "stale cache" else pl_res$status %||% "ok",
                   pl_res$fetched_utc %||% "—")
  )
}

# Сувора відповідність цільовій валюті: ніколи не підмінює відсутню валюту ціною з іншого регіону!
summarize_price_analytics <- function(ph_res, cur_prices_df, target_currency = "USD") {
  t_cur <- toupper(target_currency)
  cur_row <- if (!is.null(cur_prices_df) && nrow(cur_prices_df) > 0L) {
    r <- cur_prices_df[!is.na(cur_prices_df$currency) & toupper(cur_prices_df$currency) == t_cur, , drop = FALSE]
    if (nrow(r) > 0L) r[1, , drop = FALSE] else NULL
  } else NULL

  cur_avail <- !is.null(cur_row)
  c_ini <- if (cur_avail) cur_row$initial_price else NA_real_
  c_fin <- if (cur_avail) cur_row$final_price else NA_real_
  c_dsc <- if (cur_avail) cur_row$discount_percent else NA_integer_
  c_st  <- if (cur_avail) cur_row$price_state else "unavailable_currency"

  if (is.null(ph_res) || !isTRUE(ph_res$ok) || is.null(ph_res$df) || nrow(ph_res$df) == 0L) {
    return(list(
      available = FALSE,
      current_available = cur_avail,
      status = ph_res$status %||% "unavailable",
      currency = t_cur,
      current_initial = c_ini,
      current_final = c_fin,
      current_discount = c_dsc,
      price_state = c_st,
      hist_min = NA_real_, hist_min_at = NA_character_, hist_max = NA_real_,
      last_hist_final = NA_real_, last_hist_at = NA_character_,
      n_changes = 0L, discounted_events = 0L, discounted_share_events = NA_real_,
      fetched_utc = if (cur_avail) as.character(cur_row$fetched_utc %||% NA_character_) else NA_character_,
      is_stale = isTRUE(ph_res$is_stale),
      note = if (!cur_avail) sprintf("Поточна ціна та історія для валюти %s недоступні у провайдера.", t_cur)
             else "Історія цін для цієї гри/валюти порожня або недоступна."
    ))
  }

  df <- ph_res$df
  fin <- df$final_price[is.finite(df$final_price)]
  ini <- df$initial_price[is.finite(df$initial_price)]
  low_cand <- c(fin, if (is.finite(ph_res$lowest_price %||% NA_real_)) ph_res$lowest_price else numeric(0))
  n_disc_ev <- sum(!is.na(df$discount_percent) & df$discount_percent > 0L)

  list(
    available = TRUE,
    current_available = cur_avail,
    status = ph_res$status,
    currency = ph_res$currency %||% t_cur,
    current_initial = c_ini,
    current_final = c_fin,
    current_discount = c_dsc,
    price_state = c_st,
    last_hist_final = utils::tail(df$final_price, 1),
    last_hist_at = utils::tail(df$at_iso, 1),
    hist_min = if (length(low_cand)) min(low_cand) else NA_real_,
    hist_min_at = ph_res$lowest_at %||% NA_character_,
    hist_max = if (length(ini)) max(ini) else NA_real_,
    n_changes = nrow(df),
    discounted_events = n_disc_ev,
    discounted_share_events = if (nrow(df) > 0L) n_disc_ev / nrow(df) else NA_real_,
    fetched_utc = ph_res$fetched_utc %||% NA_character_,
    is_stale = isTRUE(ph_res$is_stale),
    note = sprintf("Історичний мінімум і частка знижкових подій (%d із %d зафіксованих змін ціни; не дорівнює кількості окремих розпродажів). Статус: %s (%s).",
                   n_disc_ev, nrow(df), if (isTRUE(ph_res$is_stale)) "stale cache" else ph_res$status %||% "ok", ph_res$fetched_utc %||% "—")
  )
}

summarize_review_analytics <- function(rh_res, profile) {
  tot_p <- suppressWarnings(as.numeric(profile$total_reviews %||% NA_real_))
  pct_p <- if (is.finite(tot_p) && tot_p > 0) profile$positive_percent %||% NA_real_ else NA_real_
  if (is.null(rh_res) || !isTRUE(rh_res$ok) || is.null(rh_res$df) || nrow(rh_res$df) == 0L) {
    return(list(
      available = FALSE,
      status = rh_res$status %||% "unavailable",
      total = tot_p,
      positive = profile$positive_reviews %||% NA_real_,
      negative = profile$negative_reviews %||% NA_real_,
      positive_percent = pct_p,
      net_change_total = NA_real_,
      pct_delta_pos_share = NA_real_,
      n_points = 0L,
      fetched_utc = rh_res$fetched_utc %||% NA_character_,
      is_stale = isTRUE(rh_res$is_stale),
      note = "Часова історія відгуків недоступна; наведено останні доступні підсумкові значення профілю."
    ))
  }
  df <- rh_res$df
  first_r <- df[1, , drop = FALSE]; last_r <- df[nrow(df), , drop = FALSE]
  net_tot <- last_r$total_reviews - first_r$total_reviews
  d_share <- if (is.finite(last_r$positive_share) && is.finite(first_r$positive_share)) {
    100 * (last_r$positive_share - first_r$positive_share)
  } else NA_real_

  tot_out <- profile$total_reviews %||% last_r$total_reviews
  pct_out <- if (is.finite(tot_out %||% NA_real_) && tot_out > 0) {
    pct_p %||% (100 * last_r$positive_share)
  } else NA_real_

  list(
    available = TRUE,
    status = rh_res$status,
    total = tot_out,
    positive = profile$positive_reviews %||% last_r$positive,
    negative = profile$negative_reviews %||% last_r$negative,
    positive_percent = pct_out,
    net_change_total = net_tot,
    pct_delta_pos_share = d_share,
    period_start = first_r$at_iso,
    period_end = last_r$at_iso,
    n_points = nrow(df),
    fetched_utc = rh_res$fetched_utc %||% NA_character_,
    is_stale = isTRUE(rh_res$is_stale),
    note = sprintf("Чиста зміна (%s → %s) є різницею агрегованих підсумків. Статус: %s (%s).",
                   substr(first_r$at_iso, 1L, 10L), substr(last_r$at_iso, 1L, 10L),
                   if (isTRUE(rh_res$is_stale)) "stale cache" else rh_res$status %||% "ok",
                   rh_res$fetched_utc %||% "—")
  )
}

build_game_timeline_events <- function(ph_res, ch_res, pl_res = NULL, rh_res = NULL) {
  ev_list <- list()
  if (!is.null(ph_res) && isTRUE(ph_res$ok) && nrow(ph_res$df) > 0L) {
    p <- ph_res$df
    ev_list[[length(ev_list) + 1L]] <- data.frame(
      at_utc = p$at_utc,
      at_iso = substr(p$at_iso, 1L, 19L),
      category = ifelse(!is.na(p$discount_percent) & p$discount_percent > 0L, "Знижка / розпродаж", "Зміна ціни"),
      detail = sprintf("%s %.2f (було %.2f, знижка %s)", p$currency, p$final_price, p$initial_price,
                       ifelse(is.na(p$discount_percent), "—", paste0(p$discount_percent, "%"))),
      caveat = "Цінова подія Steam",
      stringsAsFactors = FALSE
    )
  }
  if (!is.null(ch_res) && isTRUE(ch_res$ok) && nrow(ch_res$df) > 0L) {
    ch <- ch_res$df
    cn_uniq <- unique(ch$change_number)
    cn_rows <- lapply(utils::head(cn_uniq, 30L), function(cn) {
      sub <- ch[ch$change_number == cn, , drop = FALSE]
      has_depot <- any(sub$event_kind == "build_or_depot")
      data.frame(
        at_utc = sub$at_utc[1],
        at_iso = substr(sub$at_iso[1], 1L, 19L),
        category = if (has_depot) "Оновлення білду / depot (PICS)" else "Зміна метаданих вітрини (PICS)",
        detail = sprintf("Change #%d · %d полів (%s)", cn, nrow(sub), paste(utils::head(unique(sub$path), 2L), collapse = ", ")),
        caveat = if (has_depot) "Може відповідати патчу або тестовій гілці" else "Лише метадані/теги — не є патчем",
        stringsAsFactors = FALSE
      )
    })
    ev_list[[length(ev_list) + 1L]] <- do.call(rbind, cn_rows)
  }

  out <- if (length(ev_list)) do.call(rbind, ev_list) else data.frame(
    at_utc = as.POSIXct(character(0), tz = "UTC"), at_iso = character(),
    category = character(), detail = character(), caveat = character(), stringsAsFactors = FALSE
  )
  if (nrow(out) > 0L) {
    out <- out[order(out$at_utc, decreasing = TRUE), , drop = FALSE]
    rownames(out) <- NULL
  }
  out
}
