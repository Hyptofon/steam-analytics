# Профіль довільної гри Steam, аналітика гравців/цін/відгуків і синхронізована часова шкала подій.
# Розділяє зафіксовані дані вибірки та актуальні/історичні спостереження провайдерів.

fetch_game_intelligence_bundle <- function(runtime, app_id, snapshot_games = NULL,
                                           player_range = "30d", price_currency = "USD",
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

  # 1. Профіль гри: спочатку Steam Index, при відсутності ключа/мережі — Steam API
  prof_res <- steamidx_app_details(runtime, aid, bypass_cache = bypass_cache)
  if (!isTRUE(prof_res$ok)) {
    fb <- steam_live_fetch_profile(runtime, aid)
    if (isTRUE(fb$ok)) {
      prof_res <- fb
    }
  }

  # Якщо зовнішні джерела недоступні (повний offline без кешу), але гра є в зафіксованому snapshot:
  if (!isTRUE(prof_res$ok) && !is.null(snap_row)) {
    prof_res <- list(
      ok = TRUE, status = "snapshot_offline", from_cache = FALSE, is_stale = FALSE,
      fetched_utc = NA_character_, observed_utc = as.character(snap_row$collected_details_utc %||% ""),
      source = "research_snapshot",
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
        short_description = "Офлайн-профіль із зафіксованого дослідницького зрізу (розширений опис у snapshot не зберігався).",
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
        updated_at = as.character(snap_row$collected_details_utc %||% "")
      )
    )
  }

  if (!isTRUE(prof_res$ok)) {
    return(list(ok = FALSE, status = prof_res$status, message = prof_res$message %||% "Не вдалося отримати дані гри."))
  }

  # 2. Регіональні ціни + історія (Steam Index або частково Steam API / snapshot)
  cur_prices <- if (identical(prof_res$source, "steamidx")) {
    steamidx_current_prices(runtime, aid, currencies = unique(c(price_currency, currencies)))
  } else if (!is.null(prof_res$prices_df)) {
    list(ok = TRUE, status = prof_res$status, fetched_utc = prof_res$fetched_utc, df = prof_res$prices_df)
  } else {
    list(ok = FALSE, status = "offline", df = data.frame())
  }

  players_hist <- steamidx_players_history(runtime, aid, range = player_range)
  price_hist   <- steamidx_price_history(runtime, aid, currency = price_currency, limit = 100L)
  reviews_hist <- steamidx_reviews_history(runtime, aid)
  changes_hist <- steamidx_changes(runtime, aid, limit = 50L)

  list(
    ok = TRUE,
    appid = aid,
    in_research_sample = !is.null(snap_row),
    snapshot_row = snap_row,
    profile_res = prof_res,
    profile = prof_res$profile,
    current_prices = cur_prices,
    players_history = players_hist,
    price_history = price_hist,
    reviews_history = reviews_hist,
    changes_history = changes_hist
  )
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
      note = "Історичні дані онлайну недоступні (перевірте наявність ключа Steam Index API або локального кешу)."
    ))
  }
  df <- pl_res$df
  vals <- df$players[is.finite(df$players)]
  first_v <- vals[1]; last_v <- vals[length(vals)]
  pct_chg <- if (is.finite(first_v) && first_v > 0 && is.finite(last_v)) 100 * (last_v - first_v) / first_v else NA_real_
  list(
    available = TRUE,
    status = pl_res$status,
    current = pl_res$current %||% last_v,
    peak = max(vals, na.rm = TRUE),
    all_time_peak = pl_res$all_time_peak %||% NA_real_,
    min_val = min(vals, na.rm = TRUE),
    mean_sampled = mean(vals, na.rm = TRUE),
    pct_change = pct_chg,
    n_points = length(vals),
    resolution = pl_res$resolution %||% df$granularity[1],
    fetched_utc = pl_res$fetched_utc,
    is_stale = isTRUE(pl_res$is_stale),
    note = sprintf("Середнє обчислено як арифметичне по %d інтервальних точках (крок: %s). Поточний онлайн не є кількістю унікальних гравців за добу.",
                   length(vals), pl_res$resolution %||% "API")
  )
}

summarize_price_analytics <- function(ph_res, cur_prices_df, target_currency = "USD") {
  cur_row <- if (!is.null(cur_prices_df) && nrow(cur_prices_df) > 0L) {
    r <- cur_prices_df[cur_prices_df$currency == toupper(target_currency), , drop = FALSE]
    if (nrow(r) > 0L) r[1, , drop = FALSE] else cur_prices_df[1, , drop = FALSE]
  } else NULL

  if (is.null(ph_res) || !isTRUE(ph_res$ok) || is.null(ph_res$df) || nrow(ph_res$df) == 0L) {
    return(list(
      available = FALSE,
      status = ph_res$status %||% "unavailable",
      currency = toupper(target_currency),
      current_initial = if (!is.null(cur_row)) cur_row$initial_price else NA_real_,
      current_final = if (!is.null(cur_row)) cur_row$final_price else NA_real_,
      current_discount = if (!is.null(cur_row)) cur_row$discount_percent else NA_integer_,
      price_state = if (!is.null(cur_row)) cur_row$price_state else "missing_price",
      hist_min = NA_real_, hist_max = NA_real_,
      n_changes = 0L, n_sales = 0L, sale_share_events = NA_real_,
      note = "Історія цін для цієї гри/валюти порожня або недоступна."
    ))
  }

  df <- ph_res$df
  fin <- df$final_price[is.finite(df$final_price)]
  ini <- df$initial_price[is.finite(df$initial_price)]
  n_sales <- sum(df$discount_percent > 0, na.rm = TRUE)
  list(
    available = TRUE,
    status = ph_res$status,
    currency = ph_res$currency %||% toupper(target_currency),
    current_initial = if (!is.null(cur_row)) cur_row$initial_price else utils::tail(df$initial_price, 1),
    current_final = if (!is.null(cur_row)) cur_row$final_price else utils::tail(df$final_price, 1),
    current_discount = if (!is.null(cur_row)) cur_row$discount_percent else utils::tail(df$discount_percent, 1),
    price_state = if (!is.null(cur_row)) cur_row$price_state else "paid",
    hist_min = if (length(fin)) min(c(fin, ph_res$lowest_price), na.rm = TRUE) else ph_res$lowest_price,
    hist_min_at = ph_res$lowest_at %||% NA_character_,
    hist_max = if (length(ini)) max(ini, na.rm = TRUE) else NA_real_,
    n_changes = nrow(df),
    n_sales = n_sales,
    sale_share_events = if (nrow(df) > 0L) n_sales / nrow(df) else NA_real_,
    fetched_utc = ph_res$fetched_utc,
    is_stale = isTRUE(ph_res$is_stale),
    note = "Історичний мінімум і частота знижок пораховані виключно в межах доступних зафіксованих змін ціни."
  )
}

summarize_review_analytics <- function(rh_res, profile) {
  if (is.null(rh_res) || !isTRUE(rh_res$ok) || is.null(rh_res$df) || nrow(rh_res$df) == 0L) {
    return(list(
      available = FALSE,
      total = profile$total_reviews %||% NA_real_,
      positive = profile$positive_reviews %||% NA_real_,
      negative = profile$negative_reviews %||% NA_real_,
      positive_percent = profile$positive_percent %||% NA_real_,
      net_change_total = NA_real_,
      pct_delta_pos_share = NA_real_,
      n_points = 0L,
      note = "Часова історія відгуків недоступна; наведено останні доступні підсумкові значення."
    ))
  }
  df <- rh_res$df
  first_r <- df[1, , drop = FALSE]; last_r <- df[nrow(df), , drop = FALSE]
  net_tot <- last_r$total_reviews - first_r$total_reviews
  d_share <- if (is.finite(last_r$positive_share) && is.finite(first_r$positive_share)) {
    100 * (last_r$positive_share - first_r$positive_share)
  } else NA_real_

  list(
    available = TRUE,
    total = profile$total_reviews %||% last_r$total_reviews,
    positive = profile$positive_reviews %||% last_r$positive,
    negative = profile$negative_reviews %||% last_r$negative,
    positive_percent = profile$positive_percent %||% (100 * last_r$positive_share),
    net_change_total = net_tot,
    pct_delta_pos_share = d_share,
    period_start = first_r$at_iso,
    period_end = last_r$at_iso,
    n_points = nrow(df),
    fetched_utc = rh_res$fetched_utc,
    is_stale = isTRUE(rh_res$is_stale),
    note = "Чиста зміна за період є різницею агрегованих підсумкових значень між датами (не точною кількістю окремих нових відгуків)."
  )
}

# Синхронізована часова шкала подій (знижки/ціни + PICS зміни з розмежуванням білдів і метаданих).
build_game_timeline_events <- function(ph_res, ch_res, pl_res = NULL, rh_res = NULL) {
  ev_list <- list()
  if (!is.null(ph_res) && isTRUE(ph_res$ok) && nrow(ph_res$df) > 0L) {
    p <- ph_res$df
    ev_list[[length(ev_list) + 1L]] <- data.frame(
      at_utc = p$at_utc,
      at_iso = substr(p$at_iso, 1L, 19L),
      category = ifelse(p$discount_percent > 0, "Знижка / розпродаж", "Зміна ціни"),
      detail = sprintf("%s %.2f (було %.2f, знижка %d%%)", p$currency, p$final_price, p$initial_price, p$discount_percent),
      caveat = "Цінова подія Steam",
      stringsAsFactors = FALSE
    )
  }
  if (!is.null(ch_res) && isTRUE(ch_res$ok) && nrow(ch_res$df) > 0L) {
    ch <- ch_res$df
    # Групуємо зміни в межах одного change_number, щоб не засмічувати стрічку десятками полів одного коміту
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
