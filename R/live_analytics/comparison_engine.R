# Механіка порівняння 2–5 довільно вибраних ігор (актуальні показники, спільна історія, індекс 100, детерміноване резюме).

COMPARISON_COLORS <- c("#C9F54A", "#7955E8", "#E87155", "#38BDF8", "#F59E0B")

# Вирівнювання часових рядів кількох ігор на спільному періоді без підміни пропусків нулями.
align_comparison_series <- function(series_list, value_col, range_days = NULL, normalize_base100 = FALSE) {
  valid_names <- names(series_list)
  non_empty <- list()
  for (nm in valid_names) {
    df <- series_list[[nm]]
    if (!is.null(df) && is.data.frame(df) && nrow(df) > 0L && value_col %in% names(df) && "at_utc" %in% names(df)) {
      sub <- df[!is.na(df$at_utc) & is.finite(df[[value_col]]), , drop = FALSE]
      if (nrow(sub) > 0L) {
        sub$day <- as.Date(sub$at_utc, tz = "UTC")
        # Агрегуємо добові середні/останні значення для порівнянної денної сітки, не вигадуючи пропущених днів
        agg <- stats::aggregate(sub[[value_col]], by = list(day = sub$day), FUN = mean, na.rm = TRUE)
        names(agg)[2] <- "value"
        agg$appid <- as.integer(nm)
        non_empty[[nm]] <- agg
      }
    }
  }

  if (length(non_empty) < 1L) {
    return(list(ok = FALSE, can_normalize = FALSE, reason = "Для жодної з вибраних ігор немає доступних історичних точок.",
                df = data.frame(), coverage = data.frame()))
  }

  cov_df <- do.call(rbind, lapply(names(non_empty), function(nm) {
    d <- non_empty[[nm]]
    data.frame(appid = as.integer(nm), start_date = min(d$day), end_date = max(d$day), n_days = nrow(d), stringsAsFactors = FALSE)
  }))

  # За бажанням обмежуємо останні N днів від найсвіжішої дати
  all_max <- max(cov_df$end_date)
  if (!is.null(range_days) && is.finite(range_days) && range_days > 0) {
    cutoff <- all_max - as.integer(range_days)
    for (nm in names(non_empty)) {
      non_empty[[nm]] <- non_empty[[nm]][non_empty[[nm]]$day >= cutoff, , drop = FALSE]
    }
    non_empty <- non_empty[vapply(non_empty, nrow, integer(1)) > 0L]
  }
  if (!length(non_empty)) {
    return(list(ok = FALSE, can_normalize = FALSE, reason = "У вибраному часовому вікні відсутні історичні дані.",
                df = data.frame(), coverage = cov_df))
  }

  # Спільна базова дата для індексу 100: перша дата, що існує в УСІХ активних ігор із ненульовим значенням
  common_days <- Reduce(intersect, lapply(non_empty, function(d) as.character(d$day[d$value > 0])))
  can_norm <- length(common_days) > 0L
  base_day <- if (can_norm) as.Date(min(common_days)) else as.Date(NA)

  out_rows <- list()
  for (nm in names(non_empty)) {
    d <- non_empty[[nm]]
    if (isTRUE(normalize_base100)) {
      if (!can_norm) {
        d$plot_value <- NA_real_
      } else {
        d <- d[d$day >= base_day, , drop = FALSE]
        b_val <- d$value[d$day == base_day][1]
        d$plot_value <- if (length(b_val) == 1L && is.finite(b_val) && b_val > 0) 100 * d$value / b_val else NA_real_
      }
    } else {
      d$plot_value <- d$value
    }
    out_rows[[nm]] <- d
  }
  comb <- do.call(rbind, out_rows)
  rownames(comb) <- NULL

  list(
    ok = TRUE,
    can_normalize = can_norm,
    base_date = base_day,
    reason = if (isTRUE(normalize_base100) && !can_norm) "Немає спільної дати з ненульовими даними для нормалізації (база = 100)." else "OK",
    df = comb,
    coverage = cov_df
  )
}

load_comparison_bundle <- function(runtime, app_ids, names_map = NULL, range = "30d", currency = "USD") {
  ids <- unique(suppressWarnings(as.integer(app_ids)))
  ids <- ids[!is.na(ids) & ids > 0L]
  if (length(ids) < 2L) {
    return(list(ok = FALSE, message = "Оберіть принаймні 2 гри (до 5 ігор) для порівняння."))
  }
  ids <- utils::head(ids, 5L)

  batch <- steamidx_batch_apps(runtime, ids, currency = currency)
  cur_df <- if (isTRUE(batch$ok) && nrow(batch$df) > 0L) batch$df else data.frame()

  # Резерв через Steam API, якщо batch недоступний або неповний
  missing_ids <- setdiff(ids, if (nrow(cur_df)) cur_df$appid else integer())
  if (length(missing_ids)) {
    fb_rows <- lapply(missing_ids, function(aid) {
      fb <- steam_live_fetch_profile(runtime, aid)
      if (!isTRUE(fb$ok)) return(NULL)
      p <- fb$profile
      pr <- fb$prices_df
      data.frame(
        appid = aid, name = p$name, type = p$type, is_free = p$is_free,
        current_players = p$current_players, all_time_peak = NA_real_,
        total_reviews = p$total_reviews, positive_percent = p$positive_percent,
        review_summary = p$review_summary %||% NA_character_,
        currency = "USD",
        initial_price = if (!is.null(pr) && nrow(pr)) pr$initial_price[1] else NA_real_,
        final_price = if (!is.null(pr) && nrow(pr)) pr$final_price[1] else NA_real_,
        discount_percent = if (!is.null(pr) && nrow(pr)) pr$discount_percent[1] else 0L,
        price_state = if (!is.null(pr) && nrow(pr)) pr$price_state[1] else "missing_price",
        observed_utc = fb$observed_utc, fetched_utc = fb$fetched_utc, source = fb$source,
        stringsAsFactors = FALSE
      )
    })
    fb_df <- do.call(rbind, Filter(Negate(is.null), fb_rows))
    if (!is.null(fb_df) && nrow(fb_df)) cur_df <- rbind(cur_df, fb_df)
  }

  # Якщо деякі ігри є у кеші/не знайдено назви — гарантуємо збереження порядку
  players_map <- stats::setNames(lapply(ids, function(aid) {
    r <- steamidx_players_history(runtime, aid, range = range)
    if (isTRUE(r$ok)) r$df else data.frame()
  }), as.character(ids))

  prices_map <- stats::setNames(lapply(ids, function(aid) {
    r <- steamidx_price_history(runtime, aid, currency = currency, limit = 100L)
    if (isTRUE(r$ok)) r$df else data.frame()
  }), as.character(ids))

  reviews_map <- stats::setNames(lapply(ids, function(aid) {
    r <- steamidx_reviews_history(runtime, aid)
    if (isTRUE(r$ok)) r$df else data.frame()
  }), as.character(ids))

  colors <- stats::setNames(COMPARISON_COLORS[seq_along(ids)], as.character(ids))
  list(
    ok = TRUE,
    app_ids = ids,
    colors = colors,
    currency = toupper(currency),
    range = range,
    current_df = cur_df,
    players_map = players_map,
    prices_map = prices_map,
    reviews_map = reviews_map
  )
}

# Коротке детерміноване аналітичне резюме без LLM.
build_comparison_summary <- function(bundle) {
  if (is.null(bundle) || !isTRUE(bundle$ok)) return(character(0))
  cd <- bundle$current_df
  if (is.null(cd) || nrow(cd) == 0L) {
    return("Актуальні дані порівняння наразі недоступні (немає підключення до API або кешованих записів).")
  }
  bullets <- character()

  # Найбільший поточний онлайн
  pl_ok <- cd[is.finite(cd$current_players), , drop = FALSE]
  if (nrow(pl_ok) >= 2L) {
    top_pl <- pl_ok[which.max(pl_ok$current_players), , drop = FALSE]
    bullets <- c(bullets, sprintf("Найвищий поточний онлайн: %s (%s гравців).",
                                  top_pl$name, format(round(top_pl$current_players), big.mark = " ", trim = TRUE)))
  } else {
    bullets <- c(bullets, "Порівняння онлайну неповне: менше 2 ігор мають активний лічильник гравців.")
  }

  # Найнижча поточна ціна у вибраній валюті
  pr_ok <- cd[is.finite(cd$final_price) & cd$currency == bundle$currency, , drop = FALSE]
  if (nrow(pr_ok) >= 2L) {
    low_pr <- pr_ok[which.min(pr_ok$final_price), , drop = FALSE]
    p_lbl <- if (isTRUE(low_pr$is_free) || low_pr$price_state == "free_to_play") "безкоштовна (F2P)" else sprintf("%s %.2f", low_pr$currency, low_pr$final_price)
    bullets <- c(bullets, sprintf("Найнижча поточна ціна (%s): %s — %s.", bundle$currency, low_pr$name, p_lbl))
  }

  # Найвища частка позитивних відгуків
  rv_ok <- cd[is.finite(cd$positive_percent), , drop = FALSE]
  if (nrow(rv_ok) >= 2L) {
    top_rv <- rv_ok[which.max(rv_ok$positive_percent), , drop = FALSE]
    bullets <- c(bullets, sprintf("Найвища частка позитивних відгуків: %s (%.1f%% із %s відгуків).",
                                  top_rv$name, top_rv$positive_percent, format(round(top_rv$total_reviews), big.mark = " ", trim = TRUE)))
  }

  # Відносна зміна онлайну за період
  deltas <- vapply(as.character(bundle$app_ids), function(id_s) {
    df <- bundle$players_map[[id_s]]
    if (is.null(df) || nrow(df) < 2L) return(NA_real_)
    v1 <- df$players[1]; v2 <- df$players[nrow(df)]
    if (!is.finite(v1) || v1 <= 0 || !is.finite(v2)) NA_real_ else 100 * (v2 - v1) / v1
  }, numeric(1))
  if (sum(is.finite(deltas)) >= 2L) {
    best_id <- names(which.max(deltas))
    best_nm <- cd$name[cd$appid == as.integer(best_id)][1] %||% paste0("App ", best_id)
    bullets <- c(bullets, sprintf("Найбільша відносна зміна онлайну за період: %s (%+.1f%%).", best_nm, max(deltas, na.rm = TRUE)))
  } else {
    bullets <- c(bullets, "Історичні ряди онлайну доступні не для всіх обраних ігор (потрібен ключ Steam Index API або довший запис історії).")
  }

  bullets
}
