# Механіка порівняння 2–5 довільно вибраних ігор:
# - окрема семантика агрегації (Players mean, Prices last/step, Reviews last, Positive share last);
# - спільний часовий фільтр range_days і чесні пропуски;
# - стабільні кольори за AppID;
# - порівняння динаміки лише на спільному періоді дат.

COMPARISON_COLORS <- c("#C9F54A", "#7955E8", "#E87155", "#38BDF8", "#F59E0B")

assign_comparison_colors <- function(app_ids, existing_map = NULL) {
  ids_chr <- as.character(unique(suppressWarnings(as.integer(app_ids))))
  ids_chr <- ids_chr[!is.na(ids_chr)]
  if (!length(ids_chr)) return(character(0))
  out <- stats::setNames(character(length(ids_chr)), ids_chr)
  used <- character(0)
  if (!is.null(existing_map) && length(existing_map)) {
    for (id in ids_chr) {
      if (id %in% names(existing_map) && nzchar(existing_map[[id]])) {
        out[[id]] <- existing_map[[id]]
        used <- c(used, existing_map[[id]])
      }
    }
  }
  for (id in ids_chr) {
    if (!nzchar(out[[id]])) {
      avail <- setdiff(COMPARISON_COLORS, used)
      col <- if (length(avail)) avail[1] else COMPARISON_COLORS[((which(ids_chr == id) - 1L) %% length(COMPARISON_COLORS)) + 1L]
      out[[id]] <- col
      used <- c(used, col)
    }
  }
  out
}

range_to_days <- function(range) {
  switch(
    tolower(as.character(range %||% "30d")),
    "24h" = 1L,
    "7d"  = 7L,
    "30d" = 30L,
    "90d" = 90L,
    "1y"  = 365L,
    "all" = NULL,
    30L
  )
}

# Вирівнювання часових рядів за семантикою показника без змішування різних періодів і без підміни пропусків нулями.
align_comparison_series <- function(series_list, value_col, range_days = NULL, normalize_base100 = FALSE,
                                    metric_type = c("players", "price", "reviews", "positive_share"),
                                    carry_forward_price = FALSE, ref_end_date = NULL) {
  metric_type <- match.arg(metric_type)
  valid_names <- names(series_list)
  use_range <- !is.null(range_days) && is.finite(range_days) && range_days > 0
  ref_max <- if (!is.null(ref_end_date)) as.Date(ref_end_date, tz = "UTC") else as.Date(Sys.time(), tz = "UTC")
  cutoff <- if (use_range) ref_max - as.integer(range_days) else as.Date(-Inf, origin = "1970-01-01")

  agg_method <- switch(
    metric_type,
    players = "daily_mean",
    price = "step_last",
    reviews = "daily_last",
    positive_share = "daily_last_ratio"
  )

  non_empty <- list()
  cov_rows <- list()

  for (nm in valid_names) {
    df <- series_list[[nm]]
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L || !"at_utc" %in% names(df)) next

    # Для positive_share віддаємо пріоритет розрахунку з позитивних/загальних відгуків (0 відгуків -> NA, не 0% чи 100%!)
    vals <- if (identical(metric_type, "positive_share") && all(c("positive", "total_reviews") %in% names(df))) {
      ifelse(is.finite(df$total_reviews) & df$total_reviews > 0 & is.finite(df$positive),
             100 * df$positive / df$total_reviews, NA_real_)
    } else if (identical(metric_type, "positive_share") && "total_reviews" %in% names(df)) {
      ifelse(is.finite(df$total_reviews) & df$total_reviews > 0 & is.finite(df[[value_col]]),
             suppressWarnings(as.numeric(df[[value_col]])), NA_real_)
    } else if (value_col %in% names(df)) {
      suppressWarnings(as.numeric(df[[value_col]]))
    } else rep(NA_real_, nrow(df))

    keep <- !is.na(df$at_utc) & is.finite(vals)
    if (!any(keep)) next
    sub <- data.frame(
      at_utc = df$at_utc[keep],
      val = vals[keep],
      stringsAsFactors = FALSE
    )
    sub <- sub[order(sub$at_utc), , drop = FALSE]
    sub$day <- as.Date(sub$at_utc, tz = "UTC")

    # Денна агрегація строго за семантикою показника (ціна та відгуки ніколи не усереднюються!)
    if (identical(metric_type, "players")) {
      agg <- stats::aggregate(sub$val, by = list(day = sub$day), FUN = mean, na.rm = TRUE)
    } else {
      # Беремо останнє за часом (хронологічне) спостереження дня
      agg <- stats::aggregate(sub$val, by = list(day = sub$day), FUN = function(z) z[length(z)])
    }
    names(agg)[2] <- "value"
    agg$appid <- as.integer(nm)
    agg <- agg[order(agg$day), , drop = FALSE]

    carried <- FALSE
    if (use_range) {
      in_win <- agg[agg$day >= cutoff & agg$day <= ref_max, , drop = FALSE]
      pre_win <- agg[agg$day < cutoff, , drop = FALSE]
      if (identical(metric_type, "price") && isTRUE(carry_forward_price) && nrow(pre_win) > 0L) {
        # Переносимо останню відому до-віконну ціну лише на старт вікна (без штучного продовження до сьогодні за відсутності підтвердження)
        last_pre <- pre_win[nrow(pre_win), , drop = FALSE]
        if (nrow(in_win) == 0L || min(in_win$day) > cutoff) {
          last_pre$day <- cutoff
          in_win <- rbind(last_pre, in_win)
          carried <- TRUE
        }
      }
      agg <- in_win
    }

    if (nrow(agg) > 0L) {
      non_empty[[nm]] <- agg
      cov_rows[[nm]] <- data.frame(
        appid = as.integer(nm),
        start_date = min(agg$day),
        end_date = max(agg$day),
        n_days = nrow(agg),
        carried_from_prewindow = carried,
        stringsAsFactors = FALSE
      )
    }
  }

  cov_df <- if (length(cov_rows)) do.call(rbind, cov_rows) else data.frame()
  if (length(non_empty) < 1L) {
    return(list(
      ok = FALSE, can_normalize = FALSE, agg_method = agg_method,
      reason = "У вибраному часовому вікні відсутні історичні дані для вибраних ігор.",
      df = data.frame(), coverage = cov_df
    ))
  }

  # База 100 лише від першої спільної ненульової дати; для порівняння >=2 ігор вимагаємо >=2 ігор із даними
  n_req <- length(series_list)
  common_days <- Reduce(intersect, lapply(non_empty, function(d) as.character(d$day[is.finite(d$value) & d$value > 0])))
  need_multi_for_idx <- isTRUE(normalize_base100) && n_req >= 2L && length(non_empty) < 2L
  can_norm <- length(common_days) > 0L && length(non_empty) >= 1L && !need_multi_for_idx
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

    # Вставляємо NA-розриви для лінійних рядів при великих пропусках (>3 днів), щоб не з'єднувати порожнечі суцільною лінією
    if (!identical(metric_type, "price") && nrow(d) > 1L) {
      d <- d[order(d$day), , drop = FALSE]
      diffs <- as.numeric(diff(d$day))
      gap_idx <- which(diffs > 3)
      if (length(gap_idx)) {
        expanded <- list()
        for (k in seq_len(nrow(d))) {
          expanded[[length(expanded) + 1L]] <- d[k, , drop = FALSE]
          if (k %in% gap_idx) {
            br <- d[k, , drop = FALSE]
            br$day <- d$day[k] + 1L
            br$value <- NA_real_
            br$plot_value <- NA_real_
            expanded[[length(expanded) + 1L]] <- br
          }
        }
        d <- do.call(rbind, expanded)
      }
    }
    out_rows[[nm]] <- d
  }
  comb <- do.call(rbind, out_rows)
  rownames(comb) <- NULL

  reason_msg <- if (need_multi_for_idx) {
    sprintf("Для індексованого порівняння (база = 100) потрібні дані щонайменше для 2 ігор; наразі історія є лише для %d із %d вибраних.",
            length(non_empty), n_req)
  } else if (isTRUE(normalize_base100) && !can_norm) {
    "Немає спільної дати з ненульовими даними для нормалізації (база = 100)."
  } else "OK"

  list(
    ok = TRUE,
    can_normalize = can_norm,
    base_date = base_day,
    agg_method = agg_method,
    n_available = length(non_empty),
    n_requested = n_req,
    reason = reason_msg,
    df = comb,
    coverage = cov_df
  )
}

load_comparison_bundle <- function(runtime, app_ids, range = "30d", currency = "USD", color_map = NULL) {
  ids <- unique(suppressWarnings(as.integer(app_ids)))
  ids <- ids[!is.na(ids) & ids > 0L]
  if (length(ids) < 2L) {
    return(list(ok = FALSE, message = "Оберіть принаймні 2 гри (до 5 ігор) для порівняння."))
  }
  ids <- utils::head(ids, 5L)

  batch <- steamidx_batch_apps(runtime, ids, currency = currency)
  cur_df <- if (isTRUE(batch$ok) && nrow(batch$df) > 0L) batch$df else data.frame()
  if (nrow(cur_df) > 0L) {
    cur_df$is_stale <- isTRUE(batch$is_stale)
  }

  # Резерв через Steam API для відсутніх у batch AppID (без підміни фактичної валюти джерела!)
  missing_ids <- setdiff(ids, if (nrow(cur_df)) cur_df$appid else integer())
  if (length(missing_ids)) {
    fb_rows <- lapply(missing_ids, function(aid) {
      fb <- steam_live_fetch_profile(runtime, aid)
      if (!isTRUE(fb$ok)) return(NULL)
      p <- fb$profile
      pr <- fb$prices_df
      has_pr <- !is.null(pr) && nrow(pr) > 0L
      data.frame(
        appid = aid, name = p$name, type = p$type, is_free = p$is_free,
        current_players = p$current_players, all_time_peak = NA_real_,
        total_reviews = p$total_reviews, positive_percent = p$positive_percent,
        review_summary = p$review_summary %||% NA_character_,
        currency = if (has_pr) as.character(pr$currency[1]) else NA_character_,
        initial_price = if (has_pr) pr$initial_price[1] else NA_real_,
        final_price = if (has_pr) pr$final_price[1] else NA_real_,
        discount_percent = if (has_pr) pr$discount_percent[1] else NA_integer_,
        price_state = if (has_pr) pr$price_state[1] else "missing_price",
        observed_utc = fb$observed_utc, fetched_utc = fb$fetched_utc, source = fb$source,
        is_stale = isTRUE(fb$is_stale),
        stringsAsFactors = FALSE
      )
    })
    fb_df <- do.call(rbind, Filter(Negate(is.null), fb_rows))
    if (!is.null(fb_df) && nrow(fb_df)) cur_df <- rbind(cur_df, fb_df)
  }

  players_meta <- list(); prices_meta <- list(); reviews_meta <- list()
  players_map <- stats::setNames(lapply(ids, function(aid) {
    r <- steamidx_players_history(runtime, aid, range = range)
    players_meta[[as.character(aid)]] <<- list(ok = isTRUE(r$ok), status = r$status, fetched_utc = r$fetched_utc %||% NA_character_, is_stale = isTRUE(r$is_stale))
    if (isTRUE(r$ok)) r$df else data.frame()
  }), as.character(ids))

  prices_map <- stats::setNames(lapply(ids, function(aid) {
    r <- steamidx_price_history(runtime, aid, currency = currency, limit = 100L)
    prices_meta[[as.character(aid)]] <<- list(ok = isTRUE(r$ok), status = r$status, fetched_utc = r$fetched_utc %||% NA_character_, is_stale = isTRUE(r$is_stale))
    if (isTRUE(r$ok)) r$df else data.frame()
  }), as.character(ids))

  reviews_map <- stats::setNames(lapply(ids, function(aid) {
    r <- steamidx_reviews_history(runtime, aid)
    reviews_meta[[as.character(aid)]] <<- list(ok = isTRUE(r$ok), status = r$status, fetched_utc = r$fetched_utc %||% NA_character_, is_stale = isTRUE(r$is_stale))
    if (isTRUE(r$ok)) r$df else data.frame()
  }), as.character(ids))

  # Таблиця покриття і свіжості для ВСІХ вибраних ігор (ігри без даних ніколи не зникають мовчки)
  cov_summary <- do.call(rbind, lapply(ids, function(aid) {
    id_s <- as.character(aid)
    c_row <- if (nrow(cur_df) > 0L && aid %in% cur_df$appid) cur_df[cur_df$appid == aid, , drop = FALSE][1, , drop = FALSE] else NULL
    data.frame(
      appid = aid,
      name = if (!is.null(c_row)) c_row$name else paste0("App ", aid),
      current_ok = !is.null(c_row),
      current_source = if (!is.null(c_row)) c_row$source else "unavailable",
      current_fetched_utc = if (!is.null(c_row)) as.character(c_row$fetched_utc %||% NA_character_) else NA_character_,
      is_stale = (!is.null(c_row) && isTRUE(c_row$is_stale)) ||
                 isTRUE(players_meta[[id_s]]$is_stale) ||
                 isTRUE(prices_meta[[id_s]]$is_stale) ||
                 isTRUE(reviews_meta[[id_s]]$is_stale),
      players_n = nrow(players_map[[id_s]]),
      prices_n = nrow(prices_map[[id_s]]),
      reviews_n = nrow(reviews_map[[id_s]]),
      stringsAsFactors = FALSE
    )
  }))

  colors <- assign_comparison_colors(ids, existing_map = color_map)
  list(
    ok = TRUE,
    app_ids = ids,
    colors = colors,
    currency = toupper(currency),
    range = range,
    current_df = cur_df,
    coverage_summary = cov_summary,
    players_map = players_map,
    prices_map = prices_map,
    reviews_map = reviews_map
  )
}

# Коротке детерміноване аналітичне резюме лише по спільному періоду дат і сумісних валютах.
build_comparison_summary <- function(bundle) {
  if (is.null(bundle) || !isTRUE(bundle$ok)) return(character(0))
  cd <- bundle$current_df
  if (is.null(cd) || nrow(cd) == 0L) {
    return("Актуальні дані порівняння наразі недоступні (немає підключення до API або кешованих записів).")
  }
  bullets <- character()

  # Попередження про часткову доступність або застарілий кеш
  cs <- bundle$coverage_summary
  if (!is.null(cs) && nrow(cs) > 0L) {
    miss_pl <- cs$name[cs$players_n < 2L]
    if (length(miss_pl)) {
      bullets <- c(bullets, sprintf("Неповне покриття історії онлайну (виключено з рейтингу динаміки): %s.", paste(miss_pl, collapse = ", ")))
    }
    if (any(cs$is_stale)) {
      bullets <- c(bullets, "Частина показників отримана із застарілого кешу (stale fallback) — перегляньте фактичні дати спостережень у таблиці нижче.")
    }
  }

  # Найбільший поточний онлайн
  pl_ok <- cd[is.finite(cd$current_players), , drop = FALSE]
  if (nrow(pl_ok) >= 2L) {
    top_pl <- pl_ok[which.max(pl_ok$current_players), , drop = FALSE]
    bullets <- c(bullets, sprintf("Найвищий поточний онлайн (%d/%d ігор): %s (%s гравців).",
                                  nrow(pl_ok), length(bundle$app_ids), top_pl$name,
                                  format(round(top_pl$current_players), big.mark = " ", trim = TRUE)))
  } else {
    bullets <- c(bullets, "Порівняння поточного онлайну неможливе: менше 2 ігор мають активний лічильник.")
  }

  # Найнижча поточна ціна строго у вибраній валюті (без змішування валют)
  pr_ok <- cd[!is.na(cd$currency) & cd$currency == bundle$currency & is.finite(cd$final_price), , drop = FALSE]
  if (nrow(pr_ok) >= 2L) {
    low_pr <- pr_ok[which.min(pr_ok$final_price), , drop = FALSE]
    p_lbl <- if (isTRUE(low_pr$is_free) || identical(low_pr$price_state, "free_to_play")) "безкоштовна (F2P)" else sprintf("%s %.2f", low_pr$currency, low_pr$final_price)
    bullets <- c(bullets, sprintf("Найнижча поточна ціна у %s (%d/%d ігор): %s — %s.",
                                  bundle$currency, nrow(pr_ok), length(bundle$app_ids), low_pr$name, p_lbl))
  } else {
    bullets <- c(bullets, sprintf("Для порівняння ціни у %s бракує даних (менше 2 ігор із підтвердженою ціною у цій валюті).", bundle$currency))
  }

  # Найвища частка позитивних відгуків
  rv_ok <- cd[is.finite(cd$positive_percent), , drop = FALSE]
  if (nrow(rv_ok) >= 2L) {
    top_rv <- rv_ok[which.max(rv_ok$positive_percent), , drop = FALSE]
    bullets <- c(bullets, sprintf("Найвища частка позитивних відгуків: %s (%.1f%% із %s відгуків).",
                                  top_rv$name, top_rv$positive_percent, format(round(top_rv$total_reviews), big.mark = " ", trim = TRUE)))
  }

  # Відносна зміна онлайну СТРОГО на спільному перетині дат (однакова start і end дата!)
  rd <- range_to_days(bundle$range)
  al <- align_comparison_series(bundle$players_map, "players", range_days = rd, normalize_base100 = FALSE, metric_type = "players")
  if (isTRUE(al$ok) && nrow(al$df) > 0L) {
    d_ok <- al$df[is.finite(al$df$value), , drop = FALSE]
    app_split <- split(d_ok, d_ok$appid)
    if (length(app_split) >= 2L) {
      common_dates <- Reduce(intersect, lapply(app_split, function(x) as.character(x$day)))
      common_dates <- sort(as.Date(common_dates))
      if (length(common_dates) >= 2L) {
        d_start <- common_dates[1]
        d_end <- common_dates[length(common_dates)]
        deltas <- vapply(names(app_split), function(id_s) {
          df_g <- app_split[[id_s]]
          v1 <- df_g$value[df_g$day == d_start][1]
          v2 <- df_g$value[df_g$day == d_end][1]
          if (!is.finite(v1) || v1 <= 0 || !is.finite(v2)) NA_real_ else 100 * (v2 - v1) / v1
        }, numeric(1))
        valid_d <- deltas[is.finite(deltas)]
        if (length(valid_d) >= 2L) {
          best_id <- names(which.max(valid_d))
          best_nm <- cd$name[cd$appid == as.integer(best_id)][1] %||% paste0("App ", best_id)
          scope_lbl <- if (length(valid_d) == length(bundle$app_ids)) {
            sprintf("усі %d/%d ігор", length(valid_d), length(bundle$app_ids))
          } else {
            sprintf("підмножина %d/%d ігор із спільним періодом", length(valid_d), length(bundle$app_ids))
          }
          bullets <- c(bullets, sprintf("Найбільша відносна зміна середнього денного онлайну за спільний період (%s → %s, %s): %s (%+.1f%%).",
                                        format(d_start), format(d_end), scope_lbl, best_nm, max(valid_d)))
        } else {
          bullets <- c(bullets, sprintf("Неможливо порівняти динаміку онлайну на спільних датах (%s → %s): нульовий базовий онлайн.", format(d_start), format(d_end)))
        }
      } else {
        bullets <- c(bullets, "Немає спільного перетину дат (щонайменше 2 спільні дні) для коректного порівняння динаміки онлайну.")
      }
    } else {
      bullets <- c(bullets, "Історія онлайну за обраний період доступна менше ніж для 2 вибраних ігор.")
    }
  } else {
    bullets <- c(bullets, "Історія онлайну за обраний період відсутня.")
  }

  bullets
}
