# Порівняння довільної гри Steam із зафіксованою науковою вибіркою (випущені ігри, type = game).
# Перевіряє сумісність типу, валюти (лише USD), нульових/відсутніх метрик та використовує реальну дату snapshot з manifest.

compute_percentile_rank <- function(ref_values, target_val) {
  if (is.null(target_val) || length(target_val) != 1L || !is.finite(target_val)) return(NA_real_)
  v <- ref_values[is.finite(ref_values)]
  n <- length(v)
  if (n < 1L) return(NA_real_)
  100 * (sum(v < target_val) + 0.5 * sum(v == target_val)) / n
}

derive_game_benchmark_values <- function(profile, prices_df = NULL) {
  usd_row <- if (!is.null(prices_df) && nrow(prices_df) > 0L) {
    r <- prices_df[!is.na(prices_df$currency) & toupper(prices_df$currency) == "USD", , drop = FALSE]
    if (nrow(r) > 0L) r[1, , drop = FALSE] else NULL
  } else NULL

  price_usd <- if (isTRUE(profile$is_free)) 0 else if (!is.null(usd_row)) usd_row$initial_price else NA_real_
  age_y <- if (!is.null(profile$release_date) && !is.na(profile$release_date) && nzchar(as.character(profile$release_date))) {
    rd_s <- trimws(as.character(profile$release_date))
    dt <- tryCatch(as.Date(rd_s, format = "%Y-%m-%d"), error = function(e) as.Date(NA))
    if (is.na(dt)) {
      dt <- tryCatch(as.Date(rd_s), error = function(e) as.Date(NA))
    }
    if (is.na(dt)) {
      old_loc <- Sys.getlocale("LC_TIME")
      on.exit(tryCatch(Sys.setlocale("LC_TIME", old_loc), error = function(e) NULL), add = TRUE)
      tryCatch(Sys.setlocale("LC_TIME", "C"), error = function(e) NULL)
      for (fmt in c("%b %d, %Y", "%d %b, %Y", "%B %d, %Y")) {
        cand <- tryCatch(as.Date(rd_s, format = fmt), error = function(e) as.Date(NA))
        if (!is.na(cand)) { dt <- cand; break }
      }
    }
    if (!is.na(dt)) max(0, as.numeric(Sys.Date() - dt) / 365.25) else NA_real_
  } else NA_real_

  tot_rev <- suppressWarnings(as.numeric(profile$total_reviews %||% NA_real_))
  # 0 відгуків не можна інтерпретувати як 0% або 100% рейтинг — позитивність не визначена (NA)
  pos_share <- if (!is.finite(tot_rev) || tot_rev <= 0) {
    NA_real_
  } else if (is.finite(profile$positive_percent %||% NA_real_)) {
    profile$positive_percent / 100
  } else if (is.finite(profile$positive_reviews %||% NA_real_)) {
    profile$positive_reviews / tot_rev
  } else NA_real_

  list(
    app_type = tolower(as.character(profile$type %||% "unknown")),
    price_usd = price_usd,
    total_reviews = tot_rev,
    positive_share = pos_share,
    age_years = age_y,
    current_players = suppressWarnings(as.numeric(profile$current_players %||% NA_real_)),
    is_free = isTRUE(profile$is_free),
    genres = profile$genres %||% character(0),
    is_indie = any(tolower(profile$genres %||% character(0)) == "indie")
  )
}

filter_benchmark_peers <- function(snapshot_games, genre = "all", age_band = "all",
                                   indie = "all", mode_group = "all", biz = "all") {
  df <- snapshot_games[snapshot_games$in_analysis_base %in% TRUE, , drop = FALSE]
  if (nrow(df) == 0L) return(df)
  if (!identical(genre, "all") && nzchar(genre)) {
    gcol <- paste0("genre_", tolower(gsub("[^a-z0-9]+", "_", genre)))
    if (gcol %in% names(df)) {
      df <- df[df[[gcol]] %in% TRUE, , drop = FALSE]
    } else if ("genres" %in% names(df)) {
      df <- df[grepl(genre, df$genres, ignore.case = TRUE, fixed = TRUE), , drop = FALSE]
    }
  }
  if (!identical(age_band, "all") && "age_years" %in% names(df)) {
    a <- df$age_years
    keep <- switch(
      age_band,
      "lt2" = !is.na(a) & a < 2,
      "2_5" = !is.na(a) & a >= 2 & a < 5,
      "5_10" = !is.na(a) & a >= 5 & a <= 10,
      "gt10" = !is.na(a) & a > 10,
      rep(TRUE, nrow(df))
    )
    df <- df[keep, , drop = FALSE]
  }
  if (identical(indie, "indie") && "genre_indie" %in% names(df)) df <- df[df$genre_indie %in% TRUE, , drop = FALSE]
  if (identical(indie, "non_indie") && "genre_indie" %in% names(df)) df <- df[df$genre_indie %in% FALSE, , drop = FALSE]
  if (!identical(mode_group, "all") && "mode_group" %in% names(df)) df <- df[df$mode_group %in% mode_group, , drop = FALSE]
  if (identical(biz, "paid")) df <- df[df$price_status %in% "paid" & is.finite(df$price_usd) & df$price_usd > 0, , drop = FALSE]
  if (identical(biz, "free")) df <- df[df$is_free %in% TRUE, , drop = FALSE]
  df
}

benchmark_game_against_sample <- function(profile, prices_df, snapshot_games,
                                          snapshot_row = NULL,
                                          snapshot_date = NULL,
                                          peer_filters = list(genre = "all", age_band = "all", indie = "all", mode_group = "all", biz = "all")) {
  base_df <- snapshot_games[snapshot_games$in_analysis_base %in% TRUE, , drop = FALSE]
  peer_df <- filter_benchmark_peers(
    base_df,
    genre = peer_filters$genre %||% "all",
    age_band = peer_filters$age_band %||% "all",
    indie = peer_filters$indie %||% "all",
    mode_group = peer_filters$mode_group %||% "all",
    biz = peer_filters$biz %||% "all"
  )

  vals <- derive_game_benchmark_values(profile, prices_df)
  type_ok <- identical(vals$app_type, "game")

  eval_metric <- function(metric_lbl, val, col_name, paid_only = FALSE, fmt_fn = as.character) {
    all_sub <- if (paid_only) base_df[base_df$price_status %in% "paid" & is.finite(base_df$price_usd) & base_df$price_usd > 0, , drop = FALSE] else base_df
    pr_sub  <- if (paid_only) peer_df[peer_df$price_status %in% "paid" & is.finite(peer_df$price_usd) & peer_df$price_usd > 0, , drop = FALSE] else peer_df

    v_all <- all_sub[[col_name]]
    v_all <- v_all[is.finite(v_all)]
    v_pr  <- pr_sub[[col_name]]
    v_pr  <- v_pr[is.finite(v_pr)]

    check_val <- if (!type_ok || (paid_only && isTRUE(vals$is_free))) NA_real_ else val
    pctl_all  <- compute_percentile_rank(v_all, check_val)
    pctl_peer <- compute_percentile_rank(v_pr, check_val)

    data.frame(
      metric = metric_lbl,
      game_value = if (paid_only && isTRUE(vals$is_free)) "Безкоштовна (F2P $0)" else if (is.finite(val)) fmt_fn(val) else "—",
      sample_n = length(v_all),
      sample_median = if (length(v_all)) fmt_fn(stats::median(v_all)) else "—",
      sample_percentile = if (!type_ok) "Н/Д (інший тип)" else if (is.finite(pctl_all)) sprintf("%.1f-й перцентиль", pctl_all) else "—",
      peer_n = length(v_pr),
      peer_median = if (length(v_pr)) fmt_fn(stats::median(v_pr)) else "—",
      peer_percentile = if (!type_ok) "Н/Д (інший тип)" else if (is.finite(pctl_peer)) sprintf("%.1f-й перцентиль", pctl_peer) else "—",
      stringsAsFactors = FALSE
    )
  }

  rows <- rbind(
    eval_metric("Базова ціна (USD, серед платних)", vals$price_usd, "price_usd", paid_only = TRUE, fmt_fn = function(x) sprintf("$%.2f", x)),
    eval_metric("Накопичені відгуки", vals$total_reviews, "total_reviews", paid_only = FALSE, fmt_fn = function(x) format(round(x), big.mark = " ", trim = TRUE)),
    eval_metric("Частка позитивних оцінок", vals$positive_share, "positive_share", paid_only = FALSE, fmt_fn = function(x) sprintf("%.1f%%", 100 * x)),
    eval_metric("Вік гри (роки)", vals$age_years, "age_years", paid_only = FALSE, fmt_fn = function(x) sprintf("%.2f р.", x)),
    eval_metric("Одночасні гравці (знімок моменту)", vals$current_players, "current_players", paid_only = FALSE, fmt_fn = function(x) format(round(x), big.mark = " ", trim = TRUE))
  )

  # Динамічна дата snapshot без хардкоду
  snap_dt <- as.character(snapshot_date %||% "")
  if (!nzchar(snap_dt) && !is.null(snapshot_row) && nrow(snapshot_row) > 0L && "collected_details_utc" %in% names(snapshot_row)) {
    snap_dt <- substr(as.character(snapshot_row$collected_details_utc[1] %||% ""), 1L, 10L)
  }
  if (!nzchar(snap_dt)) snap_dt <- "невідома дата"

  snap_cmp <- NULL
  if (!is.null(snapshot_row) && nrow(snapshot_row) > 0L) {
    snap_cmp <- data.frame(
      indicator = c("Ціна (USD)", "Усього відгуків", "Позитивних (%)", "Гравці онлайн"),
      snapshot_value = c(
        if (isTRUE(snapshot_row$is_free)) "F2P ($0)" else if (is.finite(snapshot_row$price_usd)) sprintf("$%.2f", snapshot_row$price_usd) else "—",
        if (is.finite(snapshot_row$total_reviews)) format(round(snapshot_row$total_reviews), big.mark = " ", trim = TRUE) else "—",
        if (is.finite(snapshot_row$positive_share)) sprintf("%.1f%%", 100 * snapshot_row$positive_share) else "—",
        if (is.finite(snapshot_row$current_players)) format(round(snapshot_row$current_players), big.mark = " ", trim = TRUE) else "—"
      ),
      current_observed = c(
        if (isTRUE(vals$is_free)) "F2P ($0)" else if (is.finite(vals$price_usd)) sprintf("$%.2f", vals$price_usd) else "—",
        if (is.finite(vals$total_reviews)) format(round(vals$total_reviews), big.mark = " ", trim = TRUE) else "—",
        if (is.finite(vals$positive_share)) sprintf("%.1f%%", 100 * vals$positive_share) else "—",
        if (is.finite(vals$current_players)) format(round(vals$current_players), big.mark = " ", trim = TRUE) else "—"
      ),
      stringsAsFactors = FALSE
    )
  }

  type_warning <- if (!type_ok) {
    sprintf("Увага: дослідницька вибірка (N = %s) містить виключно випущені ігри (type = game). Перцентильне порівняння для типу '%s' не проводиться.",
            format(nrow(base_df), big.mark = " ", trim = TRUE), vals$app_type)
  } else NULL

  list(
    table = rows,
    sample_total_n = nrow(base_df),
    peer_total_n = nrow(peer_df),
    type_compatible = type_ok,
    type_warning = type_warning,
    snapshot_date = snap_dt,
    snapshot_comparison = snap_cmp,
    disclaimer = sprintf("Перцентиль розраховано відносно зафіксованої наукової вибірки (%s випущених ігор Steam, snapshot %s) і не є рейтингом усього каталогу Steam. Порівняння базової ціни ведеться виключно в USD серед платних ігор.",
                         format(nrow(base_df), big.mark = " ", trim = TRUE), snap_dt)
  )
}
