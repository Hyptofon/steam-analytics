# Очищення: з ledger-ів у одну таблицю «одна гра = один рядок».
# Правила (вимога §13): NA ≠ 0; безкоштовна гра має ціну 0 лише за ознакою is_free; валюта звіряється;
# викиди НЕ видаляються; кожне виключення має причину; дата розбирається без залежності від локалі.

GENRE_FLAGS <- c(indie = "Indie", action = "Action", adventure = "Adventure", casual = "Casual", rpg = "RPG",
                 simulation = "Simulation", strategy = "Strategy", sports = "Sports", racing = "Racing",
                 mmo = "Massively Multiplayer", early_access = "Early Access", free_to_play = "Free To Play")

SINGLE_CATEGORIES <- c("Single-player")
MULTI_CATEGORIES <- c("Multi-player", "PvP", "Online PvP", "LAN PvP", "Co-op", "Online Co-op", "LAN Co-op",
                      "Shared/Split Screen", "Shared/Split Screen PvP", "Shared/Split Screen Co-op",
                      "MMO", "Cross-Platform Multiplayer")

# Дата без залежності від локалі (назви місяців — англійські константи month.abb).
parse_release_date <- function(x) {
  x <- trimws(as.character(x))
  n <- length(x)
  date <- as.Date(rep(NA_character_, n))
  prec <- rep("none", n)
  x[is.na(x)] <- ""
  mon_idx <- function(m) match(tolower(substr(m, 1, 3)), tolower(month.abb))
  mk <- function(y, m, d) as.Date(sprintf("%04d-%02d-%02d", as.integer(y), as.integer(m), as.integer(d)), format = "%Y-%m-%d")

  full <- grepl("^[0-9]{1,2} [A-Za-z]{3,9},? [0-9]{4}$", x)
  if (any(full)) {
    d <- sub("^([0-9]{1,2}) .*$", "\\1", x[full]); m <- mon_idx(sub("^[0-9]{1,2} ([A-Za-z]+),? .*$", "\\1", x[full]))
    y <- sub("^.* ([0-9]{4})$", "\\1", x[full])
    dt <- suppressWarnings(mk(y, ifelse(is.na(m), 0L, m), d))
    ok <- !is.na(dt) & !is.na(m)
    date[which(full)[ok]] <- dt[ok]; prec[which(full)[ok]] <- "day"
  }
  month_year <- grepl("^[A-Za-z]{3,9},? [0-9]{4}$", x)
  if (any(month_year)) {
    m <- mon_idx(sub("^([A-Za-z]+),? .*$", "\\1", x[month_year])); y <- sub("^.* ([0-9]{4})$", "\\1", x[month_year])
    dt <- suppressWarnings(mk(y, ifelse(is.na(m), 0L, m), 1L))
    ok <- !is.na(dt) & !is.na(m)
    date[which(month_year)[ok]] <- dt[ok]; prec[which(month_year)[ok]] <- "month"
  }
  year_only <- grepl("^[0-9]{4}$", x)
  if (any(year_only)) {
    dt <- mk(x[year_only], 7L, 1L)                  # середина року; точність позначено
    date[which(year_only)] <- dt; prec[which(year_only)] <- "year"
  }
  list(date = date, precision = prec)
}

# Режими гри за категоріями appdetails. Правило фіксується в протоколі ДО аналізу.
classify_modes <- function(categories) {
  desc <- vapply(categories, function(c) as.character(c$description %||% NA), character(1))
  single <- any(desc %in% SINGLE_CATEGORIES); multi <- any(desc %in% MULTI_CATEGORIES)
  list(has_single = single, has_multi = multi,
       mode_group = if (single && multi) "both" else if (single) "single" else if (multi) "multi" else NA_character_)
}

genre_names <- function(genres) vapply(genres, function(g) as.character(g$description %||% NA), character(1))

# Таблиця ігор для вибраних appid. reference_date — фіксована дата «зараз» для віку гри (кінець збору).
build_games_table <- function(paths, ids, cfg, reference_date) {
  det <- ledger_latest(paths$details); rev <- ledger_latest(paths$reviews); ply <- ledger_latest(paths$players)
  key <- as.character(ids)
  d <- det[key]; r <- rev[key]; p <- ply[key]
  names(d) <- names(r) <- names(p) <- key
  pl <- function(x) if (is.null(x)) NULL else x$payload
  chr <- function(f, lst) vapply(lst, function(x) { v <- f(x); if (is.null(v) || length(v) == 0) NA_character_ else as.character(v[[1]]) }, character(1), USE.NAMES = FALSE)
  num <- function(f, lst) vapply(lst, function(x) { v <- f(x); if (is.null(v) || length(v) == 0) NA_real_ else as.numeric(v[[1]]) }, numeric(1), USE.NAMES = FALSE)
  lgl <- function(f, lst) vapply(lst, function(x) { v <- f(x); if (is.null(v) || length(v) == 0) NA else as.logical(v[[1]]) }, logical(1), USE.NAMES = FALSE)

  dstatus <- chr(function(x) x$status, d); rstatus <- chr(function(x) x$status, r); pstatus <- chr(function(x) x$status, p)
  dp <- lapply(d, pl); rp <- lapply(r, pl); pp <- lapply(p, pl)

  type <- chr(function(x) x$type, dp)
  coming_soon <- lgl(function(x) x$release_date$coming_soon, dp)
  is_free <- lgl(function(x) x$is_free, dp)
  currency <- chr(function(x) x$price_overview$currency, dp)
  init_raw <- num(function(x) x$price_overview$initial, dp); final_raw <- num(function(x) x$price_overview$final, dp)
  has_price <- !vapply(dp, function(x) is.null(x$price_overview), logical(1))
  cur_ok <- !is.na(currency) & currency == cfg$store$expected_currency
  price_status <- ifelse(is.na(is_free), "unknown",
                  ifelse(is_free, "free",
                  ifelse(!has_price, "paid_no_price", ifelse(cur_ok, "paid", "paid_currency_mismatch"))))
  price_usd <- ifelse(price_status == "free", 0, ifelse(price_status == "paid", init_raw / 100, NA_real_))
  price_final_usd <- ifelse(price_status == "free", 0, ifelse(price_status == "paid", final_raw / 100, NA_real_))

  rd <- parse_release_date(chr(function(x) x$release_date$date, dp))
  age_years <- as.numeric(difftime(reference_date, rd$date, units = "days")) / 365.25

  modes <- lapply(dp, function(x) classify_modes(x$categories %||% list()))
  gnames <- lapply(dp, function(x) genre_names(x$genres %||% list()))
  flags <- lapply(names(GENRE_FLAGS), function(f) vapply(gnames, function(g) any(g == GENRE_FLAGS[[f]], na.rm = TRUE), logical(1), USE.NAMES = FALSE))
  names(flags) <- paste0("genre_", names(GENRE_FLAGS))
  first_of <- function(f) chr(function(x) { v <- f(x); if (length(v)) v[[1]] else NULL }, dp)

  tot <- num(function(x) x$total_reviews, rp); pos <- num(function(x) x$total_positive, rp); neg <- num(function(x) x$total_negative, rp)
  has_det <- dstatus %in% "ok"; has_rev <- rstatus %in% "ok"
  exclusion <- ifelse(!has_det, "no_details",
               ifelse(!(type %in% cfg$sampling$valid_requires$type), "not_game",
               ifelse(isTRUE(cfg$sampling$valid_requires$coming_soon == FALSE) & coming_soon %in% TRUE, "coming_soon",
               ifelse(!has_rev, "no_review_data", NA_character_))))

  df <- data.frame(
    appid = as.integer(ids), name = chr(function(x) x$name, dp), type = type,
    details_status = dstatus, reviews_status = rstatus, players_status = pstatus,
    exclusion_reason = exclusion,
    is_free = is_free, price_status = price_status, price_currency = currency,
    price_usd = price_usd, price_final_usd = price_final_usd, discount_percent = num(function(x) x$price_overview$discount_percent, dp),
    release_date_raw = chr(function(x) x$release_date$date, dp), release_date = rd$date, release_precision = rd$precision,
    age_years = age_years, coming_soon = coming_soon,
    developer_main = first_of(function(x) x$developers), publisher_main = first_of(function(x) x$publishers),
    n_developers = num(function(x) length(x$developers), dp), n_publishers = num(function(x) length(x$publishers), dp),
    platform_windows = lgl(function(x) x$platforms$windows, dp), platform_mac = lgl(function(x) x$platforms$mac, dp),
    platform_linux = lgl(function(x) x$platforms$linux, dp),
    has_single = vapply(modes, function(m) m$has_single, logical(1), USE.NAMES = FALSE),
    has_multi = vapply(modes, function(m) m$has_multi, logical(1), USE.NAMES = FALSE),
    mode_group = vapply(modes, function(m) as.character(m$mode_group), character(1), USE.NAMES = FALSE),
    genres = vapply(gnames, function(g) paste(g[!is.na(g)], collapse = ";"), character(1), USE.NAMES = FALSE),
    n_genres = vapply(gnames, function(g) sum(!is.na(g)), numeric(1), USE.NAMES = FALSE),
    n_categories = num(function(x) length(x$categories), dp),
    required_age = num(function(x) x$required_age, dp), dlc_count = num(function(x) x$dlc_count, dp),
    supported_languages_n = num(function(x) x$supported_languages_n, dp),
    metacritic_score = num(function(x) x$metacritic_score, dp), achievements_total = num(function(x) x$achievements_total, dp),
    store_recommendations_total = num(function(x) x$recommendations_total, dp),
    total_reviews = tot, total_positive = pos, total_negative = neg,
    positive_share = ifelse(tot > 0, pos / tot, NA_real_),
    reviews_consistent = lgl(function(x) x$consistent, rp),
    current_players = num(function(x) x$player_count, pp),
    collected_details_utc = chr(function(x) x$collected_at_utc, d), collected_reviews_utc = chr(function(x) x$collected_at_utc, r),
    collected_players_utc = chr(function(x) x$collected_at_utc, p),
    stringsAsFactors = FALSE
  )
  df <- cbind(df, as.data.frame(flags))
  df$in_analysis_base <- is.na(df$exclusion_reason)
  df
}

# Воронка відбору: скільки AppID залишилось після кожного кроку.
sample_funnel <- function(df) {
  steps <- c("no_details", "not_game", "coming_soon", "no_review_data")
  n <- nrow(df); out <- data.frame(step = "Відібрано AppID (префікс перестановки)", n_remaining = n, n_excluded = 0L, stringsAsFactors = FALSE)
  labels <- c(no_details = "appdetails недоступний (success=false, 404, збій)", not_game = "тип не «game»",
              coming_soon = "ще не вийшла (coming_soon)", no_review_data = "немає даних про відгуки")
  rem <- n
  for (s in steps) {
    k <- sum(df$exclusion_reason %in% s)
    rem <- rem - k
    out <- rbind(out, data.frame(step = paste("Виключено:", labels[[s]]), n_remaining = rem, n_excluded = k, stringsAsFactors = FALSE))
  }
  out
}
