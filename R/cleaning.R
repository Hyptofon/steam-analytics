# Очищення: з ledger-ів у одну таблицю «одна гра = один рядок».
# Правила (вимога §13, P1-06, P1-07, §7.1–7.2):
#   * NA ≠ 0 і NA ≠ FALSE (відсутні жанри -> genre_* = NA, не Non-Indie; відсутні категорії -> NA);
#   * часткові пропуски платформ (напр. Windows=TRUE, Linux=NA, Mac=NA) дають n_platforms = NA
#     (а окремо фіксується n_platforms_confirmed);
#   * безкоштовна гра має ціну 0 лише за підтвердженої ознаки is_free = TRUE;
#   * coming_soon = NA або некоректний логічний тип виключається як "unknown_release_status" (протокол §7, §14);
#   * дата розбирається без залежності від локалі (DMY, MDY, ISO, MY, Y) зі збереженням точності.

GENRE_FLAGS <- c(indie = "Indie", action = "Action", adventure = "Adventure", casual = "Casual", rpg = "RPG",
                 simulation = "Simulation", strategy = "Strategy", sports = "Sports", racing = "Racing",
                 mmo = "Massively Multiplayer", early_access = "Early Access", free_to_play = "Free To Play")

SINGLE_CATEGORIES <- c("Single-player")
MULTI_CATEGORIES <- c("Multi-player", "PvP", "Online PvP", "LAN PvP", "Co-op", "Online Co-op", "LAN Co-op",
                      "Shared/Split Screen", "Shared/Split Screen PvP", "Shared/Split Screen Co-op",
                      "MMO", "Cross-Platform Multiplayer")

month_index_en <- function(m) {
  m_low <- tolower(trimws(as.character(m)))
  idx <- match(m_low, tolower(month.abb))
  miss <- is.na(idx)
  if (any(miss)) idx[miss] <- match(m_low[miss], tolower(month.name))
  miss2 <- is.na(idx) & m_low == "sept"
  if (any(miss2)) idx[miss2] <- 9L
  idx
}

parse_release_date <- function(x) {
  x <- trimws(gsub("\\s+", " ", as.character(x)))
  n <- length(x)
  date <- as.Date(rep(NA_character_, n))
  prec <- rep("none", n)
  x[is.na(x)] <- ""
  mk <- function(y, m, d) {
    suppressWarnings(as.Date(sprintf("%04d-%02d-%02d", as.integer(y), as.integer(m), as.integer(d)), format = "%Y-%m-%d"))
  }

  # 1. DD Mon, YYYY або DD Month YYYY
  dmy <- grepl("^[0-9]{1,2} [A-Za-z]{3,9},? [0-9]{4}$", x)
  if (any(dmy)) {
    sub_x <- x[dmy]
    d <- sub("^([0-9]{1,2}) .*$", "\\1", sub_x)
    m <- month_index_en(sub("^[0-9]{1,2} ([A-Za-z]+),? .*$", "\\1", sub_x))
    y <- sub("^.* ([0-9]{4})$", "\\1", sub_x)
    dt <- mk(y, ifelse(is.na(m), 0L, m), d)
    ok <- !is.na(dt) & !is.na(m)
    date[which(dmy)[ok]] <- dt[ok]; prec[which(dmy)[ok]] <- "day"
  }

  # 2. Mon DD, YYYY або Month DD, YYYY (типовий формат Steam US)
  mdy <- !dmy & grepl("^[A-Za-z]{3,9} [0-9]{1,2},? [0-9]{4}$", x)
  if (any(mdy)) {
    sub_x <- x[mdy]
    m <- month_index_en(sub("^([A-Za-z]+) .*$", "\\1", sub_x))
    d <- sub("^[A-Za-z]+ ([0-9]{1,2}),? [0-9]{4}$", "\\1", sub_x)
    y <- sub("^.* ([0-9]{4})$", "\\1", sub_x)
    dt <- mk(y, ifelse(is.na(m), 0L, m), d)
    ok <- !is.na(dt) & !is.na(m)
    date[which(mdy)[ok]] <- dt[ok]; prec[which(mdy)[ok]] <- "day"
  }

  # 3. ISO YYYY-MM-DD
  iso_d <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)
  if (any(iso_d)) {
    dt <- suppressWarnings(as.Date(x[iso_d], format = "%Y-%m-%d"))
    ok <- !is.na(dt)
    date[which(iso_d)[ok]] <- dt[ok]; prec[which(iso_d)[ok]] <- "day"
  }

  # 4. Mon YYYY або Month, YYYY
  my <- !dmy & !mdy & grepl("^[A-Za-z]{3,9},? [0-9]{4}$", x)
  if (any(my)) {
    sub_x <- x[my]
    m <- month_index_en(sub("^([A-Za-z]+),? .*$", "\\1", sub_x))
    y <- sub("^.* ([0-9]{4})$", "\\1", sub_x)
    dt <- mk(y, ifelse(is.na(m), 0L, m), 1L)
    ok <- !is.na(dt) & !is.na(m)
    date[which(my)[ok]] <- dt[ok]; prec[which(my)[ok]] <- "month"
  }

  # 5. ISO YYYY-MM
  iso_m <- grepl("^[0-9]{4}-[0-9]{2}$", x)
  if (any(iso_m)) {
    sub_x <- x[iso_m]
    y <- substr(sub_x, 1, 4); m <- substr(sub_x, 6, 7)
    dt <- mk(y, m, 1L)
    ok <- !is.na(dt)
    date[which(iso_m)[ok]] <- dt[ok]; prec[which(iso_m)[ok]] <- "month"
  }

  # 6. YYYY
  yr <- grepl("^[0-9]{4}$", x)
  if (any(yr)) {
    dt <- mk(x[yr], 7L, 1L)
    ok <- !is.na(dt)
    date[which(yr)[ok]] <- dt[ok]; prec[which(yr)[ok]] <- "year"
  }

  list(date = date, precision = prec)
}

classify_modes <- function(categories) {
  if (is.null(categories) || length(categories) == 0) {
    return(list(has_single = NA, has_multi = NA, mode_group = NA_character_))
  }
  desc <- vapply(categories, function(c) as.character(c$description %||% NA), character(1))
  if (all(is.na(desc))) {
    return(list(has_single = NA, has_multi = NA, mode_group = NA_character_))
  }
  single <- any(desc %in% SINGLE_CATEGORIES)
  multi <- any(desc %in% MULTI_CATEGORIES)
  list(has_single = single, has_multi = multi,
       mode_group = if (single && multi) "both" else if (single) "single" else if (multi) "multi" else NA_character_)
}

genre_names <- function(genres) {
  if (is.null(genres) || length(genres) == 0) return(character())
  vapply(genres, function(g) as.character(g$description %||% NA), character(1))
}

# Суворе читання логічного скаляра зі збереженого payload (старі записи без boolean_types_valid перевіряються так само).
strict_lgl_field <- function(f, lst) {
  vapply(lst, function(x) {
    v <- f(x)
    if (is.null(v) || length(v) != 1L || !is.logical(v)) NA else v
  }, logical(1), USE.NAMES = FALSE)
}

strict_lgl_type_ok <- function(f, lst) {
  vapply(lst, function(x) {
    v <- f(x)
    is.null(v) || (is.logical(v) && length(v) == 1L)
  }, logical(1), USE.NAMES = FALSE)
}

build_games_table <- function(paths, ids, cfg, reference_date) {
  det <- ledger_latest(paths$details); rev <- ledger_latest(paths$reviews); ply <- ledger_latest(paths$players)
  key <- as.character(ids)
  d <- det[key]; r <- rev[key]; p <- ply[key]
  names(d) <- names(r) <- names(p) <- key
  pl <- function(x) if (is.null(x)) NULL else x$payload
  chr <- function(f, lst) vapply(lst, function(x) { v <- f(x); if (is.null(v) || length(v) == 0) NA_character_ else as.character(v[[1]]) }, character(1), USE.NAMES = FALSE)
  num <- function(f, lst) vapply(lst, function(x) { v <- f(x); if (is.null(v) || length(v) == 0) NA_real_ else suppressWarnings(as.numeric(v[[1]])) }, numeric(1), USE.NAMES = FALSE)

  dstatus <- chr(function(x) x$status, d); rstatus <- chr(function(x) x$status, r); pstatus <- chr(function(x) x$status, p)
  dp <- lapply(d, pl); rp <- lapply(r, pl); pp <- lapply(p, pl)

  type <- chr(function(x) x$type, dp)
  steam_appid_vec <- as.integer(num(function(x) x$steam_appid, dp))
  coming_soon <- strict_lgl_field(function(x) x$release_date$coming_soon, dp)
  is_free <- strict_lgl_field(function(x) x$is_free, dp)

  plat_w <- strict_lgl_field(function(x) x$platforms$windows, dp)
  plat_m <- strict_lgl_field(function(x) x$platforms$mac, dp)
  plat_l <- strict_lgl_field(function(x) x$platforms$linux, dp)

  # Для старих записів (commit 11c261b без boolean_types_valid) НЕ позначаємо вихідний тип API як підтверджений:
  # зберігаємо NA (неперевірений legacy-запис), а FALSE ставимо лише при підтвердженому порушенні типу (Етап E).
  stored_bool_ok <- strict_lgl_field(function(x) x$boolean_types_valid, dp)
  direct_bool_ok <- strict_lgl_type_ok(function(x) x$is_free, dp) &
                    strict_lgl_type_ok(function(x) x$release_date$coming_soon, dp) &
                    strict_lgl_type_ok(function(x) x$platforms$windows, dp) &
                    strict_lgl_type_ok(function(x) x$platforms$mac, dp) &
                    strict_lgl_type_ok(function(x) x$platforms$linux, dp)
  bool_types_valid <- ifelse(is.na(stored_bool_ok),
                             ifelse(direct_bool_ok, NA, FALSE),
                             stored_bool_ok & direct_bool_ok)

  currency <- chr(function(x) x$price_overview$currency, dp)
  init_raw <- num(function(x) x$price_overview$initial, dp); final_raw <- num(function(x) x$price_overview$final, dp)
  has_price <- !vapply(dp, function(x) is.null(x) || is.null(x$price_overview), logical(1))
  cur_ok <- !is.na(currency) & currency == cfg$store$expected_currency
  price_status <- ifelse(is.na(is_free), "unknown",
                  ifelse(is_free, "free",
                  ifelse(!has_price, "paid_no_price", ifelse(cur_ok, "paid", "paid_currency_mismatch"))))
  price_usd <- ifelse(price_status == "free", 0, ifelse(price_status == "paid", init_raw / 100, NA_real_))
  price_final_usd <- ifelse(price_status == "free", 0, ifelse(price_status == "paid", final_raw / 100, NA_real_))

  rd <- parse_release_date(chr(function(x) x$release_date$date, dp))
  age_years <- as.numeric(difftime(reference_date, rd$date, units = "days")) / 365.25

  modes <- lapply(dp, function(x) if (is.null(x)) classify_modes(NULL) else classify_modes(x$categories))
  gnames <- lapply(dp, function(x) if (is.null(x)) NULL else genre_names(x$genres))
  genres_known <- vapply(seq_along(dp), function(i) !is.null(dp[[i]]) && !is.null(dp[[i]]$genres) && length(gnames[[i]]) > 0 && !all(is.na(gnames[[i]])), logical(1))

  flags <- lapply(names(GENRE_FLAGS), function(f) {
    vapply(seq_along(dp), function(i) {
      if (!genres_known[i]) return(NA)
      any(gnames[[i]] == GENRE_FLAGS[[f]], na.rm = TRUE)
    }, logical(1), USE.NAMES = FALSE)
  })
  names(flags) <- paste0("genre_", names(GENRE_FLAGS))

  genres_str <- vapply(seq_along(dp), function(i) {
    if (!genres_known[i]) return(NA_character_)
    paste(gnames[[i]][!is.na(gnames[[i]])], collapse = ";")
  }, character(1), USE.NAMES = FALSE)
  n_genres_vec <- vapply(seq_along(dp), function(i) {
    if (is.null(dp[[i]]) || is.null(dp[[i]]$genres)) return(NA_real_)
    sum(!is.na(gnames[[i]]))
  }, numeric(1), USE.NAMES = FALSE)

  list_len <- function(f) {
    vapply(dp, function(x) {
      if (is.null(x)) return(NA_real_)
      v <- f(x)
      if (is.null(v)) NA_real_ else as.numeric(length(v))
    }, numeric(1), USE.NAMES = FALSE)
  }
  first_of <- function(f) chr(function(x) { v <- f(x); if (!is.null(v) && length(v)) v[[1]] else NULL }, dp)

  # Часткові пропуски платформ -> n_platforms = NA (вимога §7.1, протокол §14);
  # окремо рахується n_platforms_confirmed (мінімальна підтверджена кількість).
  plat_complete <- !is.na(plat_w) & !is.na(plat_m) & !is.na(plat_l)
  n_plat_confirmed <- ifelse(is.na(plat_w) & is.na(plat_m) & is.na(plat_l), NA_integer_,
                             as.integer(plat_w %in% TRUE) + as.integer(plat_m %in% TRUE) + as.integer(plat_l %in% TRUE))
  n_plat <- ifelse(plat_complete, n_plat_confirmed, NA_integer_)

  tot <- num(function(x) x$total_reviews, rp); pos <- num(function(x) x$total_positive, rp); neg <- num(function(x) x$total_negative, rp)
  has_det <- dstatus %in% "ok"; has_rev <- rstatus %in% "ok"
  need_released <- identical(cfg$sampling$valid_requires$coming_soon, FALSE)
  exclusion <- ifelse(!has_det, "no_details",
               ifelse(!(type %in% cfg$sampling$valid_requires$type), "not_game",
               ifelse(need_released & (coming_soon %in% TRUE), "coming_soon",
               ifelse(need_released & is.na(coming_soon), "unknown_release_status",
               ifelse(!has_rev, "no_review_data", NA_character_)))))

  df <- data.frame(
    appid = as.integer(ids), steam_appid = steam_appid_vec, name = chr(function(x) x$name, dp), type = type,
    details_status = dstatus, reviews_status = rstatus, players_status = pstatus,
    exclusion_reason = exclusion, boolean_types_valid = bool_types_valid,
    is_free = is_free, price_status = price_status, price_currency = currency,
    price_usd = price_usd, price_final_usd = price_final_usd, discount_percent = num(function(x) x$price_overview$discount_percent, dp),
    release_date_raw = chr(function(x) x$release_date$date, dp), release_date = rd$date, release_precision = rd$precision,
    age_years = age_years, coming_soon = coming_soon,
    developer_main = first_of(function(x) x$developers), publisher_main = first_of(function(x) x$publishers),
    n_developers = list_len(function(x) x$developers), n_publishers = list_len(function(x) x$publishers),
    platform_windows = plat_w, platform_mac = plat_m, platform_linux = plat_l,
    n_platforms = n_plat, n_platforms_confirmed = n_plat_confirmed,
    has_single = vapply(modes, function(m) m$has_single, logical(1), USE.NAMES = FALSE),
    has_multi = vapply(modes, function(m) m$has_multi, logical(1), USE.NAMES = FALSE),
    mode_group = vapply(modes, function(m) as.character(m$mode_group), character(1), USE.NAMES = FALSE),
    genres = genres_str,
    n_genres = n_genres_vec,
    n_categories = list_len(function(x) x$categories),
    required_age = num(function(x) x$required_age, dp), dlc_count = num(function(x) x$dlc_count, dp),
    supported_languages_n = num(function(x) x$supported_languages_n, dp),
    metacritic_score = num(function(x) x$metacritic_score, dp), achievements_total = num(function(x) x$achievements_total, dp),
    store_recommendations_total = num(function(x) x$recommendations_total, dp),
    total_reviews = tot, total_positive = pos, total_negative = neg,
    positive_share = ifelse(!is.na(tot) & tot > 0 & !is.na(pos) & pos <= tot, pos / tot, NA_real_),
    reviews_consistent = strict_lgl_field(function(x) x$consistent, rp),
    current_players = num(function(x) x$player_count, pp),
    collected_details_utc = chr(function(x) x$collected_at_utc, d), collected_reviews_utc = chr(function(x) x$collected_at_utc, r),
    collected_players_utc = chr(function(x) x$collected_at_utc, p),
    stringsAsFactors = FALSE
  )
  df <- cbind(df, as.data.frame(flags))
  df$in_analysis_base <- is.na(df$exclusion_reason)
  df
}

sample_funnel <- function(df) {
  steps <- c("no_details", "not_game", "coming_soon", "unknown_release_status", "no_review_data")
  n <- nrow(df); out <- data.frame(step = "Відібрано AppID (префікс перестановки)", n_remaining = n, n_excluded = 0L, stringsAsFactors = FALSE)
  labels <- c(no_details = "appdetails недоступний (success=false, 404, збій)",
              not_game = "тип не «game»",
              coming_soon = "ще не вийшла (coming_soon=true)",
              unknown_release_status = "невідомий або некоректний статус релізу (coming_soon=NA)",
              no_review_data = "немає даних про відгуки")
  rem <- n
  for (s in steps) {
    k <- sum(df$exclusion_reason %in% s)
    rem <- rem - k
    out <- rbind(out, data.frame(step = paste("Виключено:", labels[[s]]), n_remaining = rem, n_excluded = k, stringsAsFactors = FALSE))
  }
  out
}
