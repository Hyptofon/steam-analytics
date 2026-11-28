# Перевірки якості даних. Розділяють рівні критичності:
#   * error   — порушення інваріантів цілісності / схеми (блокує snapshot);
#   * warning — неповні або граничні характеристики (документується у звіті, не ховається);
#   * info    — описова структура вибірки.

check_row <- function(name, severity, n_checked, n_violations, description) {
  data.frame(check = name, severity = severity, n_checked = as.integer(n_checked),
             n_violations = as.integer(n_violations),
             passed = n_violations == 0L, description = description, stringsAsFactors = FALSE)
}

validate_games <- function(df, cfg, reference_date, now_time = Sys.time()) {
  base <- df[df$in_analysis_base %in% TRUE, , drop = FALSE]
  det_ok <- df[df$details_status %in% "ok", , drop = FALSE]
  rev_ok <- df[df$reviews_status %in% "ok", , drop = FALSE]
  paid <- df[df$price_status %in% "paid", , drop = FALSE]
  ply_ok <- df[df$players_status %in% "ok", , drop = FALSE]

  ts <- function(x) suppressWarnings(as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  bad_ts <- function(vec) {
    x <- vec[!is.na(vec) & nzchar(vec)]
    if (!length(x)) return(0L)
    p <- ts(x)
    sum(is.na(p) | p > now_time)
  }
  is_nonneg_int <- function(v) !is.na(v) & is.finite(v) & v >= 0 & v == floor(v)

  has_steam_id <- det_ok[!is.na(det_ok$steam_appid), , drop = FALSE]
  has_zero_rev <- rev_ok[!is.na(rev_ok$total_reviews) & rev_ok$total_reviews == 0, , drop = FALSE]
  has_pos_rev <- rev_ok[!is.na(rev_ok$total_reviews) & rev_ok$total_reviews > 0, , drop = FALSE]
  has_both_date_age <- df[!is.na(df$release_date) & !is.na(df$age_years), , drop = FALSE]
  expected_age <- as.numeric(difftime(reference_date, has_both_date_age$release_date, units = "days")) / 365.25
  bad_age_diff <- sum(abs(has_both_date_age$age_years - expected_age) > 1e-4 | !is.finite(has_both_date_age$age_years), na.rm = TRUE)

  rows <- list(
    check_row("appid_unique", "error", nrow(df), sum(duplicated(df$appid)), "AppID унікальні"),
    check_row("appid_positive", "error", nrow(df), sum(is.na(df$appid) | df$appid <= 0), "AppID — додатні цілі"),
    check_row("appid_match_steam", "warning", nrow(has_steam_id),
              sum(has_steam_id$steam_appid != has_steam_id$appid),
              "steam_appid у відповіді збігається із запитаним AppID (інакше можливий редірект на пакет/інший ID)"),
    check_row("boolean_types_valid", "warning", nrow(det_ok),
              sum(det_ok$boolean_types_valid %in% FALSE),
              "підтверджені порушення логічних типів (is_free, coming_soon, platforms) у відповіді API"),
    check_row("boolean_types_legacy_unverified", "info", nrow(det_ok),
              sum(is.na(det_ok$boolean_types_valid)),
              "записи старої проєкції (11c261b) без прапорця boolean_types_valid: нормалізовано через isTRUE()"),
    check_row("unknown_release_excluded", "error", nrow(base),
              sum(!(base$coming_soon %in% FALSE)),
              "усі ігри бази аналізу мають підтверджене coming_soon = FALSE"),
    check_row("reviews_sum", "error", nrow(rev_ok),
              sum(!(rev_ok$reviews_consistent %in% TRUE)),
              "total_positive + total_negative = total_reviews"),
    check_row("reviews_nonneg_integer", "error", nrow(rev_ok),
              sum(!is_nonneg_int(rev_ok$total_reviews) | !is_nonneg_int(rev_ok$total_positive) | !is_nonneg_int(rev_ok$total_negative)),
              "total_reviews, total_positive і total_negative — невід'ємні цілі"),
    check_row("positive_share_range", "error", sum(!is.na(df$positive_share)),
              sum(!is.na(df$positive_share) & (!is.finite(df$positive_share) | df$positive_share < 0 | df$positive_share > 1)),
              "частка позитивних скінченна і в [0, 1]"),
    check_row("positive_share_zero_reviews_na", "error", nrow(has_zero_rev),
              sum(!is.na(has_zero_rev$positive_share)),
              "при 0 відгуків positive_share має значення NA (не 0)"),
    check_row("positive_share_present_when_nonzero", "error", nrow(has_pos_rev),
              sum(is.na(has_pos_rev$positive_share)),
              "при >0 відгуків positive_share обчислено"),
    check_row("price_nonneg", "error", sum(!is.na(df$price_usd)),
              sum(!is.na(df$price_usd) & (!is.finite(df$price_usd) | df$price_usd < 0)),
              "базова ціна скінченна і невід'ємна"),
    check_row("price_final_nonneg_finite", "error", sum(!is.na(df$price_final_usd)),
              sum(!is.na(df$price_final_usd) & (!is.finite(df$price_final_usd) | df$price_final_usd < 0)),
              "фінальна ціна скінченна і невід'ємна"),
    check_row("free_has_zero_price", "error", sum(df$price_status %in% "free"),
              sum(df$price_status %in% "free" & !(df$price_usd %in% 0)),
              "безкоштовна гра має ціну 0 лише за підтвердженого is_free"),
    check_row("paid_price_positive", "warning", nrow(paid), sum(paid$price_usd <= 0, na.rm = TRUE),
              "платна гра з ціною 0 (можливо, помилка або акція)"),
    check_row("final_not_above_initial", "error", sum(!is.na(paid$price_final_usd)),
              sum(paid$price_final_usd > paid$price_usd, na.rm = TRUE),
              "ціна зі знижкою не перевищує базову"),
    check_row("discount_range", "error", sum(!is.na(df$discount_percent)),
              sum(!is.na(df$discount_percent) & (!is.finite(df$discount_percent) | df$discount_percent < 0 | df$discount_percent > 100)),
              "знижка скінченна і в [0, 100]"),
    check_row("currency_expected", "warning", sum(df$price_status %in% c("paid", "paid_currency_mismatch")),
              sum(df$price_status %in% "paid_currency_mismatch"),
              "валюта збігається з очікуваною (USD)"),
    check_row("paid_without_price", "warning", sum(df$is_free %in% FALSE),
              sum(df$price_status %in% "paid_no_price"),
              "платна гра без price_overview (NA, не 0)"),
    check_row("release_date_range", "warning", sum(!is.na(df$release_date)),
              sum(df$release_date < as.Date("1990-01-01") | df$release_date > reference_date, na.rm = TRUE),
              "дата випуску в 1990-01-01…дата збору"),
    check_row("release_precision_valid", "error", nrow(df),
              sum(!(df$release_precision %in% c("day", "month", "year", "none"))),
              "release_precision належить множині {day, month, year, none}"),
    check_row("release_date_missing_in_base", "warning", nrow(base), sum(is.na(base$release_date)),
              "у базі аналізу немає розібраної дати випуску"),
    check_row("age_consistent_with_date", "error", nrow(has_both_date_age), bad_age_diff,
              "age_years точно відповідає (reference_date - release_date) / 365.25"),
    check_row("age_nonneg", "warning", sum(!is.na(df$age_years)), sum(df$age_years < 0, na.rm = TRUE),
              "вік гри невід'ємний"),
    check_row("platforms_range_consistent", "error", sum(!is.na(df$n_platforms)),
              sum(!(df$n_platforms[!is.na(df$n_platforms)] %in% 0:3)) +
                sum(!is.na(df$n_platforms) & (is.na(df$platform_windows) | is.na(df$platform_mac) | is.na(df$platform_linux))),
              "n_platforms у 0..3 і не NA лише коли всі 3 платформи відомі"),
    check_row("current_players_nonneg_int", "error", sum(!is.na(ply_ok$current_players)),
              sum(!is_nonneg_int(ply_ok$current_players)),
              "current_players — невід'ємне ціле (або NA якщо players недоступний)"),
    check_row("name_present", "warning", nrow(det_ok),
              sum(is.na(det_ok$name) | !nzchar(det_ok$name)),
              "назва гри непорожня"),
    check_row("timestamps_details_valid", "error", sum(!is.na(df$collected_details_utc)),
              bad_ts(df$collected_details_utc),
              "час збору appdetails розбирається й не в майбутньому"),
    check_row("timestamps_reviews_valid", "error", sum(!is.na(df$collected_reviews_utc)),
              bad_ts(df$collected_reviews_utc),
              "час збору reviews розбирається й не в майбутньому"),
    check_row("timestamps_players_valid", "error", sum(!is.na(df$collected_players_utc)),
              bad_ts(df$collected_players_utc),
              "час збору players розбирається й не в майбутньому"),
    check_row("genres_nonempty_in_base", "info", nrow(base), sum(is.na(base$genres) | !nzchar(base$genres)),
              "ігри без жодного жанру (genre_* лишаються NA)"),
    check_row("modes_unclassified_in_base", "info", nrow(base), sum(is.na(base$mode_group)),
              "ігри без категорій single/multi"),
    check_row("zero_reviews_in_base", "info", nrow(base), sum(base$total_reviews == 0, na.rm = TRUE),
              "ігри без жодного відгуку (справжній нуль)")
  )
  do.call(rbind, rows)
}

missingness_table <- function(df) {
  data.frame(column = names(df), n = nrow(df), n_missing = vapply(df, function(x) sum(is.na(x)), numeric(1)),
             share_missing = vapply(df, function(x) mean(is.na(x)), numeric(1)), stringsAsFactors = FALSE, row.names = NULL)
}
