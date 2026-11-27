# Перевірки якості даних. Кожна перевірка повертає кількість порушень; помилки (error) блокують
# створення snapshot, попередження (warning) фіксуються у звіті, інформація (info) — для опису даних.

check_row <- function(name, severity, n_checked, n_violations, description) {
  data.frame(check = name, severity = severity, n_checked = n_checked, n_violations = n_violations,
             passed = n_violations == 0, description = description, stringsAsFactors = FALSE)
}

validate_games <- function(df, cfg, reference_date, now_time = Sys.time()) {
  base <- df[df$in_analysis_base %in% TRUE, , drop = FALSE]
  rev_ok <- df[df$reviews_status %in% "ok", , drop = FALSE]
  paid <- df[df$price_status %in% "paid", , drop = FALSE]
  ts <- function(x) suppressWarnings(as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  now <- now_time
  rows <- list(
    check_row("appid_unique", "error", nrow(df), sum(duplicated(df$appid)), "AppID унікальні"),
    check_row("appid_positive", "error", nrow(df), sum(is.na(df$appid) | df$appid <= 0), "AppID — додатні цілі"),
    check_row("reviews_sum", "error", nrow(rev_ok), sum(!(rev_ok$reviews_consistent %in% TRUE)), "total_positive + total_negative = total_reviews"),
    check_row("reviews_nonneg_integer", "error", nrow(rev_ok),
              sum(rev_ok$total_reviews < 0 | rev_ok$total_reviews != floor(rev_ok$total_reviews) | is.na(rev_ok$total_reviews)), "лічильники відгуків — невід'ємні цілі"),
    check_row("positive_share_range", "error", sum(!is.na(df$positive_share)), sum(df$positive_share < 0 | df$positive_share > 1, na.rm = TRUE), "частка позитивних у [0, 1]"),
    check_row("price_nonneg", "error", sum(!is.na(df$price_usd)), sum(df$price_usd < 0, na.rm = TRUE), "ціна невід'ємна"),
    check_row("free_has_zero_price", "error", sum(df$price_status %in% "free"), sum(df$price_status %in% "free" & !(df$price_usd %in% 0)), "безкоштовна гра має ціну 0 лише за is_free"),
    check_row("paid_price_positive", "warning", nrow(paid), sum(paid$price_usd <= 0, na.rm = TRUE), "платна гра з ціною 0 (можливо, помилка або акція)"),
    check_row("final_not_above_initial", "error", sum(!is.na(paid$price_final_usd)), sum(paid$price_final_usd > paid$price_usd, na.rm = TRUE), "ціна зі знижкою не перевищує базову"),
    check_row("discount_range", "error", sum(!is.na(df$discount_percent)), sum(df$discount_percent < 0 | df$discount_percent > 100, na.rm = TRUE), "знижка у [0, 100]"),
    check_row("currency_expected", "warning", sum(df$price_status %in% c("paid", "paid_currency_mismatch")), sum(df$price_status %in% "paid_currency_mismatch"), "валюта збігається з очікуваною (USD)"),
    check_row("paid_without_price", "warning", sum(df$is_free %in% FALSE), sum(df$price_status %in% "paid_no_price"), "платна гра без price_overview (NA, не 0)"),
    check_row("release_date_range", "warning", sum(!is.na(df$release_date)),
              sum(df$release_date < as.Date("1990-01-01") | df$release_date > reference_date, na.rm = TRUE), "дата випуску в 1990-01-01…дата збору"),
    check_row("release_date_missing_in_base", "warning", nrow(base), sum(is.na(base$release_date)), "у вибірці аналізу немає розібраної дати випуску"),
    check_row("age_nonneg", "warning", sum(!is.na(df$age_years)), sum(df$age_years < 0, na.rm = TRUE), "вік гри невід'ємний"),
    check_row("name_present", "warning", sum(df$details_status %in% "ok"), sum(df$details_status %in% "ok" & (is.na(df$name) | !nzchar(df$name))), "назва гри непорожня"),
    check_row("timestamps_valid", "error", sum(!is.na(df$collected_details_utc)),
              sum(is.na(ts(df$collected_details_utc[!is.na(df$collected_details_utc)])) | ts(df$collected_details_utc[!is.na(df$collected_details_utc)]) > now),
              "час збору розбирається й не в майбутньому"),
    check_row("genres_nonempty_in_base", "info", nrow(base), sum(is.na(base$genres) | !nzchar(base$genres)), "ігри без жодного жанру"),
    check_row("modes_unclassified_in_base", "info", nrow(base), sum(is.na(base$mode_group)), "ігри без категорій single/multi (не потрапляють у групи режимів)"),
    check_row("zero_reviews_in_base", "info", nrow(base), sum(base$total_reviews == 0, na.rm = TRUE), "ігри без жодного відгуку (справжній нуль)")
  )
  do.call(rbind, rows)
}

missingness_table <- function(df) {
  data.frame(column = names(df), n = nrow(df), n_missing = vapply(df, function(x) sum(is.na(x)), numeric(1)),
             share_missing = vapply(df, function(x) mean(is.na(x)), numeric(1)), stringsAsFactors = FALSE, row.names = NULL)
}
