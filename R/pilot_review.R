# Технічний огляд пілоту (шлюз G3): чи доступні поля, яка частка валідних ігор, які статуси й швидкість.
# УВАГА: функція навмисно НЕ рахує жодного зв'язку між ціною та кількістю відгуків — пілот не
# використовується для вибору моделей чи гіпотез (протокол §«Пілот»).

pilot_review <- function(paths, cfg, order, reference_date = Sys.Date(), max_failed_attempts = 3L) {
  ids <- order$appid[seq_len(min(cfg$sampling$pilot_size, nrow(order)))]
  df <- build_games_table(paths, ids, cfg, reference_date)
  games <- df[df$type %in% "game" & !(df$coming_soon %in% TRUE), , drop = FALSE]
  share <- function(x) if (length(x)) mean(x) else NA_real_
  status_tab <- function(col, label) {
    t <- table(factor(ifelse(is.na(df[[col]]), "не запитувався", df[[col]])))
    data.frame(section = "статуси", metric = paste(label, names(t)), value = as.numeric(t), stringsAsFactors = FALSE)
  }
  processed <- sum(df$details_status %in% c("ok", "no_data", "not_found", "forbidden", "schema_error"))
  rows <- rbind(
    data.frame(section = "вибірка", metric = c("AppID у пілоті", "оброблено (є остаточний запис appdetails)", "валідних ігор (type=game, вже вийшла)", "частка валідних серед оброблених"),
               value = c(length(ids), processed, nrow(games), if (processed > 0) nrow(games) / processed else NA_real_), stringsAsFactors = FALSE),
    status_tab("details_status", "appdetails:"), status_tab("reviews_status", "reviews:"), status_tab("players_status", "players:"),
    data.frame(section = "наявність полів (валідні ігри)",
               metric = c("є ціна у USD (платні й безкоштовні)", "платні: є price_overview у USD", "є розібрана дата випуску",
                          "є хоча б один жанр", "визначено режим (single/multi/both)", "є дані про відгуки", "є поточний онлайн (player_count)",
                          "позначено Indie", "є Early Access"),
               value = c(share(!is.na(games$price_usd)), share(games$price_status[games$is_free %in% FALSE] %in% "paid"), share(!is.na(games$release_date)),
                         share(!is.na(games$genres) & nzchar(games$genres)), share(!is.na(games$mode_group)), share(games$reviews_status %in% "ok"),
                         share(games$players_status %in% "ok"), share(games$genre_indie %in% TRUE), share(games$genre_early_access %in% TRUE)),
               stringsAsFactors = FALSE)
  )
  rows$n_games <- nrow(games)
  rows
}
