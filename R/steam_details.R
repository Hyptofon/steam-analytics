# Steam Store appdetails. Неофіційний endpoint (без гарантій стабільності) — ізольований у цьому модулі.
# Зберігаємо лише білий список структурованих фактів: без описів, скриншотів, відео й HTML-контенту.

details_request <- function(cfg, appid) {
  list(url = steam_url(cfg, "store", cfg$details$endpoint),
       query = list(appids = appid, cc = cfg$store$country_code, l = cfg$store$language))
}

strict_logical_scalar <- function(x) {
  if (is.null(x)) return(list(value = NA, valid = TRUE))
  if (is.logical(x) && length(x) == 1L) return(list(value = x, valid = TRUE))
  list(value = NA, valid = FALSE)
}

# Розбір відповіді {"<appid>": {success, data}}.
parse_appdetails <- function(json, appid) {
  if (!is.list(json) || is.null(names(json))) {
    return(list(state = "schema_error", reason = "корінь відповіді не є об'єктом з ключем appid"))
  }
  entry <- json[[as.character(appid)]]
  if (is.null(entry) || is.null(entry$success)) {
    return(list(state = "schema_error", reason = "немає запису для appid або поля success"))
  }
  if (!is.logical(entry$success) || length(entry$success) != 1L || is.na(entry$success)) {
    return(list(state = "schema_error", reason = "поле success не є логічним скаляром"))
  }
  if (!identical(entry$success, TRUE)) return(list(state = "no_data", reason = "success=false"))
  if (!is.list(entry$data) || is.null(entry$data$type)) {
    return(list(state = "schema_error", reason = "success=true, але немає data$type"))
  }
  list(state = "ok", data = entry$data)
}

count_supported_languages <- function(html) {
  if (is.null(html) || is.na(html) || !nzchar(trimws(as.character(html)))) return(NA_integer_)
  txt <- gsub("<[^>]+>", "", as.character(html))
  txt <- gsub("\\*?\\s*languages with full audio support", "", txt, ignore.case = TRUE)
  parts <- trimws(gsub("\\*", "", strsplit(txt, ",", fixed = TRUE)[[1]]))
  n <- sum(nzchar(parts))
  if (n == 0L) NA_integer_ else as.integer(n)
}

named_pairs <- function(x) {
  if (is.null(x)) return(NULL)
  if (length(x) == 0) return(list())
  lapply(x, function(e) list(id = as.character(e$id %||% NA), description = e$description %||% NA_character_))
}

# Білий список полів. Відсутнє необов'язкове поле лишається NULL (не 0 і не FALSE): NA ≠ 0.
# Некоректні логічні типи НЕ перетворюються на FALSE через isTRUE(), а фіксуються прапорцем boolean_types_valid.
project_appdetails <- function(data) {
  po <- data$price_overview
  pl_raw <- data$platforms
  plat_w <- if (is.null(pl_raw)) list(value = NA, valid = TRUE) else strict_logical_scalar(pl_raw$windows)
  plat_m <- if (is.null(pl_raw)) list(value = NA, valid = TRUE) else strict_logical_scalar(pl_raw$mac)
  plat_l <- if (is.null(pl_raw)) list(value = NA, valid = TRUE) else strict_logical_scalar(pl_raw$linux)
  platforms <- if (is.null(pl_raw)) NULL else list(
    windows = plat_w$value,
    mac = plat_m$value,
    linux = plat_l$value
  )
  free_chk <- strict_logical_scalar(data$is_free)
  cs_chk <- if (is.null(data$release_date)) list(value = NA, valid = TRUE) else strict_logical_scalar(data$release_date$coming_soon)
  bool_valid <- isTRUE(free_chk$valid) && isTRUE(cs_chk$valid) &&
                isTRUE(plat_w$valid) && isTRUE(plat_m$valid) && isTRUE(plat_l$valid)

  list(
    type = data$type,
    name = data$name %||% NA_character_,
    steam_appid = suppressWarnings(as.integer(data$steam_appid %||% NA)),
    required_age = suppressWarnings(as.integer(data$required_age %||% NA)),
    is_free = free_chk$value,
    boolean_types_valid = bool_valid,
    dlc_count = if (is.null(data$dlc)) NULL else as.integer(length(data$dlc)),
    developers = if (is.null(data$developers)) NULL else as.list(unlist(data$developers)),
    publishers = if (is.null(data$publishers)) NULL else as.list(unlist(data$publishers)),
    platforms = platforms,
    categories = named_pairs(data$categories),
    genres = named_pairs(data$genres),
    release_date = if (is.null(data$release_date)) NULL else
      list(coming_soon = cs_chk$value,
           date = data$release_date$date %||% NA_character_),
    supported_languages_n = count_supported_languages(data$supported_languages),
    price_overview = if (is.null(po)) NULL else
      list(currency = po$currency %||% NA_character_,
           initial = suppressWarnings(as.numeric(po$initial %||% NA)),
           final = suppressWarnings(as.numeric(po$final %||% NA)),
           discount_percent = suppressWarnings(as.numeric(po$discount_percent %||% NA))),
    metacritic_score = if (is.null(data$metacritic$score)) NULL else suppressWarnings(as.integer(data$metacritic$score)),
    recommendations_total = if (is.null(data$recommendations$total)) NULL else suppressWarnings(as.numeric(data$recommendations$total)),
    achievements_total = if (is.null(data$achievements$total)) NULL else suppressWarnings(as.numeric(data$achievements$total)),
    fields_present = as.list(sort(names(data)))
  )
}

# Один AppID -> запис для ledger (без виконання запису).
fetch_appdetails <- function(ctx, appid) {
  rq <- details_request(ctx$cfg, appid)
  r <- steam_get(ctx, "appdetails", rq$url, rq$query, salt = as.character(appid))
  at <- utc_iso(ctx$now_time())
  rec <- list(appid = as.integer(appid), source = "appdetails", http_status = r$http_status,
              attempts = r$attempts, collected_at_utc = at, status = r$status, reason = NA_character_, payload = NULL)
  if (r$status != "ok") { rec$reason <- r$error; return(rec) }
  p <- parse_appdetails(r$json, appid)
  rec$status <- p$state
  if (p$state == "ok") rec$payload <- project_appdetails(p$data) else rec$reason <- p$reason
  rec
}
