# Каталог AppID: IStoreService/GetAppList (потребує ключ). Пріоритетний, не застарілий інтерфейс.
# Структура відповіді {response: {apps: [...], have_more_results, last_appid}} відома з практики,
# але в документації Steamworks не описана — тому розбір суворий, а probe фіксує фактичну форму.

catalog_request <- function(cfg, key, last_appid = 0, max_results = NULL) {
  cc <- cfg$catalog
  params <- list(include_games = cc$include_games, include_dlc = cc$include_dlc,
                 include_software = cc$include_software, include_videos = cc$include_videos,
                 include_hardware = cc$include_hardware, last_appid = last_appid,
                 max_results = max_results %||% cc$max_results)
  query <- if (identical(cc$param_style, "input_json")) {
    list(key = key, input_json = to_json(params))
  } else {
    c(list(key = key), lapply(params, function(v) if (is.logical(v)) tolower(as.character(v)) else v))
  }
  list(url = steam_url(cfg, "web_api", cc$endpoint), query = query)
}

parse_catalog_page <- function(json) {
  resp <- json$response
  if (is.null(resp) || !is.list(resp)) {
    return(list(state = "schema_error", reason = "немає об'єкта response"))
  }
  apps <- resp$apps
  if (is.null(apps)) apps <- list()          # остання/порожня сторінка
  rows <- lapply(apps, function(a) {
    if (is.null(a$appid)) return(NULL)
    data.frame(appid = as.integer(a$appid), name = a$name %||% NA_character_,
               last_modified = as.numeric(a$last_modified %||% NA_real_),
               price_change_number = as.numeric(a$price_change_number %||% NA_real_),
               stringsAsFactors = FALSE)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(apps) > 0 && length(rows) == 0) {
    return(list(state = "schema_error", reason = "елементи apps без поля appid"))
  }
  page <- if (length(rows)) do.call(rbind, rows) else
    data.frame(appid = integer(), name = character(), last_modified = numeric(),
               price_change_number = numeric(), stringsAsFactors = FALSE)
  list(state = "ok", apps = page, have_more = isTRUE(resp$have_more_results),
       last_appid = resp$last_appid %||% NA)
}

# Усі сторінки каталогу. Повертає список: apps (унікальні, впорядковані за appid), pages, requests.
fetch_catalog <- function(ctx, max_pages = 30L, max_results = NULL) {
  if (!nzchar(ctx$key)) {
    stop("STEAM_API_KEY не задано: IStoreService/GetAppList потребує ключ (див. README, .Renviron.example).", call. = FALSE)
  }
  cfg <- ctx$cfg
  pages <- list(); last <- 0
  for (i in seq_len(max_pages)) {
    rq <- catalog_request(cfg, ctx$key, last_appid = last, max_results = max_results)
    r <- steam_get(ctx, "catalog", rq$url, rq$query, salt = as.character(last))
    if (r$status != "ok") {
      stop(sprintf("Каталог: сторінка %d, статус '%s' (HTTP %s). Повторіть пізніше.",
                   i, r$status, r$http_status), call. = FALSE)
    }
    p <- parse_catalog_page(r$json)
    if (p$state != "ok") stop("Каталог: змінилась структура відповіді (", p$reason, ").", call. = FALSE)
    pages[[i]] <- p$apps
    log_info(sprintf("Каталог: сторінка %d, %d записів, ще є: %s", i, nrow(p$apps), p$have_more))
    if (!p$have_more || nrow(p$apps) == 0) break
    if (is.na(p$last_appid) || p$last_appid <= last) stop("Каталог: last_appid не просувається — зупинка.", call. = FALSE)
    last <- p$last_appid
  }
  apps <- do.call(rbind, pages)
  apps <- apps[!duplicated(apps$appid), , drop = FALSE]
  apps <- apps[order(apps$appid), , drop = FALSE]
  rownames(apps) <- NULL
  list(apps = apps, pages = length(pages), complete = !p$have_more)
}
