# Читання та перевірка config/collection.yml.

load_config <- function(path = file.path(project_root(), "config", "collection.yml")) {
  cfg <- yaml::read_yaml(path)
  # Перевизначення хостів — ЛИШЕ для тестів проти локального mock-сервера.
  web <- Sys.getenv("STEAM_ANALYTICS_WEBAPI_HOST", "")
  store <- Sys.getenv("STEAM_ANALYTICS_STORE_HOST", "")
  if (nzchar(web)) cfg$hosts$web_api <- web
  if (nzchar(store)) cfg$hosts$store <- store
  validate_config(cfg)
  cfg
}

validate_config <- function(cfg) {
  need <- list(
    c("schema_version"), c("seed"), c("hosts", "web_api"), c("hosts", "store"),
    c("store", "country_code"), c("store", "language"), c("store", "expected_currency"),
    c("http", "max_retries"), c("http", "backoff_base_seconds"), c("http", "breaker", "consecutive_failures"),
    c("rate_limits", "appdetails", "min_interval_seconds"),
    c("budgets", "max_requests_per_run"),
    c("reviews", "endpoint_kind"), c("sampling", "pilot_size"), c("sampling", "target_valid_games")
  )
  missing <- vapply(need, function(p) is.null(do.call(pluck_chr, c(list(cfg), as.list(p)))), logical(1))
  if (any(missing)) {
    stop("У config/collection.yml бракує полів: ",
         paste(vapply(need[missing], paste, character(1), collapse = "$"), collapse = ", "), call. = FALSE)
  }
  if (!cfg$reviews$endpoint_kind %in% c("service", "legacy")) {
    stop("reviews.endpoint_kind має бути 'service' або 'legacy'.", call. = FALSE)
  }
  if (!is.numeric(cfg$seed) || length(cfg$seed) != 1L) stop("seed має бути одним числом.", call. = FALSE)
  invisible(TRUE)
}

# Семантично значущі параметри, зміна яких змінює визначення даних і заборонена при resume.
semantic_config <- function(cfg) {
  list(
    schema_version = as.character(cfg$schema_version),
    seed = as.numeric(cfg$seed),
    store = cfg$store[c("country_code", "language", "expected_currency")],
    catalog = cfg$catalog[c("include_games", "include_dlc", "include_software", "include_videos", "include_hardware")],
    reviews = cfg$reviews[c("endpoint_kind", "languages", "purchase_type", "filter_offtopic_activity",
                            "review_type", "filter", "num_per_page")],
    sampling = list(valid_requires = cfg$sampling$valid_requires)
  )
}

semantic_config_sha256 <- function(cfg) {
  sha256_text(to_json(semantic_config(cfg)))
}

# TRUE, якщо хости — офіційні хости Steam (а не mock). Потрібно, щоб probe не видавав
# результат на mock-сервері за результат реального Steam.
is_official_steam_host <- function(cfg) {
  grepl("^https://(api\\.steampowered\\.com|partner\\.steam-api\\.com|store\\.steampowered\\.com)$",
        c(cfg$hosts$web_api, cfg$hosts$store))
}
