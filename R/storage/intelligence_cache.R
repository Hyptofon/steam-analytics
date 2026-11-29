# Атомарний файловий кеш для Dashboard V2 (TTL, дедуплікація, обмеження розміру, stale fallback).
# Ніколи не змінює sealed snapshot або published research bundle.

INTEL_CACHE_TTLS <- c(
  search = 6 * 3600,
  app = 6 * 3600,
  batch = 900,
  players = 900,
  prices = 3600,
  prices_history = 12 * 3600,
  reviews_history = 12 * 3600,
  changes = 6 * 3600,
  usage = 180
)

intel_cache_root <- function(root = project_root()) {
  file.path(root, "outputs", "cache", "intelligence")
}

intel_cache_key <- function(provider, endpoint, params = list()) {
  norm_p <- if (length(params)) params[order(names(params))] else list()
  payload <- paste(provider, endpoint, jsonlite::toJSON(norm_p, auto_unbox = TRUE, null = "null"), sep = "::")
  sha256_text(payload)
}

intel_cache_path <- function(cache_dir, key) {
  file.path(cache_dir, paste0(key, ".rds"))
}

# Читання запису кешу. Повертає метадані свіжості; застарілий запис може бути використаний як stale fallback.
intel_cache_get <- function(key, cache_dir = intel_cache_root(), ttl_seconds = 3600, allow_stale = TRUE) {
  fp <- intel_cache_path(cache_dir, key)
  if (!file.exists(fp)) {
    return(list(hit = FALSE, fresh = FALSE, stale = FALSE, data = NULL, fetched_utc = NA_character_))
  }
  rec <- tryCatch(readRDS(fp), error = function(e) NULL)
  if (is.null(rec) || !is.list(rec) || is.null(rec$data)) {
    return(list(hit = FALSE, fresh = FALSE, stale = FALSE, data = NULL, fetched_utc = NA_character_))
  }
  now_ep <- as.numeric(Sys.time())
  age_s <- now_ep - as.numeric(rec$fetched_epoch %||% 0)
  is_fresh <- is.finite(age_s) && age_s <= ttl_seconds
  if (!is_fresh && !isTRUE(allow_stale)) {
    return(list(hit = FALSE, fresh = FALSE, stale = FALSE, data = NULL, fetched_utc = rec$fetched_utc %||% NA_character_))
  }
  # Оновлення часу доступу (mtime) забезпечує коректний LRU-порядок при чищенні кешу
  tryCatch(Sys.setFileTime(fp, Sys.time()), error = function(e) NULL)
  list(
    hit = TRUE,
    fresh = is_fresh,
    stale = !is_fresh,
    age_seconds = max(0, age_s),
    fetched_utc = rec$fetched_utc %||% NA_character_,
    provider = rec$provider %||% NA_character_,
    endpoint = rec$endpoint %||% NA_character_,
    data = rec$data
  )
}

# Атомарний запис запису в кеш із контролем загального ліміту розміру/кількості файлів.
intel_cache_set <- function(key, data, provider = "unknown", endpoint = "",
                            cache_dir = intel_cache_root(), max_files = 500L, max_bytes = 64 * 1024^2) {
  ensure_dir(cache_dir)
  fp <- intel_cache_path(cache_dir, key)
  tmp <- paste0(fp, ".tmp.", Sys.getpid())
  on.exit(if (file.exists(tmp)) unlink(tmp, force = TRUE), add = TRUE)
  rec <- list(
    key = key,
    provider = provider,
    endpoint = endpoint,
    fetched_epoch = as.numeric(Sys.time()),
    fetched_utc = utc_iso(),
    data = data
  )
  ok <- tryCatch({
    saveRDS(rec, tmp)
    file.rename(tmp, fp)
  }, error = function(e) FALSE)
  if (isTRUE(ok)) {
    intel_cache_prune(cache_dir = cache_dir, max_files = max_files, max_bytes = max_bytes)
  }
  invisible(isTRUE(ok))
}

intel_cache_prune <- function(cache_dir = intel_cache_root(), max_files = 500L, max_bytes = 64 * 1024^2) {
  if (!dir.exists(cache_dir)) return(invisible(0L))
  files <- list.files(cache_dir, pattern = "\\.rds$", full.names = TRUE)
  if (!length(files)) return(invisible(0L))
  info <- file.info(files)
  info$path <- rownames(info)
  info <- info[!is.na(info$size), , drop = FALSE]
  total_b <- sum(info$size)
  if (nrow(info) <= max_files && total_b <= max_bytes) return(invisible(0L))
  ord <- info[order(info$mtime, decreasing = FALSE), , drop = FALSE]
  removed <- 0L
  for (i in seq_len(nrow(ord))) {
    if ((nrow(ord) - removed) <= max_files && total_b <= max_bytes) break
    if ((nrow(ord) - removed) <= 1L && total_b <= max_bytes) break
    if (unlink(ord$path[i], force = TRUE) == 0L) {
      total_b <- total_b - ord$size[i]
      removed <- removed + 1L
    }
  }
  invisible(removed)
}

intel_cache_stats <- function(cache_dir = intel_cache_root()) {
  if (!dir.exists(cache_dir)) return(list(n_files = 0L, total_mb = 0, last_utc = NA_character_))
  files <- list.files(cache_dir, pattern = "\\.rds$", full.names = TRUE)
  if (!length(files)) return(list(n_files = 0L, total_mb = 0, last_utc = NA_character_))
  info <- file.info(files)
  last_t <- max(info$mtime, na.rm = TRUE)
  list(
    n_files = length(files),
    total_mb = round(sum(info$size, na.rm = TRUE) / (1024^2), 2),
    last_utc = if (is.finite(as.numeric(last_t))) format(as.POSIXct(last_t, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ") else NA_character_
  )
}
