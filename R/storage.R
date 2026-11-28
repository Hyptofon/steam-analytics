# Сховище сирих даних: append-only JSONL-«книги» (ledger) по одному на джерело.
#
# * Кожен запис = один термінальний або тимчасовий результат для (appid, джерело).
# * Записи ніколи не змінюються й не видаляються: повторний запуск лише дописує.
# * Проєкція за білим списком виконується ДО запису; у ledger немає відповідей цілком.
# * sha256 корисного навантаження дозволяє перевірити цілісність.
# * Класифікація статусів (P1-05):
#     - безумовно термінальні (не повторюються): ok, no_data, not_found;
#     - авторизація/доступ (forbidden) і розбір схеми (schema_error) НЕ є назавжди
#       термінальними за 1 збоєм: їх можна безпечно перезапитувати після виправлення ключа/парсера,
#       не створюючи дублікатів для вже успішних (ok) записів;
#     - тимчасові збої (rate_limited, server_error, network_error, invalid_json, client_error)
#       повторюються до max_failed_attempts.

LEDGER_SCHEMA_VERSION <- "1.0.0"
PERMANENT_TERMINAL_STATUSES <- c("ok", "no_data", "not_found")
TERMINAL_STATUSES <- PERMANENT_TERMINAL_STATUSES

STATUS_CATEGORIES <- c(
  ok = "success",
  no_data = "genuine_missing_data",
  not_found = "permanent_unavailable",
  forbidden = "authentication_failure",
  schema_error = "schema_mismatch",
  rate_limited = "rate_limited",
  server_error = "transient_failure",
  network_error = "transient_failure",
  invalid_json = "transient_failure",
  client_error = "transient_failure"
)

status_category <- function(status) {
  out <- unname(STATUS_CATEGORIES[as.character(status)])
  out[is.na(out)] <- "unknown"
  out
}

collection_paths <- function(root, collection_id) {
  dir <- file.path(root, "data", "raw", collection_id)
  list(dir = dir,
       catalog = file.path(dir, "catalog.csv"),
       order = file.path(dir, "sample_order.csv"),
       meta = file.path(dir, "collection_meta.json"),
       http_state = file.path(dir, "http_state.json"),
       details = file.path(dir, "details.jsonl"),
       reviews = file.path(dir, "reviews.jsonl"),
       players = file.path(dir, "players.jsonl"))
}

# Якщо процес обірвався посеред рядка, файл не закінчується '\n': відсікаємо недописаний хвіст.
ledger_repair <- function(path) {
  if (!file.exists(path) || file.size(path) == 0) return(invisible(0L))
  bytes <- readBin(path, "raw", file.size(path))
  if (bytes[length(bytes)] == as.raw(10)) return(invisible(0L))
  nl <- which(bytes == as.raw(10))
  keep <- if (length(nl)) nl[length(nl)] else 0L
  dropped <- length(bytes) - keep
  writeBin(bytes[seq_len(keep)], path)
  log_warn("Ledger ", basename(path), ": відсічено недописаний рядок (", dropped, " байт).")
  invisible(dropped)
}

ledger_record <- function(rec, run_id) {
  payload_json <- if (is.null(rec$payload)) NULL else to_json(rec$payload)
  list(schema_version = LEDGER_SCHEMA_VERSION, run_id = run_id,
       appid = rec$appid, source = rec$source, status = rec$status,
       status_category = status_category(rec$status),
       http_status = rec$http_status, attempts = rec$attempts,
       collected_at_utc = rec$collected_at_utc, reason = rec$reason,
       endpoint_kind = rec$endpoint_kind %||% NA_character_,
       payload = rec$payload,
       payload_sha256 = if (is.null(payload_json)) NA_character_ else sha256_text(payload_json))
}

ledger_append <- function(path, rec, run_id) {
  ensure_dir(dirname(path))
  line <- to_json(ledger_record(rec, run_id))
  cat(line, "\n", file = path, append = TRUE, sep = "")
  invisible(TRUE)
}

# Читає всі записи; пошкоджені рядки пропускає й лічить (а не мовчить про них).
ledger_read <- function(path) {
  if (!file.exists(path) || file.size(path) == 0) return(list(records = list(), n_bad = 0L))
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lines <- lines[nzchar(lines)]
  if (length(lines) == 0) return(list(records = list(), n_bad = 0L))
  parsed <- lapply(lines, function(l) tryCatch(jsonlite::fromJSON(l, simplifyVector = FALSE), error = function(e) NULL))
  bad <- vapply(parsed, is.null, logical(1))
  list(records = parsed[!bad], n_bad = sum(bad))
}

# Стан кожного appid у O(N): чи термінальний, скільки було спроб (з урахуванням retry_statuses).
# Якщо allow_retry_statuses містить "schema_error" або "forbidden", старі записи цих статусів
# не блокують повторну спробу (при цьому вже наявні "ok"/"no_data"/"not_found" лишаються термінальними).
ledger_state <- function(path, max_failed_attempts = 3L, allow_retry_statuses = character()) {
  rd <- ledger_read(path)
  if (length(rd$records) == 0) {
    return(data.frame(appid = integer(), last_status = character(), last_category = character(),
                      n_records = integer(), n_effective_failures = integer(),
                      terminal = logical(), stringsAsFactors = FALSE))
  }
  recs <- rd$records
  appid <- vapply(recs, function(r) as.integer(r$appid), integer(1))
  status <- vapply(recs, function(r) as.character(r$status), character(1))
  is_perm <- status %in% PERMANENT_TERMINAL_STATUSES
  is_ignored <- status %in% allow_retry_statuses

  idx_by_id <- split(seq_along(appid), appid)
  ids <- as.integer(names(idx_by_id))
  n_records <- unname(lengths(idx_by_id))
  last_idx <- vapply(idx_by_id, function(k) k[length(k)], integer(1), USE.NAMES = FALSE)
  last_status <- status[last_idx]
  has_perm <- vapply(idx_by_id, function(k) any(is_perm[k]), logical(1), USE.NAMES = FALSE)
  n_eff <- vapply(idx_by_id, function(k) sum(!is_perm[k] & !is_ignored[k]), integer(1), USE.NAMES = FALSE)
  term <- has_perm | (n_eff >= max_failed_attempts)
  term_reason <- ifelse(has_perm,
                        ifelse(last_status %in% PERMANENT_TERMINAL_STATUSES, paste0("permanent_", last_status), "permanent_prior"),
                        ifelse(term, "retry_exhausted", "pending"))

  data.frame(
    appid = ids,
    last_status = last_status,
    last_category = status_category(last_status),
    n_records = n_records,
    n_effective_failures = n_eff,
    terminal = term,
    terminal_reason = term_reason,
    stringsAsFactors = FALSE
  )
}

summarize_ledger_outcomes <- function(path, max_failed_attempts = 3L) {
  st <- ledger_state(path, max_failed_attempts = max_failed_attempts)
  if (nrow(st) == 0L) {
    return(data.frame(last_status = character(), last_category = character(),
                      terminal_reason = character(), n_appids = integer(), stringsAsFactors = FALSE))
  }
  stats::aggregate(
    list(n_appids = st$appid),
    by = list(last_status = st$last_status, last_category = st$last_category, terminal_reason = st$terminal_reason),
    FUN = length
  )
}

# Останній безумовно термінальний (або, якщо його немає, останній) запис кожного appid у O(N).
ledger_latest <- function(path) {
  rd <- ledger_read(path)
  if (length(rd$records) == 0) return(list())
  recs <- rd$records
  keys <- vapply(recs, function(r) as.character(r$appid), character(1))
  status <- vapply(recs, function(r) as.character(r$status), character(1))
  is_perm <- status %in% PERMANENT_TERMINAL_STATUSES
  idx_by_key <- split(seq_along(recs), keys)
  pick <- vapply(idx_by_key, function(k) {
    perm_k <- k[is_perm[k]]
    if (length(perm_k)) perm_k[length(perm_k)] else k[length(k)]
  }, integer(1))
  out <- recs[pick]
  names(out) <- names(idx_by_key)
  out
}

# Перевірка цілісності: sha256 навантаження перераховується.
ledger_verify <- function(path) {
  rd <- ledger_read(path)
  bad <- 0L
  for (r in rd$records) {
    if (!is.null(r$payload)) {
      if (!identical(sha256_text(to_json(r$payload)), r$payload_sha256)) bad <- bad + 1L
    }
  }
  list(n_records = length(rd$records), n_unparseable = rd$n_bad, n_hash_mismatch = bad,
       ok = rd$n_bad == 0L && bad == 0L)
}
