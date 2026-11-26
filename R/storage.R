# Сховище сирих даних: append-only JSONL-«книги» (ledger) по одному на джерело.
#
# * Кожен запис = один термінальний або тимчасовий результат для (appid, джерело).
# * Записи ніколи не змінюються й не видаляються: повторний запуск лише дописує.
# * Проєкція за білим списком виконується ДО запису; у ledger немає відповідей цілком.
# * sha256 корисного навантаження дозволяє перевірити цілісність.
# * Відновлення: appid із термінальним записом пропускаються; тимчасові збої повторюються,
#   доки не набереться max_failed_attempts (тоді запис вважається остаточною невдачею).

LEDGER_SCHEMA_VERSION <- "1.0.0"
TERMINAL_STATUSES <- c("ok", "no_data", "not_found", "forbidden", "schema_error")

collection_paths <- function(root, collection_id) {
  dir <- file.path(root, "data", "raw", collection_id)
  list(dir = dir,
       catalog = file.path(dir, "catalog.csv"),
       order = file.path(dir, "sample_order.csv"),
       meta = file.path(dir, "collection_meta.json"),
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
  parsed <- lapply(lines, function(l) tryCatch(jsonlite::fromJSON(l, simplifyVector = FALSE), error = function(e) NULL))
  bad <- vapply(parsed, is.null, logical(1))
  list(records = parsed[!bad], n_bad = sum(bad))
}

# Стан кожного appid: чи термінальний, скільки було спроб.
ledger_state <- function(path, max_failed_attempts = 3L) {
  rd <- ledger_read(path)
  if (length(rd$records) == 0) {
    return(data.frame(appid = integer(), last_status = character(), n_records = integer(), terminal = logical(),
                      stringsAsFactors = FALSE))
  }
  appid <- vapply(rd$records, function(r) as.integer(r$appid), integer(1))
  status <- vapply(rd$records, function(r) as.character(r$status), character(1))
  df <- data.frame(appid = appid, status = status, stringsAsFactors = FALSE)
  ids <- unique(df$appid)
  out <- do.call(rbind, lapply(ids, function(i) {
    s <- df$status[df$appid == i]
    data.frame(appid = i, last_status = s[length(s)], n_records = length(s),
               terminal = any(s %in% TERMINAL_STATUSES) || length(s) >= max_failed_attempts,
               stringsAsFactors = FALSE)
  }))
  out
}

# Останній термінальний (або, якщо його немає, останній) запис кожного appid.
ledger_latest <- function(path) {
  rd <- ledger_read(path)
  if (length(rd$records) == 0) return(list())
  by_id <- split(rd$records, vapply(rd$records, function(r) as.character(r$appid), character(1)))
  lapply(by_id, function(recs) {
    term <- Filter(function(r) r$status %in% TERMINAL_STATUSES, recs)
    if (length(term)) term[[length(term)]] else recs[[length(recs)]]
  })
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
