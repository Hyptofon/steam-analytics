# Журналювання з обов'язковим редагуванням секретів.
# Секрет (ключ Steam) ніколи не потрапляє ні в консоль, ні у файл логу, ні в ledger.

.log_state <- new.env(parent = emptyenv())
.log_state$file <- NULL
.log_state$secrets <- character()
.log_state$quiet <- FALSE

redact_secrets <- function(x, secrets = .log_state$secrets) {
  x <- as.character(x)
  # key=..., access_token=... у URL або тексті помилок
  x <- gsub("(?i)\\b(key|access_token|token)=[^&\\s\"']+", "\\1=<redacted>", x, perl = TRUE)
  # "key":"..." у JSON
  x <- gsub("(?i)(\"(?:key|access_token|token)\"\\s*:\\s*)\"[^\"]*\"", "\\1\"<redacted>\"", x, perl = TRUE)
  for (s in secrets[nzchar(secrets)]) {
    x <- gsub(s, "<redacted>", x, fixed = TRUE)
    x <- gsub(utils::URLencode(s, reserved = TRUE), "<redacted>", x, fixed = TRUE)
  }
  x
}

log_init <- function(file = NULL, secrets = character(), quiet = FALSE) {
  .log_state$file <- file
  .log_state$secrets <- unique(c(secrets[nzchar(secrets)]))
  .log_state$quiet <- quiet
  if (!is.null(file)) ensure_dir(dirname(file))
  invisible(NULL)
}

log_register_secret <- function(secret) {
  if (length(secret) == 1L && nzchar(secret)) {
    .log_state$secrets <- unique(c(.log_state$secrets, secret))
  }
  invisible(NULL)
}

log_msg <- function(level, ...) {
  text <- redact_secrets(paste0(..., collapse = ""))
  line <- sprintf("%s [%s] %s", utc_iso(), toupper(level), text)
  if (!isTRUE(.log_state$quiet)) message(line)
  if (!is.null(.log_state$file)) {
    cat(line, "\n", file = .log_state$file, append = TRUE, sep = "")
  }
  invisible(line)
}

log_info  <- function(...) log_msg("info", ...)
log_warn  <- function(...) log_msg("warn", ...)
log_error <- function(...) log_msg("error", ...)
