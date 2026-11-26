# Невеликі спільні функції. Нічого, що стосується Steam, тут немає.

`%||%` <- function(a, b) if (is.null(a)) b else a

# Корінь проєкту = каталог, у якому лежить config/collection.yml (шукаємо вгору від wd).
project_root <- function(start = getwd()) {
  dir <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    if (file.exists(file.path(dir, "config", "collection.yml"))) return(dir)
    parent <- dirname(dir)
    if (identical(parent, dir)) {
      stop("Не знайдено config/collection.yml. Запускайте команди з каталогу проєкту.", call. = FALSE)
    }
    dir <- parent
  }
}

utc_iso <- function(time = Sys.time()) {
  format(as.POSIXct(time, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

sha256_text <- function(x) {
  digest::digest(enc2utf8(paste(x, collapse = "")), algo = "sha256", serialize = FALSE)
}

sha256_file <- function(path) {
  digest::digest(file = path, algo = "sha256")
}

# Стабільний JSON: однаковий об'єкт -> однаковий текст -> однаковий хеш.
to_json <- function(x, pretty = FALSE) {
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null",
                                digits = NA, pretty = pretty))
}

# Детермінований «джитер» у [0, 1) із рядка: без глобального RNG (не зсуває seed вибірки).
hash_unit <- function(x) {
  h <- substr(digest::digest(x, algo = "md5", serialize = FALSE), 1, 7)
  strtoi(h, 16L) / (16^7)
}

# Безпечне читання вкладеного поля зі списку (NULL, якщо немає).
pluck_chr <- function(x, ...) {
  path <- list(...)
  for (p in path) {
    if (is.null(x) || !is.list(x) || is.null(x[[p]])) return(NULL)
    x <- x[[p]]
  }
  x
}

ensure_dir <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  invisible(path)
}

# Виконує expr з фіксованим seed і ПОВЕРТАЄ глобальний стан RNG як було.
# Явно задані генератори, щоб результат не залежав від налаштувань R користувача.
with_local_seed <- function(seed, expr) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had) old <- get(".Random.seed", envir = globalenv())
  on.exit({
    if (had) assign(".Random.seed", old, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
  }, add = TRUE)
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  force(expr)
}
