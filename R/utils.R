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

# Безпечний відносний шлях без виходу за межі директорії (захист від path traversal).
is_safe_rel_path <- function(rel) {
  if (is.null(rel) || !is.character(rel) || length(rel) != 1L || is.na(rel) || !nzchar(rel)) return(FALSE)
  norm <- gsub("\\\\", "/", rel)
  if (startsWith(norm, "/") || grepl("^[A-Za-z]:", norm)) return(FALSE)
  parts <- strsplit(norm, "/", fixed = TRUE)[[1]]
  !any(parts %in% c("..", ""))
}

# Перевірка активності процесу ОС (використовується при міжпроцесному блокуванні).
is_pid_running <- function(pid) {
  pid <- suppressWarnings(as.integer(pid))
  if (is.na(pid) || pid <= 0L) return(FALSE)
  if (identical(pid, as.integer(Sys.getpid()))) return(TRUE)
  if (.Platform$OS.type == "windows") {
    out <- suppressWarnings(tryCatch(
      system2("tasklist", c("/FI", shQuote(sprintf("PID eq %d", pid)), "/NH"), stdout = TRUE, stderr = FALSE),
      error = function(e) character()
    ))
    any(grepl(sprintf("\\b%d\\b", pid), out))
  } else {
    file.exists(sprintf("/proc/%d", pid)) ||
      identical(suppressWarnings(system2("kill", c("-0", as.character(pid)), stdout = FALSE, stderr = FALSE)), 0L)
  }
}

# Windows-сумісна заміна файлу без вікна видалення (MoveFileEx overwrite + persistent .bak).
atomic_replace_file_safe <- function(tmp_path, target_path, keep_backup = TRUE) {
  if (!file.exists(tmp_path)) stop("Тимчасовий файл для заміни не існує: ", tmp_path, call. = FALSE)
  ensure_dir(dirname(target_path))
  bak_path <- paste0(target_path, ".bak")
  if (isTRUE(keep_backup) && file.exists(target_path)) {
    bak_tmp <- paste0(bak_path, ".tmp.", Sys.getpid())
    if (!isTRUE(file.copy(target_path, bak_tmp, overwrite = TRUE))) {
      unlink(tmp_path)
      stop("Не вдалося створити резервну копію файлу: ", target_path, call. = FALSE)
    }
    suppressWarnings(file.rename(bak_tmp, bak_path))
  }
  ok <- suppressWarnings(file.rename(tmp_path, target_path))
  if (!isTRUE(ok) || !file.exists(target_path)) {
    unlink(tmp_path)
    stop("Не вдалося атомарно замінити файл: ", target_path, call. = FALSE)
  }
  TRUE
}

atomic_write_text <- function(lines, target_path, keep_backup = TRUE) {
  ensure_dir(dirname(target_path))
  tmp_path <- paste0(target_path, ".tmp.", Sys.getpid(), ".", as.integer(stats::runif(1, 1000, 9999)))
  writeLines(lines, tmp_path, useBytes = TRUE)
  atomic_replace_file_safe(tmp_path, target_path, keep_backup = keep_backup)
  invisible(target_path)
}

read_json_recoverable <- function(path, allow_backup_recovery = FALSE) {
  bak_path <- paste0(path, ".bak")
  if (file.exists(path)) {
    obj <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(obj) && is.list(obj)) return(list(ok = TRUE, data = obj, recovered = FALSE))
    if (isTRUE(allow_backup_recovery) && file.exists(bak_path)) {
      bak_obj <- tryCatch(jsonlite::fromJSON(bak_path, simplifyVector = FALSE), error = function(e) NULL)
      if (!is.null(bak_obj) && is.list(bak_obj)) {
        corrupt_bak <- paste0(path, ".corrupt.", format(Sys.time(), "%Y%m%dT%H%M%S", tz = "UTC"))
        suppressWarnings(file.copy(path, corrupt_bak, overwrite = TRUE))
        return(list(ok = TRUE, data = bak_obj, recovered = TRUE, corrupt_saved = corrupt_bak))
      }
    }
    return(list(ok = FALSE, data = NULL, recovered = FALSE, reason = "corrupt"))
  }
  if (isTRUE(allow_backup_recovery) && file.exists(bak_path)) {
    bak_obj <- tryCatch(jsonlite::fromJSON(bak_path, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(bak_obj) && is.list(bak_obj)) return(list(ok = TRUE, data = bak_obj, recovered = TRUE))
  }
  list(ok = FALSE, data = NULL, recovered = FALSE, reason = "missing")
}

# Атомарне міжпроцесне блокування через CreateDirectory (dir.create(..., recursive = FALSE)).
acquire_dir_lock <- function(lock_dir, owner_info = list(), wait_owner_ms = 500L) {
  ensure_dir(dirname(lock_dir))
  token <- paste0(Sys.getpid(), "_", format(Sys.time(), "%Y%m%d%H%M%S"), "_", as.integer(stats::runif(1, 10000, 99999)))
  owner <- utils::modifyList(list(pid = Sys.getpid(), token = token, started_utc = utc_iso()), owner_info)
  owner_file <- file.path(lock_dir, "owner.json")
  reclaim_dir <- paste0(lock_dir, ".reclaim")

  for (attempt in seq_len(3L)) {
    if (suppressWarnings(dir.create(lock_dir, recursive = FALSE, showWarnings = FALSE))) {
      tmp_own <- paste0(owner_file, ".tmp.", Sys.getpid())
      write_ok <- tryCatch({
        writeLines(to_json(owner, pretty = TRUE), tmp_own, useBytes = TRUE)
        atomic_replace_file_safe(tmp_own, owner_file, keep_backup = FALSE)
      }, error = function(e) FALSE)
      if (!isTRUE(write_ok) || !file.exists(owner_file)) {
        unlink(tmp_own, force = TRUE)
        unlink(lock_dir, recursive = TRUE, force = TRUE)
        stop("Не вдалося записати метадані власника блокування (fail-closed): ", owner_file, call. = FALSE)
      }
      return(list(path = lock_dir, token = token, pid = Sys.getpid()))
    }

    # Інший процес міг щойно створити директорію і ще дописує owner.json — очікуємо появу owner.json
    old <- NULL
    n_wait <- max(1L, as.integer(wait_owner_ms / 25L))
    for (w in seq_len(n_wait)) {
      if (file.exists(owner_file)) {
        old <- tryCatch(jsonlite::fromJSON(owner_file, simplifyVector = FALSE), error = function(e) NULL)
        if (!is.null(old)) break
      }
      Sys.sleep(0.025)
    }
    if (is.null(old) || is.null(old$pid) || is.null(old$token)) {
      stop(sprintf("Ресурс '%s' має блокування без валідного owner.json (%s). Перевірте активні процеси та приберіть '%s' вручну (fail-closed).",
                   basename(lock_dir), lock_dir, lock_dir), call. = FALSE)
    }
    old_pid <- suppressWarnings(as.integer(old$pid))
    if (!is.na(old_pid) && is_pid_running(old_pid)) {
      stop(sprintf("Ресурс '%s' уже заблоковано активним процесом (PID=%s, старт=%s).",
                   basename(lock_dir), as.character(old_pid), old$started_utc %||% "?"), call. = FALSE)
    }

    # Безпечне очищення застарілого lock лише під координуючим mutex і з повторною перевіркою token+PID
    if (!suppressWarnings(dir.create(reclaim_dir, recursive = FALSE, showWarnings = FALSE))) {
      stop(sprintf("Конкурентне очищення застарілого блокування '%s' (fail-closed). За потреби перевірте та видаліть '%s' вручну.",
                   basename(lock_dir), lock_dir), call. = FALSE)
    }
    reclaim_res <- tryCatch({
      old2 <- if (file.exists(owner_file)) tryCatch(jsonlite::fromJSON(owner_file, simplifyVector = FALSE), error = function(e) NULL) else NULL
      if (is.null(old2) || !identical(old2$token, old$token) || !identical(suppressWarnings(as.integer(old2$pid)), old_pid)) {
        list(action = "changed", pid = if (!is.null(old2)) old2$pid else NA_integer_)
      } else if (!is.na(old_pid) && is_pid_running(old_pid)) {
        list(action = "alive", pid = old_pid)
      } else {
        stale_dir <- paste0(lock_dir, ".stale.", Sys.getpid(), ".", attempt)
        if (isTRUE(suppressWarnings(file.rename(lock_dir, stale_dir)))) {
          log_warn("Знайдено застаріле блокування '", basename(lock_dir), "' (PID=", as.character(old_pid), " не активний); очищено.")
          unlink(stale_dir, recursive = TRUE, force = TRUE)
          list(action = "reclaimed")
        } else {
          list(action = "rename_failed")
        }
      }
    }, finally = {
      unlink(reclaim_dir, recursive = TRUE, force = TRUE)
    })

    if (identical(reclaim_res$action, "alive")) {
      stop(sprintf("Ресурс '%s' заблоковано активним процесом (PID=%s).", basename(lock_dir), as.character(reclaim_res$pid)), call. = FALSE)
    }
    if (!identical(reclaim_res$action, "reclaimed")) {
      stop(sprintf("Неоднозначний стан блокування '%s' (власник змінився під час перевірки або rename не вдався; fail-closed). Перевірте '%s'.",
                   basename(lock_dir), lock_dir), call. = FALSE)
    }
  }
  stop("Не вдалося отримати ексклюзивне блокування: ", lock_dir, call. = FALSE)
}

release_dir_lock <- function(lock_handle) {
  if (is.null(lock_handle)) return(invisible(FALSE))
  lock_dir <- if (is.list(lock_handle)) lock_handle$path else as.character(lock_handle)
  token <- if (is.list(lock_handle)) lock_handle$token else NULL
  if (!dir.exists(lock_dir)) return(invisible(FALSE))
  owner_file <- file.path(lock_dir, "owner.json")
  cur <- if (file.exists(owner_file)) tryCatch(jsonlite::fromJSON(owner_file, simplifyVector = FALSE), error = function(e) NULL) else NULL
  own_ok <- is.null(cur) ||
            (identical(as.integer(cur$pid), as.integer(Sys.getpid())) && (is.null(token) || identical(cur$token, token)))
  if (isTRUE(own_ok)) {
    unlink(lock_dir, recursive = TRUE, force = TRUE)
    return(invisible(TRUE))
  }
  invisible(FALSE)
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
