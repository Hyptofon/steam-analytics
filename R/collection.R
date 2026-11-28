# Збір: для кожного AppID у порядку перестановки — appdetails; для валідних ігор — відгуки та гравці.
# Усі записи йдуть у ledger одразу після відповіді, тому переривання не втрачає зроблене.
#
# Виправлення P0-01, §7.2, §8.2:
#   * target_valid_games вимагає валідних appdetails І reviews_status="ok" (якщо with_reviews=TRUE);
#   * coming_soon=FALSE перевіряється строго (coming_soon=NA чи некоректний тип відхиляється);
#   * захист від одночасного запуску колекторів однієї колекції (collection.lock).

is_valid_game_payload <- function(payload, cfg) {
  req <- cfg$sampling$valid_requires
  if (is.null(payload)) return(FALSE)
  if (!identical(payload$type, req$type)) return(FALSE)
  if (identical(req$coming_soon, FALSE)) {
    cs <- if (is.list(payload$release_date)) payload$release_date$coming_soon else NULL
    if (!identical(cs, FALSE)) return(FALSE)
  }
  TRUE
}

is_pid_running <- function(pid) {
  pid <- suppressWarnings(as.integer(pid))
  if (is.na(pid) || pid <= 0L) return(FALSE)
  if (.Platform$OS.type == "windows") {
    out <- suppressWarnings(tryCatch(
      system2("tasklist", c("/FI", sprintf("PID eq %d", pid), "/NH"), stdout = TRUE, stderr = FALSE),
      error = function(e) character()
    ))
    any(grepl(sprintf("\\b%d\\b", pid), out))
  } else {
    file.exists(sprintf("/proc/%d", pid)) ||
      identical(suppressWarnings(system2("kill", c("-0", as.character(pid)), stdout = FALSE, stderr = FALSE)), 0L)
  }
}

acquire_collection_lock <- function(lock_path, stage = "main", collection_id = "main", use_project_lock = TRUE) {
  ensure_dir(dirname(lock_path))
  col_dir <- dirname(lock_path)
  raw_parent <- dirname(col_dir)
  proj_handle <- if (isTRUE(use_project_lock) && identical(basename(raw_parent), "raw")) {
    acquire_dir_lock(file.path(raw_parent, ".collector.lockdir"),
                     owner_info = list(stage = stage, collection_id = collection_id, scope = "project"))
  } else NULL

  lock_dir <- paste0(lock_path, ".dir")
  handle <- tryCatch(
    acquire_dir_lock(lock_dir, owner_info = list(stage = stage, collection_id = collection_id)),
    error = function(e) {
      if (!is.null(proj_handle)) release_dir_lock(proj_handle)
      stop(e)
    }
  )
  info <- list(pid = Sys.getpid(), token = handle$token, stage = stage, collection_id = collection_id, started_utc = utc_iso())
  atomic_write_text(to_json(info, pretty = TRUE), lock_path, keep_backup = FALSE)
  structure(lock_path, dir_lock = handle, project_lock = proj_handle)
}

release_collection_lock <- function(lock_path) {
  if (is.null(lock_path)) return(invisible(TRUE))
  dir_handle <- attr(lock_path, "dir_lock")
  proj_handle <- attr(lock_path, "project_lock")
  if (file.exists(lock_path)) {
    cur <- tryCatch(jsonlite::fromJSON(lock_path, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(cur) || identical(as.integer(cur$pid), as.integer(Sys.getpid()))) {
      unlink(lock_path)
    }
  }
  if (!is.null(dir_handle)) {
    release_dir_lock(dir_handle)
  } else {
    lock_dir <- paste0(as.character(lock_path), ".dir")
    if (dir.exists(lock_dir)) release_dir_lock(lock_dir)
  }
  if (!is.null(proj_handle)) {
    release_dir_lock(proj_handle)
  }
  invisible(TRUE)
}

terminal_set <- function(path, max_failed_attempts = 3L, allow_retry_statuses = character()) {
  st <- ledger_state(path, max_failed_attempts, allow_retry_statuses = allow_retry_statuses)
  env <- new.env(parent = emptyenv())
  for (i in st$appid[st$terminal]) assign(as.character(i), TRUE, envir = env)
  fails <- new.env(parent = emptyenv())
  non_term <- which(!st$terminal)
  for (k in non_term) assign(as.character(st$appid[k]), st$n_effective_failures[k], envir = fails)
  list(done = env, fails = fails)
}

is_done <- function(ts, appid) exists(as.character(appid), envir = ts$done, inherits = FALSE)

mark_after_record <- function(ts, rec, max_failed_attempts) {
  key <- as.character(rec$appid)
  if (rec$status %in% PERMANENT_TERMINAL_STATUSES) {
    assign(key, TRUE, envir = ts$done)
  } else {
    n <- (if (exists(key, envir = ts$fails, inherits = FALSE)) get(key, envir = ts$fails) else 0L) + 1L
    assign(key, n, envir = ts$fails)
    if (n >= max_failed_attempts) assign(key, TRUE, envir = ts$done)
  }
}

HALT_STATUSES <- c("circuit_open", "budget_exhausted")

collect_games <- function(ctx, cfg, paths, order, stage = c("pilot", "main"), run_id,
                          max_minutes = Inf, max_failed_attempts = 3L,
                          with_reviews = TRUE, with_players = TRUE, progress_every = 100L,
                          allow_retry_statuses = character(), use_lock = TRUE) {
  stage <- match.arg(stage)
  started <- ctx$clock()
  limit <- if (stage == "pilot") min(cfg$sampling$pilot_size, nrow(order)) else min(cfg$sampling$max_ranks, nrow(order))
  target_valid <- if (stage == "main") cfg$sampling$target_valid_games else Inf

  lock_path <- if (isTRUE(use_lock) && !is.null(paths$dir)) {
    acquire_collection_lock(file.path(paths$dir, "collection.lock"), stage = stage, collection_id = basename(paths$dir))
  } else NULL
  on.exit({
    if (!is.null(lock_path)) release_collection_lock(lock_path)
    save_http_state(ctx)
  }, add = TRUE)

  for (p in c(paths$details, paths$reviews, paths$players)) ledger_repair(p)
  ts_det <- terminal_set(paths$details, max_failed_attempts, allow_retry_statuses = allow_retry_statuses)
  ts_rev <- terminal_set(paths$reviews, max_failed_attempts, allow_retry_statuses = allow_retry_statuses)
  ts_ply <- terminal_set(paths$players, max_failed_attempts, allow_retry_statuses = allow_retry_statuses)
  latest_det <- ledger_latest(paths$details)
  latest_rev <- ledger_latest(paths$reviews)
  rev_ok_env <- new.env(parent = emptyenv())
  for (nm in names(latest_rev)) {
    if (identical(latest_rev[[nm]]$status, "ok")) assign(nm, TRUE, envir = rev_ok_env)
  }

  seen <- character()
  valid_details_count <- 0L
  analysis_base_count <- 0L
  schema_streak <- c(appdetails = 0L, reviews = 0L, players = 0L)
  players_disabled <- FALSE
  stop_reason <- "limit_reached"
  ranks_visited <- 0L

  note <- function(rec) {
    seen <<- c(seen, paste(rec$source, rec$status, sep = ":"))
    s <- rec$source
    schema_streak[[s]] <<- if (rec$status == "schema_error") schema_streak[[s]] + 1L else 0L
    if (schema_streak[[s]] >= 5L) {
      if (identical(s, "players")) {
        if (!players_disabled) {
          log_warn("Необов'язкове джерело 'players' повернуло 5 schema_error поспіль; вимкнено для решти запуску, збір details/reviews триває.")
        }
        players_disabled <<- TRUE
      } else {
        stop_reason <<- paste0("schema_changed:", s)
      }
    }
  }
  step <- function(ts, ledger, fetch_fn, appid, optional = FALSE) {
    if (is_done(ts, appid)) return(list(skipped = TRUE))
    rec <- fetch_fn(ctx, appid)
    if (identical(rec$status, "budget_exhausted")) {
      stop_reason <<- rec$status
      return(list(halt = TRUE))
    }
    if (rec$status %in% HALT_STATUSES) {
      if (isTRUE(optional)) {
        if (!players_disabled) {
          log_warn(sprintf("Необов'язкове джерело '%s' повернуло '%s'; вимкнено для решти запуску, збір details/reviews триває.",
                           rec$source %||% "players", rec$status))
        }
        players_disabled <<- TRUE
        return(list(rec = rec, skipped = FALSE, optional_disabled = TRUE))
      }
      stop_reason <<- rec$status
      return(list(halt = TRUE))
    }
    ledger_append(ledger, rec, run_id)
    mark_after_record(ts, rec, max_failed_attempts)
    note(rec)
    list(rec = rec, skipped = FALSE)
  }

  result <- tryCatch({
    for (i in seq_len(limit)) {
      if (analysis_base_count >= target_valid) { stop_reason <- "target_reached"; break }
      if ((ctx$clock() - started) / 60 >= max_minutes) { stop_reason <- "time_limit"; break }
      appid <- order$appid[i]
      key <- as.character(appid)

      det_payload <- NULL
      if (is_done(ts_det, appid)) {
        r <- latest_det[[key]]
        if (!is.null(r) && identical(r$status, "ok")) det_payload <- r$payload
      } else {
        s <- step(ts_det, paths$details, fetch_appdetails, appid, optional = FALSE)
        if (isTRUE(s$halt) || stop_reason != "limit_reached") break
        if (identical(s$rec$status, "ok")) det_payload <- s$rec$payload
      }
      ranks_visited <- i
      if (!is_valid_game_payload(det_payload, cfg)) next

      if (with_reviews) {
        s <- step(ts_rev, paths$reviews, function(c, a) fetch_review_summary(c, a, kind = cfg$reviews$endpoint_kind), appid, optional = FALSE)
        if (isTRUE(s$halt) || stop_reason != "limit_reached") break
        if (!isTRUE(s$skipped) && identical(s$rec$status, "ok")) {
          assign(key, TRUE, envir = rev_ok_env)
        }
      }
      if (with_players && !players_disabled) {
        s <- step(ts_ply, paths$players, fetch_current_players, appid, optional = TRUE)
        if (isTRUE(s$halt) || stop_reason != "limit_reached") break
      }

      valid_details_count <- valid_details_count + 1L
      has_rev_ok <- !with_reviews || exists(key, envir = rev_ok_env, inherits = FALSE)
      if (has_rev_ok) analysis_base_count <- analysis_base_count + 1L

      if (length(seen) > 0 && i %% progress_every == 0) {
        el <- (ctx$clock() - started)
        log_info(sprintf("Ранг %d/%d, база аналізу %d (деталі %d), нових записів %d, запитів %d, %.1f хв",
                         i, limit, analysis_base_count, valid_details_count, length(seen), ctx$requests_made, el / 60))
      }
      if (analysis_base_count >= target_valid) { stop_reason <- "target_reached"; break }
    }
    "completed"
  }, interrupt = function(e) { stop_reason <<- "interrupted"; "interrupted" })

  if (identical(result, "completed") && stop_reason == "limit_reached" && analysis_base_count < target_valid && stage == "main") {
    stop_reason <- "ranks_exhausted_before_target"
  }
  tab <- if (length(seen)) as.list(table(seen)) else list()
  summary <- list(run_id = run_id, stage = stage, finished_utc = utc_iso(ctx$now_time()),
                  stop_reason = stop_reason, ranks_visited = ranks_visited,
                  valid_details_in_prefix = valid_details_count,
                  valid_games_in_prefix = analysis_base_count,
                  requests_made = ctx$requests_made, new_records = tab,
                  elapsed_minutes = (ctx$clock() - started) / 60,
                  http = http_summary(ctx))
  log_info("Збір завершено: причина зупинки = ", stop_reason, ", ранг ", ranks_visited,
           ", у базі аналізу ", analysis_base_count, " (валідних деталей ", valid_details_count, ")")
  summary
}

read_meta <- function(path) {
  if (!file.exists(path) && !file.exists(paste0(path, ".bak"))) return(NULL)
  rec <- read_json_recoverable(path, allow_backup_recovery = TRUE)
  if (!isTRUE(rec$ok)) {
    stop("Файл collection_meta.json пошкоджено і резервна копія недоступна: ", path, call. = FALSE)
  }
  if (isTRUE(rec$recovered)) log_warn("Відновлено collection_meta.json із резервної копії: ", path)
  rec$data
}

write_meta <- function(path, meta) {
  atomic_write_text(to_json(meta, pretty = TRUE), path, keep_backup = TRUE)
}
