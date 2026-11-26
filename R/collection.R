# Збір: для кожного AppID у порядку перестановки — appdetails; для валідних ігор — відгуки та гравці.
# Усі записи йдуть у ledger одразу після відповіді, тому переривання (Ctrl-C, збій мережі, закриття
# комп'ютера) не втрачає зроблене, а повторний запуск продовжує з місця зупинки.

is_valid_game_payload <- function(payload, cfg) {
  req <- cfg$sampling$valid_requires
  if (is.null(payload)) return(FALSE)
  if (!identical(payload$type, req$type)) return(FALSE)
  if (identical(req$coming_soon, FALSE) && isTRUE(payload$release_date$coming_soon)) return(FALSE)
  TRUE
}

# Набір appid, для яких запис уже остаточний (за станом ledger).
terminal_set <- function(path, max_failed_attempts) {
  st <- ledger_state(path, max_failed_attempts)
  env <- new.env(parent = emptyenv())
  for (i in st$appid[st$terminal]) assign(as.character(i), TRUE, envir = env)
  fails <- new.env(parent = emptyenv())
  for (k in seq_len(nrow(st))) if (!st$terminal[k]) assign(as.character(st$appid[k]), st$n_records[k], envir = fails)
  list(done = env, fails = fails)
}

is_done <- function(ts, appid) exists(as.character(appid), envir = ts$done, inherits = FALSE)

mark_after_record <- function(ts, rec, max_failed_attempts) {
  key <- as.character(rec$appid)
  if (rec$status %in% TERMINAL_STATUSES) {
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
                          with_reviews = TRUE, with_players = TRUE, progress_every = 100L) {
  stage <- match.arg(stage)
  started <- ctx$clock()
  limit <- if (stage == "pilot") min(cfg$sampling$pilot_size, nrow(order)) else min(cfg$sampling$max_ranks, nrow(order))
  target_valid <- if (stage == "main") cfg$sampling$target_valid_games else Inf

  for (p in c(paths$details, paths$reviews, paths$players)) ledger_repair(p)
  ts_det <- terminal_set(paths$details, max_failed_attempts)
  ts_rev <- terminal_set(paths$reviews, max_failed_attempts)
  ts_ply <- terminal_set(paths$players, max_failed_attempts)
  latest_det <- ledger_latest(paths$details)

  seen <- character()            # «source:status» нових записів цього запуску
  valid_count <- 0L
  schema_streak <- c(appdetails = 0L, reviews = 0L, players = 0L)
  stop_reason <- "limit_reached"
  ranks_visited <- 0L

  note <- function(rec) {
    seen <<- c(seen, paste(rec$source, rec$status, sep = ":"))
    s <- rec$source
    schema_streak[[s]] <<- if (rec$status == "schema_error") schema_streak[[s]] + 1L else 0L
    if (schema_streak[[s]] >= 5L) stop_reason <<- paste0("schema_changed:", s)
  }
  step <- function(ts, ledger, fetch_fn, appid) {
    if (is_done(ts, appid)) return(NULL)
    rec <- fetch_fn(ctx, appid)
    if (rec$status %in% HALT_STATUSES) { stop_reason <<- rec$status; return(list(halt = TRUE)) }
    ledger_append(ledger, rec, run_id)
    mark_after_record(ts, rec, max_failed_attempts)
    note(rec)
    list(rec = rec)
  }

  result <- tryCatch({
    for (i in seq_len(limit)) {
      if (valid_count >= target_valid) { stop_reason <- "target_reached"; break }
      if ((ctx$clock() - started) / 60 >= max_minutes) { stop_reason <- "time_limit"; break }
      appid <- order$appid[i]
      ranks_visited <- i

      # --- appdetails -------------------------------------------------------------------
      det_payload <- NULL
      if (is_done(ts_det, appid)) {
        r <- latest_det[[as.character(appid)]]
        if (!is.null(r) && identical(r$status, "ok")) det_payload <- r$payload
      } else {
        s <- step(ts_det, paths$details, fetch_appdetails, appid)
        if (isTRUE(s$halt) || stop_reason != "limit_reached") break
        if (identical(s$rec$status, "ok")) det_payload <- s$rec$payload
      }
      if (!is_valid_game_payload(det_payload, cfg)) next
      valid_count <- valid_count + 1L

      # --- відгуки та гравці лише для валідних ігор -------------------------------------------
      if (with_reviews) {
        s <- step(ts_rev, paths$reviews, function(c, a) fetch_review_summary(c, a, kind = cfg$reviews$endpoint_kind), appid)
        if (isTRUE(s$halt) || stop_reason != "limit_reached") break
      }
      if (with_players) {
        s <- step(ts_ply, paths$players, fetch_current_players, appid)
        if (isTRUE(s$halt) || stop_reason != "limit_reached") break
      }
      if (length(seen) > 0 && i %% progress_every == 0) {
        el <- (ctx$clock() - started)
        log_info(sprintf("Ранг %d/%d, валідних ігор %d, нових записів %d, запитів %d, %.1f хв",
                         i, limit, valid_count, length(seen), ctx$requests_made, el / 60))
      }
    }
    "completed"
  }, interrupt = function(e) { stop_reason <<- "interrupted"; "interrupted" })

  if (identical(result, "completed") && stop_reason == "limit_reached" && valid_count < target_valid && stage == "main") {
    stop_reason <- "ranks_exhausted_before_target"
  }
  tab <- if (length(seen)) as.list(table(seen)) else list()
  summary <- list(run_id = run_id, stage = stage, finished_utc = utc_iso(ctx$now_time()),
                  stop_reason = stop_reason, ranks_visited = ranks_visited, valid_games_in_prefix = valid_count,
                  requests_made = ctx$requests_made, new_records = tab,
                  elapsed_minutes = (ctx$clock() - started) / 60,
                  http = http_summary(ctx))
  log_info("Збір завершено: причина зупинки = ", stop_reason, ", ранг ", ranks_visited, ", валідних ігор ", valid_count)
  summary
}

# Метадані збору: seed, хеш каталогу, перелік запусків. Дописуються, а не перезаписуються.
read_meta <- function(path) {
  if (!file.exists(path)) return(NULL)
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

write_meta <- function(path, meta) {
  writeLines(to_json(meta, pretty = TRUE), path, useBytes = TRUE)
}
