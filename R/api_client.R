# HTTP-клієнт для всіх джерел Steam. Єдине місце, де виконуються мережеві запити.
#
# Властивості (вимоги §9, P1-04, §8.1):
#   * мінімальний інтервал між запитами до кожного джерела (rate limiter);
#   * бюджет запитів на запуск І справжній ковзний 24-годинний (rolling 24h) бюджет;
#   * персистентний http_state.json з перевіркою file.rename() та захистом від тихого скидання при пошкодженні;
#   * контрольована міграція старого формату http_state.json без обнулення лічильника;
#   * обмежені повторні спроби з exponential backoff і детермінованим джитером;
#   * повага до Retry-After; адаптивне сповільнення після HTTP 429;
#   * circuit breaker та фільтрація секретів (STEAM_API_KEY ніколи не потрапляє в логи).

new_http_context <- function(cfg, key = Sys.getenv("STEAM_API_KEY", ""),
                             clock = function() as.numeric(Sys.time()),
                             sleep = Sys.sleep,
                             now_time = Sys.time,
                             state_path = NULL) {
  ctx <- new.env(parent = emptyenv())
  ctx$cfg <- cfg
  ctx$key <- key
  ctx$clock <- clock
  ctx$sleep <- sleep
  ctx$now_time <- now_time
  ctx$state_path <- state_path
  ctx$requests_made <- 0L
  now_epoch <- clock()
  ctx$daily_window_start <- now_epoch
  ctx$daily_buckets <- list()   # minute_epoch_str -> integer count (rolling 24h)
  ctx$daily_requests_made <- 0L
  ctx$sources <- new.env(parent = emptyenv())
  log_register_secret(key)
  if (!is.null(state_path) && file.exists(state_path)) {
    load_http_state(ctx, state_path)
  }
  ctx
}

prune_daily_buckets <- function(ctx, now_epoch = ctx$clock()) {
  if (is.null(ctx$daily_buckets) || !length(ctx$daily_buckets)) {
    ctx$daily_buckets <- list()
    ctx$daily_requests_made <- 0L
    return(0L)
  }
  keys <- names(ctx$daily_buckets)
  ts <- suppressWarnings(as.numeric(keys))
  # Відкидаємо бакети старші 86400 с (справжній rolling 24h); відхиляємо майбутні > +300с при зсуві годинника
  keep <- !is.na(ts) & ts > (now_epoch - 86400) & ts <= (now_epoch + 300)
  ctx$daily_buckets <- ctx$daily_buckets[keep]
  total <- if (length(ctx$daily_buckets)) sum(unlist(ctx$daily_buckets, use.names = FALSE)) else 0L
  ctx$daily_requests_made <- as.integer(total)
  ctx$daily_requests_made
}

record_daily_request <- function(ctx, now_epoch = ctx$clock()) {
  prune_daily_buckets(ctx, now_epoch)
  bkey <- as.character(floor(now_epoch / 60) * 60)
  prev <- as.integer(ctx$daily_buckets[[bkey]] %||% 0L)
  ctx$daily_buckets[[bkey]] <- prev + 1L
  ctx$daily_requests_made <- ctx$daily_requests_made + 1L
  ctx$daily_requests_made
}

source_state <- function(ctx, source) {
  st <- ctx$sources[[source]]
  if (is.null(st)) {
    st <- new.env(parent = emptyenv())
    st$last_at <- NA_real_
    st$slowdown <- 1
    st$ok_streak <- 0L
    st$retry_after_until <- NA_real_
    st$consecutive_failures <- 0L
    st$forbidden_streak <- 0L
    st$rate_limited_streak <- 0L
    st$recent <- logical()
    st$open <- FALSE
    st$halt_reason <- NA_character_
    st$counts <- c(ok = 0, not_found = 0, forbidden = 0, rate_limited = 0, server_error = 0,
                   client_error = 0, network_error = 0, invalid_json = 0)
    st$latencies <- numeric()
    st$retry_after_seen <- numeric()
    ctx$sources[[source]] <- st
  }
  st
}

atomic_replace_file <- function(tmp_path, target_path) {
  bak_path <- paste0(target_path, ".bak.", Sys.getpid())
  had <- file.exists(target_path)
  if (had) {
    if (!isTRUE(file.copy(target_path, bak_path, overwrite = TRUE))) {
      unlink(tmp_path)
      stop("Не вдалося створити резервну копію файлу стану HTTP: ", target_path, call. = FALSE)
    }
    unlink(target_path)
  }
  ok <- suppressWarnings(file.rename(tmp_path, target_path))
  if (!isTRUE(ok) || !file.exists(target_path)) {
    if (had && file.exists(bak_path)) suppressWarnings(file.rename(bak_path, target_path))
    unlink(tmp_path)
    stop("Не вдалося атомарно оновити файл стану HTTP: ", target_path, call. = FALSE)
  }
  if (file.exists(bak_path)) unlink(bak_path)
  TRUE
}

save_http_state <- function(ctx, path = ctx$state_path) {
  if (is.null(path) || !nzchar(path)) return(invisible(FALSE))
  ensure_dir(dirname(path))
  prune_daily_buckets(ctx, ctx$clock())
  src_names <- ls(ctx$sources)
  sources_out <- lapply(src_names, function(s) {
    st <- ctx$sources[[s]]
    list(
      last_at_epoch = st$last_at,
      last_at_utc = if (is.na(st$last_at)) NA_character_ else utc_iso(as.POSIXct(st$last_at, origin = "1970-01-01", tz = "UTC")),
      slowdown = st$slowdown,
      ok_streak = st$ok_streak,
      retry_after_until_epoch = st$retry_after_until,
      last_halt_reason = st$halt_reason
    )
  })
  names(sources_out) <- src_names
  state <- list(
    state_schema_version = "2.0.0",
    saved_utc = utc_iso(ctx$now_time()),
    daily_window_start_epoch = ctx$daily_window_start,
    daily_requests_made = ctx$daily_requests_made,
    daily_buckets = ctx$daily_buckets,
    sources = sources_out
  )
  tmp <- paste0(path, ".tmp.", Sys.getpid())
  writeLines(to_json(state, pretty = TRUE), tmp, useBytes = TRUE)
  atomic_replace_file(tmp, path)
  invisible(TRUE)
}

load_http_state <- function(ctx, path = ctx$state_path) {
  if (is.null(path) || !file.exists(path)) return(invisible(FALSE))
  raw <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(raw) || !is.list(raw)) {
    corrupt_bak <- paste0(path, ".corrupt.", format(Sys.time(), "%Y%m%dT%H%M%S", tz = "UTC"))
    suppressWarnings(file.copy(path, corrupt_bak, overwrite = TRUE))
    stop(sprintf("Файл стану HTTP '%s' пошкоджено (збережено в '%s'). Захищено від тихого обнулення 24h бюджету.",
                 basename(path), basename(corrupt_bak)), call. = FALSE)
  }
  now_epoch <- ctx$clock()
  if (is.list(raw$daily_buckets)) {
    ctx$daily_buckets <- lapply(raw$daily_buckets, as.integer)
    prune_daily_buckets(ctx, now_epoch)
  } else {
    # Контрольована міграція старого формату (1.x): переносимо наявний лічильник без обнулення.
    ws <- suppressWarnings(as.numeric(raw$daily_window_start_epoch %||% now_epoch))
    cnt <- suppressWarnings(as.integer(raw$daily_requests_made %||% 0L))
    ctx$daily_buckets <- list()
    if (!is.na(ws) && !is.na(cnt) && cnt > 0L && (now_epoch - ws) < 86400 && (now_epoch - ws) >= 0) {
      # Розміщуємо мігровану кількість у бакеті завершення попереднього збереження або початку вікна
      anchor <- min(now_epoch, ws + (now_epoch - ws) / 2)
      bkey <- as.character(floor(anchor / 60) * 60)
      ctx$daily_buckets[[bkey]] <- cnt
      ctx$daily_window_start <- ws
      log_info("Мігровано http_state v1 -> rolling 24h buckets (", cnt, " запитів збережено).")
    }
    prune_daily_buckets(ctx, now_epoch)
  }

  if (is.list(raw$sources)) {
    for (s in names(raw$sources)) {
      saved <- raw$sources[[s]]
      st <- source_state(ctx, s)
      la <- suppressWarnings(as.numeric(saved$last_at_epoch %||% NA_real_))
      if (!is.na(la) && la <= now_epoch) st$last_at <- la
      sd <- suppressWarnings(as.numeric(saved$slowdown %||% 1))
      if (!is.na(sd) && sd >= 1) st$slowdown <- min(sd, ctx$cfg$http$slowdown_max %||% 8)
      st$ok_streak <- as.integer(saved$ok_streak %||% 0L)
      ra <- suppressWarnings(as.numeric(saved$retry_after_until_epoch %||% NA_real_))
      if (!is.na(ra) && ra > now_epoch) st$retry_after_until <- ra
    }
  }
  invisible(TRUE)
}

steam_url <- function(cfg, host, path) {
  paste0(sub("/+$", "", cfg$hosts[[host]]), path)
}

rate_limit_wait <- function(ctx, source) {
  st <- source_state(ctx, source)
  base <- ctx$cfg$rate_limits[[source]]$min_interval_seconds %||% 2
  interval <- base * st$slowdown
  now <- ctx$clock()
  target_at <- now
  if (!is.na(st$last_at)) target_at <- max(target_at, st$last_at + interval)
  if (!is.na(st$retry_after_until) && st$retry_after_until > now) {
    rem <- st$retry_after_until - now
    if (rem > ctx$cfg$http$max_retry_after_seconds) {
      open_breaker(st, source, sprintf("Активний Retry-After (залишилось %.0f с > дозволених %d с)",
                                       rem, ctx$cfg$http$max_retry_after_seconds))
      return(invisible(FALSE))
    }
    target_at <- max(target_at, st$retry_after_until)
  }
  wait <- target_at - now
  if (wait > 0) ctx$sleep(wait)
  if (!is.na(st$retry_after_until) && ctx$clock() >= st$retry_after_until) {
    st$retry_after_until <- NA_real_
  }
  st$last_at <- ctx$clock()
  invisible(TRUE)
}

backoff_delay <- function(attempt, cfg_http, salt = "") {
  raw <- min(cfg_http$backoff_cap_seconds, cfg_http$backoff_base_seconds * 2^(attempt - 1))
  jit <- hash_unit(paste(salt, attempt))
  raw * (1 + cfg_http$backoff_jitter * (2 * jit - 1))
}

parse_retry_after <- function(value) {
  if (is.null(value) || is.na(value) || !nzchar(value)) return(NA_real_)
  num <- suppressWarnings(as.numeric(value))
  if (!is.na(num)) return(max(0, num))
  when <- tryCatch(as.POSIXct(strptime(value, "%a, %d %b %Y %H:%M:%S", tz = "GMT")),
                   error = function(e) NA)
  if (is.na(when)) return(NA_real_)
  max(0, as.numeric(difftime(when, Sys.time(), units = "secs")))
}

perform_once <- function(ctx, url, query) {
  http <- ctx$cfg$http
  req <- httr2::request(url)
  req <- httr2::req_url_query(req, !!!query)
  req <- httr2::req_user_agent(req, http$user_agent)
  req <- httr2::req_timeout(req, http$timeout_seconds)
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  t0 <- ctx$clock()
  resp <- tryCatch(httr2::req_perform(req), error = function(e) e)
  elapsed <- ctx$clock() - t0
  if (inherits(resp, "error")) {
    return(list(kind = "network_error", http_status = NA_integer_, text = NULL, retry_after = NA_real_,
                error = redact_secrets(conditionMessage(resp)), elapsed = elapsed))
  }
  code <- httr2::resp_status(resp)
  kind <- if (code >= 200 && code < 300) "ok"
          else if (code == 404) "not_found"
          else if (code == 403) "forbidden"
          else if (code == 429) "rate_limited"
          else if (code >= 500) "server_error"
          else "client_error"
  text <- tryCatch(httr2::resp_body_string(resp), error = function(e) NA_character_)
  ra <- parse_retry_after(tryCatch(httr2::resp_header(resp, "Retry-After"), error = function(e) NULL))
  list(kind = kind, http_status = code, text = text, retry_after = ra, error = NA_character_, elapsed = elapsed)
}

record_attempt <- function(st, att, kind) {
  st$counts[[kind]] <- st$counts[[kind]] + 1
  st$latencies <- c(st$latencies, att$elapsed)
  if (!is.na(att$retry_after)) st$retry_after_seen <- c(st$retry_after_seen, att$retry_after)
}

open_breaker <- function(st, source, reason) {
  if (!st$open) {
    st$open <- TRUE
    st$halt_reason <- reason
    log_error("Circuit breaker для джерела '", source, "' відкрито: ", reason,
              ". Збір зупинено; відновіть пізніше (результати вже збережені).")
  }
}

update_breaker <- function(ctx, source, status) {
  st <- source_state(ctx, source)
  b <- ctx$cfg$http$breaker
  healthy <- status %in% c("ok", "not_found")
  st$recent <- utils::tail(c(st$recent, !healthy), b$window)
  st$consecutive_failures <- if (healthy) 0L else st$consecutive_failures + 1L
  st$forbidden_streak <- if (status == "forbidden") st$forbidden_streak + 1L else 0L
  st$rate_limited_streak <- if (status == "rate_limited") st$rate_limited_streak + 1L else 0L
  if (status == "ok") {
    st$ok_streak <- st$ok_streak + 1L
    if (st$slowdown > 1 && st$ok_streak >= ctx$cfg$http$slowdown_recovery_successes) {
      st$slowdown <- max(1, st$slowdown * 0.8)
      st$ok_streak <- 0L
    }
  } else {
    st$ok_streak <- 0L
  }
  if (st$forbidden_streak >= b$forbidden_consecutive) {
    open_breaker(st, source, sprintf("%d підряд відповідей HTTP 403", st$forbidden_streak))
  } else if (st$rate_limited_streak >= b$rate_limited_consecutive) {
    open_breaker(st, source, sprintf("%d підряд відповідей HTTP 429 після всіх повторних спроб", st$rate_limited_streak))
  } else if (st$consecutive_failures >= b$consecutive_failures) {
    open_breaker(st, source, sprintf("%d невдалих запитів підряд", st$consecutive_failures))
  } else if (length(st$recent) >= b$window && mean(st$recent) >= b$max_failure_share) {
    open_breaker(st, source, sprintf("частка невдач %.0f%% за останні %d запитів", 100 * mean(st$recent), b$window))
  }
  invisible(st)
}

make_result <- function(status, http_status = NA_integer_, json = NULL, attempts = 0L,
                        retry_after = NA_real_, error = NA_character_, snippet = NA_character_) {
  list(status = status, http_status = http_status, json = json, attempts = attempts,
       retry_after = retry_after, error = error, snippet = snippet)
}

check_budgets <- function(ctx) {
  prune_daily_buckets(ctx, ctx$clock())
  if (ctx$requests_made >= ctx$cfg$budgets$max_requests_per_run) {
    return("run_budget")
  }
  daily_cap <- ctx$cfg$budgets$max_requests_per_day %||% 90000L
  if (ctx$daily_requests_made >= daily_cap) {
    return("daily_budget")
  }
  NULL
}

steam_get <- function(ctx, source, url, query = list(), salt = "") {
  st <- source_state(ctx, source)
  http <- ctx$cfg$http
  if (st$open) return(make_result("circuit_open", error = st$halt_reason))
  attempts <- 0L
  repeat {
    b_hit <- check_budgets(ctx)
    if (!is.null(b_hit)) {
      save_http_state(ctx)
      msg <- if (b_hit == "daily_budget") "Добовий бюджет (rolling 24h) запитів вичерпано" else "Бюджет запитів за запуск вичерпано"
      return(make_result("budget_exhausted", attempts = attempts, error = msg))
    }
    if (!isTRUE(rate_limit_wait(ctx, source))) {
      save_http_state(ctx)
      return(make_result("circuit_open", attempts = attempts, error = st$halt_reason))
    }
    ctx$requests_made <- ctx$requests_made + 1L
    record_daily_request(ctx, ctx$clock())
    attempts <- attempts + 1L
    if (ctx$requests_made %% 10L == 0L) save_http_state(ctx)

    att <- perform_once(ctx, url, query)
    kind <- att$kind
    json <- NULL
    snippet <- NA_character_
    if (kind == "ok") {
      json <- tryCatch(jsonlite::fromJSON(att$text, simplifyVector = FALSE), error = function(e) NULL)
      if (is.null(json)) {
        kind <- "invalid_json"
        snippet <- substr(redact_secrets(gsub("[\r\n]+", " ", att$text %||% "")), 1, 120)
      }
    }
    record_attempt(source_state(ctx, source), att, kind)

    terminal <- kind %in% c("ok", "not_found", "forbidden", "client_error")
    if (kind == "rate_limited") {
      st$slowdown <- min(http$slowdown_max, st$slowdown * http$slowdown_on_429)
      if (!is.na(att$retry_after)) {
        st$retry_after_until <- max(st$retry_after_until %||% 0, ctx$clock() + att$retry_after, na.rm = TRUE)
      }
      log_warn("HTTP 429 від '", source, "': інтервал збільшено до ",
               round(st$slowdown * ctx$cfg$rate_limits[[source]]$min_interval_seconds, 2), " с.")
      if (!is.na(att$retry_after) && att$retry_after > http$max_retry_after_seconds) {
        open_breaker(st, source, sprintf("Retry-After = %.0f с перевищує дозволені %d с", att$retry_after, http$max_retry_after_seconds))
        update_breaker(ctx, source, "rate_limited")
        save_http_state(ctx)
        return(make_result("rate_limited", att$http_status, attempts = attempts, retry_after = att$retry_after))
      }
      save_http_state(ctx)
    }
    if (terminal || attempts > http$max_retries) {
      status <- if (kind == "ok") "ok" else kind
      update_breaker(ctx, source, status)
      if (st$open || (ctx$requests_made %% 10L == 0L)) save_http_state(ctx)
      return(make_result(status, att$http_status, json = json, attempts = attempts,
                         retry_after = att$retry_after, error = att$error, snippet = snippet))
    }
    delay <- if (kind == "rate_limited" && !is.na(att$retry_after)) att$retry_after
             else backoff_delay(attempts, http, salt = paste(source, salt))
    log_info("Повтор ", attempts, "/", http$max_retries, " для '", source, "' (", kind, "), пауза ", round(delay, 1), " с.")
    ctx$sleep(delay)
    if (!is.na(st$retry_after_until) && ctx$clock() >= st$retry_after_until) {
      st$retry_after_until <- NA_real_
    }
    if (st$open) {
      save_http_state(ctx)
      return(make_result("circuit_open", attempts = attempts, error = st$halt_reason))
    }
  }
}

http_summary <- function(ctx) {
  nm <- ls(ctx$sources)
  out <- lapply(nm, function(s) {
    st <- ctx$sources[[s]]
    lat <- st$latencies
    list(source = s,
         attempts = sum(st$counts),
         counts = as.list(st$counts),
         slowdown_factor = st$slowdown,
         latency_median_s = if (length(lat)) stats::median(lat) else NA_real_,
         latency_p95_s = if (length(lat)) unname(stats::quantile(lat, 0.95)) else NA_real_,
         retry_after_seen_s = st$retry_after_seen,
         breaker_open = st$open,
         halt_reason = st$halt_reason)
  })
  names(out) <- nm
  out
}
