# Безпечний HTTP-транспорт для інтеграцій Dashboard V2 (Steam Index API v1 та Steam Web/Store API).
# Ізольовані мережеві запити: дозволені хости, timeout, retry, Retry-After, backoff, облік квот і приховування ключів.

ALLOWED_INTEL_HOSTS <- c(
  "public-api.steamidx.com",
  "api.steampowered.com",
  "store.steampowered.com"
)

new_intel_runtime <- function(root = project_root(), cache_dir = NULL) {
  env <- new.env(parent = emptyenv())
  env$root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  env$cache_dir <- cache_dir %||% intel_cache_root(env$root)
  env$inflight <- new.env(parent = emptyenv())
  env$rate <- list(
    steamidx = list(
      limit = 1440L, remaining = NA_integer_, reset_sec = NA_integer_,
      updated_utc = NA_character_, exhausted_until = NULL,
      minute_limit = 60L, recent_epochs = numeric(0)
    )
  )
  env$last_error <- NULL
  steamidx_k <- Sys.getenv("STEAM_INDEX_API_KEY", "")
  steam_k <- Sys.getenv("STEAM_API_KEY", "")
  if (nzchar(steamidx_k)) log_register_secret(steamidx_k)
  if (nzchar(steam_k)) log_register_secret(steam_k)
  env
}

validate_intel_url <- function(url) {
  if (!is.character(url) || length(url) != 1L || !nzchar(url)) {
    stop("Порожній URL для запиту.", call. = FALSE)
  }
  m <- regexec("^https://([^/:]+)(?::[0-9]+)?(/.*)?$", url)
  parts <- regmatches(url, m)[[1]]
  if (length(parts) < 2L || !(parts[2] %in% ALLOWED_INTEL_HOSTS)) {
    stop(sprintf("Заборонений хост у HTTP-запиті: %s", parts[2] %||% url), call. = FALSE)
  }
  TRUE
}

redact_header_secrets <- function(x) {
  if (is.null(x) || !length(x)) return("")
  s <- as.character(x)
  k1 <- Sys.getenv("STEAM_INDEX_API_KEY", "")
  k2 <- Sys.getenv("STEAM_API_KEY", "")
  if (nzchar(k1)) s <- gsub(k1, "[REDACTED]", s, fixed = TRUE)
  if (nzchar(k2)) s <- gsub(k2, "[REDACTED]", s, fixed = TRUE)
  s
}

# Перевірка та резервування локального бюджету перед КОЖНОЮ фактичною HTTP-спробою (включно з retry).
# Автоматично скидає застаріле блокування після завершення exhausted_until (дозволяючи контрольний запит).
steamidx_check_and_reserve_budget <- function(runtime) {
  now_t <- Sys.time()
  now_ep <- as.numeric(now_t)
  rl <- runtime$rate$steamidx

  if (!is.null(rl$exhausted_until)) {
    if (now_t < rl$exhausted_until) {
      wait_s <- max(1L, as.integer(ceiling(as.numeric(difftime(rl$exhausted_until, now_t, units = "secs")))))
      kind <- rl$exhausted_kind %||% "quota"
      msg <- if (identical(kind, "daily")) {
        sprintf("Денну квоту Steam Index вичерпано (скидання через ~%d с).", wait_s)
      } else {
        sprintf("Хвилинний ліміт Steam Index тимчасово досягнуто (повтор через ~%d с).", wait_s)
      }
      return(list(allowed = FALSE, message = msg))
    }
    # Період очікування минув: скидаємо застарілий стан і дозволяємо контрольний запит для оновлення заголовків
    runtime$rate$steamidx$exhausted_until <- NULL
    runtime$rate$steamidx$exhausted_kind <- NULL
    if (!is.na(rl$remaining) && rl$remaining <= 0L) {
      runtime$rate$steamidx$remaining <- NA_integer_
    }
    rl <- runtime$rate$steamidx
  }

  # Якщо remaining == 0 без exhausted_until (залишок із попередньої перевірки/моку), перевіряємо час reset
  if (!is.na(rl$remaining) && rl$remaining <= 0L) {
    upd_t <- if (!is.null(rl$updated_utc) && !is.na(rl$updated_utc) && nzchar(rl$updated_utc)) {
      tryCatch(as.POSIXct(sub("\\.[0-9]+Z$", "Z", rl$updated_utc), format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), error = function(e) NULL)
    } else NULL
    rst_w <- if (!is.na(rl$reset_sec) && rl$reset_sec > 0L) as.numeric(rl$reset_sec) else 60
    if (!is.null(upd_t) && !is.na(upd_t) && as.numeric(difftime(now_t, upd_t, units = "secs")) >= rst_w) {
      runtime$rate$steamidx$remaining <- NA_integer_
    } else {
      return(list(allowed = FALSE, message = "Денну квоту Steam Index вичерпано (remaining = 0)."))
    }
  }

  rec_ep <- rl$recent_epochs[rl$recent_epochs >= (now_ep - 60)]
  runtime$rate$steamidx$recent_epochs <- rec_ep
  if (length(rec_ep) >= (rl$minute_limit %||% 60L)) {
    return(list(allowed = FALSE, message = "Локальний хвилинний ліміт (60 зап./хв) тимчасово досягнуто."))
  }

  runtime$rate$steamidx$recent_epochs <- c(rec_ep, now_ep)
  list(allowed = TRUE, message = NULL)
}

# Виконання HTTP GET з обмеженими retry, повагою до Retry-After, обліком кожної спроби й кешуванням.
intel_http_get_json <- function(runtime, provider, url, query = list(), headers = list(),
                                ttl_seconds = 3600, timeout_sec = 12, max_retries = 2L,
                                bypass_cache = FALSE, cache_endpoint = NULL) {
  validate_intel_url(url)
  ep_name <- cache_endpoint %||% sub("^https://[^/]+", "", url)
  ckey <- intel_cache_key(provider, ep_name, query)

  if (!isTRUE(bypass_cache)) {
    hit <- intel_cache_get(ckey, cache_dir = runtime$cache_dir, ttl_seconds = ttl_seconds, allow_stale = FALSE)
    if (isTRUE(hit$hit) && isTRUE(hit$fresh)) {
      return(list(
        ok = TRUE, status = "cache_hit", http_status = 200L, source = provider,
        from_cache = TRUE, is_stale = FALSE, fetched_utc = hit$fetched_utc,
        data = hit$data, error_code = NULL, message = NULL
      ))
    }
  }

  # Дедуплікація паралельних запитів у межах однієї сесії
  if (exists(ckey, envir = runtime$inflight, inherits = FALSE)) {
    stale_hit <- intel_cache_get(ckey, cache_dir = runtime$cache_dir, ttl_seconds = ttl_seconds, allow_stale = TRUE)
    if (isTRUE(stale_hit$hit)) {
      return(list(
        ok = TRUE, status = "stale_cache", from_cache = TRUE, is_stale = TRUE,
        fetched_utc = stale_hit$fetched_utc, source = provider, data = stale_hit$data
      ))
    }
  }
  assign(ckey, TRUE, envir = runtime$inflight)
  on.exit(if (exists(ckey, envir = runtime$inflight, inherits = FALSE)) rm(list = ckey, envir = runtime$inflight), add = TRUE)

  attempt <- 0L
  last_err <- list(code = "network_error", status = NA_integer_, message = "Не вдалося виконати запит")

  while (attempt <= max_retries) {
    attempt <- attempt + 1L
    if (identical(provider, "steamidx")) {
      b_chk <- steamidx_check_and_reserve_budget(runtime)
      if (!isTRUE(b_chk$allowed)) {
        last_err <- list(code = "rate_limit_budget_exhausted", status = 429L, message = b_chk$message)
        break
      }
    }
    req <- httr2::request(url)
    if (length(query)) req <- do.call(httr2::req_url_query, c(list(req), query))
    req <- httr2::req_user_agent(req, "steam-analytics-intelligence/2.0 (university-research)")
    req <- httr2::req_timeout(req, timeout_sec)
    req <- httr2::req_error(req, is_error = function(resp) FALSE)
    if (length(headers)) {
      req <- do.call(httr2::req_headers, c(list(req), headers))
    }

    resp <- tryCatch(httr2::req_perform(req), error = function(e) e)
    if (inherits(resp, "error")) {
      msg <- redact_header_secrets(conditionMessage(resp))
      is_to <- grepl("timeout|timed out", msg, ignore.case = TRUE)
      last_err <- list(code = if (is_to) "timeout" else "offline_or_network", status = NA_integer_, message = msg)
      if (attempt <= max_retries) { Sys.sleep(0.35 * attempt); next }
      break
    }

    st <- httr2::resp_status(resp)
    hdrs <- httr2::resp_headers(resp)
    if (identical(provider, "steamidx")) {
      rl_lim <- suppressWarnings(as.integer(hdrs[["ratelimit-limit"]] %||% NA))
      rl_rem <- suppressWarnings(as.integer(hdrs[["ratelimit-remaining"]] %||% NA))
      rl_rst <- suppressWarnings(as.integer(hdrs[["ratelimit-reset"]] %||% NA))
      if (!is.na(rl_lim)) runtime$rate$steamidx$limit <- rl_lim
      if (!is.na(rl_rem)) runtime$rate$steamidx$remaining <- rl_rem
      if (!is.na(rl_rst)) runtime$rate$steamidx$reset_sec <- rl_rst
      runtime$rate$steamidx$updated_utc <- utc_iso()
      if (!is.na(rl_rem) && rl_rem <= 0L) {
        rst_wait <- if (!is.na(rl_rst) && rl_rst > 0L) rl_rst else 3600L
        runtime$rate$steamidx$exhausted_until <- Sys.time() + rst_wait
        runtime$rate$steamidx$exhausted_kind <- "daily"
      } else if (!is.na(rl_rem) && rl_rem > 0L) {
        runtime$rate$steamidx$exhausted_until <- NULL
        runtime$rate$steamidx$exhausted_kind <- NULL
      }
    }

    if (st >= 200L && st < 300L) {
      parsed <- tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE), error = function(e) NULL)
      if (is.null(parsed)) {
        last_err <- list(code = "invalid_json", status = st, message = "Некоректна JSON-відповідь сервера")
        break
      }
      intel_cache_set(ckey, parsed, provider = provider, endpoint = ep_name, cache_dir = runtime$cache_dir)
      return(list(
        ok = TRUE, status = "ok", http_status = st, source = provider,
        from_cache = FALSE, is_stale = FALSE, fetched_utc = utc_iso(),
        data = parsed, error_code = NULL, message = NULL
      ))
    }

    if (st == 429L) {
      ra <- suppressWarnings(as.numeric(hdrs[["retry-after"]] %||% NA))
      err_json <- tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE), error = function(e) NULL)
      err_code <- err_json$error$code %||% "rate_limited"
      err_msg <- err_json$error$message %||% sprintf("Перевищено ліміт запитів (HTTP 429)")
      last_err <- list(code = err_code, status = 429L, message = redact_header_secrets(err_msg))
      if (identical(provider, "steamidx")) {
        is_daily <- identical(err_code, "daily_limit_reached") || (!is.na(runtime$rate$steamidx$remaining) && runtime$rate$steamidx$remaining <= 0L)
        blk_sec <- if (is.finite(ra) && ra > 0) ra else if (is_daily) 3600 else 60
        runtime$rate$steamidx$exhausted_until <- Sys.time() + blk_sec
        runtime$rate$steamidx$exhausted_kind <- if (is_daily) "daily" else "minute"
        if (is_daily) runtime$rate$steamidx$remaining <- 0L
      }
      # Не чекаємо довго, якщо це добовий ліміт або Retry-After > 3 секунд у інтерактивній UI-сесії
      if (!identical(err_code, "daily_limit_reached") && is.finite(ra) && ra > 0 && ra <= 3 && attempt <= max_retries) {
        Sys.sleep(ra)
        next
      }
      break
    }

    if (st >= 500L && attempt <= max_retries) {
      last_err <- list(code = "provider_unavailable", status = st, message = sprintf("Тимчасова помилка сервера (HTTP %d)", st))
      Sys.sleep(0.4 * attempt)
      next
    }

    err_json <- tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE), error = function(e) NULL)
    last_err <- list(
      code = err_json$error$code %||% paste0("http_", st),
      status = st,
      message = redact_header_secrets(err_json$error$message %||% sprintf("HTTP %d", st))
    )
    break
  }

  runtime$last_error <- last_err
  # Stale fallback: повертаємо останній успішний кешований результат, якщо мережа чи API тимчасово недоступні
  stale_hit <- intel_cache_get(ckey, cache_dir = runtime$cache_dir, ttl_seconds = ttl_seconds, allow_stale = TRUE)
  if (isTRUE(stale_hit$hit)) {
    return(list(
      ok = TRUE, status = "stale_cache", http_status = last_err$status, source = provider,
      from_cache = TRUE, is_stale = TRUE, fetched_utc = stale_hit$fetched_utc,
      data = stale_hit$data, error_code = last_err$code, message = last_err$message
    ))
  }

  list(
    ok = FALSE, status = last_err$code, http_status = last_err$status, source = provider,
    from_cache = FALSE, is_stale = FALSE, fetched_utc = NA_character_,
    data = NULL, error_code = last_err$code, message = last_err$message
  )
}
