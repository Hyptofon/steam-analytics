# Перевірка доступності API (M1). Виконується НА КОМП'ЮТЕРІ КОРИСТУВАЧА з його ключем.
# Результат — три файли без секретів і без персональних даних:
#   probe_summary.json    статуси джерел, відмінності параметрів, швидкість, покриття
#   probe_fields.csv      наявність полів
#   probe_structure.json  лише назви полів і типи значень (значення не зберігаються)
# Сирі відповіді на диск не пишуться.

structure_of <- function(x, depth = 0, max_depth = 6) {
  if (is.null(x)) return("null")
  if (is.list(x)) {
    if (length(x) == 0) return("empty")
    if (is.null(names(x))) return(list(`_array_of` = structure_of(x[[1]], depth + 1, max_depth), `_example_length` = length(x)))
    if (depth >= max_depth) return("object")
    return(lapply(x, structure_of, depth = depth + 1, max_depth = max_depth))
  }
  if (is.character(x)) "string" else if (is.logical(x)) "boolean" else if (is.integer(x)) "integer" else "number"
}

raw_structure <- function(ctx, source, rq) {
  r <- steam_get(ctx, source, rq$url, rq$query, salt = "structure")
  list(status = r$status, http_status = r$http_status, structure = if (r$status == "ok") structure_of(r$json) else NULL)
}

source_verdict <- function(recs, thresholds, min_valid_share = 0.5) {
  n <- length(recs)
  if (n == 0) return(list(verdict = "NOT_TESTED", n = 0L, http_ok_share = NA_real_, valid_share = NA_real_, statuses = list()))
  st <- vapply(recs, function(r) r$status, character(1))
  http_ok <- mean(st %in% c("ok", "no_data", "schema_error"))
  valid <- mean(st == "ok")
  schema <- mean(st == "schema_error")
  v <- if (http_ok >= thresholds$working_ok_share && valid >= min_valid_share && schema <= 0.05) "WORKING"
       else if (http_ok >= thresholds$limited_ok_share) "LIMITED"
       else "UNAVAILABLE"
  list(verdict = v, n = n, http_ok_share = http_ok, valid_share = valid, schema_error_share = schema,
       statuses = as.list(table(st)))
}

# Відносна різниця підсумків між двома варіантами; «збіг» = ≤ 1 % або ≤ 5 відгуків (відгуки з'являються між запитами).
totals_match <- function(a, b) {
  abs(a - b) <= pmax(5, 0.01 * pmax(a, b))
}

release_year <- function(date_chr) {
  y <- suppressWarnings(as.integer(sub(".*?((?:19|20)[0-9]{2}).*", "\\1", date_chr, perl = TRUE)))
  ifelse(grepl("(19|20)[0-9]{2}", date_chr), y, NA_integer_)
}

select_probe_appids <- function(cfg, catalog_apps, n_random, anchors) {
  random_ids <- integer()
  if (!is.null(catalog_apps) && nrow(catalog_apps) > 0) {
    pool <- setdiff(catalog_apps$appid, anchors)
    random_ids <- with_local_seed(cfg$probe$seed, sort(sample(pool, min(n_random, length(pool)))))
  }
  data.frame(appid = c(anchors, random_ids), role = c(rep("anchor", length(anchors)), rep("random", length(random_ids))),
             stringsAsFactors = FALSE)
}

run_probe <- function(ctx, cfg, out_dir, quick = FALSE) {
  started <- utc_iso(ctx$now_time())
  pc <- cfg$probe
  if (quick) { pc$n_random <- 12L; pc$n_legacy_compare <- 5L; pc$n_param_matrix_apps <- 4L; pc$n_achievements <- 5L }
  ensure_dir(out_dir)
  official <- all(is_official_steam_host(cfg))
  log_info("Probe: старт. Офіційні хости Steam: ", official, "; ключ задано: ", nzchar(ctx$key))

  # --- 1. Каталог -----------------------------------------------------------------------------------
  catalog <- list(verdict = "SKIPPED_NO_KEY", note = "STEAM_API_KEY не задано: випадкова вибірка неможлива, перевірено лише якірні AppID")
  catalog_apps <- NULL
  if (nzchar(ctx$key)) {
    res <- tryCatch(fetch_catalog(ctx), error = function(e) e)
    if (inherits(res, "error") && !is.null(cfg$hosts$web_api_alt)) {
      log_warn("Каталог на основному хості не спрацював (", redact_secrets(conditionMessage(res)), "); пробуємо ", cfg$hosts$web_api_alt)
      saved_host <- ctx$cfg$hosts$web_api
      ctx$cfg$hosts$web_api <- cfg$hosts$web_api_alt
      ctx$sources$catalog <- NULL                       # свіжі лічильники та breaker для нового хоста
      res_alt <- tryCatch(fetch_catalog(ctx), error = function(e) e)
      if (inherits(res_alt, "error")) ctx$cfg$hosts$web_api <- saved_host else { res <- res_alt; catalog$host_working <- cfg$hosts$web_api_alt }
    }
    if (inherits(res, "error") && identical(cfg$catalog$param_style, "input_json")) {
      log_warn("Каталог через input_json не спрацював (", redact_secrets(conditionMessage(res)), "); пробуємо звичайні параметри.")
      saved_cfg <- ctx$cfg
      ctx$cfg$catalog$param_style <- "query"
      res2 <- tryCatch(fetch_catalog(ctx), error = function(e) e)
      ctx$cfg <- saved_cfg
      if (!inherits(res2, "error")) { res <- res2; catalog$param_style_working <- "query" }
    } else if (!inherits(res, "error")) catalog$param_style_working <- cfg$catalog$param_style
    if (inherits(res, "error")) {
      catalog <- list(verdict = "UNAVAILABLE", error = redact_secrets(conditionMessage(res)))
    } else {
      catalog_apps <- res$apps
      catalog <- c(list(verdict = "WORKING", n_apps = nrow(res$apps), pages = res$pages, complete = res$complete,
                        n_with_name = sum(nzchar(res$apps$name %||% "")), requests = ctx$sources$catalog$counts[["ok"]]),
                   catalog[setdiff(names(catalog), c("verdict", "note"))])
    }
  }
  ids <- select_probe_appids(cfg, catalog_apps, pc$n_random, pc$anchors)
  ids <- ids[!duplicated(ids$appid), , drop = FALSE]
  log_info("Probe: AppID для перевірки: ", nrow(ids), " (якірних: ", sum(ids$role == "anchor"), ")")

  # --- 2. appdetails, відгуки, гравці --------------------------------------------------------------
  det <- list(); rev <- list(); ply <- list()
  for (i in seq_len(nrow(ids))) {
    a <- ids$appid[i]
    det[[i]] <- fetch_appdetails(ctx, a)
    if (isTRUE(ctx$sources$appdetails$open)) { log_error("Probe: appdetails зупинено breaker-ом."); break }
    rev[[i]] <- fetch_review_summary(ctx, a, kind = "service", source = "reviews")
    ply[[i]] <- fetch_current_players(ctx, a)
    if (i %% 20 == 0) log_info(sprintf("Probe: %d/%d AppID", i, nrow(ids)))
  }
  n_done <- length(det)

  # --- 3. Порівняння ендпоінтів відгуків (service vs legacy) ---------------------------------------
  ok_rev_idx <- which(vapply(rev, function(r) identical(r$status, "ok") && r$payload$total_reviews > 0, logical(1)))
  legacy_idx <- utils::head(ok_rev_idx, pc$n_legacy_compare)
  leg <- vector("list", length(legacy_idx))
  for (k in seq_along(legacy_idx)) {
    i <- legacy_idx[k]
    leg[[k]] <- fetch_review_summary(ctx, ids$appid[i], kind = "legacy", source = "reviews_legacy")
    if (isTRUE(ctx$sources$reviews_legacy$open)) {
      leg <- leg[seq_len(k)]
      log_warn("Probe: reviews_legacy зупинено breaker-ом достроково.")
      break
    }
  }
  leg_ok <- vapply(leg, function(r) identical(r$status, "ok"), logical(1))
  cmp <- if (any(leg_ok)) {
    a <- vapply(legacy_idx[leg_ok], function(i) rev[[i]]$payload$total_reviews, numeric(1))
    b <- vapply(leg[leg_ok], function(r) r$payload$total_reviews, numeric(1))
    list(n = length(a), share_match = mean(totals_match(a, b)))
  } else list(n = 0L, share_match = NA_real_)

  # --- 4. Вплив параметрів на підрахунок відгуків ---------------------------------------------------
  matrix_idx <- utils::head(ok_rev_idx, pc$n_param_matrix_apps)
  variants <- list(
    english_only = list(languages = list("english")),
    steam_purchase_only = list(purchase_type = 0),
    offtopic_included = list(filter_offtopic_activity = FALSE),
    filter_helpful = list(filter = 0),
    filter_updated = list(filter = 2)
  )
  param_effects <- lapply(names(variants), function(nm) {
    rr <- lapply(matrix_idx, function(i) fetch_review_summary(ctx, ids$appid[i], variant = variants[[nm]], kind = "service", source = "reviews"))
    ok <- vapply(rr, function(r) identical(r$status, "ok"), logical(1))
    if (!any(ok)) return(list(variant = nm, n = 0L))
    base <- vapply(matrix_idx[ok], function(i) rev[[i]]$payload$total_reviews, numeric(1))
    alt <- vapply(rr[ok], function(r) r$payload$total_reviews, numeric(1))
    list(variant = nm, n = length(base), share_equal_to_baseline = mean(totals_match(alt, base)),
         median_ratio_to_baseline = stats::median(alt / base))
  })

  # --- 5. Досягнення (необов'язкове джерело) --------------------------------------------------------
  ach_idx <- utils::head(which(vapply(det, function(r) identical(r$status, "ok") && !is.null(r$payload$achievements_total), logical(1))),
                         pc$n_achievements)
  ach <- lapply(ach_idx, function(i) fetch_achievements(ctx, ids$appid[i]))

  # --- 6. Вердикти по джерелах ----------------------------------------------------------------------
  th <- pc$thresholds
  verdicts <- list(
    catalog = catalog,
    appdetails = source_verdict(det, th, min_valid_share = 0.5),
    reviews_service = source_verdict(rev, th, min_valid_share = 0.8),
    reviews_legacy = source_verdict(leg, th, min_valid_share = 0.8),
    players = source_verdict(ply, th, min_valid_share = 0.6),
    achievements = source_verdict(ach, th, min_valid_share = 0.6)
  )

  # --- 7. Наявність полів і покриття ---------------------------------------------------------------
  ok_det <- Filter(function(r) identical(r$status, "ok"), det)
  games <- Filter(function(r) identical(r$payload$type, "game"), ok_det)
  raw_fields <- c("type", "name", "steam_appid", "required_age", "is_free", "dlc", "developers", "publishers", "platforms",
                  "categories", "genres", "release_date", "supported_languages", "price_overview", "metacritic",
                  "recommendations", "achievements")
  field_rows <- lapply(raw_fields, function(f) {
    n_present <- sum(vapply(ok_det, function(r) f %in% unlist(r$payload$fields_present), logical(1)))
    data.frame(source = "appdetails", field = f, n_records = length(ok_det), n_present = n_present,
               share_present = if (length(ok_det)) n_present / length(ok_det) else NA_real_, stringsAsFactors = FALSE)
  })
  paid <- Filter(function(r) isFALSE(r$payload$is_free), games)
  extra <- data.frame(
    source = "appdetails", field = c("price_overview [лише платні ігри]", "genres непорожній [ігри]", "categories непорожній [ігри]",
                                     "рік випуску розібраний [ігри]", "валюта = очікувана [платні ігри]"),
    n_records = c(length(paid), rep(length(games), 3), length(paid)),
    n_present = c(sum(vapply(paid, function(r) !is.null(r$payload$price_overview), logical(1))),
                  sum(vapply(games, function(r) length(r$payload$genres) > 0, logical(1))),
                  sum(vapply(games, function(r) length(r$payload$categories) > 0, logical(1))),
                  sum(vapply(games, function(r) !is.na(release_year(r$payload$release_date$date %||% NA_character_)), logical(1))),
                  sum(vapply(paid, function(r) identical(r$payload$price_overview$currency, cfg$store$expected_currency), logical(1)))),
    stringsAsFactors = FALSE)
  extra$share_present <- ifelse(extra$n_records > 0, extra$n_present / extra$n_records, NA_real_)
  rev_ok <- Filter(function(r) identical(r$status, "ok"), rev)
  ply_ok <- Filter(function(r) identical(r$status, "ok"), ply)
  other <- data.frame(
    source = c("reviews", "reviews", "reviews", "players"),
    field = c("total_positive+total_negative=total_reviews", "total_reviews > 0", "reviews_objects_returned > 0 (при num_per_page=0)", "player_count"),
    n_records = c(rep(length(rev_ok), 3), length(ply)),
    n_present = c(sum(vapply(rev_ok, function(r) isTRUE(r$payload$consistent), logical(1))),
                  sum(vapply(rev_ok, function(r) r$payload$total_reviews > 0, logical(1))),
                  sum(vapply(rev_ok, function(r) r$payload$reviews_objects_returned > 0, logical(1))),
                  length(ply_ok)), stringsAsFactors = FALSE)
  other$share_present <- ifelse(other$n_records > 0, other$n_present / other$n_records, NA_real_)
  fields <- rbind(do.call(rbind, field_rows), extra, other)

  yrs <- vapply(games, function(r) release_year(r$payload$release_date$date %||% NA_character_), numeric(1))
  tot <- vapply(rev_ok, function(r) r$payload$total_reviews, numeric(1))
  coverage <- list(
    games_in_sample = length(games), free = sum(vapply(games, function(r) isTRUE(r$payload$is_free), logical(1))), paid = length(paid),
    released_before_2012 = sum(yrs < 2012, na.rm = TRUE), released_2012_2018 = sum(yrs >= 2012 & yrs <= 2018, na.rm = TRUE),
    released_2019_plus = sum(yrs >= 2019, na.rm = TRUE),
    reviews_zero = sum(tot == 0), reviews_1_99 = sum(tot >= 1 & tot < 100), reviews_100_9999 = sum(tot >= 100 & tot < 10000),
    reviews_10000_plus = sum(tot >= 10000),
    with_indie_genre = sum(vapply(games, function(r) any(vapply(r$payload$genres, function(g) identical(g$description, "Indie"), logical(1))), logical(1)))
  )
  missing_cat <- names(coverage)[unlist(coverage) == 0]

  # --- 8. Структура відповідей (лише типи) ---------------------------------------------------------
  first_ok <- function(recs) { i <- which(vapply(recs, function(r) identical(r$status, "ok"), logical(1)))[1]; if (is.na(i)) NA_integer_ else i }
  ex_idx <- first_ok(det); ex_rev <- first_ok(rev)
  structure <- list(
    appdetails = if (!is.na(ex_idx)) raw_structure(ctx, "appdetails", details_request(cfg, ids$appid[ex_idx])) else NULL,
    reviews_service = if (!is.na(ex_rev)) raw_structure(ctx, "reviews", reviews_request(cfg, ids$appid[ex_rev], kind = "service")) else NULL,
    reviews_legacy = if (!is.na(ex_rev)) raw_structure(ctx, "reviews_legacy", reviews_request(cfg, ids$appid[ex_rev], kind = "legacy")) else NULL,
    players = if (!is.na(first_ok(ply))) raw_structure(ctx, "players", players_request(cfg, ids$appid[first_ok(ply)])) else NULL,
    achievements = if (length(ach_idx)) raw_structure(ctx, "achievements", achievements_request(cfg, ids$appid[ach_idx[1]])) else NULL
  )
  if (nzchar(ctx$key)) {
    structure$catalog <- raw_structure(ctx, "catalog", catalog_request(cfg, ctx$key, last_appid = 0, max_results = 3))
  }

  # --- 9. Рекомендації для config ------------------------------------------------------------------
  svc_ok <- verdicts$reviews_service$verdict %in% c("WORKING", "LIMITED")
  leg_ok_v <- verdicts$reviews_legacy$verdict %in% c("WORKING", "LIMITED")
  rec_kind <- if (svc_ok) "service" else if (leg_ok_v) "legacy" else "none"
  recommendations <- list(
    reviews_endpoint_kind = rec_kind,
    reviews_num_per_page_0_returns_review_objects = if (length(rev_ok)) any(vapply(rev_ok, function(r) r$payload$reviews_objects_returned > 0, logical(1))) else NA,
    note_rate = "Інтервал у config залишається; 0 відповідей 429 у цьому запуску не доводить відсутності ліміту — остаточно підтверджує пілот."
  )

  summ <- http_summary(ctx)
  result <- list(
    probe_version = "1.0.0", started_utc = started, finished_utc = utc_iso(ctx$now_time()),
    mock = !official, official_steam_hosts = official, key_present = nzchar(ctx$key),
    environment = list(r_version = R.version.string, platform = R.version$platform, httr2 = as.character(utils::packageVersion("httr2"))),
    config_used = list(country_code = cfg$store$country_code, language = cfg$store$language, rate_limits = cfg$rate_limits,
                       reviews = cfg$reviews[c("endpoint_kind", "languages", "purchase_type", "filter_offtopic_activity", "review_type", "filter", "num_per_page")]),
    sample = list(n_appids_planned = nrow(ids), n_appids_done = n_done, n_anchor = sum(ids$role == "anchor"), n_random = sum(ids$role == "random"), quick = quick),
    verdicts = verdicts, reviews_endpoint_comparison = cmp, review_parameter_effects = param_effects,
    coverage = coverage, coverage_categories_missing = as.list(missing_cat),
    http = summ, requests_made = ctx$requests_made, recommendations = recommendations
  )
  writeLines(to_json(result, pretty = TRUE), file.path(out_dir, "probe_summary.json"), useBytes = TRUE)
  utils::write.csv(fields, file.path(out_dir, "probe_fields.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  writeLines(to_json(structure, pretty = TRUE), file.path(out_dir, "probe_structure.json"), useBytes = TRUE)
  log_info("Probe: готово. Файли записано в ", out_dir)
  invisible(result)
}
