# Запечатаний snapshot аналітичного шару: CSV + manifest із контрольними сумами.
# Після створення файли лише читаються (права 0444 де можливо); аналітичні потреби читають
# snapshot через load_research_context() або read_snapshot_games().
#
# Виправлення P0-01..P0-03, P1-08, P1-09, §4.3, §8.4:
#   * select_prefix() розділяє обов'язкові джерела (details, reviews) і додаткові (players);
#   * target_valid_games вимагає валідних appdetails (з confirmed coming_soon=FALSE) І reviews_status="ok";
#   * manifest фіксує protocol_version, protocol_sha256, players_optional_status, semantic_config_sha256;
#   * атомарний запис через staging-директорію з перевіркою file.rename().

git_commit_or_unknown <- function(root) {
  if (!nzchar(Sys.which("git"))) return("unknown")
  out <- suppressWarnings(tryCatch(system2("git", c("-C", shQuote(root), "rev-parse", "HEAD"), stdout = TRUE, stderr = FALSE), error = function(e) character()))
  if (length(out) == 1L && grepl("^[0-9a-f]{40}$", out)) out else "unknown"
}

status_env <- function(path, max_failed_attempts) {
  st <- ledger_state(path, max_failed_attempts)
  term <- new.env(parent = emptyenv())
  last_st <- new.env(parent = emptyenv())
  for (k in seq_len(nrow(st))) {
    key <- as.character(st$appid[k])
    if (st$terminal[k]) assign(key, TRUE, envir = term)
    assign(key, st$last_status[k], envir = last_st)
  }
  list(term = term, last_st = last_st)
}

select_prefix <- function(paths, order, cfg, target = cfg$sampling$target_valid_games,
                          max_failed_attempts = 3L, require_reviews = TRUE,
                          require_players = FALSE,
                          stop_on_missing_sources = TRUE) {
  det <- ledger_latest(paths$details)
  det_se <- status_env(paths$details, max_failed_attempts)
  rev <- if (require_reviews) ledger_latest(paths$reviews) else list()
  rev_se <- if (require_reviews) status_env(paths$reviews, max_failed_attempts) else NULL
  ply_se <- if (require_players) status_env(paths$players, max_failed_attempts) else NULL

  valid_details <- 0L
  valid_analysis <- 0L
  last <- 0L
  stopped_incomplete <- FALSE
  stop_detail <- NA_character_

  for (i in seq_len(nrow(order))) {
    appid <- order$appid[i]
    key <- as.character(appid)
    if (!exists(key, envir = det_se$term, inherits = FALSE)) {
      stopped_incomplete <- TRUE
      stop_detail <- sprintf("ранг %d (AppID %d): відсутній остаточний запис appdetails", i, appid)
      break
    }
    r <- det[[key]]
    is_game <- !is.null(r) && identical(r$status, "ok") && is_valid_game_payload(r$payload, cfg)
    if (is_game) {
      missing_rev <- require_reviews && !exists(key, envir = rev_se$term, inherits = FALSE)
      missing_ply <- require_players && !exists(key, envir = ply_se$term, inherits = FALSE)
      if (missing_rev || missing_ply) {
        stopped_incomplete <- TRUE
        if (is.na(stop_detail)) {
          miss_src <- if (missing_rev) "reviews" else "players"
          stop_detail <- sprintf("ранг %d (AppID %d): відсутній остаточний запис %s", i, appid, miss_src)
        }
        if (stop_on_missing_sources) break
      }
      valid_details <- valid_details + 1L
      rev_ok <- !require_reviews || (!is.null(rev[[key]]) && identical(rev[[key]]$status, "ok"))
      if (rev_ok) valid_analysis <- valid_analysis + 1L
    }
    last <- i
    if (valid_analysis >= target && !stopped_incomplete) break
  }
  list(prefix_n = last, n_valid = valid_analysis, n_valid_details = valid_details,
       reached = (valid_analysis >= target) && !stopped_incomplete,
       stopped_incomplete = stopped_incomplete, stop_detail = stop_detail)
}

write_csv_utf8 <- function(df, path) {
  readr::write_csv(df, path, na = "")
  invisible(path)
}

source_period_summary <- function(recs) {
  stamps <- unlist(lapply(recs, function(r) r$collected_at_utc), use.names = FALSE)
  stamps <- stamps[!is.na(stamps) & nzchar(stamps)]
  if (length(stamps) == 0L) return(list(first_utc = NA_character_, last_utc = NA_character_, n_records = 0L))
  parsed <- as.POSIXct(stamps, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  parsed <- parsed[!is.na(parsed)]
  if (length(parsed) == 0L) return(list(first_utc = NA_character_, last_utc = NA_character_, n_records = 0L))
  list(first_utc = utc_iso(min(parsed)), last_utc = utc_iso(max(parsed)), n_records = length(parsed))
}

create_snapshot <- function(root, collection_id, cfg, allow_incomplete = FALSE, max_failed_attempts = 3L,
                            snapshot_id = NULL, require_players = FALSE, use_lock = TRUE) {
  paths <- collection_paths(root, collection_id)
  if (isTRUE(use_lock)) {
    # Захист від зчитування ledger одночасно з іншим активним процесом запису (D1)
    if (file.exists(file.path(paths$dir, "collection.lock"))) {
      old <- tryCatch(jsonlite::fromJSON(file.path(paths$dir, "collection.lock"), simplifyVector = FALSE), error = function(e) NULL)
      if (!is.null(old) && !is.null(old$pid) && !identical(as.integer(old$pid), as.integer(Sys.getpid())) && is_pid_running(old$pid)) {
        stop(sprintf("Неможливо створити snapshot: колекція '%s' блокується процесом PID=%s.", collection_id, as.character(old$pid)), call. = FALSE)
      }
    }
    lk <- acquire_dir_lock(file.path(paths$dir, "collection.lockdir"), list(stage = "snapshot", collection_id = collection_id))
    on.exit(release_dir_lock(lk), add = TRUE)
  }
  stopifnot(file.exists(paths$order), file.exists(paths$meta), file.exists(paths$catalog))
  for (p in c(paths$details, paths$reviews, paths$players)) {
    v <- ledger_verify(p)
    if (!v$ok) stop(sprintf("Ledger %s пошкоджений: нерозібраних рядків %d, невідповідностей sha256 %d.", basename(p), v$n_unparseable, v$n_hash_mismatch), call. = FALSE)
  }
  meta <- read_meta(paths$meta)
  cat_now <- utils::read.csv(paths$catalog)
  compat <- check_collection_compat(meta, cat_now, cfg)
  if (!compat$ok) {
    stop("Несумісна конфігурація або каталог для snapshot (", paste(compat$mismatches, collapse = ", "),
         "). Відновіть початковий config або використайте іншу колекцію.", call. = FALSE)
  }
  if (!is.null(meta$order_sha256) && !identical(meta$order_sha256, sha256_file(paths$order))) {
    stop("Файл sample_order.csv змінено відносно зафіксованого у collection_meta.json.", call. = FALSE)
  }

  order <- utils::read.csv(paths$order)
  req_ply <- isTRUE(require_players)
  sel <- select_prefix(paths, order, cfg, max_failed_attempts = max_failed_attempts,
                       require_reviews = TRUE,
                       require_players = req_ply,
                       stop_on_missing_sources = !allow_incomplete)
  if (!sel$reached && !allow_incomplete) {
    extra <- if (!is.na(sel$stop_detail)) paste0(" Зупинено на: ", sel$stop_detail, ".") else ""
    stop(sprintf("Ціль не досягнута: у базі аналізу %d із %d (валідних деталей %d, префікс %d рангів).%s Продовжіть збір або запустіть з allow_incomplete = TRUE для технічного snapshot.",
                 sel$n_valid, cfg$sampling$target_valid_games, sel$n_valid_details, sel$prefix_n, extra), call. = FALSE)
  }
  ids <- order$appid[seq_len(sel$prefix_n)]
  if (length(ids) == 0L) stop("Префікс вибірки порожній: немає завершених записів для snapshot.", call. = FALSE)

  det <- ledger_latest(paths$details); rev <- ledger_latest(paths$reviews); ply <- ledger_latest(paths$players)
  keys <- as.character(ids)
  per_det <- source_period_summary(det[keys])
  per_rev <- source_period_summary(rev[keys])
  per_ply <- source_period_summary(ply[keys])
  all_stamps <- c(per_det$first_utc, per_det$last_utc, per_rev$first_utc, per_rev$last_utc, per_ply$first_utc, per_ply$last_utc)
  all_stamps <- all_stamps[!is.na(all_stamps)]
  all_dt <- as.POSIXct(all_stamps, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  reference_date <- as.Date(max(all_dt, na.rm = TRUE))

  games <- build_games_table(paths, ids, cfg, reference_date)
  checks <- validate_games(games, cfg, reference_date)
  if (any(checks$severity == "error" & !checks$passed)) {
    bad <- checks[checks$severity == "error" & !checks$passed, ]
    stop("Перевірки якості з помилками: ", paste(bad$check, "(", bad$n_violations, ")", collapse = "; "), call. = FALSE)
  }
  funnel <- sample_funnel(games)
  miss <- missingness_table(games)
  sample_rows <- order[seq_len(sel$prefix_n), ]

  stamp <- format(reference_date, "%Y%m%d")
  tmp_games <- tempfile(fileext = ".csv"); write_csv_utf8(games, tmp_games)
  on.exit(unlink(tmp_games), add = TRUE)
  id <- snapshot_id %||% paste0("snapshot_", stamp, "_", substr(sha256_file(tmp_games), 1, 8))
  dir <- file.path(root, "data", "snapshots", id)
  if (dir.exists(dir)) stop("Snapshot ", id, " уже існує і запечатаний. Створіть новий із новою датою або видаліть його вручну.", call. = FALSE)

  staging <- file.path(root, "data", "snapshots", paste0(".staging_", id, "_", Sys.getpid()))
  if (dir.exists(staging)) unlink(staging, recursive = TRUE, force = TRUE)
  on.exit(if (dir.exists(staging)) unlink(staging, recursive = TRUE, force = TRUE), add = TRUE)

  ensure_dir(file.path(staging, "raw"))
  file.copy(tmp_games, file.path(staging, "games.csv"))
  write_csv_utf8(sample_rows, file.path(staging, "sample_order_prefix.csv"))
  write_csv_utf8(funnel, file.path(staging, "sample_funnel.csv"))
  write_csv_utf8(checks, file.path(staging, "validation_checks.csv"))
  write_csv_utf8(miss, file.path(staging, "missingness.csv"))
  for (src in c("details", "reviews", "players")) {
    gz <- gzfile(file.path(staging, "raw", paste0(src, ".jsonl.gz")), "wb")
    if (file.exists(paths[[src]])) {
      writeLines(readLines(paths[[src]], warn = FALSE, encoding = "UTF-8"), gz, useBytes = TRUE)
    }
    close(gz)
  }
  file.copy(paths$catalog, file.path(staging, "raw", "catalog.csv"))
  file.copy(paths$order, file.path(staging, "raw", "sample_order.csv"))

  files <- sort(gsub("\\\\", "/", list.files(staging, recursive = TRUE)))
  fl <- data.frame(path = files, sha256 = vapply(file.path(staging, files), sha256_file, character(1)),
                   bytes = file.size(file.path(staging, files)), stringsAsFactors = FALSE)
  pkgs <- c("httr2", "jsonlite", "yaml", "digest", "readr")
  sem <- meta$semantic_config %||% semantic_config(cfg)
  n_base <- sum(games$in_analysis_base %in% TRUE)
  n_ply_ok <- sum(games$in_analysis_base %in% TRUE & games$players_status %in% "ok")
  n_doc_missing <- sum(!(games$reviews_status %in% "ok") & games$type %in% "game" & (games$coming_soon %in% FALSE))
  snapshot_kind <- if (!sel$reached || (isTRUE(allow_incomplete) && isTRUE(sel$stopped_incomplete))) {
    "incomplete_technical"
  } else if (n_doc_missing > 0L) {
    "complete_with_documented_missing"
  } else {
    "complete"
  }

  proto <- if (exists("protocol_metadata")) protocol_metadata(root) else list(version = NA_character_, sha256 = NA_character_)
  git_dirty_val <- if (exists("git_is_dirty")) git_is_dirty(root) else NA

  manifest <- list(
    snapshot_id = id, created_utc = utc_iso(), schema_version = cfg$schema_version, ledger_schema_version = LEDGER_SCHEMA_VERSION,
    snapshot_kind = snapshot_kind,
    is_research_ready = isTRUE(sel$reached) && !isTRUE(sel$stopped_incomplete) && !identical(snapshot_kind, "incomplete_technical"),
    collection_id = collection_id, seed = cfg$seed, catalog_sha256 = meta$catalog_sha256, catalog_size = meta$catalog_size,
    sample_order_sha256 = sha256_file(paths$order),
    semantic_config_sha256 = meta$semantic_config_sha256 %||% semantic_config_sha256(cfg),
    protocol_version = proto$version,
    protocol_sha256 = proto$sha256,
    sample = list(prefix_ranks = sel$prefix_n, valid_details = sel$n_valid_details, valid_games = sel$n_valid,
                  target_valid_games = cfg$sampling$target_valid_games, target_reached = sel$reached,
                  stopped_incomplete = sel$stopped_incomplete,
                  n_rows = nrow(games), n_analysis_base = n_base,
                  n_documented_missing_reviews = n_doc_missing),
    sources_policy = list(
      mandatory_sources = c("details", "reviews"),
      optional_sources = c("players"),
      players_required = req_ply,
      players_ok_in_base = n_ply_ok,
      players_optional_status = if (n_base == 0L) "empty" else if (n_ply_ok == n_base) "complete" else if (n_ply_ok > 0L) "partial" else "unavailable"
    ),
    collection_period = list(first_utc = utc_iso(min(all_dt)), last_utc = utc_iso(max(all_dt)),
                             reference_date = as.character(reference_date)),
    source_periods = list(details = per_det, reviews = per_rev, players = per_ply),
    store = sem$store,
    reviews_parameters = sem$reviews,
    sampling_criteria = sem$sampling,
    config_sha256 = sha256_file(file.path(root, "config", "collection.yml")),
    code_commit = git_commit_or_unknown(root),
    git_dirty = git_dirty_val,
    environment = list(r_version = R.version.string, platform = R.version$platform,
                       packages = stats::setNames(lapply(pkgs, function(p) as.character(utils::packageVersion(p))), pkgs)),
    validation = list(errors = sum(checks$severity == "error" & !checks$passed), warnings = sum(checks$severity == "warning" & !checks$passed)),
    files = lapply(seq_len(nrow(fl)), function(i) as.list(fl[i, ]))
  )
  writeLines(to_json(manifest, pretty = TRUE), file.path(staging, "manifest.json"), useBytes = TRUE)
  writeLines(c(paste("Snapshot", id, "запечатано", utc_iso()), paste("Тип:", snapshot_kind),
               "Не змінюйте файли. Перевірка: verify_snapshot()."), file.path(staging, "SEALED.txt"))

  ensure_dir(dirname(dir))
  ok_rename <- file.rename(staging, dir)
  if (!isTRUE(ok_rename) || !dir.exists(dir)) stop("Не вдалося атомарно перемістити snapshot у ", dir, call. = FALSE)
  for (f in list.files(dir, recursive = TRUE, full.names = TRUE)) Sys.chmod(f, "0444")
  log_info("Snapshot створено (", snapshot_kind, "): ", dir, " (рядків ", nrow(games), ", у вибірці аналізу ", n_base, ")")
  invisible(list(dir = dir, id = id, manifest = manifest, games = games, checks = checks, funnel = funnel))
}

verify_snapshot <- function(dir, require_all_core_files = TRUE) {
  mf_p <- file.path(dir, "manifest.json")
  if (!file.exists(mf_p)) {
    return(data.frame(path = "manifest.json", expected = NA_character_, actual = NA_character_,
                      ok = FALSE, detail = "missing_manifest", stringsAsFactors = FALSE))
  }
  mf <- tryCatch(jsonlite::fromJSON(mf_p, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(mf) || !is.list(mf) || is.null(mf$files) || length(mf$files) == 0L) {
    return(data.frame(path = "manifest.json", expected = NA_character_, actual = NA_character_,
                      ok = FALSE, detail = "corrupt_or_empty_files_list", stringsAsFactors = FALSE))
  }

  paths_vec <- vapply(mf$files, function(f) as.character(f$path %||% ""), character(1))
  res <- do.call(rbind, lapply(mf$files, function(f) {
    rel <- as.character(f$path %||% "")
    if (!is_safe_rel_path(rel)) {
      return(data.frame(path = rel, expected = as.character(f$sha256 %||% NA), actual = NA_character_,
                        ok = FALSE, detail = "unsafe_path_traversal", stringsAsFactors = FALSE))
    }
    p <- file.path(dir, rel)
    now <- if (file.exists(p)) sha256_file(p) else NA_character_
    exp_bytes <- suppressWarnings(as.numeric(f$bytes %||% NA))
    act_bytes <- if (file.exists(p)) as.numeric(file.size(p)) else NA_real_
    bytes_ok <- is.na(exp_bytes) || identical(act_bytes, exp_bytes)
    hash_ok <- identical(now, f$sha256)
    data.frame(path = rel, expected = as.character(f$sha256 %||% NA), actual = now,
               ok = hash_ok && bytes_ok,
               detail = if (!hash_ok) "hash_mismatch_or_missing" else if (!bytes_ok) "bytes_mismatch" else "ok",
               stringsAsFactors = FALSE)
  }))

  # Перевірка на дублікати і повноту обов'язкових файлів snapshot (B1)
  dups <- unique(paths_vec[duplicated(paths_vec)])
  if (length(dups) > 0L) {
    res <- rbind(res, data.frame(path = dups, expected = "unique", actual = "duplicate",
                                 ok = FALSE, detail = "duplicate_file_entry", stringsAsFactors = FALSE))
  }
  if (isTRUE(require_all_core_files)) {
    req_files <- c("games.csv", "sample_order_prefix.csv", "sample_funnel.csv",
                   "validation_checks.csv", "missingness.csv",
                   "raw/catalog.csv", "raw/sample_order.csv",
                   "raw/details.jsonl.gz", "raw/reviews.jsonl.gz")
    miss_req <- setdiff(req_files, paths_vec)
    if (length(miss_req) > 0L) {
      res <- rbind(res, data.frame(path = miss_req, expected = "present_in_manifest", actual = "missing",
                                   ok = FALSE, detail = "missing_required_snapshot_file", stringsAsFactors = FALSE))
    }
    if (!file.exists(file.path(dir, "SEALED.txt"))) {
      res <- rbind(res, data.frame(path = "SEALED.txt", expected = "present_on_disk", actual = "missing",
                                   ok = FALSE, detail = "missing_sealed_marker", stringsAsFactors = FALSE))
    }
  }
  res
}

read_snapshot_games <- function(dir, verify = TRUE) {
  if (verify) {
    v <- verify_snapshot(dir)
    if (!all(v$ok)) stop("Snapshot змінено або пошкоджено: ", paste(v$path[!v$ok], collapse = ", "), call. = FALSE)
  }
  readr::read_csv(file.path(dir, "games.csv"), show_col_types = FALSE, na = "",
                  col_types = readr::cols(.default = readr::col_guess(),
                                          appid = readr::col_integer(), steam_appid = readr::col_integer(),
                                          release_date = readr::col_date(),
                                          release_date_raw = readr::col_character(), name = readr::col_character(),
                                          genres = readr::col_character(), developer_main = readr::col_character(),
                                          publisher_main = readr::col_character()))
}
