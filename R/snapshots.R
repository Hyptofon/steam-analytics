# Запечатаний snapshot аналітичного шару: CSV + manifest із контрольними сумами.
# Після створення файли лише читаються (права 0444 де можливо); аналітичні notebook читають
# snapshot через read_snapshot_games(), який за замовчуванням перевіряє контрольні суми.

git_commit_or_unknown <- function(root) {
  if (!nzchar(Sys.which("git"))) return("unknown")
  out <- suppressWarnings(tryCatch(system2("git", c("-C", shQuote(root), "rev-parse", "HEAD"), stdout = TRUE, stderr = FALSE), error = function(e) character()))
  if (length(out) == 1L && grepl("^[0-9a-f]{40}$", out)) out else "unknown"
}

# Найкоротший префікс перестановки, у якому ≥ target валідних ігор. Рух лише по суцільних рангах:
# зупиняємось на першому appid без остаточного запису (термінального або вичерпаного за спробами).
select_prefix <- function(paths, order, cfg, target = cfg$sampling$target_valid_games, max_failed_attempts = 3L) {
  det <- ledger_latest(paths$details)
  st <- ledger_state(paths$details, max_failed_attempts)
  final_ids <- st$appid[st$terminal]
  valid <- 0L; last <- 0L
  for (i in seq_len(nrow(order))) {
    appid <- order$appid[i]
    if (!(appid %in% final_ids)) break
    last <- i
    r <- det[[as.character(appid)]]
    if (identical(r$status, "ok") && is_valid_game_payload(r$payload, cfg)) valid <- valid + 1L
    if (valid >= target) break
  }
  list(prefix_n = last, n_valid = valid, reached = valid >= target)
}

write_csv_utf8 <- function(df, path) {
  readr::write_csv(df, path, na = "")
  invisible(path)
}

create_snapshot <- function(root, collection_id, cfg, allow_incomplete = FALSE, max_failed_attempts = 3L,
                            snapshot_id = NULL) {
  paths <- collection_paths(root, collection_id)
  stopifnot(file.exists(paths$order), file.exists(paths$meta), file.exists(paths$catalog))
  for (p in c(paths$details, paths$reviews, paths$players)) {
    v <- ledger_verify(p)
    if (!v$ok) stop(sprintf("Ledger %s пошкоджений: нерозібраних рядків %d, невідповідностей sha256 %d.", basename(p), v$n_unparseable, v$n_hash_mismatch), call. = FALSE)
  }
  meta <- read_meta(paths$meta)
  order <- utils::read.csv(paths$order)
  sel <- select_prefix(paths, order, cfg, max_failed_attempts = max_failed_attempts)
  if (!sel$reached && !allow_incomplete) {
    stop(sprintf("Ціль не досягнута: валідних ігор %d із %d (префікс %d рангів). Продовжіть збір або запустіть з allow_incomplete = TRUE і поясніть це у протоколі.",
                 sel$n_valid, cfg$sampling$target_valid_games, sel$prefix_n), call. = FALSE)
  }
  ids <- order$appid[seq_len(sel$prefix_n)]
  det <- ledger_latest(paths$details)
  stamps <- unlist(lapply(det[as.character(ids)], function(r) r$collected_at_utc))
  collected <- as.POSIXct(stamps, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  reference_date <- as.Date(max(collected, na.rm = TRUE))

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
  id <- snapshot_id %||% paste0("snapshot_", stamp, "_", substr(sha256_file(tmp_games), 1, 8))
  dir <- file.path(root, "data", "snapshots", id)
  if (dir.exists(dir)) stop("Snapshot ", id, " уже існує і запечатаний. Створіть новий із новою датою або видаліть його вручну.", call. = FALSE)
  ensure_dir(file.path(dir, "raw"))
  file.copy(tmp_games, file.path(dir, "games.csv"))
  write_csv_utf8(sample_rows, file.path(dir, "sample_order_prefix.csv"))
  write_csv_utf8(funnel, file.path(dir, "sample_funnel.csv"))
  write_csv_utf8(checks, file.path(dir, "validation_checks.csv"))
  write_csv_utf8(miss, file.path(dir, "missingness.csv"))
  for (src in c("details", "reviews", "players")) {
    gz <- gzfile(file.path(dir, "raw", paste0(src, ".jsonl.gz")), "wb")
    writeLines(readLines(paths[[src]], warn = FALSE, encoding = "UTF-8"), gz, useBytes = TRUE); close(gz)
  }
  file.copy(paths$catalog, file.path(dir, "raw", "catalog.csv"))
  file.copy(paths$order, file.path(dir, "raw", "sample_order.csv"))

  files <- list.files(dir, recursive = TRUE)
  fl <- data.frame(path = files, sha256 = vapply(file.path(dir, files), sha256_file, character(1)),
                   bytes = file.size(file.path(dir, files)), stringsAsFactors = FALSE)
  pkgs <- c("httr2", "jsonlite", "yaml", "digest", "readr")
  manifest <- list(
    snapshot_id = id, created_utc = utc_iso(), schema_version = cfg$schema_version, ledger_schema_version = LEDGER_SCHEMA_VERSION,
    collection_id = collection_id, seed = cfg$seed, catalog_sha256 = meta$catalog_sha256, catalog_size = meta$catalog_size,
    sample = list(prefix_ranks = sel$prefix_n, valid_games = sel$n_valid, target_valid_games = cfg$sampling$target_valid_games,
                  target_reached = sel$reached, n_rows = nrow(games), n_analysis_base = sum(games$in_analysis_base)),
    collection_period = list(first_utc = utc_iso(min(collected, na.rm = TRUE)), last_utc = utc_iso(max(collected, na.rm = TRUE)),
                             reference_date = as.character(reference_date)),
    store = list(country_code = cfg$store$country_code, language = cfg$store$language, expected_currency = cfg$store$expected_currency),
    reviews_parameters = cfg$reviews[c("endpoint_kind", "languages", "purchase_type", "filter_offtopic_activity", "review_type", "filter", "num_per_page")],
    config_sha256 = sha256_file(file.path(root, "config", "collection.yml")),
    code_commit = git_commit_or_unknown(root),
    environment = list(r_version = R.version.string, platform = R.version$platform,
                       packages = stats::setNames(lapply(pkgs, function(p) as.character(utils::packageVersion(p))), pkgs)),
    validation = list(errors = sum(checks$severity == "error" & !checks$passed), warnings = sum(checks$severity == "warning" & !checks$passed)),
    files = lapply(seq_len(nrow(fl)), function(i) as.list(fl[i, ]))
  )
  writeLines(to_json(manifest, pretty = TRUE), file.path(dir, "manifest.json"), useBytes = TRUE)
  writeLines(c(paste("Snapshot", id, "запечатано", utc_iso()), "Не змінюйте файли. Перевірка: verify_snapshot()."), file.path(dir, "SEALED.txt"))
  for (f in list.files(dir, recursive = TRUE, full.names = TRUE)) Sys.chmod(f, "0444")
  log_info("Snapshot створено: ", dir, " (рядків ", nrow(games), ", у вибірці аналізу ", sum(games$in_analysis_base), ")")
  invisible(list(dir = dir, id = id, manifest = manifest, games = games, checks = checks, funnel = funnel))
}

verify_snapshot <- function(dir) {
  mf <- jsonlite::fromJSON(file.path(dir, "manifest.json"), simplifyVector = FALSE)
  res <- do.call(rbind, lapply(mf$files, function(f) {
    p <- file.path(dir, f$path)
    now <- if (file.exists(p)) sha256_file(p) else NA_character_
    data.frame(path = f$path, expected = f$sha256, actual = now, ok = identical(now, f$sha256), stringsAsFactors = FALSE)
  }))
  res
}

read_snapshot_games <- function(dir, verify = TRUE) {
  if (verify) {
    v <- verify_snapshot(dir)
    if (!all(v$ok)) stop("Snapshot змінено або пошкоджено: ", paste(v$path[!v$ok], collapse = ", "), call. = FALSE)
  }
  readr::read_csv(file.path(dir, "games.csv"), show_col_types = FALSE, na = "",
                  col_types = readr::cols(.default = readr::col_guess(),
                                          appid = readr::col_integer(), release_date = readr::col_date(),
                                          release_date_raw = readr::col_character(), name = readr::col_character(),
                                          genres = readr::col_character(), developer_main = readr::col_character(),
                                          publisher_main = readr::col_character()))
}
