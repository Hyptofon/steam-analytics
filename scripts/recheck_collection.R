# Пост-збірна перевірка суворої валідності вже зібраних записів (без зміни сирих журналів, read-only).
# Використовується ПІСЛЯ зупинки активного збору (Етап E):
#   * використовує ту саму reference_date і правила очищення/валідації, що й create_snapshot();
#   * чесно розрізняє неперевірювані legacy-записи (11c261b без сирого JSON) і підтверджені порушення;
#   * перевіряє обов'язкові validation checks та відповідність цілі target_valid_games;
#   * при нестачі ігор готує детермінований план продовження без зміни seed або порядку відбору.
#
# Запуск: Rscript scripts/recheck_collection.R [--collection=main] [--require-players]

source(file.path("R", "load_all.R"))
opts <- parse_cli()
root <- project_root()
cfg <- load_config(file.path(root, "config", "collection.yml"))
collection <- cli_get(opts, "collection", "main")
req_ply <- isTRUE(opts[["require-players"]])
paths <- collection_paths(root, collection)

stopifnot(file.exists(paths$order), file.exists(paths$meta), file.exists(paths$catalog), file.exists(paths$details))
meta <- read_meta(paths$meta)
cat_now <- utils::read.csv(paths$catalog)
compat <- check_collection_compat(meta, cat_now, cfg)
if (!compat$ok) {
  stop("Несумісна конфігурація або каталог: ", paste(compat$mismatches, collapse = ", "), call. = FALSE)
}
if (!is.null(meta$order_sha256) && !identical(meta$order_sha256, sha256_file(paths$order))) {
  stop("Файл sample_order.csv змінено відносно collection_meta.json.", call. = FALSE)
}

for (p in c(paths$details, paths$reviews, paths$players)) {
  v <- ledger_verify(p)
  if (!v$ok) {
    stop(sprintf("Пошкоджено ledger %s: нерозібраних=%d, sha256_mismatch=%d",
                 basename(p), v$n_unparseable, v$n_hash_mismatch), call. = FALSE)
  }
}

order <- utils::read.csv(paths$order)
sel <- select_prefix(paths, order, cfg, require_reviews = TRUE,
                     require_players = req_ply,
                     stop_on_missing_sources = TRUE)
cat("=== Результат повторної перевірки колекції:", collection, "===\n")
cat("Рангів у суцільному префіксі:", sel$prefix_n, "\n")
cat("Валідних деталей (coming_soon === FALSE):", sel$n_valid_details, "\n")
cat("У базі аналізу (деталі + ok відгуки):", sel$n_valid, "/", cfg$sampling$target_valid_games, "\n")

err_n <- 0L
if (sel$prefix_n > 0L) {
  ids <- order$appid[seq_len(sel$prefix_n)]
  keys <- as.character(ids)
  det <- ledger_latest(paths$details); rev <- ledger_latest(paths$reviews); ply <- ledger_latest(paths$players)
  per_det <- source_period_summary(det[keys])
  per_rev <- source_period_summary(rev[keys])
  per_ply <- source_period_summary(ply[keys])
  all_stamps <- c(per_det$first_utc, per_det$last_utc, per_rev$first_utc, per_rev$last_utc, per_ply$first_utc, per_ply$last_utc)
  all_stamps <- all_stamps[!is.na(all_stamps)]
  all_dt <- as.POSIXct(all_stamps, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  reference_date <- as.Date(max(all_dt, na.rm = TRUE))

  g <- build_games_table(paths, ids, cfg, reference_date)
  checks <- validate_games(g, cfg, reference_date)
  err_n <- sum(checks$severity == "error" & !checks$passed)
  wrn_n <- sum(checks$severity == "warning" & !checks$passed)

  det_ok <- g[g$details_status %in% "ok", , drop = FALSE]
  n_unk_cs <- sum(g$exclusion_reason %in% "unknown_release_status")
  n_bad_bool <- sum(det_ok$boolean_types_valid %in% FALSE)
  n_leg_bool <- sum(is.na(det_ok$boolean_types_valid))
  n_steam_mismatch <- sum(!is.na(g$steam_appid) & g$steam_appid != g$appid)

  cat("Reference date (як у create_snapshot):", as.character(reference_date), "\n")
  cat("Виключено як unknown_release_status (coming_soon=NA):", n_unk_cs, "\n")
  cat("Підтверджених некоректних boolean-типів:", n_bad_bool,
      "| legacy-записів без сирого типу (is.na):", n_leg_bool, "\n")
  cat("Записів зі steam_appid != appid:", n_steam_mismatch, "\n")
  cat(sprintf("Обов'язкові перевірки якості validate_games(): помилок = %d, попереджень = %d\n", err_n, wrn_n))
  if (err_n > 0L) print(checks[checks$severity == "error" & !checks$passed, ], row.names = FALSE)
}

cat("\nПідсумок статусів details:\n"); print(summarize_ledger_outcomes(paths$details), row.names = FALSE)
cat("\nПідсумок статусів reviews:\n"); print(summarize_ledger_outcomes(paths$reviews), row.names = FALSE)

if (err_n > 0L) {
  cat("\nБЛОКЕР ЯКОСТІ: виявлено критичні порушення validate_games(). Не створюйте research snapshot до розбору.\n")
  quit(status = 3L)
}
if (!sel$reached) {
  cat(sprintf("\nПЛАН ПРОДОВЖЕННЯ: бракує %d валідних ігор у базі аналізу.\n",
              cfg$sampling$target_valid_games - sel$n_valid))
  cat(sprintf("Продовжуйте з рангу %d у sample_order.csv тим самим seed без зміни критеріїв:\n  .\\scripts\\run.ps1 --stage=collect\n",
              sel$prefix_n + 1L))
  quit(status = 2L)
} else {
  cat("\nЦіль досягнута за суворими правилами й усі перевірки validate_games() пройшли. Можна створювати фінальний snapshot.\n")
}
