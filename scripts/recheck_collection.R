# Пост-збірна перевірка суворої валідності вже зібраних записів (без зміни сирих журналів).
# Використовується ПІСЛЯ зупинки активного збору (§7.2):
#   * виявляє записи з coming_soon = NA (unknown_release_status), некоректні boolean типи та retry_exhausted;
#   * перевіряє, чи досягнуто ціль target_valid_games за суворими правилами;
#   * якщо не досягнуто — повідомляє точний діапазон рангів sample_order.csv для детермінованого дозбору.
#
# Запуск: Rscript scripts/recheck_collection.R [--collection=main] [--no-players]

source(file.path("R", "load_all.R"))
opts <- parse_cli()
root <- project_root()
cfg <- load_config(file.path(root, "config", "collection.yml"))
collection <- cli_get(opts, "collection", "main")
req_ply <- !isTRUE(opts[["no-players"]])
paths <- collection_paths(root, collection)

stopifnot(file.exists(paths$order), file.exists(paths$meta), file.exists(paths$details))
for (p in c(paths$details, paths$reviews, paths$players)) {
  v <- ledger_verify(p)
  if (!v$ok) {
    stop(sprintf("Пошкоджено ledger %s: нерозібраних=%d, sha256_mismatch=%d",
                 basename(p), v$n_unparseable, v$n_hash_mismatch), call. = FALSE)
  }
}

order <- utils::read.csv(paths$order)
sel <- select_prefix(paths, order, cfg, require_reviews = TRUE,
                     require_players = req_ply && file.exists(paths$players),
                     stop_on_missing_sources = TRUE)
cat("=== Результат повторної перевірки колекції:", collection, "===\n")
cat("Рангів у суцільному префіксі:", sel$prefix_n, "\n")
cat("Валідних деталей (coming_soon === FALSE):", sel$n_valid_details, "\n")
cat("У базі аналізу (деталі + ok відгуки):", sel$n_valid, "/", cfg$sampling$target_valid_games, "\n")

if (sel$prefix_n > 0L) {
  ids <- order$appid[seq_len(sel$prefix_n)]
  g <- build_games_table(paths, ids, cfg, Sys.Date())
  n_unk_cs <- sum(g$exclusion_reason %in% "unknown_release_status")
  n_bad_bool <- sum(!(g$boolean_types_valid %in% TRUE), na.rm = TRUE)
  n_steam_mismatch <- sum(!is.na(g$steam_appid) & g$steam_appid != g$appid)
  cat("Виключено як unknown_release_status (coming_soon=NA):", n_unk_cs, "\n")
  cat("Записів із некоректним boolean-типом:", n_bad_bool, "\n")
  cat("Записів зі steam_appid != appid:", n_steam_mismatch, "\n")
}

cat("\nПідсумок статусів details:\n"); print(summarize_ledger_outcomes(paths$details), row.names = FALSE)
cat("\nПідсумок статусів reviews:\n"); print(summarize_ledger_outcomes(paths$reviews), row.names = FALSE)

if (!sel$reached) {
  cat(sprintf("\nПЛАН ПРОДОВЖЕННЯ: бракує %d валідних ігор у базі аналізу.\n",
              cfg$sampling$target_valid_games - sel$n_valid))
  cat(sprintf("Продовжуйте з рангу %d у sample_order.csv командою:\n  .\\scripts\\run.ps1 --stage=collect\n",
              sel$prefix_n + 1L))
  quit(status = 2L)
} else {
  cat("\nЦіль досягнута за суворими правилами. Можна створювати фінальний snapshot.\n")
}
