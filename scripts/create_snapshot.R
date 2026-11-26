# Крок 4: sealed snapshot аналітичного шару (games.csv + manifest із контрольними сумами).
# Запуск: Rscript scripts/create_snapshot.R [--collection=main] [--allow-incomplete]
source(file.path("R", "load_all.R"))
opts <- parse_cli()
root <- project_root(); cfg <- load_config()
log_init(file = file.path(root, "logs", paste0("snapshot_", format(Sys.Date(), "%Y%m%d"), ".log")))
res <- create_snapshot(root, cli_get(opts, "collection", "main"), cfg, allow_incomplete = isTRUE(opts[["allow-incomplete"]]))
cat("Snapshot:", res$dir, "\n")
print(res$funnel, row.names = FALSE)
cat("\nПорушення перевірок якості: помилок", res$manifest$validation$errors, ", попереджень", res$manifest$validation$warnings, "\n")
