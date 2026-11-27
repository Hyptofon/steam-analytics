# Крок 4: sealed snapshot аналітичного шару (games.csv + manifest із контрольними сумами).
# Запуск: Rscript scripts/create_snapshot.R [--collection=main] [--allow-incomplete] [--no-players]
source(file.path("R", "load_all.R"))
opts <- parse_cli()
root <- project_root(); cfg <- load_config()
log_init(file = file.path(root, "logs", paste0("snapshot_", format(Sys.Date(), "%Y%m%d"), ".log")))
req_ply <- if (isTRUE(opts[["no-players"]])) FALSE else NULL
res <- create_snapshot(root, cli_get(opts, "collection", "main"), cfg,
                       allow_incomplete = isTRUE(opts[["allow-incomplete"]]),
                       require_players = req_ply)
cat("Snapshot:", res$dir, "\n")
cat("Тип:", res$manifest$snapshot_kind, "| Готовий для дослідження:", res$manifest$is_research_ready, "\n")
print(res$funnel, row.names = FALSE)
cat("\nПорушення перевірок якості: помилок", res$manifest$validation$errors, ", попереджень", res$manifest$validation$warnings, "\n")
