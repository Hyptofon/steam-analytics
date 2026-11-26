# Перевірка контрольних сум snapshot. Запуск: Rscript scripts/verify_snapshot.R data/snapshots/<id>
source(file.path("R", "load_all.R"))
dir <- parse_cli()[[1]]
res <- verify_snapshot(dir)
print(res[, c("path", "ok")], row.names = FALSE)
cat(if (all(res$ok)) "\nУсі файли збігаються з manifest.\n" else "\nУВАГА: є змінені або відсутні файли!\n")
quit(status = if (all(res$ok)) 0L else 1L)
