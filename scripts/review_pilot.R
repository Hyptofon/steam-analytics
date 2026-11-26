# Технічний огляд пілоту (G3). Запуск: Rscript scripts/review_pilot.R [--collection=main]
# Пише outputs/tables/pilot_technical_review.csv. Зв'язок ціна–популярність НЕ оцінюється.
source(file.path("R", "load_all.R"))
opts <- parse_cli()
root <- project_root(); cfg <- load_config()
paths <- collection_paths(root, cli_get(opts, "collection", "main"))
order <- utils::read.csv(paths$order)
res <- pilot_review(paths, cfg, order)
ensure_dir(file.path(root, "outputs", "tables"))
utils::write.csv(res, file.path(root, "outputs", "tables", "pilot_technical_review.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(res[, c("section", "metric", "value")], row.names = FALSE)
cat("\nФайл: outputs/tables/pilot_technical_review.csv. Надішліть його виконавцю разом із collection_meta.json.\n")
