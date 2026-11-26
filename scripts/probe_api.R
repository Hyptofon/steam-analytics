# Перевірка доступності Steam API (M1, шлюз G1).
# Запуск із кореня проєкту (PowerShell або термінал):
#     Rscript scripts/probe_api.R              # повна перевірка, ≈ 10–15 хвилин
#     Rscript scripts/probe_api.R --quick      # скорочена (≈ 2–3 хвилини), лише для контролю
# Результат: outputs/probe/probe_summary.json, probe_fields.csv, probe_structure.json
# (без ключа і без персональних даних). Ці три файли передаються виконавцю.

args <- commandArgs(trailingOnly = TRUE)
quick <- "--quick" %in% args
out_dir_arg <- sub("^--out-dir=", "", args[grepl("^--out-dir=", args)])

source(file.path("R", "load_all.R"))
root <- project_root()
cfg <- load_config(file.path(root, "config", "collection.yml"))
log_init(file = file.path(root, "logs", paste0("probe_", format(Sys.Date(), "%Y%m%d"), ".log")),
         secrets = Sys.getenv("STEAM_API_KEY", ""))

if (!all(is_official_steam_host(cfg))) {
  stop("Хости в конфігурації не є офіційними хостами Steam (змінні STEAM_ANALYTICS_*_HOST задано?). ",
       "Для реального probe приберіть їх.", call. = FALSE)
}
if (!nzchar(Sys.getenv("STEAM_API_KEY", ""))) {
  log_warn("STEAM_API_KEY не задано: каталог (IStoreService) буде пропущено, випадкової вибірки не буде. ",
           "Див. README, розділ «Ключ Steam API».")
}

out_dir <- if (length(out_dir_arg) == 1L && nzchar(out_dir_arg)) out_dir_arg else file.path(root, "outputs", "probe")
ctx <- new_http_context(cfg)
res <- run_probe(ctx, cfg, out_dir, quick = quick)

v <- res$verdicts
cat("\n=== Підсумок probe ===\n")
for (nm in names(v)) cat(sprintf("%-16s %s\n", nm, v[[nm]]$verdict))
cat(sprintf("Запитів виконано: %d\nФайли: %s\n", res$requests_made, out_dir))
cat("Надішліть виконавцю probe_summary.json, probe_fields.csv, probe_structure.json.\n")
