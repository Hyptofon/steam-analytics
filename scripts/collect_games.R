# Крок 2–3 збору: appdetails + відгуки + гравці у порядку вибірки. Відновлюється після будь-якої зупинки.
# Запуск:
#   Rscript scripts/collect_games.R --stage=pilot [--collection=main] [--max-minutes=120]
#   Rscript scripts/collect_games.R --stage=main  [--collection=main] [--max-minutes=240]
# Пілот (1 000 AppID) — ТЕХНІЧНИЙ огляд: зв'язок ціна–популярність на ньому не оцінюється.
source(file.path("R", "load_all.R"))
opts <- parse_cli()
root <- project_root(); cfg <- load_config()
stage <- cli_get(opts, "stage", "pilot"); collection <- cli_get(opts, "collection", "main")
max_minutes <- as.numeric(cli_get(opts, "max-minutes", Inf))
if (!stage %in% c("pilot", "main")) stop("--stage має бути pilot або main", call. = FALSE)
paths <- collection_paths(root, collection)
log_init(file = file.path(root, "logs", paste0("collect_", collection, "_", format(Sys.Date(), "%Y%m%d"), ".log")),
         secrets = Sys.getenv("STEAM_API_KEY", ""))
if (!file.exists(paths$order)) stop("Немає каталогу й порядку вибірки. Спершу: Rscript scripts/collect_catalog.R", call. = FALSE)
if (!all(is_official_steam_host(cfg))) stop("Хости не є офіційними хостами Steam (тестове перевизначення). Приберіть STEAM_ANALYTICS_*_HOST.", call. = FALSE)

order <- utils::read.csv(paths$order)
meta <- read_meta(paths$meta)
cat_now <- utils::read.csv(paths$catalog)
compat <- check_order_compat(meta, cat_now, cfg$seed)
if (!all(unlist(compat))) stop("Seed або каталог змінились відносно першого запуску: продовження небезпечне.", call. = FALSE)

run_id <- paste0(format(Sys.time(), "%Y%m%dT%H%M%S", tz = "UTC"), "_", stage)
ctx <- new_http_context(cfg)
res <- collect_games(ctx, cfg, paths, order, stage = stage, run_id = run_id, max_minutes = max_minutes)
run_info <- res[c("run_id", "stage", "finished_utc", "stop_reason", "ranks_visited",
                  "valid_games_in_prefix", "requests_made", "new_records", "elapsed_minutes")]
run_info$http <- lapply(res$http, function(h) h[c("attempts", "counts", "latency_median_s", "latency_p95_s", "slowdown_factor", "halt_reason")])
meta$runs[[length(meta$runs) + 1L]] <- run_info
write_meta(paths$meta, meta)
cat(sprintf("\nПричина зупинки: %s\nРанг: %d, валідних ігор: %d, запитів: %d, хвилин: %.1f\n",
            res$stop_reason, res$ranks_visited, res$valid_games_in_prefix, res$requests_made, res$elapsed_minutes))
if (res$stop_reason %in% c("time_limit", "interrupted", "circuit_open", "budget_exhausted")) {
  cat("Збір не завершено. Просто запустіть ту саму команду ще раз — він продовжить із місця зупинки.\n")
}
