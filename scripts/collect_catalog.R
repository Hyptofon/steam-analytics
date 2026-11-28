# Крок 1 збору: каталог AppID і порядок вибірки (перестановка з seed). Потрібен STEAM_API_KEY.
# Запуск: Rscript scripts/collect_catalog.R [--collection=main]
# Каталог фіксується ОДИН раз: повторний запуск нічого не перезаписує (інакше змінився б порядок вибірки).
source(file.path("R", "load_all.R"))
opts <- parse_cli()
root <- project_root(); cfg <- load_config()
collection <- cli_get(opts, "collection", "main")
paths <- collection_paths(root, collection)
log_init(file = file.path(root, "logs", paste0("collect_", collection, "_", format(Sys.Date(), "%Y%m%d"), ".log")),
         secrets = Sys.getenv("STEAM_API_KEY", ""))
ensure_dir(paths$dir)
lock_h <- acquire_collection_lock(file.path(paths$dir, "collection.lock"), stage = "catalog", collection_id = collection)
on.exit(release_collection_lock(lock_h), add = TRUE)

if (file.exists(paths$catalog)) {
  cat("Каталог уже зафіксовано:", paths$catalog, "\nНічого не змінюю. Щоб почати інший збір, вкажіть інший --collection=.\n")
  quit(status = 0)
}
ctx <- new_http_context(cfg, state_path = paths$http_state)
cat_res <- fetch_catalog(ctx)
save_http_state(ctx)
if (!cat_res$complete) stop("Каталог неповний (досягнуто ліміт сторінок). Збір не починаємо.", call. = FALSE)
utils::write.csv(cat_res$apps, paths$catalog, row.names = FALSE, fileEncoding = "UTF-8")
order <- make_sample_order(cat_res$apps, cfg$seed)
utils::write.csv(order, paths$order, row.names = FALSE)
write_meta(paths$meta, list(
  collection_id = collection,
  created_utc = utc_iso(),
  schema_version = cfg$schema_version,
  seed = cfg$seed,
  catalog_size = nrow(cat_res$apps),
  catalog_sha256 = catalog_fingerprint(cat_res$apps),
  order_sha256 = sha256_file(paths$order),
  catalog_pages = cat_res$pages,
  semantic_config = semantic_config(cfg),
  semantic_config_sha256 = semantic_config_sha256(cfg),
  config_sha256 = sha256_file(file.path(root, "config", "collection.yml")),
  runs = list()
))
cat(sprintf("Каталог: %d AppID, сторінок %d. Порядок вибірки записано у %s\n", nrow(cat_res$apps), cat_res$pages, paths$order))
