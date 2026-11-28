# Канонічний ізольований end-to-end тест усього конвеєра STEAM ANALYTICS (Етапи J/L).
# Пише виключно у --out-dir (або тимчасову директорію tempdir()), НЕ модифікує data/raw/main/ і вихідні notebooks/.
#
# Запуск:
#   Rscript scripts/run_e2e_qa.R [--out-dir=<шлях>] [--skip-quarto]

source(file.path("R", "load_all.R"), encoding = "UTF-8")
source(file.path("tests", "testthat", "helper-mock-steam.R"), encoding = "UTF-8")

opts <- parse_cli()
root <- project_root()
e2e_root <- cli_get(opts, "out-dir", file.path(tempdir(), paste0("steam_e2e_", Sys.getpid())))
skip_quarto <- isTRUE(opts[["skip-quarto"]])

if (dir.exists(e2e_root)) unlink(e2e_root, recursive = TRUE, force = TRUE)
ensure_dir(e2e_root)
on.exit({
  if (!nzchar(cli_get(opts, "out-dir", ""))) unlink(e2e_root, recursive = TRUE, force = TRUE)
}, add = TRUE)

proj_tmp <- file.path(e2e_root, "mock_proj")
ensure_dir(file.path(proj_tmp, "config"))
file.copy(file.path(root, "config", "collection.yml"), file.path(proj_tmp, "config", "collection.yml"), overwrite = TRUE)

proc <- webfakes::local_app_process(mock_steam_app(), start = TRUE)
on.exit(proc$stop(), add = TRUE)

cfg <- test_config(proc$url())
cfg$sampling$target_valid_games <- 500L
cfg$sampling$pilot_size <- 140L
cfg$sampling$max_ranks <- 500L
for (s in names(cfg$rate_limits)) cfg$rate_limits[[s]]$min_interval_seconds <- 0.01

paths <- collection_paths(proj_tmp, "qa")
ensure_dir(paths$dir)
ids <- c(101:260, 900012L, 900014L)
cat_apps <- data.frame(appid = as.integer(ids), name = paste("G", ids), last_modified = 1, price_change_number = 1)
utils::write.csv(cat_apps, paths$catalog, row.names = FALSE)
order <- make_sample_order(cat_apps, cfg$seed)
utils::write.csv(order, paths$order, row.names = FALSE)
write_meta(paths$meta, list(
  collection_id = "qa", created_utc = "2026-06-01T00:00:00Z",
  schema_version = cfg$schema_version, seed = cfg$seed,
  catalog_size = nrow(cat_apps), catalog_sha256 = catalog_fingerprint(cat_apps),
  order_sha256 = sha256_file(paths$order),
  semantic_config = semantic_config(cfg), semantic_config_sha256 = semantic_config_sha256(cfg),
  runs = list()
))

cat("1. Mock-збір (140 AppID)...\n")
res <- collect_games(virtual_context(cfg), cfg, paths, order, "pilot", "qa_r1")
stopifnot(res$valid_games_in_prefix > 0L)

cat("2. Створення ізольованого тестового snapshot...\n")
snap <- create_snapshot(proj_tmp, "qa", cfg, allow_incomplete = TRUE, snapshot_id = "test_snap_qa")
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")

cat("3. Негативна перевірка блокування Research Mode...\n")
st_block <- suppressWarnings(system2(rscript, c("scripts/steam_analytics.R", "--stage=analyze",
                                                paste0("--snapshot=", shQuote(snap$dir)))))
stopifnot(!identical(st_block, 0L))

cat("4. Повний прогін --stage=analyze --test-mode (статистика + канонічні Notebook 00-05)...\n")
out_e2e <- file.path(e2e_root, "out")
ensure_dir(out_e2e)
nb_hashes_before <- vapply(sort(list.files("notebooks", "\\.ipynb$", full.names = TRUE)), sha256_file, character(1))
st_an <- system2(rscript, c("scripts/steam_analytics.R", "--stage=analyze", "--test-mode",
                            paste0("--snapshot=", shQuote(snap$dir)),
                            paste0("--out-dir=", shQuote(out_e2e))))
stopifnot(identical(st_an, 0L))
nb_hashes_after <- vapply(sort(list.files("notebooks", "\\.ipynb$", full.names = TRUE)), sha256_file, character(1))
stopifnot(identical(nb_hashes_before, nb_hashes_after))

runs <- sort(list.dirs(file.path(out_e2e, snap$id), recursive = FALSE, full.names = TRUE), decreasing = TRUE)
runs <- runs[!grepl("^\\.staging_", basename(runs))]
stopifnot(length(runs) == 1L)
adir <- runs[1]
vb <- verify_analysis_bundle(adir, root = root, expected_mode = "test", require_notebooks = TRUE, verify_snapshot_chain = TRUE)
stopifnot(isTRUE(vb$ok), identical(vb$manifest$lifecycle_state, "NOTEBOOKS_COMPLETED"))
stopifnot(!file.exists("outputs/published_research.json"))

if (!skip_quarto) {
  cat("5. Тестовий рендеринг Quarto (--stage=render --test-mode)...\n")
  rep_out <- file.path(e2e_root, "report")
  st_rd <- system2(rscript, c("scripts/steam_analytics.R", "--stage=render", "--test-mode",
                              paste0("--analysis-dir=", shQuote(adir)),
                              paste0("--out-dir=", shQuote(rep_out))))
  stopifnot(identical(st_rd, 0L))
  rep_html <- file.path(rep_out, "Test_Report.html")
  stopifnot(file.exists(rep_html), !file.exists("reports/Report.html"))
  vb_rep <- verify_analysis_bundle(adir, root = root, expected_mode = "test",
                                   require_notebooks = TRUE, require_report = TRUE, verify_snapshot_chain = TRUE)
  stopifnot(isTRUE(vb_rep$ok), identical(vb_rep$manifest$lifecycle_state, "REPORT_COMPLETED"),
            file.exists(file.path(adir, vb_rep$manifest$report_file)))
}

cat("E2E_QA_REPRO_OK\n")
