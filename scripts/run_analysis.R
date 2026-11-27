# Повний статистичний конвеєр на запечатаному snapshot (Етап H, без мережевих запитів).
# Викликається безпосередньо або через `scripts/steam_analytics.R --stage=analyze`.
# Генерує всі таблиці в `outputs/tables/` та єдиний реєстр `outputs/metadata/key_results.json`.

source(file.path("R", "load_all.R"))
opts <- parse_cli()
root <- project_root()
cfg <- load_config()

snap_dir <- cli_get(opts, "snapshot", NULL)
if (is.null(snap_dir)) {
  snap_root <- file.path(root, "data", "snapshots")
  dirs <- sort(list.dirs(snap_root, recursive = FALSE, full.names = TRUE), decreasing = TRUE)
  dirs <- dirs[!grepl("^\\.staging_", basename(dirs))]
  for (d in dirs) {
    mf_p <- file.path(d, "manifest.json")
    if (file.exists(mf_p)) {
      mf <- jsonlite::fromJSON(mf_p, simplifyVector = FALSE)
      if (isTRUE(mf$is_research_ready)) { snap_dir <- d; break }
    }
  }
}
if (is.null(snap_dir) || !dir.exists(snap_dir)) {
  stop("Не знайдено запечатаного дослідницького snapshot. Вкажіть --snapshot=<шлях>.", call. = FALSE)
}

games <- read_snapshot_games(snap_dir, verify = TRUE)
mf <- jsonlite::fromJSON(file.path(snap_dir, "manifest.json"), simplifyVector = FALSE)

out_tbl <- file.path(root, "outputs", "tables")
out_meta <- file.path(root, "outputs", "metadata")
ensure_dir(out_tbl); ensure_dir(out_meta)

# 1. Реплікація Table 4 (варіант A: з безкоштовними; варіант B: лише платні)
rep_a <- compute_replication_table4(games, "A_all")
rep_b <- compute_replication_table4(games, "B_paid")
rep_sum_a <- summarize_replication_verdict(rep_a)
rep_sum_b <- summarize_replication_verdict(rep_b)

readr::write_csv(rbind(rep_a, rep_b), file.path(out_tbl, "replication_table4.csv"), na = "")

# 2. Регресійні моделі M1–M3, M3F, H3 і діагностика
core <- fit_core_models(games)
diag <- run_m3_diagnostics(core$models$M3, core$df)
readr::write_csv(core$table, file.path(out_tbl, "regression_models.csv"), na = "")
readr::write_csv(core$h3_contrast, file.path(out_tbl, "heterogeneity_h3.csv"), na = "")
readr::write_csv(diag$summary, file.path(out_tbl, "diagnostics_summary.csv"), na = "")
readr::write_csv(diag$gvif, file.path(out_tbl, "diagnostics_gvif.csv"), na = "")

# 3. Перевірки стійкості (R1–R10) і плацебо (1 000 перестановок)
rob <- run_robustness_suite(games, core)
placebo <- run_placebo_permutation(core$df, seed = cfg$seed, n_iter = 1000L)
readr::write_csv(rob, file.path(out_tbl, "robustness_checks.csv"), na = "")
readr::write_csv(data.frame(iter = seq_along(placebo$perm_betas), beta = placebo$perm_betas),
                 file.path(out_tbl, "placebo_permutations.csv"), na = "")

# 4. Вердикти гіпотез та таблиця "Оригінал vs ми"
verdicts <- build_hypothesis_verdicts(rep_a, rep_sum_a, core, rob, placebo)
readr::write_csv(verdicts, file.path(out_tbl, "hypotheses_verdicts.csv"), na = "")

orig_vs_us <- data.frame(
  group = paste(rep_a$indie_label, rep_a$mode_group, sep = " / "),
  original_r = rep_a$orig_r,
  our_n = rep_a$n,
  our_spearman = round(rep_a$v1_spearman, 4),
  our_ci_95 = sprintf("[%.3f; %.3f]", rep_a$v1_ci_low, rep_a$v1_ci_high),
  our_pearson = round(rep_a$v2_pearson, 4),
  magnitude_match = rep_a$magnitude_verdict,
  group_verdict = rep_a$group_verdict,
  stringsAsFactors = FALSE
)
readr::write_csv(orig_vs_us, file.path(out_tbl, "original_vs_us.csv"), na = "")

# 5. Збереження sample_funnel / missingness у outputs/tables (без успадкування 0444 read-only на Windows)
for (fn in c("sample_funnel.csv", "missingness.csv")) {
  dst <- file.path(out_tbl, fn)
  if (file.exists(dst)) Sys.chmod(dst, "0644")
  readr::write_csv(readr::read_csv(file.path(snap_dir, fn), show_col_types = FALSE), dst, na = "")
}

# 6. Єдине джерело ключових результатів (R-701)
m3_p <- core$table[core$table$model == "M3" & core$table$term == "P", ]
m1_p <- core$table[core$table$model == "M1" & core$table$term == "P", ]
m2_p <- core$table[core$table$model == "M2" & core$table$term == "P", ]
key_results <- list(
  generated_utc = utc_iso(),
  snapshot_id = mf$snapshot_id,
  reference_date = mf$collection_period$reference_date,
  n_snapshot_rows = nrow(games),
  n_analysis_base = sum(games$in_analysis_base %in% TRUE),
  n_paid_regression = nrow(core$df),
  n_all_m3f = nrow(core$df_all),
  replication_A = rep_sum_a,
  replication_B = rep_sum_b,
  m1_price = as.list(m1_p[1, ]),
  m2_price = as.list(m2_p[1, ]),
  m3_price = as.list(m3_p[1, ]),
  h3_contrast = core$h3_contrast,
  placebo = placebo[setdiff(names(placebo), "perm_betas")],
  verdicts = verdicts
)
writeLines(to_json(key_results, pretty = TRUE), file.path(out_meta, "key_results.json"), useBytes = TRUE)
cat("Аналіз завершено. Результати записано в outputs/tables/ та outputs/metadata/key_results.json\n")
