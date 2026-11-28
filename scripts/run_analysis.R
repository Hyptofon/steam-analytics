# Повний статистичний конвеєр на перевіреному snapshot (Етап H, без мережевих запитів).
# Гарантує:
#   * обов'язкову перевірку дослідницького контексту (load_research_context);
#   * ізоляцію результатів у outputs/research/<snapshot_id>/<analysis_run_id>/;
#   * атомарне запечатування через staging-директорію та SHA-256 analysis_manifest.json;
#   * окремий --test-mode, що не публікує результати у outputs/published_research.json.
#
# Запуск:
#   Rscript scripts/run_analysis.R [--snapshot=data/snapshots/<id>] [--test-mode] [--out-dir=<path>]

source(file.path("R", "load_all.R"))
opts <- parse_cli()
root <- project_root()
test_mode <- isTRUE(opts[["test-mode"]])
snap_dir <- cli_get(opts, "snapshot", NULL)
out_override <- cli_get(opts, "out-dir", NULL)
run_info_file <- cli_get(opts, "run-info-file", NULL)

started_utc <- utc_iso()
ctx <- load_research_context(
  root = root,
  snapshot_dir = snap_dir,
  mode = if (test_mode) "test" else "research",
  require_protocol = !test_mode,
  verify = TRUE,
  test_output_dir = out_override
)

games <- ctx$games
mf <- ctx$manifest
cfg <- ctx$cfg

run_id <- paste0(format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"), "_",
                 substr(sha256_text(paste(Sys.getpid(), ctx$snapshot_id, stats::runif(1))), 1, 6))
base_out <- if (!is.null(out_override) && nzchar(out_override)) {
  normalizePath(out_override, winslash = "/", mustWork = FALSE)
} else {
  ctx$output_root
}
final_dir <- file.path(base_out, ctx$snapshot_id, run_id)
staging_dir <- file.path(base_out, ctx$snapshot_id, paste0(".staging_", run_id, "_", Sys.getpid()))
if (dir.exists(staging_dir)) unlink(staging_dir, recursive = TRUE, force = TRUE)
on.exit(if (dir.exists(staging_dir)) unlink(staging_dir, recursive = TRUE, force = TRUE), add = TRUE)

out_tbl <- file.path(staging_dir, "tables")
out_meta <- file.path(staging_dir, "metadata")
ensure_dir(out_tbl); ensure_dir(out_meta)

stage_statuses <- list(
  snapshot_verified = "PASSED",
  stats = "PENDING",
  notebooks = "PENDING",
  report = "PENDING"
)

# 1. Реплікація Table 4 (Варіант A з безкоштовними; Варіант B лише платні)
rep_a <- compute_replication_table4(games, "A_all")
rep_b <- compute_replication_table4(games, "B_paid")
rep_sum_a <- summarize_replication_verdict(rep_a)
rep_sum_b <- summarize_replication_verdict(rep_b)
readr::write_csv(rbind(rep_a, rep_b), file.path(out_tbl, "replication_table4.csv"), na = "")
stage_statuses$replication <- if (nrow(rep_a) == 6L && all(!is.na(rep_a$n))) "PASSED" else "PARTIAL_FAILED"

# 2. Регресійні моделі M1–M3, M3F, H3, таблиця втрат, контрасти і діагностика
core <- fit_core_models(games)
diag <- run_m3_diagnostics(core$models$M3, core$df)
readr::write_csv(core$table, file.path(out_tbl, "regression_models.csv"), na = "")
readr::write_csv(core$loss_table, file.path(out_tbl, "regression_sample_loss.csv"), na = "")
readr::write_csv(core$price_contrasts, file.path(out_tbl, "price_contrasts.csv"), na = "")
readr::write_csv(core$h3_contrast, file.path(out_tbl, "heterogeneity_h3.csv"), na = "")
readr::write_csv(diag$summary, file.path(out_tbl, "diagnostics_summary.csv"), na = "")
readr::write_csv(diag$gvif, file.path(out_tbl, "diagnostics_gvif.csv"), na = "")
readr::write_csv(diag$residuals, file.path(out_tbl, "diagnostics_residuals.csv"), na = "")
core_main_ok <- all(core$table$model_status[core$table$model %in% c("M1", "M2", "M3")] == "SUCCESS")
stage_statuses$regression <- if (core_main_ok && !any(core$table$model_status == "FAILED")) "PASSED" else if (core_main_ok) "PARTIAL_FAILED" else "FAILED"
stage_statuses$diagnostics <- if (identical(diag$status, "SUCCESS")) "PASSED" else if (identical(diag$status, "FAILED")) "FAILED" else "PARTIAL_FAILED"

# 3. Перевірки стійкості R1–R10 і плацебо-діагностика (1 000 ітерацій)
rob <- run_robustness_suite(games, core)
placebo <- run_placebo_permutation(core$df, seed = cfg$seed, n_iter = 1000L)
readr::write_csv(rob, file.path(out_tbl, "robustness_checks.csv"), na = "")
readr::write_csv(data.frame(iter = seq_along(placebo$perm_betas), beta = placebo$perm_betas),
                 file.path(out_tbl, "placebo_permutations.csv"), na = "")
mand_ok <- all(rob$exec_status[rob$h2_mandatory %in% TRUE] == "SUCCESS")
stage_statuses$robustness <- if (mand_ok) "PASSED" else "PARTIAL_FAILED"
stage_statuses$placebo <- if (identical(placebo$status, "SUCCESS")) "PASSED" else "FAILED"
stage_statuses$stats <- if (identical(stage_statuses$regression, "FAILED") || identical(stage_statuses$diagnostics, "FAILED")) "FAILED" else "PASSED"

# 4. Вердикти гіпотез та таблиця «Оригінал vs ми»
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
  equivalence_proven = rep_a$equivalence_proven,
  stringsAsFactors = FALSE
)
readr::write_csv(orig_vs_us, file.path(out_tbl, "original_vs_us.csv"), na = "")

# 5. Копіювання funnel / missingness у staging без read-only прав 0444
for (fn in c("sample_funnel.csv", "missingness.csv")) {
  src <- file.path(ctx$snapshot_dir, fn)
  dst <- file.path(out_tbl, fn)
  if (file.exists(src)) {
    readr::write_csv(readr::read_csv(src, show_col_types = FALSE), dst, na = "")
  }
}

# 6. Єдине джерело ключових результатів
m3_p <- core$table[core$table$model == "M3" & core$table$term == "P", , drop = FALSE]
m1_p <- core$table[core$table$model == "M1" & core$table$term == "P", , drop = FALSE]
m2_p <- core$table[core$table$model == "M2" & core$table$term == "P", , drop = FALSE]
key_results <- list(
  generated_utc = utc_iso(),
  analysis_run_id = run_id,
  is_test_mode = test_mode,
  snapshot_id = ctx$snapshot_id,
  snapshot_kind = mf$snapshot_kind,
  reference_date = mf$collection_period$reference_date,
  protocol_version = ctx$protocol$version %||% NA_character_,
  protocol_sha256 = ctx$protocol$sha256 %||% NA_character_,
  n_snapshot_rows = nrow(games),
  n_analysis_base = sum(games$in_analysis_base %in% TRUE),
  n_paid_regression = nrow(core$df),
  n_all_m3f = nrow(core$df_all),
  replication_A = rep_sum_a,
  replication_B = rep_sum_b,
  m1_price = as.list(m1_p[1, ]),
  m2_price = as.list(m2_p[1, ]),
  m3_price = as.list(m3_p[1, ]),
  h3_status = core$h3_status,
  h3_reason = core$h3_reason,
  h3_contrast = core$h3_contrast,
  price_contrasts = core$price_contrasts,
  placebo = placebo[setdiff(names(placebo), "perm_betas")],
  verdicts = verdicts
)
writeLines(to_json(key_results, pretty = TRUE), file.path(out_meta, "key_results.json"), useBytes = TRUE)

required_rel <- c(
  "tables/replication_table4.csv",
  "tables/regression_models.csv",
  "tables/regression_sample_loss.csv",
  "tables/price_contrasts.csv",
  "tables/heterogeneity_h3.csv",
  "tables/diagnostics_summary.csv",
  "tables/diagnostics_gvif.csv",
  "tables/diagnostics_residuals.csv",
  "tables/robustness_checks.csv",
  "tables/placebo_permutations.csv",
  "tables/hypotheses_verdicts.csv",
  "tables/original_vs_us.csv",
  "metadata/key_results.json"
)
pkgs <- c("stats", "sandwich", "lmtest", "car", "MASS", "dplyr", "readr")
pkg_vers <- stats::setNames(lapply(pkgs, function(p) as.character(utils::packageVersion(p))), pkgs)
manifest_meta <- list(
  analysis_run_id = run_id,
  mode = if (test_mode) "test" else "research",
  is_test_mode = test_mode,
  lifecycle_state = "STATS_COMPLETED",
  snapshot_id = ctx$snapshot_id,
  snapshot_dir = ctx$snapshot_dir,
  snapshot_rel_dir = ctx$snapshot_rel_dir,
  snapshot_manifest_sha256 = ctx$snapshot_manifest_sha256,
  schema_version = cfg$schema_version,
  protocol_version = ctx$protocol$version %||% NA_character_,
  protocol_sha256 = ctx$protocol$sha256 %||% NA_character_,
  code_commit = git_commit_or_unknown(root),
  git_dirty = git_is_dirty(root),
  r_version = R.version.string,
  packages = pkg_vers,
  seed = cfg$seed,
  started_utc = started_utc,
  finished_utc = utc_iso(),
  stage_status = stage_statuses,
  scientific_verdicts = list(
    replication_A = rep_sum_a$overall_verdict,
    replication_B = rep_sum_b$overall_verdict,
    h2 = verdicts$verdict[verdicts$hypothesis == "H2"][1],
    h3 = verdicts$verdict[verdicts$hypothesis == "H3"][1]
  )
)

published_dir <- publish_analysis_staging(
  staging_dir = staging_dir,
  final_dir = final_dir,
  metadata = manifest_meta,
  required_rel_paths = required_rel,
  root = root,
  publish_pointer = FALSE,
  test_mode = test_mode
)
if (!is.null(run_info_file) && nzchar(run_info_file)) {
  atomic_write_text(to_json(list(
    analysis_dir = published_dir,
    analysis_run_id = run_id,
    snapshot_id = ctx$snapshot_id,
    mode = manifest_meta$mode,
    lifecycle_state = manifest_meta$lifecycle_state
  ), pretty = TRUE), run_info_file, keep_backup = FALSE)
}
cat(sprintf("Статистичний аналіз завершено [%s, lifecycle=STATS_COMPLETED]. Candidate run: %s\n",
            if (test_mode) "TEST MODE" else "RESEARCH MODE", published_dir))
