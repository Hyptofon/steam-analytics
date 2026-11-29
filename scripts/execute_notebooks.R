# Канонічний виконавець Jupyter Notebook (00–05) через чисте R-ядро (IRkernel + nbclient).
# Використовує наявні .ipynb у notebooks/ як вихідні матеріали (без генерації з Python-рядків).
# При будь-якій помилці виконання або відсутності Jupyter/IRkernel завершується ненульовим кодом виходу.
#
# Запуск:
#   Rscript scripts/execute_notebooks.R [--snapshot=data/snapshots/<id>] [--analysis-dir=<path>] [--test-mode] [--out-dir=<path>]

source(file.path("R", "load_all.R"))
opts <- parse_cli()
root <- project_root()
test_mode <- isTRUE(opts[["test-mode"]])
read_only_bundle <- isTRUE(opts[["read-only-bundle"]])
snap_dir <- cli_get(opts, "snapshot", NULL)
out_dir <- cli_get(opts, "out-dir", NULL)
analysis_dir <- cli_get(opts, "analysis-dir", NULL)
if (read_only_bundle && (is.null(out_dir) || !nzchar(out_dir))) {
  stop("При використанні --read-only-bundle необхідно задати окремий --out-dir поза запечатаним пакетом.", call. = FALSE)
}

ctx <- load_research_context(
  root = root,
  snapshot_dir = snap_dir,
  mode = if (test_mode) "test" else "research",
  require_protocol = !test_mode,
  verify = TRUE
)

if (!is.null(analysis_dir) && nzchar(analysis_dir)) {
  analysis_dir <- normalizePath(analysis_dir, winslash = "/", mustWork = TRUE)
  vb <- verify_analysis_bundle(
    analysis_dir = analysis_dir,
    root = root,
    expected_snapshot_id = ctx$snapshot_id,
    expected_mode = if (test_mode) "test" else "research",
    require_notebooks = FALSE,
    verify_snapshot_chain = TRUE
  )
  if (!isTRUE(vb$ok)) stop("Candidate analysis bundle не пройшов перевірку перед виконанням Notebook: ", vb$reason, call. = FALSE)
} else if (!test_mode) {
  stop("У Research Mode для execute_notebooks.R необхідно явно передати --analysis-dir=<candidate_run_dir>.", call. = FALSE)
}

find_python <- function() {
  cands <- c(
    file.path(Sys.getenv("LOCALAPPDATA", ""), "Programs", "Python", "Python314", "python.exe"),
    file.path(Sys.getenv("LOCALAPPDATA", ""), "Programs", "Python", "Python313", "python.exe"),
    file.path(Sys.getenv("LOCALAPPDATA", ""), "Programs", "Python", "Python312", "python.exe"),
    file.path(Sys.getenv("LOCALAPPDATA", ""), "Programs", "Python", "Python311", "python.exe")
  )
  hit <- cands[file.exists(cands)]
  if (length(hit)) return(normalizePath(hit[1], winslash = "/", mustWork = FALSE))
  py <- Sys.which("python")
  if (nzchar(py)) {
    py_long <- normalizePath(py, winslash = "/", mustWork = FALSE)
    if (!grepl("WindowsApps|WINDOW~1", py_long, ignore.case = TRUE)) return(unname(py_long))
  }
  ""
}

py <- find_python()
if (!nzchar(py)) stop("Не знайдено Python для виклику Jupyter nbclient (IRkernel).", call. = FALSE)

# Перевіряємо наявність nbformat, nbclient та зареєстрованого IRkernel через тимчасовий скрипт (без проблем екранування Windows)
chk_py <- tempfile(fileext = ".py")
writeLines(c(
  "import nbformat, nbclient, jupyter_client",
  "km = jupyter_client.kernelspec.KernelSpecManager()",
  "specs = km.find_kernel_specs()",
  "assert 'ir' in specs, 'IRkernel (ir) not found'",
  "print('OK:', nbclient.__version__, specs['ir'])"
), chk_py, useBytes = TRUE)
chk_res <- suppressWarnings(system2(py, shQuote(chk_py), stdout = TRUE, stderr = TRUE))
unlink(chk_py)
if (!identical(attr(chk_res, "status") %||% 0L, 0L)) {
  stop("Jupyter або IRkernel недоступні: ", paste(chk_res, collapse = " "), call. = FALSE)
}

src_nb_dir <- file.path(root, "notebooks")
nbs <- file.path(src_nb_dir, EXPECTED_CANONICAL_NOTEBOOKS)
miss_src <- EXPECTED_CANONICAL_NOTEBOOKS[!file.exists(nbs)]
if (length(miss_src) > 0L) {
  stop("У notebooks/ бракує обов'язкових канонічних Notebook: ", paste(miss_src, collapse = ", "), call. = FALSE)
}

norm_cmp <- function(p) {
  np <- normalizePath(p, winslash = "/", mustWork = FALSE)
  np <- sub("/+$", "", np)
  if (.Platform$OS.type == "windows") tolower(np) else np
}
is_same_or_under <- function(cand, parent) {
  cand == parent || startsWith(cand, paste0(parent, "/"))
}

# Ізольоване виконання: ЗАВЖДИ виконуємо копії 6 канонічних Notebook поза вихідними notebooks/ і чужими запусками (B8).
work_nb_dir <- if (!is.null(out_dir) && nzchar(out_dir)) {
  out_dir
} else if (!is.null(analysis_dir) && nzchar(analysis_dir)) {
  file.path(analysis_dir, "executed_notebooks")
} else if (test_mode) {
  file.path(ctx$output_root, "notebooks")
} else {
  file.path(tempdir(), paste0("steam_nb_work_", Sys.getpid()))
}

out_cmp <- norm_cmp(work_nb_dir)
for (bad_p in list(
  list(p = src_nb_dir, lbl = "канонічні notebooks/"),
  list(p = file.path(root, "data"), lbl = "data/ (сирі дані та snapshots)"),
  list(p = file.path(root, "reports"), lbl = "reports/"),
  list(p = file.path(root, "outputs", "published_research.json"), lbl = "published_research.json")
)) {
  bp_cmp <- norm_cmp(bad_p$p)
  if (is_same_or_under(out_cmp, bp_cmp) || is_same_or_under(bp_cmp, out_cmp)) {
    stop("Заборонений шлях --out-dir: може перезаписати ", bad_p$lbl, " (", work_nb_dir, ").", call. = FALSE)
  }
}

res_root_cmp <- norm_cmp(file.path(root, "outputs", "research"))
if (is_same_or_under(out_cmp, res_root_cmp)) {
  allowed_sub <- if (!is.null(analysis_dir) && nzchar(analysis_dir)) norm_cmp(file.path(analysis_dir, "executed_notebooks")) else ""
  if (!nzchar(allowed_sub) || !identical(out_cmp, allowed_sub)) {
    stop("Заборонений --out-dir усередині outputs/research/ поза ізольованою підпапкою executed_notebooks поточного запуску: ",
         work_nb_dir, call. = FALSE)
  }
}

if (!is.null(out_dir) && nzchar(out_dir) && dir.exists(work_nb_dir)) {
  existing_nbs <- list.files(work_nb_dir, pattern = "\\.ipynb$", full.names = TRUE)
  if (length(existing_nbs) > 0L) {
    stop("Цільова директорія --out-dir уже містить виконані .ipynb файли інших запусків: ", work_nb_dir, call. = FALSE)
  }
}

ensure_dir(work_nb_dir)
target_nbs <- file.path(work_nb_dir, EXPECTED_CANONICAL_NOTEBOOKS)
if (!read_only_bundle && !is.null(analysis_dir) && nzchar(analysis_dir) && dir.exists(file.path(analysis_dir, "notebooks")) &&
    length(list.files(file.path(analysis_dir, "notebooks"), pattern = "\\.ipynb$")) > 0L) {
  stop("У запуску вже присутні виконані Notebook; створіть новий analysis_run_id (не перезаписуйте існуючий run).", call. = FALSE)
}
for (i in seq_along(nbs)) {
  ok_cp <- file.copy(nbs[i], target_nbs[i], overwrite = TRUE)
  if (!isTRUE(ok_cp) || !file.exists(target_nbs[i])) {
    stop("Не вдалося скопіювати канонічний Notebook у робочу директорію: ", basename(nbs[i]), call. = FALSE)
  }
}
work_nb_dir <- normalizePath(work_nb_dir, winslash = "/", mustWork = TRUE)
target_nbs <- file.path(work_nb_dir, EXPECTED_CANONICAL_NOTEBOOKS)

Sys.setenv(
  STEAM_SNAPSHOT_DIR = ctx$snapshot_dir,
  STEAM_NB_MODE = if (test_mode) "test" else "research",
  STEAM_TEST_MODE = if (test_mode) "1" else "0"
)
if (!is.null(analysis_dir) && nzchar(analysis_dir)) {
  Sys.setenv(STEAM_ANALYSIS_DIR = analysis_dir)
} else {
  Sys.unsetenv("STEAM_ANALYSIS_DIR")
}

run_py <- tempfile(fileext = ".py")
on.exit(unlink(run_py), add = TRUE)
writeLines(c(
  "import sys, nbformat",
  "from nbclient import NotebookClient",
  "p, wd = sys.argv[1], sys.argv[2]",
  "nb = nbformat.read(p, as_version=4)",
  "client = NotebookClient(nb, timeout=600, kernel_name='ir', resources={'metadata': {'path': wd}})",
  "client.execute()",
  "nbformat.write(nb, p)",
  "print('EXECUTED:', p)"
), run_py, useBytes = TRUE)

for (nb_path in target_nbs) {
  cat("Виконання Notebook:", basename(nb_path), "...\n")
  st <- system2(py, c(shQuote(run_py), shQuote(nb_path), shQuote(src_nb_dir)))
  if (!identical(st, 0L)) {
    stop("Помилка виконання Notebook ", basename(nb_path), " (код виходу ", st, ").", call. = FALSE)
  }
}
if (!read_only_bundle && !is.null(analysis_dir) && nzchar(analysis_dir)) {
  record_notebooks_completion(analysis_dir, target_nbs, status = "PASSED", root = root)
}
cat("Усі", length(target_nbs), "Notebook успішно виконано в чистому ядрі R ->", work_nb_dir, "\n")
