# Єдина точка входу STEAM ANALYTICS.
# Використання:
#   Rscript scripts/steam_analytics.R --stage=doctor
#   Rscript scripts/steam_analytics.R --stage=probe [--quick]
#   Rscript scripts/steam_analytics.R --stage=collect [--collection=main] [--max-minutes=240]
#   Rscript scripts/steam_analytics.R --stage=analyze [--snapshot=data/snapshots/<id>] [--only-stats] [--test-mode] [--out-dir=<path>]
#   Rscript scripts/steam_analytics.R --stage=render [--analysis-dir=<path>] [--test-mode] [--out-dir=<path>]
#   Rscript scripts/steam_analytics.R --stage=dashboard [--port=3838] [--test-mode]

source(file.path("R", "load_all.R"))
opts <- parse_cli()
root <- project_root()
stage <- cli_get(opts, "stage", "")

usage <- function() {
  cat(paste(
    "Використання: Rscript scripts/steam_analytics.R --stage=<етап> [опції]",
    "Етапи:",
    "  doctor     Перевірка R, пакетів, конфігурації, Quarto, Jupyter/IRkernel, protocol_lock та STEAM_API_KEY",
    "  probe      Перевірка реальних Steam API (опція --quick для скороченого контролю)",
    "  collect    Поетапний збір із resume: каталог -> пілот -> технічний огляд -> основний збір -> snapshot",
    "  analyze    Повний аналіз: статистика -> ізольовані Notebook 00-05 (candidate run; --only-stats лише таблиці)",
    "  render     Збирання Quarto-звіту reports/report.qmd і публікація (після завершення циклу)",
    "  publish    Явна перевірка та публікація завершеного candidate run у outputs/published_research.json",
    "  dashboard  Запуск інтерактивного Shiny Dashboard (dashboard/app.R)",
    sep = "\n"
  ), "\n")
}

if (!stage %in% c("doctor", "probe", "collect", "analyze", "render", "publish", "dashboard")) {
  usage()
  quit(status = 1L)
}

run_rscript <- function(rel_script, extra_args = character()) {
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  if (!file.exists(rscript)) rscript <- "Rscript"
  status <- system2(rscript, c(shQuote(file.path(root, rel_script)), extra_args))
  if (!identical(status, 0L)) {
    stop(sprintf("Скрипт %s завершився з кодом %d.", rel_script, status), call. = FALSE)
  }
  invisible(TRUE)
}

find_quarto <- function() {
  q <- Sys.which("quarto")
  if (nzchar(q)) return(unname(q))
  cands <- c(
    file.path(Sys.getenv("LOCALAPPDATA", ""), "Programs", "Quarto", "bin", "quarto.exe"),
    "C:/Program Files/Quarto/bin/quarto.exe"
  )
  hit <- cands[file.exists(cands)]
  if (length(hit)) hit[1] else ""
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

if (stage == "doctor") {
  run_rscript("scripts/check_environment.R")
  quarto <- find_quarto()
  cat(sprintf("%-5s %-28s %s\n", if (nzchar(quarto)) "OK" else "WARN", "Quarto CLI",
              if (nzchar(quarto)) quarto else "не знайдено (потрібно для stage=render)"))
  py <- find_python()
  ir_ok <- FALSE
  if (nzchar(py)) {
    tmp_chk <- tempfile(fileext = ".py")
    writeLines(c("import nbformat, nbclient, jupyter_client",
                 "specs = jupyter_client.kernelspec.KernelSpecManager().find_kernel_specs()",
                 "assert 'ir' in specs",
                 "print('OK')"), tmp_chk, useBytes = TRUE)
    chk <- suppressWarnings(system2(py, shQuote(tmp_chk), stdout = TRUE, stderr = TRUE))
    unlink(tmp_chk)
    ir_ok <- identical(attr(chk, "status") %||% 0L, 0L)
  }
  cat(sprintf("%-5s %-28s %s\n", if (ir_ok) "OK" else "WARN", "Jupyter nbclient + IRkernel",
              if (ir_ok) py else "не знайдено або немає ядра ir (потрібно для повного stage=analyze)"))
  plock <- verify_protocol_lock(root)
  cat(sprintf("%-5s %-28s %s\n", if (plock$ok) "OK" else "FAIL", "Замок протоколу реплікації",
              if (plock$ok) sprintf("%s (SHA-256 %s...)", plock$version, substr(plock$sha256, 1, 10)) else plock$reason))
  sn <- list_research_snapshots(root)
  ready <- sn[sn$is_research_ready, , drop = FALSE]
  cat(sprintf("%-5s %-28s %s\n", if (nrow(ready)) "OK" else "INFO", "Дослідницький snapshot",
              if (nrow(ready)) ready$snapshot_id[1] else "ще не створено"))
  pub <- find_published_research(root)
  cat(sprintf("%-5s %-28s %s\n", if (!is.null(pub)) "OK" else "INFO", "Опублікований аналіз",
              if (!is.null(pub)) paste0(pub$snapshot_id, " / ", pub$analysis_run_id) else "ще не виконано"))
  if (!plock$ok) quit(status = 1L)
} else if (stage == "probe") {
  extra <- if (isTRUE(opts[["quick"]])) "--quick" else character()
  run_rscript("scripts/probe_api.R", extra)
} else if (stage == "collect") {
  cfg <- load_config()
  collection <- cli_get(opts, "collection", "main")
  max_minutes <- cli_get(opts, "max-minutes", NULL)
  paths <- collection_paths(root, collection)

  probe_file <- file.path(root, "outputs", "probe", "probe_summary.json")
  if (!file.exists(probe_file)) {
    stop("Шлюз G1: спершу виконайте реальну перевірку API (--stage=probe).", call. = FALSE)
  }
  ps <- jsonlite::fromJSON(probe_file, simplifyVector = FALSE)
  if (!isTRUE(ps$official_steam_hosts)) {
    stop("Шлюз G1: outputs/probe/probe_summary.json отримано на mock-хості. Запустіть --stage=probe проти реального Steam.", call. = FALSE)
  }
  if (!(ps$verdicts$appdetails$verdict %in% c("WORKING", "LIMITED")) ||
      !(ps$verdicts$reviews_service$verdict %in% c("WORKING", "LIMITED"))) {
    stop("Критичні джерела Steam (appdetails/reviews) мають статус UNAVAILABLE за probe_summary.json. Масовий збір заблоковано.", call. = FALSE)
  }

  if (!file.exists(paths$catalog)) {
    if (!nzchar(Sys.getenv("STEAM_API_KEY", ""))) {
      stop("STEAM_API_KEY не задано у .Renviron або змінних середовища.", call. = FALSE)
    }
    run_rscript("scripts/collect_catalog.R", paste0("--collection=", collection))
  } else {
    cat("Каталог уже існує:", paths$catalog, "\n")
  }

  order <- utils::read.csv(paths$order)
  pilot_n <- min(cfg$sampling$pilot_size, nrow(order))
  pilot_ids <- order$appid[seq_len(pilot_n)]
  det_st <- if (file.exists(paths$details)) ledger_state(paths$details) else data.frame(appid = integer(), terminal = logical())
  pilot_done <- all(pilot_ids %in% det_st$appid[det_st$terminal])

  if (!pilot_done) {
    args <- c("--stage=pilot", paste0("--collection=", collection))
    if (!is.null(max_minutes)) args <- c(args, paste0("--max-minutes=", max_minutes))
    run_rscript("scripts/collect_games.R", args)
    run_rscript("scripts/review_pilot.R", paste0("--collection=", collection))
  } else {
    cat("Пілот уже завершено; оновлюю технічний огляд...\n")
    run_rscript("scripts/review_pilot.R", paste0("--collection=", collection))
  }

  if (!is_protocol_frozen(root)) {
    stop("Шлюз G2: протокол реплікації не зафіксовано (verify_protocol_lock=FALSE).", call. = FALSE)
  }

  args_main <- c("--stage=main", paste0("--collection=", collection))
  if (!is.null(max_minutes)) args_main <- c(args_main, paste0("--max-minutes=", max_minutes))
  if (isTRUE(opts[["no-players"]])) args_main <- c(args_main, "--no-players")
  run_rscript("scripts/collect_games.R", args_main)

  req_ply <- isTRUE(opts[["require-players"]])
  sel <- select_prefix(paths, order, cfg,
                       require_reviews = TRUE,
                       require_players = req_ply)
  if (sel$reached) {
    snap_args <- paste0("--collection=", collection)
    if (req_ply) snap_args <- c(snap_args, "--require-players")
    run_rscript("scripts/create_snapshot.R", snap_args)
  } else {
    cat(sprintf("Основний збір ще не досяг цілі (%d/%d у базі аналізу). Запустіть --stage=collect ще раз для продовження.\n",
                sel$n_valid, cfg$sampling$target_valid_games))
  }
} else if (stage == "analyze") {
  test_mode <- isTRUE(opts[["test-mode"]])
  only_stats <- isTRUE(opts[["only-stats"]])
  snap_arg <- cli_get(opts, "snapshot", NULL)
  out_arg <- cli_get(opts, "out-dir", NULL)

  ctx <- load_research_context(
    root = root,
    snapshot_dir = snap_arg,
    mode = if (test_mode) "test" else "research",
    require_protocol = !test_mode,
    verify = TRUE,
    test_output_dir = out_arg
  )

  run_info_file <- tempfile(pattern = "steam_run_info_", fileext = ".json")
  on.exit(unlink(run_info_file), add = TRUE)

  args_stat <- c(paste0("--snapshot=", shQuote(ctx$snapshot_dir)),
                 paste0("--run-info-file=", shQuote(run_info_file)))
  if (test_mode) args_stat <- c(args_stat, "--test-mode")
  if (!is.null(out_arg) && nzchar(out_arg)) args_stat <- c(args_stat, paste0("--out-dir=", shQuote(out_arg)))
  run_rscript("scripts/run_analysis.R", args_stat)

  if (!file.exists(run_info_file)) stop("Не отримано точні метадані analysis_run_id від run_analysis.R.", call. = FALSE)
  rinfo <- jsonlite::fromJSON(run_info_file, simplifyVector = TRUE)
  exact_adir <- rinfo$analysis_dir

  if (!only_stats) {
    args_nb <- c(paste0("--snapshot=", shQuote(ctx$snapshot_dir)),
                 paste0("--analysis-dir=", shQuote(exact_adir)))
    if (test_mode) {
      out_base <- if (!is.null(out_arg) && nzchar(out_arg)) normalizePath(out_arg, winslash = "/", mustWork = FALSE) else ctx$output_root
      args_nb <- c(args_nb, "--test-mode", paste0("--out-dir=", shQuote(file.path(out_base, "notebooks"))))
    }
    run_rscript("scripts/execute_notebooks.R", args_nb)
  }
  cat(sprintf("Етап analyze завершено [%s%s].\n",
              if (test_mode) "TEST MODE" else "RESEARCH MODE",
              if (only_stats) " | лише статистика (STATS_COMPLETED; не опубліковано)" else " | статистика + усі Notebook 00-05 (NOTEBOOKS_COMPLETED)"))
  cat("Точний шлях candidate run:", exact_adir, "\n")
  if (!only_stats) {
    cat(sprintf("Наступний крок: Rscript scripts/steam_analytics.R --stage=render --analysis-dir=%s%s\n",
                shQuote(exact_adir), if (test_mode) " --test-mode" else ""))
  }
} else if (stage == "render") {
  quarto <- find_quarto()
  if (!nzchar(quarto)) stop("Quarto CLI не знайдено.", call. = FALSE)
  r_bin <- normalizePath(R.home("bin"), winslash = "/", mustWork = FALSE)
  old_path <- Sys.getenv("PATH", "")
  if (!grepl(r_bin, old_path, fixed = TRUE)) {
    Sys.setenv(PATH = paste(r_bin, old_path, sep = .Platform$path.sep))
  }
  test_mode <- isTRUE(opts[["test-mode"]])
  explicit_adir <- cli_get(opts, "analysis-dir", NULL)
  src_mode <- if (test_mode) "test" else if (!is.null(explicit_adir) && nzchar(explicit_adir)) "candidate" else "published"
  adir <- resolve_analysis_dir(root, analysis_dir = explicit_adir, source_mode = src_mode)
  if (is.null(adir)) {
    stop("Не знайдено результатів аналізу. Для нового циклу передайте точний --analysis-dir=<candidate_run_dir>.", call. = FALSE)
  }
  vb <- verify_analysis_bundle(
    analysis_dir = adir,
    root = root,
    expected_mode = if (test_mode) "test" else "research",
    require_notebooks = !test_mode,
    verify_snapshot_chain = TRUE
  )
  if (!isTRUE(vb$ok)) stop("Результати аналізу пошкоджено або незавершені: ", vb$reason, call. = FALSE)

  Sys.setenv(STEAM_ROOT = root, STEAM_ANALYSIS_DIR = adir, STEAM_TEST_MODE = if (test_mode) "1" else "0")
  rep_qmd <- file.path(root, "reports", "report.qmd")
  if (!file.exists(rep_qmd)) stop("Файл reports/report.qmd ще не створено.", call. = FALSE)

  # Відтворюємо відносні шляхи QMD до локального MathJax в ізольованому рендері.
  stage_report_inputs <- function(stage_root) {
    files <- c("reports/report.qmd", "reports/references.bib",
               "presentation/assets/mathjax_head.html", "presentation/assets/mathjax/tex-svg-full.js")
    stage_root <- normalizePath(stage_root, winslash = "/", mustWork = TRUE)
    for (rel in files) {
      dest <- file.path(stage_root, rel)
      ensure_dir(dirname(dest))
      if (!isTRUE(file.copy(file.path(root, rel), dest, overwrite = TRUE))) {
        stop("Не вдалося підготувати ресурс звіту: ", rel, call. = FALSE)
      }
    }
    file.path(stage_root, "reports")
  }

  if (test_mode) {
    out_dir <- cli_get(opts, "out-dir", file.path(tempdir(), paste0("steam_test_report_", Sys.getpid())))
    ensure_dir(out_dir)
    out_dir <- normalizePath(out_dir, winslash = "/", mustWork = TRUE)
    report_dir <- stage_report_inputs(out_dir)
    old_wd <- getwd(); on.exit(setwd(old_wd), add = TRUE)
    setwd(report_dir)
    st1 <- system2(quarto, c("render", shQuote("report.qmd"), "--output", shQuote("Test_Report.html")))
    setwd(old_wd)
    if (!identical(st1, 0L)) stop("Не вдалося зібрати тестовий Quarto-звіт.", call. = FALSE)
    test_rep <- file.path(out_dir, "Test_Report.html")
    if (!isTRUE(file.copy(file.path(report_dir, "Test_Report.html"), test_rep, overwrite = TRUE))) {
      stop("Не вдалося скопіювати тестовий Quarto-звіт.", call. = FALSE)
    }
    record_report_completion(adir, report_path = test_rep, status = "PASSED", root = root)
    cat("Тестовий звіт (TEST DATA — NOT RESEARCH RESULTS):", test_rep, "\n")
  } else {
    # Рендеримо у тимчасову робочу папку, щоб НЕ перезаписувати reports/Report.html попередньої публікації до перевірки та promote
    stage_rep_dir <- file.path(tempdir(), paste0("steam_render_", Sys.getpid()))
    if (dir.exists(stage_rep_dir)) unlink(stage_rep_dir, recursive = TRUE, force = TRUE)
    ensure_dir(stage_rep_dir)
    on.exit(unlink(stage_rep_dir, recursive = TRUE, force = TRUE), add = TRUE)
    report_dir <- stage_report_inputs(stage_rep_dir)
    old_wd <- getwd(); on.exit(setwd(old_wd), add = TRUE)
    setwd(report_dir)
    st1 <- system2(quarto, c("render", shQuote("report.qmd"), "--output", shQuote("Report.html")))
    setwd(old_wd)
    if (!identical(st1, 0L)) stop("Не вдалося зібрати reports/report.qmd.", call. = FALSE)
    rendered_html <- file.path(report_dir, "Report.html")
    if (!file.exists(rendered_html)) stop("Quarto не створив Report.html.", call. = FALSE)
    record_report_completion(adir, report_path = rendered_html, status = "PASSED", root = root)
    promote_published_research(root = root, analysis_dir = adir, require_notebooks = TRUE, require_report = TRUE)
    # Локальна зручна копія прийнятого звіту оновлюється ЛИШЕ після успішного запечатування та публікації
    pub_rep <- file.path(adir, "report", "Report.html")
    conv_tmp <- file.path(root, "reports", paste0("Report.html.tmp.", Sys.getpid()))
    if (isTRUE(file.copy(pub_rep, conv_tmp, overwrite = TRUE))) {
      atomic_replace_file_safe(conv_tmp, file.path(root, "reports", "Report.html"), keep_backup = FALSE)
    } else {
      unlink(conv_tmp, force = TRUE)
    }
    cat("Опубліковано фінальне дослідження (lifecycle=PUBLISHED) у outputs/published_research.json\n")
    pres_qmd <- file.path(root, "presentation", "presentation.qmd")
    if (file.exists(pres_qmd)) {
      st2 <- system2(quarto, c("render", shQuote(pres_qmd)))
      if (!identical(st2, 0L)) stop("Не вдалося зібрати presentation/presentation.qmd.", call. = FALSE)
    }
  }
} else if (stage == "publish") {
  adir <- cli_get(opts, "analysis-dir", NULL)
  if (is.null(adir) || !nzchar(adir)) stop("Для --stage=publish вкажіть --analysis-dir=<шлях>.", call. = FALSE)
  ptr <- promote_published_research(root = root, analysis_dir = adir, require_notebooks = TRUE, require_report = TRUE)
  cat("Опубліковано run:", ptr$analysis_run_id, "| snapshot:", ptr$snapshot_id, "\n")
} else if (stage == "dashboard") {
  app <- file.path(root, "dashboard", "app.R")
  if (!file.exists(app)) stop("Файл dashboard/app.R ще не створено.", call. = FALSE)
  if (isTRUE(opts[["test-mode"]])) Sys.setenv(STEAM_TEST_MODE = "1")
  port <- as.integer(cli_get(opts, "port", 3838L))
  shiny::runApp(file.path(root, "dashboard"), port = port, launch.browser = !isTRUE(opts[["no-browser"]]))
}
