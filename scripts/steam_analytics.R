# Єдина точка входу STEAM ANALYTICS (Етап 7).
# Використання:
#   Rscript scripts/steam_analytics.R --stage=doctor
#   Rscript scripts/steam_analytics.R --stage=probe [--quick]
#   Rscript scripts/steam_analytics.R --stage=collect [--collection=main] [--max-minutes=240]
#   Rscript scripts/steam_analytics.R --stage=analyze [--snapshot=data/snapshots/<id>]
#   Rscript scripts/steam_analytics.R --stage=render
#   Rscript scripts/steam_analytics.R --stage=dashboard [--port=3838]

source(file.path("R", "load_all.R"))
opts <- parse_cli()
root <- project_root()
stage <- cli_get(opts, "stage", "")

usage <- function() {
  cat(paste(
    "Використання: Rscript scripts/steam_analytics.R --stage=<етап> [опції]",
    "Етапи:",
    "  doctor     Перевірка R, пакетів, конфігурації, Quarto та наявності STEAM_API_KEY",
    "  probe      Перевірка реальних Steam API (опція --quick для скороченого контролю)",
    "  collect    Поетапний збір із resume: каталог -> пілот -> технічний огляд -> основний збір -> snapshot",
    "  analyze    Статистичний аналіз і виконання Notebook 00-05 на запечатаному snapshot",
    "  render     Збирання Quarto-звіту (reports/report.qmd) і презентації (якщо погоджена)",
    "  dashboard  Запуск інтерактивного Shiny Dashboard (dashboard/app.R)",
    sep = "\n"
  ), "\n")
}

if (!stage %in% c("doctor", "probe", "collect", "analyze", "render", "dashboard")) {
  usage()
  quit(status = 1L)
}

run_rscript <- function(rel_script, extra_args = character()) {
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  if (!file.exists(rscript)) rscript <- "Rscript"
  status <- system2(rscript, c(file.path(root, rel_script), extra_args))
  if (!identical(status, 0L)) {
    stop(sprintf("Скрипт %s завершився з кодом %d.", rel_script, status), call. = FALSE)
  }
  invisible(TRUE)
}

is_protocol_frozen <- function() {
  p <- file.path(root, "docs", "REPLICATION_PROTOCOL.md")
  if (!file.exists(p)) return(FALSE)
  txt <- paste(readLines(p, n = 15, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  grepl("v1\\.0", txt) && !grepl("ЧЕРНЕТКА,\\s*НЕ\\s*ЗАМОРОЖЕНА", txt)
}

latest_research_snapshot <- function() {
  snap_root <- file.path(root, "data", "snapshots")
  if (!dir.exists(snap_root)) return(NULL)
  dirs <- list.dirs(snap_root, recursive = FALSE, full.names = TRUE)
  dirs <- dirs[!grepl("^\\.staging_", basename(dirs))]
  ready <- character()
  for (d in sort(dirs, decreasing = TRUE)) {
    mf_path <- file.path(d, "manifest.json")
    if (!file.exists(mf_path)) next
    mf <- tryCatch(jsonlite::fromJSON(mf_path, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(mf) && isTRUE(mf$is_research_ready)) ready <- c(ready, d)
  }
  if (length(ready)) ready[1] else NULL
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

if (stage == "doctor") {
  run_rscript("scripts/check_environment.R")
  quarto <- find_quarto()
  cat(sprintf("%-5s %-28s %s\n", if (nzchar(quarto)) "OK" else "WARN", "Quarto CLI",
              if (nzchar(quarto)) quarto else "не знайдено (потрібно для stage=render)"))
  cat(sprintf("%-5s %-28s %s\n", if (is_protocol_frozen()) "OK" else "WARN", "Протокол реплікації",
              if (is_protocol_frozen()) "v1.0 (заморожено)" else "чернетка (не заморожено до G2)"))
  snap <- latest_research_snapshot()
  cat(sprintf("%-5s %-28s %s\n", if (!is.null(snap)) "OK" else "INFO", "Дослідницький snapshot",
              if (!is.null(snap)) basename(snap) else "ще не створено"))
} else if (stage == "probe") {
  extra <- if (isTRUE(opts[["quick"]])) "--quick" else character()
  run_rscript("scripts/probe_api.R", extra)
} else if (stage == "collect") {
  cfg <- load_config()
  collection <- cli_get(opts, "collection", "main")
  max_minutes <- cli_get(opts, "max-minutes", NULL)
  paths <- collection_paths(root, collection)

  # Шлюз G1: потрібна підтверджена доступність API (probe_summary.json із офіційними хостами)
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

  # Каталог
  if (!file.exists(paths$catalog)) {
    if (!nzchar(Sys.getenv("STEAM_API_KEY", ""))) {
      stop("STEAM_API_KEY не задано у .Renviron або змінних середовища. Без ключа неможливо зібрати каталог IStoreService/GetAppList.", call. = FALSE)
    }
    run_rscript("scripts/collect_catalog.R", paste0("--collection=", collection))
  } else {
    cat("Каталог уже існує:", paths$catalog, "\n")
  }

  # Пілот (1 000 AppID)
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
    cat("Технічний огляд пілоту збережено в outputs/tables/pilot_technical_review.csv.\n")
  } else {
    cat("Пілот уже завершено; оновлюю технічний огляд...\n")
    run_rscript("scripts/review_pilot.R", paste0("--collection=", collection))
  }

  # Шлюз G2: основний збір вимагає замороженого протоколу v1.0
  if (!is_protocol_frozen()) {
    stop("Шлюз G2: протокол docs/REPLICATION_PROTOCOL.md ще не заморожено (v1.0). Заморозьте протокол до основного збору й аналізу.", call. = FALSE)
  }

  args_main <- c("--stage=main", paste0("--collection=", collection))
  if (!is.null(max_minutes)) args_main <- c(args_main, paste0("--max-minutes=", max_minutes))
  if (isTRUE(opts[["no-players"]])) args_main <- c(args_main, "--no-players")
  run_rscript("scripts/collect_games.R", args_main)

  # Якщо ціль досягнуто — створюємо snapshot
  sel <- select_prefix(paths, order, cfg,
                       require_reviews = TRUE,
                       require_players = !isTRUE(opts[["no-players"]]) && file.exists(paths$players))
  if (sel$reached) {
    snap_args <- paste0("--collection=", collection)
    if (isTRUE(opts[["no-players"]])) snap_args <- c(snap_args, "--no-players")
    run_rscript("scripts/create_snapshot.R", snap_args)
  } else {
    cat(sprintf("Основний збір ще не досяг цілі (%d/%d у базі аналізу). Запустіть --stage=collect ще раз для продовження.\n",
                sel$n_valid, cfg$sampling$target_valid_games))
  }
} else if (stage == "analyze") {
  if (!is_protocol_frozen()) {
    stop("Шлюз G2: протокол docs/REPLICATION_PROTOCOL.md має бути заморожений (v1.0) перед запуском основного аналізу.", call. = FALSE)
  }
  snap_dir <- cli_get(opts, "snapshot", latest_research_snapshot())
  if (is.null(snap_dir) || !dir.exists(snap_dir)) {
    stop("Не знайдено готового запечатаного snapshot. Спершу виконайте --stage=collect або вкажіть --snapshot=<шлях>.", call. = FALSE)
  }
  v <- verify_snapshot(snap_dir)
  if (!all(v$ok)) stop("Перевірка контрольних сум snapshot не пройдена!", call. = FALSE)
  mf <- jsonlite::fromJSON(file.path(snap_dir, "manifest.json"), simplifyVector = FALSE)
  if (!isTRUE(mf$is_research_ready)) {
    stop("Вказаний snapshot має статус ", mf$snapshot_kind, " і не є завершеним дослідницьким snapshot.", call. = FALSE)
  }
  cat("Запуск статистичного конвеєра на snapshot:", snap_dir, "\n")
  run_rscript("scripts/run_analysis.R", paste0("--snapshot=", snap_dir))
  py <- Sys.which("python")
  if (!nzchar(py)) {
    py_cands <- c(file.path(Sys.getenv("LOCALAPPDATA", ""), "Programs", "Python", "Python314", "python.exe"),
                  file.path(Sys.getenv("LOCALAPPDATA", ""), "Programs", "Python", "Python312", "python.exe"))
    hit_py <- py_cands[file.exists(py_cands)]
    if (length(hit_py)) py <- hit_py[1]
  }
  nb_builder <- file.path(root, "scripts", "build_notebooks.py")
  if (nzchar(py) && file.exists(nb_builder)) {
    cat("Виконання Notebook 00-05 на snapshot:", snap_dir, "\n")
    st_nb <- system2(py, c(shQuote(nb_builder), "--execute", paste0("--snapshot=", shQuote(snap_dir))))
    if (!identical(st_nb, 0L)) warning("Не вдалося виконати всі Notebook через Python nbclient.")
  }
} else if (stage == "render") {
  quarto <- find_quarto()
  if (!nzchar(quarto)) stop("Quarto CLI не знайдено.", call. = FALSE)
  r_bin <- normalizePath(R.home("bin"), winslash = "/", mustWork = FALSE)
  old_path <- Sys.getenv("PATH", "")
  if (!grepl(r_bin, old_path, fixed = TRUE)) {
    Sys.setenv(PATH = paste(r_bin, old_path, sep = .Platform$path.sep))
  }
  kr <- file.path(root, "outputs", "metadata", "key_results.json")
  if (!file.exists(kr)) stop("Не знайдено outputs/metadata/key_results.json. Спершу запустіть --stage=analyze.", call. = FALSE)
  rep_qmd <- file.path(root, "reports", "report.qmd")
  if (!file.exists(rep_qmd)) stop("Файл reports/report.qmd ще не створено.", call. = FALSE)
  st1 <- system2(quarto, c("render", shQuote(rep_qmd)))
  if (!identical(st1, 0L)) stop("Не вдалося зібрати reports/report.qmd.", call. = FALSE)
  pres_qmd <- file.path(root, "presentation", "presentation.qmd")
  if (file.exists(pres_qmd)) {
    st2 <- system2(quarto, c("render", shQuote(pres_qmd)))
    if (!identical(st2, 0L)) stop("Не вдалося зібрати presentation/presentation.qmd.", call. = FALSE)
  }
} else if (stage == "dashboard") {
  app <- file.path(root, "dashboard", "app.R")
  if (!file.exists(app)) stop("Файл dashboard/app.R ще не створено.", call. = FALSE)
  port <- as.integer(cli_get(opts, "port", 3838L))
  shiny::runApp(file.path(root, "dashboard"), port = port, launch.browser = TRUE)
}
