# Єдиний дослідницький контекст, перевірка замороженого протоколу та ізольована публікація результатів.

protocol_metadata <- function(root = project_root()) {
  proto_path <- file.path(root, "docs", "REPLICATION_PROTOCOL.md")
  lock_path <- file.path(root, "config", "protocol_lock.json")
  if (!file.exists(proto_path)) {
    return(list(exists = FALSE, frozen = FALSE, version = NA_character_,
                sha256 = NA_character_, lock_exists = file.exists(lock_path),
                lock_ok = FALSE, reason = "Відсутній docs/REPLICATION_PROTOCOL.md"))
  }
  lines <- readLines(proto_path, n = 20, warn = FALSE, encoding = "UTF-8")
  txt <- paste(lines, collapse = "\n")
  has_ver <- grepl("v1\\.[0-9]+(\\.[0-9]+)?", txt)
  not_draft <- !grepl("ЧЕРНЕТКА,\\s*НЕ\\s*ЗАМОРОЖЕНА", txt)
  frozen_hdr <- grepl("ЗАМОРОЖЕНА", txt)
  ver_m <- regmatches(txt, regexpr("v[0-9]+\\.[0-9]+(?:\\.[0-9]+)?", txt))
  ver <- if (length(ver_m) == 1L && nzchar(ver_m)) sub("^v", "", ver_m) else NA_character_
  cur_sha <- sha256_file(proto_path)

  lock_ok <- FALSE
  lock_reason <- "Відсутній config/protocol_lock.json"
  lock_obj <- NULL
  if (file.exists(lock_path)) {
    lock_obj <- tryCatch(jsonlite::fromJSON(lock_path, simplifyVector = FALSE), error = function(e) NULL)
    lock_ver <- if (!is.null(lock_obj) && !is.null(lock_obj$protocol_version)) sub("^v", "", as.character(lock_obj$protocol_version)) else NA_character_
    if (is.null(lock_obj) || is.null(lock_obj$protocol_sha256)) {
      lock_reason <- "Пошкоджений config/protocol_lock.json"
    } else if (!identical(lock_obj$protocol_sha256, cur_sha)) {
      lock_reason <- sprintf("Хеш docs/REPLICATION_PROTOCOL.md (%s) не збігається із замком config/protocol_lock.json (%s)",
                             substr(cur_sha, 1, 10), substr(lock_obj$protocol_sha256, 1, 10))
    } else if (!identical(lock_ver, ver)) {
      lock_reason <- sprintf("Версія протоколу (%s) не збігається із замком (%s)", ver, lock_obj$protocol_version)
    } else {
      lock_ok <- TRUE
      lock_reason <- "OK"
    }
  }

  list(
    exists = TRUE,
    frozen = has_ver && not_draft && frozen_hdr && lock_ok,
    header_frozen = has_ver && not_draft && frozen_hdr,
    version = ver,
    sha256 = cur_sha,
    lock_exists = file.exists(lock_path),
    lock_ok = lock_ok,
    lock = lock_obj,
    reason = lock_reason
  )
}

verify_protocol_lock <- function(root = project_root()) {
  pm <- protocol_metadata(root)
  list(
    ok = isTRUE(pm$frozen) && isTRUE(pm$lock_ok),
    version = pm$version,
    sha256 = pm$sha256,
    expected_sha256 = if (!is.null(pm$lock)) pm$lock$protocol_sha256 else NA_character_,
    frozen_utc = if (!is.null(pm$lock)) pm$lock$frozen_utc else NA_character_,
    pre_data = if (!is.null(pm$lock)) isTRUE(pm$lock$pre_data) else FALSE,
    reason = pm$reason
  )
}

is_protocol_frozen <- function(root = project_root()) {
  isTRUE(verify_protocol_lock(root)$ok)
}

git_is_dirty <- function(root) {
  if (!nzchar(Sys.which("git"))) return(NA)
  out <- suppressWarnings(tryCatch(
    system2("git", c("-C", shQuote(root), "status", "--porcelain"), stdout = TRUE, stderr = FALSE),
    error = function(e) character()
  ))
  length(out[nzchar(out)]) > 0L
}

list_research_snapshots <- function(root = project_root()) {
  snap_root <- file.path(root, "data", "snapshots")
  empty <- data.frame(snapshot_id = character(), path = character(), snapshot_kind = character(),
                      is_research_ready = logical(), reference_date = character(),
                      last_utc = character(), n_rows = integer(), n_analysis_base = integer(),
                      stringsAsFactors = FALSE)
  if (!dir.exists(snap_root)) return(empty)
  dirs <- sort(list.dirs(snap_root, recursive = FALSE, full.names = TRUE), decreasing = TRUE)
  dirs <- dirs[!grepl("^\\.staging_", basename(dirs))]
  rows <- lapply(dirs, function(d) {
    mf_p <- file.path(d, "manifest.json")
    if (!file.exists(mf_p)) return(NULL)
    mf <- tryCatch(jsonlite::fromJSON(mf_p, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(mf)) return(NULL)
    data.frame(
      snapshot_id = mf$snapshot_id %||% basename(d),
      path = normalizePath(d, winslash = "/", mustWork = FALSE),
      snapshot_kind = mf$snapshot_kind %||% "unknown",
      is_research_ready = isTRUE(mf$is_research_ready),
      reference_date = mf$collection_period$reference_date %||% "",
      last_utc = mf$collection_period$last_utc %||% "",
      n_rows = as.integer(mf$sample$n_rows %||% NA_integer_),
      n_analysis_base = as.integer(mf$sample$n_analysis_base %||% NA_integer_),
      stringsAsFactors = FALSE
    )
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) empty else do.call(rbind, rows)
}

find_published_research <- function(root = project_root()) {
  ptr_path <- file.path(root, "outputs", "published_research.json")
  if (!file.exists(ptr_path)) return(NULL)
  ptr <- tryCatch(jsonlite::fromJSON(ptr_path, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(ptr) || is.null(ptr$research_dir)) return(NULL)
  res_dir <- file.path(root, ptr$research_dir)
  if (!dir.exists(res_dir) && dir.exists(ptr$research_dir)) res_dir <- ptr$research_dir
  ptr$resolved_dir <- normalizePath(res_dir, winslash = "/", mustWork = FALSE)
  ptr
}

load_research_context <- function(root = project_root(),
                                  snapshot_dir = NULL,
                                  mode = c("research", "test"),
                                  require_protocol = identical(mode[1], "research"),
                                  verify = TRUE,
                                  test_output_dir = NULL) {
  mode <- match.arg(mode)
  cfg <- load_config(file.path(root, "config", "collection.yml"))
  proto <- verify_protocol_lock(root)

  if (require_protocol && !isTRUE(proto$ok)) {
    stop("Протокол реплікації не пройшов перевірку замка: ", proto$reason, call. = FALSE)
  }

  snap_resolved <- snapshot_dir
  if (is.null(snap_resolved) || !nzchar(snap_resolved)) {
    env_snap <- Sys.getenv("STEAM_SNAPSHOT_DIR", "")
    if (nzchar(env_snap)) {
      snap_resolved <- env_snap
    } else if (mode == "research") {
      ptr <- find_published_research(root)
      if (!is.null(ptr) && !is.null(ptr$snapshot_id)) {
        cand <- file.path(root, "data", "snapshots", ptr$snapshot_id)
        if (dir.exists(cand)) snap_resolved <- cand
      }
      if (is.null(snap_resolved) || !nzchar(snap_resolved)) {
        sn <- list_research_snapshots(root)
        ready <- sn[sn$is_research_ready, , drop = FALSE]
        if (nrow(ready) > 0L) snap_resolved <- ready$path[1]
      }
    }
  }

  if (is.null(snap_resolved) || !nzchar(snap_resolved) || !dir.exists(snap_resolved)) {
    stop("Не знайдено дослідницький snapshot (або не вказано шлях).", call. = FALSE)
  }
  snap_resolved <- normalizePath(snap_resolved, winslash = "/", mustWork = TRUE)

  mf_path <- file.path(snap_resolved, "manifest.json")
  if (!file.exists(mf_path)) stop("У snapshot відсутній manifest.json: ", snap_resolved, call. = FALSE)
  mf <- tryCatch(jsonlite::fromJSON(mf_path, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(mf)) stop("Пошкоджений manifest.json у snapshot: ", snap_resolved, call. = FALSE)

  if (verify) {
    v <- verify_snapshot(snap_resolved)
    if (!all(v$ok)) {
      stop("Контрольні суми snapshot не збігаються: ", paste(v$path[!v$ok], collapse = ", "), call. = FALSE)
    }
  }

  if (mode == "research") {
    if (!isTRUE(mf$is_research_ready) || identical(mf$snapshot_kind, "incomplete_technical")) {
      stop(sprintf("Snapshot '%s' має статус '%s' (is_research_ready=FALSE) і заборонений у Research Mode.",
                   mf$snapshot_id %||% basename(snap_resolved), mf$snapshot_kind %||% "unknown"), call. = FALSE)
    }
    if (!identical(as.character(mf$schema_version), as.character(cfg$schema_version))) {
      stop(sprintf("Невідповідність schema_version: snapshot=%s, config=%s",
                   mf$schema_version, cfg$schema_version), call. = FALSE)
    }
    if (!is.null(mf$semantic_config_sha256) && !identical(mf$semantic_config_sha256, semantic_config_sha256(cfg))) {
      stop("Невідповідність semantic_config_sha256 між snapshot та поточним config/collection.yml.", call. = FALSE)
    }
  }

  games <- read_snapshot_games(snap_resolved, verify = FALSE)
  if (!is.null(mf$sample$n_rows) && !identical(as.integer(nrow(games)), as.integer(mf$sample$n_rows))) {
    stop(sprintf("Кількість рядків games.csv (%d) не збігається з manifest (%d).",
                 nrow(games), as.integer(mf$sample$n_rows)), call. = FALSE)
  }
  if (!is.null(mf$sample$n_analysis_base)) {
    n_base_actual <- sum(games$in_analysis_base %in% TRUE)
    if (!identical(as.integer(n_base_actual), as.integer(mf$sample$n_analysis_base))) {
      stop(sprintf("Кількість записів in_analysis_base (%d) не збігається з manifest (%d).",
                   n_base_actual, as.integer(mf$sample$n_analysis_base)), call. = FALSE)
    }
  }

  out_root <- if (mode == "test") {
    test_output_dir %||% file.path(tempdir(), paste0("steam_test_out_", Sys.getpid()))
  } else {
    file.path(root, "outputs", "research")
  }

  list(
    mode = mode,
    is_test_mode = (mode == "test"),
    root = root,
    cfg = cfg,
    protocol = proto,
    snapshot_dir = snap_resolved,
    snapshot_id = mf$snapshot_id %||% basename(snap_resolved),
    snapshot_manifest_sha256 = sha256_file(mf_path),
    manifest = mf,
    games = games,
    output_root = out_root,
    can_publish = (mode == "research")
  )
}

verify_analysis_bundle <- function(analysis_dir, expected_snapshot_id = NULL) {
  mf_path <- file.path(analysis_dir, "analysis_manifest.json")
  if (!file.exists(mf_path)) {
    return(list(ok = FALSE, reason = "Відсутній analysis_manifest.json", missing = "analysis_manifest.json", corrupted = character()))
  }
  mf <- tryCatch(jsonlite::fromJSON(mf_path, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(mf) || is.null(mf$files) || is.null(mf$snapshot_id)) {
    return(list(ok = FALSE, reason = "Пошкоджений analysis_manifest.json", missing = character(), corrupted = "analysis_manifest.json"))
  }
  if (!is.null(expected_snapshot_id) && !identical(mf$snapshot_id, expected_snapshot_id)) {
    return(list(ok = FALSE,
                reason = sprintf("Невідповідність snapshot_id: очікувалось '%s', у таблицях '%s'",
                                 expected_snapshot_id, mf$snapshot_id),
                missing = character(), corrupted = character()))
  }
  missing <- character()
  corrupted <- character()
  for (f in mf$files) {
    fp <- file.path(analysis_dir, f$path)
    if (!file.exists(fp)) {
      missing <- c(missing, f$path)
    } else if (!identical(sha256_file(fp), f$sha256)) {
      corrupted <- c(corrupted, f$path)
    }
  }
  ok <- length(missing) == 0L && length(corrupted) == 0L
  reason <- if (ok) "OK" else paste(c(
    if (length(missing)) paste("відсутні:", paste(missing, collapse = ", ")),
    if (length(corrupted)) paste("змінені/пошкоджені:", paste(corrupted, collapse = ", "))
  ), collapse = "; ")
  list(ok = ok, reason = reason, missing = missing, corrupted = corrupted, manifest = mf)
}

publish_analysis_staging <- function(staging_dir, final_dir, metadata, required_rel_paths,
                                     root = project_root(), publish_pointer = TRUE,
                                     test_mode = FALSE) {
  if (!dir.exists(staging_dir)) stop("Staging-директорія не існує: ", staging_dir, call. = FALSE)
  missing_req <- required_rel_paths[!file.exists(file.path(staging_dir, required_rel_paths))]
  if (length(missing_req) > 0L) {
    stop("У staging-директорії бракує обов'язкових файлів: ", paste(missing_req, collapse = ", "), call. = FALSE)
  }
  empty_req <- required_rel_paths[file.size(file.path(staging_dir, required_rel_paths)) <= 0]
  if (length(empty_req) > 0L) {
    stop("Обов'язкові файли порожні: ", paste(empty_req, collapse = ", "), call. = FALSE)
  }

  files <- sort(list.files(staging_dir, recursive = TRUE))
  fl <- lapply(files, function(rel) {
    fp <- file.path(staging_dir, rel)
    list(path = rel, sha256 = sha256_file(fp), bytes = as.integer(file.size(fp)))
  })
  manifest <- metadata
  manifest$files <- fl
  mf_path <- file.path(staging_dir, "analysis_manifest.json")
  writeLines(to_json(manifest, pretty = TRUE), mf_path, useBytes = TRUE)

  if (dir.exists(final_dir)) {
    stop("Цільова директорія аналізу вже існує: ", final_dir, call. = FALSE)
  }
  ensure_dir(dirname(final_dir))
  ok_mv <- file.rename(staging_dir, final_dir)
  if (!isTRUE(ok_mv) || !dir.exists(final_dir)) {
    stop("Не вдалося атомарно перемістити результати аналізу у ", final_dir, call. = FALSE)
  }

  if (!test_mode && isTRUE(publish_pointer)) {
    ptr_dir <- file.path(root, "outputs")
    ensure_dir(ptr_dir)
    ptr_path <- file.path(ptr_dir, "published_research.json")
    tmp_ptr <- paste0(ptr_path, ".tmp.", Sys.getpid())
    rel_dir <- if (startsWith(normalizePath(final_dir, winslash = "/"),
                              paste0(normalizePath(root, winslash = "/"), "/"))) {
      substring(normalizePath(final_dir, winslash = "/"),
                nchar(normalizePath(root, winslash = "/")) + 2L)
    } else final_dir
    ptr <- list(
      published_utc = utc_iso(),
      snapshot_id = manifest$snapshot_id,
      analysis_run_id = manifest$analysis_run_id,
      research_dir = rel_dir,
      analysis_manifest_sha256 = sha256_file(file.path(final_dir, "analysis_manifest.json")),
      snapshot_manifest_sha256 = manifest$snapshot_manifest_sha256,
      protocol_version = manifest$protocol_version,
      protocol_sha256 = manifest$protocol_sha256,
      code_commit = manifest$code_commit
    )
    writeLines(to_json(ptr, pretty = TRUE), tmp_ptr, useBytes = TRUE)
    bak_ptr <- paste0(ptr_path, ".bak.", Sys.getpid())
    had_ptr <- file.exists(ptr_path)
    if (had_ptr && !isTRUE(file.copy(ptr_path, bak_ptr, overwrite = TRUE))) {
      unlink(tmp_ptr)
      stop("Не вдалося створити резервну копію published_research.json", call. = FALSE)
    }
    if (had_ptr) unlink(ptr_path)
    ok_ptr <- file.rename(tmp_ptr, ptr_path)
    if (!isTRUE(ok_ptr)) {
      if (had_ptr && file.exists(bak_ptr)) file.rename(bak_ptr, ptr_path)
      unlink(tmp_ptr)
      stop("Не вдалося атомарно оновити outputs/published_research.json", call. = FALSE)
    }
    if (file.exists(bak_ptr)) unlink(bak_ptr)
  }
  invisible(final_dir)
}

resolve_analysis_dir <- function(root = project_root(), analysis_dir = NULL, snapshot_id = NULL) {
  cand <- analysis_dir
  if (is.null(cand) || !nzchar(cand)) {
    env_ad <- Sys.getenv("STEAM_ANALYSIS_DIR", "")
    if (nzchar(env_ad)) cand <- env_ad
  }
  if (is.null(cand) || !nzchar(cand)) {
    ptr <- find_published_research(root)
    if (!is.null(ptr)) {
      if (is.null(snapshot_id) || identical(ptr$snapshot_id, snapshot_id)) {
        cand <- ptr$resolved_dir
      }
    }
  }
  if ((is.null(cand) || !nzchar(cand)) && !is.null(snapshot_id)) {
    base_s <- file.path(root, "outputs", "research", snapshot_id)
    if (dir.exists(base_s)) {
      runs <- sort(list.dirs(base_s, recursive = FALSE, full.names = TRUE), decreasing = TRUE)
      runs <- runs[!grepl("^\\.staging_", basename(runs))]
      if (length(runs)) cand <- runs[1]
    }
  }
  if (is.null(cand) || !nzchar(cand) || !dir.exists(cand)) return(NULL)
  normalizePath(cand, winslash = "/", mustWork = FALSE)
}

load_published_analysis <- function(root = project_root(), snapshot_id = NULL, analysis_dir = NULL) {
  adir <- resolve_analysis_dir(root, analysis_dir = analysis_dir, snapshot_id = snapshot_id)
  if (is.null(adir)) {
    stop("Не знайдено опублікованого набору результатів аналізу.", call. = FALSE)
  }
  vb <- verify_analysis_bundle(adir, expected_snapshot_id = snapshot_id)
  if (!isTRUE(vb$ok)) {
    stop("Перевірка результатів аналізу не пройдена: ", vb$reason, call. = FALSE)
  }
  tbl <- function(nm) readr::read_csv(file.path(adir, "tables", nm), show_col_types = FALSE)
  kr <- jsonlite::fromJSON(file.path(adir, "metadata", "key_results.json"), simplifyVector = TRUE)
  list(
    analysis_dir = adir,
    manifest = vb$manifest,
    key_results = kr,
    replication = tbl("replication_table4.csv"),
    regression = tbl("regression_models.csv"),
    sample_loss = tbl("regression_sample_loss.csv"),
    price_contrasts = tbl("price_contrasts.csv"),
    h3_contrast = tbl("heterogeneity_h3.csv"),
    diagnostics_summary = tbl("diagnostics_summary.csv"),
    diagnostics_gvif = tbl("diagnostics_gvif.csv"),
    diagnostics_residuals = tbl("diagnostics_residuals.csv"),
    robustness = tbl("robustness_checks.csv"),
    placebo = tbl("placebo_permutations.csv"),
    verdicts = tbl("hypotheses_verdicts.csv"),
    original_vs_us = tbl("original_vs_us.csv"),
    sample_funnel = tbl("sample_funnel.csv"),
    missingness = tbl("missingness.csv")
  )
}
