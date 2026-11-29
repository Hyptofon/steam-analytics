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

capture_git_state <- function(root = project_root()) {
  list(
    commit = if (exists("git_commit_or_unknown", mode = "function")) git_commit_or_unknown(root) else "unknown",
    dirty = git_is_dirty(root)
  )
}

resolve_path_strict <- function(path) {
  if (is.null(path) || !is.character(path) || length(path) != 1L || is.na(path) || !nzchar(trimws(path))) {
    stop("Порожній або некоректний шлях.", call. = FALSE)
  }
  p <- gsub("\\\\", "/", trimws(path))
  is_abs <- startsWith(p, "/") || grepl("^[A-Za-z]:(/|$)", p)
  if (!is_abs) {
    wd <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
    p <- paste0(sub("/+$", "", wd), "/", p)
  }
  if (grepl("^[A-Za-z]:", p)) {
    prefix <- substr(p, 1L, 2L)
    rest <- substring(p, 3L)
    cur <- paste0(prefix, "/")
  } else {
    prefix <- "/"
    rest <- sub("^/+", "", p)
    cur <- "/"
  }
  parts <- strsplit(rest, "/", fixed = TRUE)[[1]]
  for (seg in parts) {
    if (!nzchar(seg) || identical(seg, ".")) next
    if (identical(seg, "..")) {
      if (file.exists(cur) || dir.exists(cur)) {
        cur <- normalizePath(cur, winslash = "/", mustWork = TRUE)
      }
      nxt <- dirname(cur)
      if (nzchar(nxt)) cur <- nxt
      next
    }
    cur <- if (endsWith(cur, "/")) paste0(cur, seg) else paste0(cur, "/", seg)
    if (file.exists(cur) || dir.exists(cur)) {
      cur <- normalizePath(cur, winslash = "/", mustWork = TRUE)
    }
  }
  cur <- sub("/+$", "", cur)
  if (.Platform$OS.type == "windows") tolower(cur) else cur
}

is_same_or_under_path <- function(cand, parent) {
  cand == parent || startsWith(cand, paste0(parent, "/"))
}

validate_notebook_out_dir <- function(work_nb_dir,
                                      root = project_root(),
                                      analysis_dir = NULL,
                                      read_only_bundle = FALSE) {
  raw_parts <- strsplit(gsub("\\\\", "/", trimws(work_nb_dir %||% "")), "/", fixed = TRUE)[[1]]
  if (any(raw_parts == "..")) {
    stop("Заборонений шлях --out-dir містить відносний перехід '..': ", work_nb_dir, call. = FALSE)
  }
  out_real <- resolve_path_strict(work_nb_dir)
  root_real <- resolve_path_strict(root)

  forbidden <- list(
    list(p = file.path(root_real, "notebooks"), lbl = "канонічні notebooks/"),
    list(p = file.path(root_real, "data"), lbl = "data/ (сирі дані та snapshots)"),
    list(p = file.path(root_real, "reports"), lbl = "reports/"),
    list(p = file.path(root_real, "outputs", "published_research.json"), lbl = "published_research.json")
  )
  for (item in forbidden) {
    bp <- resolve_path_strict(item$p)
    if (is_same_or_under_path(out_real, bp) || is_same_or_under_path(bp, out_real)) {
      stop("Заборонений шлях --out-dir: може перезаписати ", item$lbl, " (", work_nb_dir, ").", call. = FALSE)
    }
  }

  res_root_real <- resolve_path_strict(file.path(root_real, "outputs", "research"))
  adir_real <- if (!is.null(analysis_dir) && nzchar(analysis_dir)) resolve_path_strict(analysis_dir) else ""
  adir_is_sealed <- FALSE
  if (nzchar(adir_real) && dir.exists(adir_real)) {
    mf_cand <- file.path(adir_real, "analysis_manifest.json")
    mf_obj <- if (file.exists(mf_cand)) tryCatch(jsonlite::fromJSON(mf_cand, simplifyVector = FALSE), error = function(e) NULL) else NULL
    adir_is_sealed <- file.exists(file.path(adir_real, "SEALED.txt")) ||
      (!is.null(mf_obj) && identical(mf_obj$lifecycle_state, "PUBLISHED"))
  }

  if (isTRUE(read_only_bundle)) {
    if (is_same_or_under_path(out_real, res_root_real) || is_same_or_under_path(res_root_real, out_real)) {
      stop("Заборонений --out-dir у режимі --read-only-bundle: запис усередині outputs/research/ заборонено (",
           work_nb_dir, ").", call. = FALSE)
    }
    if (nzchar(adir_real) && (is_same_or_under_path(out_real, adir_real) || is_same_or_under_path(adir_real, out_real))) {
      stop("Заборонений --out-dir у режимі --read-only-bundle: запис усередині analysis_dir заборонено (",
           work_nb_dir, ").", call. = FALSE)
    }
  } else {
    if (nzchar(adir_real) && isTRUE(adir_is_sealed) &&
        (is_same_or_under_path(out_real, adir_real) || is_same_or_under_path(adir_real, out_real))) {
      stop("Заборонений запис у запечатаний PUBLISHED bundle (використайте --read-only-bundle і --out-dir поза bundle): ",
           work_nb_dir, call. = FALSE)
    }
    if (is_same_or_under_path(out_real, res_root_real) || is_same_or_under_path(res_root_real, out_real)) {
      allowed_sub <- if (nzchar(adir_real)) resolve_path_strict(file.path(adir_real, "executed_notebooks")) else ""
      if (!nzchar(allowed_sub) || !identical(out_real, allowed_sub)) {
        stop("Заборонений --out-dir усередині outputs/research/ поза ізольованою підпапкою executed_notebooks поточного запуску: ",
             work_nb_dir, call. = FALSE)
      }
    }
  }

  anc <- out_real
  repeat {
    if (dir.exists(anc)) {
      mf_a <- file.path(anc, "analysis_manifest.json")
      mf_o <- if (file.exists(mf_a)) tryCatch(jsonlite::fromJSON(mf_a, simplifyVector = FALSE), error = function(e) NULL) else NULL
      if (file.exists(file.path(anc, "SEALED.txt")) || (!is.null(mf_o) && identical(mf_o$lifecycle_state, "PUBLISHED"))) {
        stop("Заборонений запис усередині запечатаної директорії: ", anc, call. = FALSE)
      }
    }
    parent_a <- dirname(anc)
    if (identical(parent_a, anc)) break
    anc <- parent_a
  }

  if (dir.exists(out_real)) {
    existing_nbs <- list.files(out_real, pattern = "\\.ipynb$", full.names = TRUE)
    if (length(existing_nbs) > 0L) {
      stop("Цільова директорія вже містить виконані .ipynb файли інших запусків: ", work_nb_dir, call. = FALSE)
    }
  }
  out_real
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
  bak_path <- paste0(ptr_path, ".bak")
  if (!file.exists(ptr_path) && !file.exists(bak_path)) return(NULL)
  rec <- read_json_recoverable(ptr_path, allow_backup_recovery = TRUE)
  if (!isTRUE(rec$ok) || is.null(rec$data$research_dir)) {
    stop("Файл покажчика outputs/published_research.json пошкоджено і резервна копія недоступна.", call. = FALSE)
  }
  if (isTRUE(rec$recovered)) {
    log_warn("Відновлено outputs/published_research.json із резервної копії після перерваного запису.")
  }
  ptr <- rec$data
  res_dir <- if (is_safe_rel_path(ptr$research_dir)) file.path(root, ptr$research_dir) else ptr$research_dir
  if (!dir.exists(res_dir) && dir.exists(ptr$research_dir)) res_dir <- ptr$research_dir
  ptr$resolved_dir <- normalizePath(res_dir, winslash = "/", mustWork = FALSE)
  ptr
}

# Загальний контракт походження й цілісності snapshot (B1): не довіряє лише is_research_ready.
validate_snapshot_provenance <- function(snap_dir, mf, games = NULL, cfg = NULL, proto = NULL, mode = c("research", "test")) {
  mode <- match.arg(mode)
  if (is.null(mf) || !is.list(mf)) stop("Пошкоджений або відсутній manifest.json snapshot.", call. = FALSE)
  v <- verify_snapshot(snap_dir, require_all_core_files = identical(mode, "research"))
  if (!all(v$ok)) {
    bad_rows <- v[!v$ok, , drop = FALSE]
    stop("Контрольні суми або файли snapshot не пройшли перевірку: ",
         paste(sprintf("%s (%s)", bad_rows$path, bad_rows$detail %||% "mismatch"), collapse = "; "), call. = FALSE)
  }

  if (mode == "research") {
    req_fields <- c("snapshot_id", "snapshot_kind", "is_research_ready", "schema_version",
                    "ledger_schema_version", "protocol_version", "protocol_sha256",
                    "semantic_config_sha256", "catalog_sha256", "sample_order_sha256",
                    "sample", "sources_policy")
    miss_fields <- req_fields[vapply(req_fields, function(k) is.null(mf[[k]]), logical(1))]
    if (length(miss_fields) > 0L) {
      stop("У manifest дослідницького snapshot відсутні обов'язкові метадані: ",
           paste(miss_fields, collapse = ", "), call. = FALSE)
    }
    if (!isTRUE(mf$is_research_ready) || identical(mf$snapshot_kind, "incomplete_technical") ||
        !(mf$snapshot_kind %in% c("complete", "complete_with_documented_missing"))) {
      stop(sprintf("Snapshot '%s' має статус '%s' (is_research_ready=%s) і заборонений у Research Mode.",
                   mf$snapshot_id %||% basename(snap_dir), mf$snapshot_kind %||% "unknown",
                   as.character(isTRUE(mf$is_research_ready))), call. = FALSE)
    }
    if (!is.null(cfg)) {
      if (!identical(as.character(mf$schema_version), as.character(cfg$schema_version))) {
        stop(sprintf("Невідповідність schema_version: snapshot=%s, config=%s", mf$schema_version, cfg$schema_version), call. = FALSE)
      }
      if (exists("LEDGER_SCHEMA_VERSION") && !identical(as.character(mf$ledger_schema_version), as.character(LEDGER_SCHEMA_VERSION))) {
        stop(sprintf("Невідповідність ledger_schema_version: snapshot=%s, очікується=%s",
                     mf$ledger_schema_version, LEDGER_SCHEMA_VERSION), call. = FALSE)
      }
      if (!identical(as.character(mf$semantic_config_sha256), as.character(semantic_config_sha256(cfg)))) {
        stop("Невідповідність semantic_config_sha256 між snapshot та поточним config/collection.yml.", call. = FALSE)
      }
      if (!identical(as.integer(mf$sample$target_valid_games %||% -1L), as.integer(cfg$sampling$target_valid_games))) {
        stop(sprintf("Невідповідність target_valid_games у snapshot (%s != %s).",
                     as.character(mf$sample$target_valid_games), as.character(cfg$sampling$target_valid_games)), call. = FALSE)
      }
    }
    if (!is.null(proto)) {
      if (!isTRUE(proto$ok)) stop("Замок протоколу реплікації не пройдено: ", proto$reason, call. = FALSE)
      snap_pver <- sub("^v", "", as.character(mf$protocol_version %||% ""))
      if (!identical(snap_pver, as.character(proto$version))) {
        stop(sprintf("Невідповідність protocol_version: snapshot=%s, активний протокол=%s", snap_pver, proto$version), call. = FALSE)
      }
      if (!identical(as.character(mf$protocol_sha256), as.character(proto$sha256))) {
        stop(sprintf("Невідповідність protocol_sha256 між snapshot (%s) і замком протоколу (%s).",
                     substr(as.character(mf$protocol_sha256), 1, 10), substr(as.character(proto$sha256), 1, 10)), call. = FALSE)
      }
    }
    if (!isTRUE(mf$sample$target_reached) || isTRUE(mf$sample$stopped_incomplete)) {
      stop("Snapshot має прапорці target_reached=FALSE або stopped_incomplete=TRUE — Research Mode заблоковано.", call. = FALSE)
    }
    mand_src <- unlist(mf$sources_policy$mandatory_sources %||% character())
    if (!all(c("details", "reviews") %in% mand_src)) {
      stop("У sources_policy snapshot відсутні обов'язкові джерела details/reviews.", call. = FALSE)
    }
    opt_src <- unlist(mf$sources_policy$optional_sources %||% character())
    if (!("players" %in% opt_src) || isTRUE(mf$sources_policy$players_required)) {
      stop("Політика джерел snapshot суперечить статусу players як опційного джерела для основного дослідження.", call. = FALSE)
    }
  }

  if (!is.null(games)) {
    if (!is.null(mf$sample$n_rows) && !identical(as.integer(nrow(games)), as.integer(mf$sample$n_rows))) {
      stop(sprintf("Кількість рядків games.csv (%d) не збігається з manifest (%d).",
                   nrow(games), as.integer(mf$sample$n_rows)), call. = FALSE)
    }
    n_base_actual <- sum(games$in_analysis_base %in% TRUE)
    if (!is.null(mf$sample$n_analysis_base) && !identical(as.integer(n_base_actual), as.integer(mf$sample$n_analysis_base))) {
      stop(sprintf("Кількість записів in_analysis_base (%d) не збігається з manifest (%d).",
                   n_base_actual, as.integer(mf$sample$n_analysis_base)), call. = FALSE)
    }
    if (mode == "research" && !is.null(cfg) && n_base_actual < as.integer(cfg$sampling$target_valid_games)) {
      stop(sprintf("Фактична база аналізу snapshot (%d) менша за цільовий поріг (%d).",
                   n_base_actual, as.integer(cfg$sampling$target_valid_games)), call. = FALSE)
    }
  }
  invisible(TRUE)
}

resolve_snapshot_for_bundle <- function(manifest, root = project_root()) {
  if (!is.null(manifest$snapshot_rel_dir) && is_safe_rel_path(manifest$snapshot_rel_dir)) {
    cand_rel <- file.path(root, manifest$snapshot_rel_dir)
    if (dir.exists(cand_rel)) return(normalizePath(cand_rel, winslash = "/", mustWork = TRUE))
  }
  if (!is.null(manifest$snapshot_id) && is_safe_rel_path(manifest$snapshot_id)) {
    cand_id <- file.path(root, "data", "snapshots", manifest$snapshot_id)
    if (dir.exists(cand_id)) return(normalizePath(cand_id, winslash = "/", mustWork = TRUE))
  }
  if (!is.null(manifest$snapshot_dir) && nzchar(manifest$snapshot_dir) && dir.exists(manifest$snapshot_dir)) {
    return(normalizePath(manifest$snapshot_dir, winslash = "/", mustWork = TRUE))
  }
  NULL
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

  games <- read_snapshot_games(snap_resolved, verify = FALSE)
  if (isTRUE(verify) || identical(mode, "research")) {
    validate_snapshot_provenance(snap_resolved, mf, games = games, cfg = cfg,
                                 proto = if (identical(mode, "research") || isTRUE(require_protocol)) proto else NULL,
                                 mode = mode)
  }

  root_norm <- normalizePath(root, winslash = "/", mustWork = TRUE)
  snap_rel <- if (startsWith(snap_resolved, paste0(root_norm, "/"))) {
    substring(snap_resolved, nchar(root_norm) + 2L)
  } else NULL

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
    snapshot_rel_dir = snap_rel,
    snapshot_id = mf$snapshot_id %||% basename(snap_resolved),
    snapshot_manifest_sha256 = sha256_file(mf_path),
    manifest = mf,
    games = games,
    output_root = out_root,
    can_publish = (mode == "research")
  )
}

ANALYSIS_REQUIRED_TABLES <- c(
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

ANALYSIS_POSTHOC_TABLES <- c(
  "tables/posthoc_spec_tests.csv",
  "tables/posthoc_price_curve.csv",
  "tables/posthoc_cluster_summary.csv",
  "tables/posthoc_influential_games.csv",
  "tables/posthoc_f2p_breakdown.csv"
)

EXPECTED_CANONICAL_NOTEBOOKS <- c(
  "00_data_collection.ipynb",
  "01_data_quality.ipynb",
  "02_eda.ipynb",
  "03_replication.ipynb",
  "04_regression.ipynb",
  "05_robustness.ipynb"
)

verify_sealed_manifest_files <- function(analysis_dir, mf) {
  fail_res <- function(reason, missing = character(), corrupted = character(), verified_entries = list()) {
    list(ok = FALSE, reason = reason, missing = missing, corrupted = corrupted, verified_entries = verified_entries)
  }
  rels <- vapply(mf$files, function(f) as.character(f$path %||% ""), character(1))
  if (anyDuplicated(rels) > 0L) {
    return(fail_res("У analysis_manifest.json виявлено дубльовані файли.", corrupted = unique(rels[duplicated(rels)])))
  }
  missing <- character()
  corrupted <- character()
  for (f in mf$files) {
    rel <- as.character(f$path %||% "")
    if (!is_safe_rel_path(rel)) {
      corrupted <- c(corrupted, rel)
      next
    }
    fp <- file.path(analysis_dir, rel)
    if (!file.exists(fp)) {
      missing <- c(missing, rel)
    } else {
      bytes_ok <- is.null(f$bytes) || identical(as.integer(file.size(fp)), as.integer(f$bytes))
      if (!identical(sha256_file(fp), f$sha256) || !bytes_ok) {
        corrupted <- c(corrupted, rel)
      }
    }
  }
  miss_core <- setdiff(ANALYSIS_REQUIRED_TABLES, rels)
  missing <- unique(c(missing, miss_core))
  if (length(missing) > 0L || length(corrupted) > 0L) {
    msg <- paste(c(
      if (length(missing)) paste("відсутні:", paste(missing, collapse = ", ")),
      if (length(corrupted)) paste("пошкоджені/змінені:", paste(corrupted, collapse = ", "))
    ), collapse = "; ")
    return(fail_res(msg, missing = missing, corrupted = corrupted))
  }

  kr <- tryCatch(jsonlite::fromJSON(file.path(analysis_dir, "metadata", "key_results.json"), simplifyVector = TRUE), error = function(e) NULL)
  if (is.null(kr) || !identical(as.character(kr$analysis_run_id), as.character(mf$analysis_run_id)) ||
      !identical(as.character(kr$snapshot_id), as.character(mf$snapshot_id))) {
    return(fail_res("key_results.json пошкоджено або не збігається за run_id / snapshot_id.", corrupted = "metadata/key_results.json"))
  }

  list(ok = TRUE, reason = "OK", missing = character(), corrupted = character(), rels = rels, verified_entries = mf$files)
}

# Перевірка повноти й схем post-hoc артефактів для нових запусків або коли require_posthoc=TRUE (J7).
verify_posthoc_artifacts <- function(analysis_dir, mf, rels) {
  posthoc_st <- mf$stage_status$posthoc %||% NULL
  if (!is.null(posthoc_st) && !identical(posthoc_st, "PASSED")) {
    return(list(ok = FALSE, reason = sprintf("Етап post-hoc діагностик не має статусу PASSED (фактично: %s).", as.character(posthoc_st))))
  }
  miss_ph <- setdiff(ANALYSIS_POSTHOC_TABLES, rels)
  if (length(miss_ph) > 0L) {
    return(list(ok = FALSE, missing = miss_ph,
                reason = paste("У analysis_manifest.json / директорії run бракує post-hoc артефактів:", paste(miss_ph, collapse = ", "))))
  }
  schemas <- list(
    "tables/posthoc_spec_tests.csv" = c("check", "se_type", "status", "p_value"),
    "tables/posthoc_price_curve.csv" = c("P", "price_usd", "y_linear", "y_spline"),
    "tables/posthoc_cluster_summary.csv" = c("n_obs", "n_clusters", "n_named_developers", "n_na_developer_apps"),
    "tables/posthoc_influential_games.csv" = c("appid", "cooks_d", "ratio_to_4n"),
    "tables/posthoc_f2p_breakdown.csv" = c("indie_label", "mode_group", "share_f2p", "median_reviews_f2p", "median_reviews_paid")
  )
  for (rel in names(schemas)) {
    fp <- file.path(analysis_dir, rel)
    if (!file.exists(fp) || file.size(fp) <= 0) {
      return(list(ok = FALSE, missing = rel, reason = paste("Порожній або відсутній post-hoc файл:", rel)))
    }
    df_ph <- tryCatch(readr::read_csv(fp, show_col_types = FALSE), error = function(e) NULL)
    if (is.null(df_ph)) {
      return(list(ok = FALSE, corrupted = rel, reason = paste("Пошкоджений post-hoc файл:", rel)))
    }
    must_have_rows <- !isTRUE(mf$is_test_mode) || !(rel %in% c("tables/posthoc_price_curve.csv", "tables/posthoc_influential_games.csv"))
    if (must_have_rows && nrow(df_ph) == 0L) {
      return(list(ok = FALSE, corrupted = rel, reason = paste("Порожній за рядками post-hoc файл:", rel)))
    }
    miss_cols <- setdiff(schemas[[rel]], names(df_ph))
    if (length(miss_cols) > 0L) {
      return(list(ok = FALSE, corrupted = rel,
                  reason = sprintf("У post-hoc таблиці %s бракує колонок: %s", rel, paste(miss_cols, collapse = ", "))))
    }
  }
  list(ok = TRUE, reason = "OK")
}

# Єдиний спільний контракт перевірки analysis bundle (B2).
verify_analysis_bundle <- function(analysis_dir,
                                   root = project_root(),
                                   expected_snapshot_id = NULL,
                                   expected_run_id = NULL,
                                   expected_mode = NULL,
                                   require_notebooks = FALSE,
                                   require_report = FALSE,
                                   require_stats_passed = NULL,
                                   verify_snapshot_chain = TRUE,
                                   require_posthoc = NULL) {
  fail_res <- function(reason, missing = character(), corrupted = character(), mf = NULL) {
    list(ok = FALSE, reason = reason, missing = missing, corrupted = corrupted, manifest = mf)
  }
  mf_path <- file.path(analysis_dir, "analysis_manifest.json")
  if (!file.exists(mf_path)) {
    return(fail_res("Відсутній analysis_manifest.json", missing = "analysis_manifest.json"))
  }
  mf <- tryCatch(jsonlite::fromJSON(mf_path, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(mf) || !is.list(mf)) {
    return(fail_res("Пошкоджений analysis_manifest.json", corrupted = "analysis_manifest.json"))
  }

  req_meta <- c("analysis_run_id", "snapshot_id", "snapshot_manifest_sha256", "mode",
                "is_test_mode", "schema_version", "protocol_version", "protocol_sha256",
                "code_commit", "lifecycle_state", "stage_status", "files")
  miss_meta <- req_meta[vapply(req_meta, function(k) is.null(mf[[k]]), logical(1))]
  if (length(miss_meta) > 0L) {
    return(fail_res(paste("В analysis_manifest.json відсутні обов'язкові метадані:", paste(miss_meta, collapse = ", ")), mf = mf))
  }
  if (length(mf$files) == 0L) {
    return(fail_res("Порожній перелік files у analysis_manifest.json", mf = mf))
  }

  if (!is.null(expected_snapshot_id) && !identical(mf$snapshot_id, expected_snapshot_id)) {
    return(fail_res(sprintf("Невідповідність snapshot_id: очікувалось '%s', у маніфесті '%s'",
                            expected_snapshot_id, mf$snapshot_id), mf = mf))
  }
  if (!is.null(expected_run_id) && !identical(mf$analysis_run_id, expected_run_id)) {
    return(fail_res(sprintf("Невідповідність analysis_run_id: очікувалось '%s', у маніфесті '%s'",
                            expected_run_id, mf$analysis_run_id), mf = mf))
  }
  if (!is.null(expected_mode)) {
    if (!identical(mf$mode, expected_mode)) {
      return(fail_res(sprintf("Невідповідність режиму bundle: очікувалось '%s', фактично '%s'", expected_mode, mf$mode), mf = mf))
    }
    if (identical(expected_mode, "research") && isTRUE(mf$is_test_mode)) {
      return(fail_res("Виявлено тестові результати (is_test_mode=TRUE) при очікуваному Research Mode!", mf = mf))
    }
    if (identical(expected_mode, "test") && !isTRUE(mf$is_test_mode)) {
      return(fail_res("Очікувався тестовий bundle (is_test_mode=TRUE).", mf = mf))
    }
  }

  # Перевірка цілісності всіх запечатаних файлів маніфесту
  vf <- verify_sealed_manifest_files(analysis_dir, mf)
  if (!isTRUE(vf$ok)) {
    return(fail_res(vf$reason, missing = vf$missing, corrupted = vf$corrupted, mf = mf))
  }
  rels <- vf$rels

  req_stats <- if (is.null(require_stats_passed)) {
    isTRUE(require_report) || isTRUE(require_notebooks) || identical(mf$mode, "research")
  } else isTRUE(require_stats_passed)

  if (identical(mf$stage_status$stats, "FAILED")) {
    return(fail_res("Статистичний етап завершився технічною помилкою (stage_status$stats=FAILED).", mf = mf))
  }
  if (isTRUE(req_stats)) {
    if (!identical(mf$stage_status$snapshot_verified, "PASSED") || !identical(mf$stage_status$stats, "PASSED")) {
      return(fail_res(sprintf("Обов'язковий статистичний етап не має статусу PASSED (snapshot=%s, stats=%s).",
                              mf$stage_status$snapshot_verified %||% "NONE", mf$stage_status$stats %||% "NONE"), mf = mf))
    }
    sub_stages <- intersect(c("replication", "regression", "diagnostics", "robustness", "placebo"), names(mf$stage_status))
    for (ss in sub_stages) {
      val <- mf$stage_status[[ss]]
      if (!identical(val, "PASSED")) {
        return(fail_res(sprintf("Під-етап '%s' не пройшов технічну перевірку (фактично: %s).", ss, as.character(val %||% "NONE")), mf = mf))
      }
    }
  }

  if (isTRUE(require_notebooks)) {
    if (!identical(mf$stage_status$notebooks, "PASSED")) {
      return(fail_res(sprintf("Етап Notebook не має статусу PASSED (фактично: %s).", mf$stage_status$notebooks %||% "NONE"), mf = mf))
    }
    exp_nbs <- paste0("notebooks/", EXPECTED_CANONICAL_NOTEBOOKS)
    miss_nbs <- setdiff(exp_nbs, rels)
    if (length(miss_nbs) > 0L) {
      return(fail_res(paste("У bundle бракує виконаних канонічних Notebook:", paste(miss_nbs, collapse = ", ")),
                      missing = miss_nbs, mf = mf))
    }
  }

  if (isTRUE(require_report)) {
    if (!identical(mf$stage_status$report, "PASSED")) {
      return(fail_res(sprintf("Етап Quarto-звіту не має статусу PASSED (фактично: %s).", mf$stage_status$report %||% "NONE"), mf = mf))
    }
    rep_rel <- as.character(mf$report_file %||% "")
    if (!nzchar(rep_rel) || !is_safe_rel_path(rep_rel) || !startsWith(rep_rel, "report/") || !(rep_rel %in% rels)) {
      return(fail_res("У дослідницькому bundle відсутній запечатаний HTML-звіт (manifest$report_file).", missing = "report/Report.html", mf = mf))
    }
    rep_meta_rel <- "report/report_meta.json"
    if (!(rep_meta_rel %in% rels)) {
      return(fail_res("У bundle відсутній report/report_meta.json.", missing = rep_meta_rel, mf = mf))
    }
    rep_meta <- tryCatch(jsonlite::fromJSON(file.path(analysis_dir, rep_meta_rel), simplifyVector = TRUE), error = function(e) NULL)
    rep_fp <- file.path(analysis_dir, rep_rel)
    if (is.null(rep_meta) || !file.exists(rep_fp) ||
        !identical(as.character(rep_meta$sha256), sha256_file(rep_fp)) ||
        !identical(as.integer(rep_meta$bytes), as.integer(file.size(rep_fp)))) {
      return(fail_res("Метадані report/report_meta.json не збігаються з HTML-файлом звіту в bundle.",
                      corrupted = c(rep_rel, rep_meta_rel), mf = mf))
    }
  }

  if (isTRUE(verify_snapshot_chain)) {
    snap_dir <- resolve_snapshot_for_bundle(mf, root = root)
    if (is.null(snap_dir)) {
      return(fail_res(sprintf("Не знайдено вихідний snapshot '%s' для перевірки ланцюга походження.", mf$snapshot_id), mf = mf))
    }
    snap_mf_p <- file.path(snap_dir, "manifest.json")
    if (!file.exists(snap_mf_p) || !identical(sha256_file(snap_mf_p), mf$snapshot_manifest_sha256)) {
      return(fail_res("Невідповідність snapshot_manifest_sha256 між analysis_manifest та вихідним snapshot.", mf = mf))
    }
    if (identical(mf$mode, "research") && !isTRUE(mf$is_test_mode)) {
      cfg <- load_config(file.path(root, "config", "collection.yml"))
      proto <- verify_protocol_lock(root)
      if (!isTRUE(proto$ok)) {
        return(fail_res(paste("Замок протоколу недійсний:", proto$reason), mf = mf))
      }
      if (!identical(sub("^v", "", as.character(mf$protocol_version)), as.character(proto$version)) ||
          !identical(as.character(mf$protocol_sha256), as.character(proto$sha256))) {
        return(fail_res("Невідповідність protocol_version / protocol_sha256 у analysis bundle.", mf = mf))
      }
      if (!identical(as.character(mf$schema_version), as.character(cfg$schema_version))) {
        return(fail_res("Невідповідність schema_version у analysis bundle.", mf = mf))
      }
      snap_mf <- tryCatch(jsonlite::fromJSON(snap_mf_p, simplifyVector = FALSE), error = function(e) NULL)
      snap_chk <- tryCatch({
        validate_snapshot_provenance(snap_dir, snap_mf, games = NULL, cfg = cfg, proto = proto, mode = "research")
        NULL
      }, error = function(e) conditionMessage(e))
      if (!is.null(snap_chk)) {
        return(fail_res(paste("Ланцюг походження snapshot порушено:", snap_chk), mf = mf))
      }
    }
  }

  if (isTRUE(require_posthoc) || !is.null(mf$stage_status$posthoc)) {
    ph_chk <- verify_posthoc_artifacts(analysis_dir, mf, rels)
    if (!isTRUE(ph_chk$ok)) {
      return(fail_res(ph_chk$reason, missing = ph_chk$missing %||% character(),
                      corrupted = ph_chk$corrupted %||% character(), mf = mf))
    }
  }

  list(ok = TRUE, reason = "OK", missing = character(), corrupted = character(), manifest = mf)
}

write_analysis_manifest <- function(adir, manifest) {
  mf_path <- file.path(adir, "analysis_manifest.json")
  if (file.exists(mf_path)) {
    cur <- tryCatch(jsonlite::fromJSON(mf_path, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(cur) && identical(cur$lifecycle_state, "PUBLISHED")) {
      stop("Заборонено перезаписувати manifest вже опублікованого запуску!", call. = FALSE)
    }
  }
  files <- sort(gsub("\\\\", "/", list.files(adir, recursive = TRUE)))
  files <- files[!grepl("^analysis_manifest\\.json(\\.bak)?$|\\.tmp\\.", files)]
  fl <- lapply(files, function(rel) {
    fp <- file.path(adir, rel)
    list(path = rel, sha256 = sha256_file(fp), bytes = as.integer(file.size(fp)))
  })
  manifest$files <- fl
  atomic_write_text(to_json(manifest, pretty = TRUE), mf_path, keep_backup = TRUE)
  mf_path
}

publish_analysis_staging <- function(staging_dir, final_dir, metadata, required_rel_paths = ANALYSIS_REQUIRED_TABLES,
                                     root = project_root(), publish_pointer = FALSE,
                                     test_mode = FALSE) {
  if (isTRUE(publish_pointer)) {
    stop("Негайна публікація без окремо виконаних Notebook та Quarto-звіту заборонена (B1).", call. = FALSE)
  }
  if (!dir.exists(staging_dir)) stop("Staging-директорія не існує: ", staging_dir, call. = FALSE)
  missing_req <- required_rel_paths[!file.exists(file.path(staging_dir, required_rel_paths))]
  if (length(missing_req) > 0L) {
    stop("У staging-директорії бракує обов'язкових файлів: ", paste(missing_req, collapse = ", "), call. = FALSE)
  }
  empty_req <- required_rel_paths[file.size(file.path(staging_dir, required_rel_paths)) <= 0]
  if (length(empty_req) > 0L) {
    stop("Обов'язкові файли порожні: ", paste(empty_req, collapse = ", "), call. = FALSE)
  }

  manifest <- metadata
  manifest$mode <- manifest$mode %||% if (isTRUE(test_mode)) "test" else "research"
  manifest$is_test_mode <- isTRUE(test_mode)
  manifest$lifecycle_state <- manifest$lifecycle_state %||% "STATS_COMPLETED"
  if (is.null(manifest$stage_status)) {
    manifest$stage_status <- list(
      snapshot_verified = "PASSED",
      stats = "PASSED",
      notebooks = "PENDING",
      report = "PENDING"
    )
  }
  files <- sort(gsub("\\\\", "/", list.files(staging_dir, recursive = TRUE)))
  files <- files[!grepl("\\.bak$|\\.tmp\\.", files)]
  fl <- lapply(files, function(rel) {
    fp <- file.path(staging_dir, rel)
    list(path = rel, sha256 = sha256_file(fp), bytes = as.integer(file.size(fp)))
  })
  manifest$files <- fl
  writeLines(to_json(manifest, pretty = TRUE), file.path(staging_dir, "analysis_manifest.json"), useBytes = TRUE)

  if (dir.exists(final_dir)) {
    stop("Цільова директорія аналізу вже існує: ", final_dir, call. = FALSE)
  }
  ensure_dir(dirname(final_dir))
  ok_mv <- file.rename(staging_dir, final_dir)
  if (!isTRUE(ok_mv) || !dir.exists(final_dir)) {
    stop("Не вдалося атомарно перемістити результати аналізу у ", final_dir, call. = FALSE)
  }
  invisible(final_dir)
}

record_notebooks_completion <- function(analysis_dir, executed_nb_paths, status = "PASSED", root = project_root()) {
  mf_path <- file.path(analysis_dir, "analysis_manifest.json")
  if (!file.exists(mf_path)) stop("Відсутній analysis_manifest.json: ", analysis_dir, call. = FALSE)
  mf <- jsonlite::fromJSON(mf_path, simplifyVector = FALSE)
  if (identical(mf$lifecycle_state, "PUBLISHED") || identical(mf$stage_status$published, "PASSED")) {
    stop("Заборонено змінювати вже опублікований run! Створіть новий analysis_run_id.", call. = FALSE)
  }
  if (identical(mf$stage_status$notebooks, "PASSED") || !identical(mf$lifecycle_state, "STATS_COMPLETED")) {
    stop(sprintf("Етап Notebook не може бути перезаписаний для run у стані '%s'. Створіть новий analysis_run_id.",
                 mf$lifecycle_state %||% "unknown"), call. = FALSE)
  }

  # B3: Спочатку перевіряємо цілісність усіх попередніх запечатаних файлів ДО додавання нових!
  vf <- verify_sealed_manifest_files(analysis_dir, mf)
  if (!isTRUE(vf$ok)) {
    stop("Попередні статистичні артефакти пошкоджено або змінено між етапами (блоковано повторне запечатування): ",
         vf$reason, call. = FALSE)
  }
  if (!identical(mf$stage_status$stats, "PASSED")) {
    stop("Неможливо зафіксувати Notebook: статистичний етап не має статусу PASSED.", call. = FALSE)
  }

  nb_dir <- file.path(analysis_dir, "notebooks")
  ensure_dir(nb_dir)
  copied_rels <- character()
  for (p in executed_nb_paths) {
    if (!file.exists(p) || file.size(p) <= 0) {
      stop("Виконаний Notebook відсутній або порожній: ", p, call. = FALSE)
    }
    dst <- file.path(nb_dir, basename(p))
    if (!isTRUE(file.copy(p, dst, overwrite = TRUE)) || !file.exists(dst)) {
      stop("Не вдалося зберегти виконаний Notebook у bundle: ", basename(p), call. = FALSE)
    }
    copied_rels <- c(copied_rels, paste0("notebooks/", basename(p)))
  }
  miss_exp <- setdiff(paste0("notebooks/", EXPECTED_CANONICAL_NOTEBOOKS), copied_rels)
  if (identical(status, "PASSED") && length(miss_exp) > 0L) {
    stop("Не передано всі 6 канонічних Notebook: ", paste(miss_exp, collapse = ", "), call. = FALSE)
  }

  new_entries <- lapply(sort(unique(copied_rels)), function(rel) {
    fp <- file.path(analysis_dir, rel)
    list(path = rel, sha256 = sha256_file(fp), bytes = as.integer(file.size(fp)))
  })
  mf$stage_status$notebooks <- status
  mf$notebooks_utc <- utc_iso()
  if (identical(status, "PASSED")) {
    mf$lifecycle_state <- "NOTEBOOKS_COMPLETED"
  }
  mf$files <- c(vf$verified_entries, new_entries)
  atomic_write_text(to_json(mf, pretty = TRUE), mf_path, keep_backup = TRUE)
  invisible(mf_path)
}

record_report_completion <- function(analysis_dir, report_path = NULL, status = "PASSED", root = project_root()) {
  mf_path <- file.path(analysis_dir, "analysis_manifest.json")
  if (!file.exists(mf_path)) stop("Відсутній analysis_manifest.json: ", analysis_dir, call. = FALSE)
  mf <- jsonlite::fromJSON(mf_path, simplifyVector = FALSE)
  if (identical(mf$lifecycle_state, "PUBLISHED") || identical(mf$stage_status$published, "PASSED")) {
    stop("Заборонено змінювати вже опублікований run! Створіть новий analysis_run_id.", call. = FALSE)
  }
  if (identical(mf$stage_status$report, "PASSED") || identical(mf$lifecycle_state, "REPORT_COMPLETED")) {
    stop("У цьому run уже зафіксовано HTML-звіт; створіть новий analysis_run_id для повторного запуску.", call. = FALSE)
  }

  # B3: Спочатку перевіряємо цілісність усіх попередніх запечатаних файлів (таблиці + Notebook)!
  vf <- verify_sealed_manifest_files(analysis_dir, mf)
  if (!isTRUE(vf$ok)) {
    stop("Артефакти попередніх етапів пошкоджено або змінено (блоковано запечатування звіту): ",
         vf$reason, call. = FALSE)
  }
  if (!identical(mf$stage_status$stats, "PASSED")) {
    stop("Неможливо зафіксувати звіт: статистичний етап не має статусу PASSED.", call. = FALSE)
  }
  if (!isTRUE(mf$is_test_mode) && !identical(mf$stage_status$notebooks, "PASSED")) {
    stop("У Research Mode неможливо зафіксувати звіт без завершених Notebook 00–05.", call. = FALSE)
  }

  if (!identical(status, "PASSED") || is.null(report_path) || !file.exists(report_path) || file.size(report_path) <= 0) {
    stop("Для фіксації етапу звіту потрібен валідний непустий HTML-файл report_path.", call. = FALSE)
  }

  rep_dir <- file.path(analysis_dir, "report")
  ensure_dir(rep_dir)
  rep_name <- basename(report_path)
  rep_rel <- paste0("report/", rep_name)
  rep_dst <- file.path(rep_dir, rep_name)
  tmp_copy <- paste0(rep_dst, ".tmp.", Sys.getpid())
  if (!isTRUE(file.copy(report_path, tmp_copy, overwrite = TRUE))) {
    unlink(tmp_copy, force = TRUE)
    stop("Не вдалося скопіювати HTML-звіт у директорію run: ", rep_dst, call. = FALSE)
  }
  if (!isTRUE(atomic_replace_file_safe(tmp_copy, rep_dst, keep_backup = FALSE)) || !file.exists(rep_dst)) {
    unlink(tmp_copy, force = TRUE)
    stop("Не вдалося атомарно зберегти HTML-звіт у bundle: ", rep_dst, call. = FALSE)
  }

  rep_meta <- list(
    file = rep_name,
    rel_path = rep_rel,
    sha256 = sha256_file(rep_dst),
    bytes = as.integer(file.size(rep_dst)),
    rendered_utc = utc_iso()
  )
  meta_rel <- "report/report_meta.json"
  atomic_write_text(to_json(rep_meta, pretty = TRUE), file.path(analysis_dir, meta_rel), keep_backup = FALSE)

  new_entries <- lapply(c(rep_rel, meta_rel), function(rel) {
    fp <- file.path(analysis_dir, rel)
    list(path = rel, sha256 = sha256_file(fp), bytes = as.integer(file.size(fp)))
  })
  mf$report_file <- rep_rel
  mf$stage_status$report <- status
  mf$report_utc <- rep_meta$rendered_utc
  mf$lifecycle_state <- "REPORT_COMPLETED"
  mf$files <- c(vf$verified_entries, new_entries)
  atomic_write_text(to_json(mf, pretty = TRUE), mf_path, keep_backup = TRUE)
  invisible(mf_path)
}

promote_published_research <- function(root = project_root(), analysis_dir, require_notebooks = TRUE, require_report = TRUE) {
  if (!isTRUE(require_notebooks) || !isTRUE(require_report)) {
    stop("Публікація дослідження без перевірки виконаних Notebook та HTML-звіту заборонена (B1).", call. = FALSE)
  }
  lock_h <- acquire_dir_lock(file.path(root, "outputs", ".publish.lockdir"), list(stage = "publish"))
  on.exit(release_dir_lock(lock_h), add = TRUE)

  vb <- verify_analysis_bundle(
    analysis_dir = analysis_dir,
    root = root,
    expected_mode = "research",
    require_notebooks = TRUE,
    require_report = TRUE,
    require_stats_passed = TRUE,
    verify_snapshot_chain = TRUE
  )
  if (!isTRUE(vb$ok)) {
    stop("Публікацію заблоковано — candidate run не пройшов перевірку цілісності: ", vb$reason, call. = FALSE)
  }
  if (identical(vb$manifest$lifecycle_state, "PUBLISHED")) {
    stop("Заборонено повторно мутувати вже опублікований run! Створіть новий analysis_run_id.", call. = FALSE)
  }
  if (!identical(vb$manifest$lifecycle_state, "REPORT_COMPLETED")) {
    stop(sprintf("Для публікації потрібен lifecycle_state='REPORT_COMPLETED' (фактично: '%s').",
                 vb$manifest$lifecycle_state %||% "NONE"), call. = FALSE)
  }

  mf <- vb$manifest
  mf$lifecycle_state <- "PUBLISHED"
  mf$stage_status$published <- "PASSED"
  mf$published_utc <- utc_iso()
  mf_path <- file.path(analysis_dir, "analysis_manifest.json")
  atomic_write_text(to_json(mf, pretty = TRUE), mf_path, keep_backup = TRUE)

  norm_adir <- normalizePath(analysis_dir, winslash = "/", mustWork = TRUE)
  norm_root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  rel_dir <- if (startsWith(norm_adir, paste0(norm_root, "/"))) {
    substring(norm_adir, nchar(norm_root) + 2L)
  } else norm_adir

  ptr <- list(
    published_utc = mf$published_utc,
    snapshot_id = mf$snapshot_id,
    analysis_run_id = mf$analysis_run_id,
    research_dir = rel_dir,
    report_file = mf$report_file,
    analysis_manifest_sha256 = sha256_file(mf_path),
    snapshot_manifest_sha256 = mf$snapshot_manifest_sha256,
    protocol_version = mf$protocol_version,
    protocol_sha256 = mf$protocol_sha256,
    schema_version = mf$schema_version,
    code_commit = mf$code_commit,
    lifecycle_state = "PUBLISHED"
  )
  ptr_path <- file.path(root, "outputs", "published_research.json")
  atomic_write_text(to_json(ptr, pretty = TRUE), ptr_path, keep_backup = TRUE)
  invisible(ptr)
}

resolve_analysis_dir <- function(root = project_root(), analysis_dir = NULL, snapshot_id = NULL,
                                 source_mode = c("published", "candidate", "test")) {
  source_mode <- match.arg(source_mode)
  if (source_mode %in% c("candidate", "test")) {
    cand <- analysis_dir
    if (is.null(cand) || !nzchar(cand)) {
      cand <- Sys.getenv("STEAM_ANALYSIS_DIR", "")
    }
    if (is.null(cand) || !nzchar(cand) || !dir.exists(cand)) return(NULL)
    return(normalizePath(cand, winslash = "/", mustWork = FALSE))
  }
  # У published-режимі НІКОЛИ не робиться неявний вибір "останньої" директорії через sort(list.dirs()) (B3)
  ptr <- find_published_research(root)
  if (is.null(ptr)) return(NULL)
  if (!is.null(snapshot_id) && !identical(ptr$snapshot_id, snapshot_id)) return(NULL)
  if (is.null(ptr$resolved_dir) || !dir.exists(ptr$resolved_dir)) return(NULL)
  ptr$resolved_dir
}

load_published_analysis <- function(root = project_root(), snapshot_id = NULL, analysis_dir = NULL,
                                    source_mode = NULL, verify_snapshot_chain = TRUE,
                                    require_notebooks = NULL, require_posthoc = NULL) {
  if (is.null(source_mode)) {
    has_explicit <- (!is.null(analysis_dir) && nzchar(analysis_dir)) || nzchar(Sys.getenv("STEAM_ANALYSIS_DIR", ""))
    source_mode <- if (identical(Sys.getenv("STEAM_TEST_MODE", ""), "1")) {
      "test"
    } else if (has_explicit) {
      "candidate"
    } else {
      "published"
    }
  }
  source_mode <- match.arg(source_mode, c("published", "candidate", "test"))
  adir <- resolve_analysis_dir(root, analysis_dir = analysis_dir, snapshot_id = snapshot_id, source_mode = source_mode)
  if (is.null(adir)) {
    stop("Не знайдено результатів аналізу для режиму '", source_mode, "'.", call. = FALSE)
  }

  req_nb <- if (is.null(require_notebooks)) identical(source_mode, "published") else isTRUE(require_notebooks)
  exp_mode <- if (identical(source_mode, "test")) "test" else "research"
  vb <- verify_analysis_bundle(
    analysis_dir = adir,
    root = root,
    expected_snapshot_id = snapshot_id,
    expected_mode = exp_mode,
    require_notebooks = req_nb,
    verify_snapshot_chain = verify_snapshot_chain,
    require_posthoc = require_posthoc
  )
  if (!isTRUE(vb$ok)) {
    stop("Перевірка результатів аналізу не пройдена: ", vb$reason, call. = FALSE)
  }

  if (identical(source_mode, "published")) {
    ptr <- find_published_research(root)
    mf_sha <- sha256_file(file.path(adir, "analysis_manifest.json"))
    if (is.null(ptr) ||
        !identical(as.character(ptr$analysis_manifest_sha256), as.character(mf_sha)) ||
        !identical(as.character(ptr$analysis_run_id), as.character(vb$manifest$analysis_run_id)) ||
        !identical(as.character(ptr$snapshot_id), as.character(vb$manifest$snapshot_id)) ||
        !identical(as.character(ptr$snapshot_manifest_sha256), as.character(vb$manifest$snapshot_manifest_sha256)) ||
        !identical(as.character(ptr$protocol_version), as.character(vb$manifest$protocol_version)) ||
        !identical(as.character(ptr$protocol_sha256), as.character(vb$manifest$protocol_sha256))) {
      stop("Невідповідність між покажчиком outputs/published_research.json та вмістом опублікованого запуску.", call. = FALSE)
    }
  }

  tbl <- function(nm) readr::read_csv(file.path(adir, "tables", nm), show_col_types = FALSE)
  opt_tbl <- function(nm) {
    p <- file.path(adir, "tables", nm)
    if (file.exists(p)) readr::read_csv(p, show_col_types = FALSE) else data.frame()
  }
  ph_tbl <- if (isTRUE(require_posthoc) || !is.null(vb$manifest$stage_status$posthoc)) tbl else opt_tbl
  kr <- jsonlite::fromJSON(file.path(adir, "metadata", "key_results.json"), simplifyVector = TRUE)
  list(
    analysis_dir = adir,
    source_mode = source_mode,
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
    missingness = tbl("missingness.csv"),
    posthoc_spec_tests = ph_tbl("posthoc_spec_tests.csv"),
    posthoc_price_curve = ph_tbl("posthoc_price_curve.csv"),
    posthoc_cluster_summary = ph_tbl("posthoc_cluster_summary.csv"),
    posthoc_influential = ph_tbl("posthoc_influential_games.csv"),
    posthoc_f2p_breakdown = ph_tbl("posthoc_f2p_breakdown.csv")
  )
}
