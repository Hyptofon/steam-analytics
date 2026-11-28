# Допоміжні функції для Shiny Dashboard (відкриття контексту, строга фільтрація, графіки та порожні стани).

dashboard_load_snapshot_list <- function(root) {
  list_research_snapshots(root)
}

dashboard_collection_lock_info <- function(root, collection = "main") {
  ldir <- file.path(root, "data", "raw", collection, "collection.lockdir", "owner.json")
  lp <- file.path(root, "data", "raw", collection, "collection.lock")
  target <- if (file.exists(ldir)) ldir else lp
  if (!file.exists(target)) return(list(locked = FALSE))
  info <- tryCatch(jsonlite::fromJSON(target, simplifyVector = FALSE), error = function(e) NULL)
  pid <- if (!is.null(info)) info$pid else NA_integer_
  alive <- !is.na(pid) && is_pid_running(pid)
  list(locked = alive, pid = pid, stage = if (!is.null(info)) info$stage else NA_character_,
       started_utc = if (!is.null(info)) info$started_utc else NA_character_)
}

dashboard_filter_games <- function(df, genre = "all", price_range = c(0, Inf), year_range = c(1990, 2030),
                                   indie = "all", biz = "all", mode = "all", plat = "all",
                                   include_na = FALSE) {
  if (is.null(df) || nrow(df) == 0L) return(df)
  if (!identical(genre, "all") && genre %in% names(df)) {
    df <- df[df[[genre]] %in% TRUE, , drop = FALSE]
  }
  p_ok <- !is.na(df$price_usd) & df$price_usd >= price_range[1] & df$price_usd <= price_range[2]
  if (isTRUE(include_na)) p_ok <- p_ok | is.na(df$price_usd)
  df <- df[p_ok, , drop = FALSE]

  y_ok <- !is.na(df$release_year) & df$release_year >= year_range[1] & df$release_year <= year_range[2]
  if (isTRUE(include_na)) y_ok <- y_ok | is.na(df$release_year)
  df <- df[y_ok, , drop = FALSE]

  if (identical(indie, "indie")) df <- df[df$genre_indie %in% TRUE, , drop = FALSE]
  if (identical(indie, "non_indie")) df <- df[df$genre_indie %in% FALSE, , drop = FALSE]
  if (!identical(biz, "all")) df <- df[df$price_status %in% biz, , drop = FALSE]
  if (!identical(mode, "all")) df <- df[df$mode_group %in% mode, , drop = FALSE]
  if (identical(plat, "windows")) df <- df[df$platform_windows %in% TRUE, , drop = FALSE]
  if (identical(plat, "mac")) df <- df[df$platform_mac %in% TRUE, , drop = FALSE]
  if (identical(plat, "linux")) df <- df[df$platform_linux %in% TRUE, , drop = FALSE]
  df
}

dashboard_load_matched_research <- function(root, snapshot_id, app_mode = "research") {
  if (is.null(snapshot_id) || !nzchar(snapshot_id)) return(list(ok = FALSE, reason = "Snapshot не обрано."))
  tryCatch({
    if (identical(app_mode, "research")) {
      an <- load_published_analysis(root = root, snapshot_id = snapshot_id,
                                    analysis_dir = NULL, source_mode = "published",
                                    verify_snapshot_chain = TRUE, require_notebooks = TRUE)
    } else {
      env_ad <- Sys.getenv("STEAM_ANALYSIS_DIR", "")
      sm <- if (identical(Sys.getenv("STEAM_TEST_MODE", ""), "1")) "test" else if (nzchar(env_ad)) "candidate" else "published"
      an <- load_published_analysis(root = root, snapshot_id = snapshot_id,
                                    analysis_dir = if (nzchar(env_ad)) env_ad else NULL,
                                    source_mode = sm, verify_snapshot_chain = TRUE, require_notebooks = FALSE)
    }
    list(ok = TRUE, analysis = an)
  }, error = function(e) {
    list(ok = FALSE, reason = conditionMessage(e))
  })
}
