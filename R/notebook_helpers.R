# Спільна ініціалізація, охайні HTML-таблиці та безпечні перевірки для Notebook 00–05.
# Кожен Notebook може виконуватися незалежно в чистому R-ядрі (без стану попереднього Notebook).

source(file.path("..", "R", "load_all.R"), encoding = "UTF-8")
source(file.path("..", "R", "chart_theme.R"), encoding = "UTF-8")

nb_init <- function(mode = Sys.getenv("STEAM_NB_MODE", ""), snapshot_dir = NULL, require_analysis = FALSE) {
  options(scipen = 999, repr.plot.width = 9.5, repr.plot.height = 5.4, repr.plot.res = 150)
  root <- project_root("..")
  if (!nzchar(mode)) {
    mode <- if (identical(Sys.getenv("STEAM_TEST_MODE", ""), "1")) "test" else "research"
  }
  ctx <- load_research_context(
    root = root,
    snapshot_dir = snapshot_dir,
    mode = mode,
    require_protocol = identical(mode, "research"),
    verify = TRUE
  )
  env_ad <- Sys.getenv("STEAM_ANALYSIS_DIR", "")
  has_ptr <- !is.null(find_published_research(root))
  an_mode <- if (ctx$is_test_mode) "test" else if (nzchar(env_ad)) "candidate" else "published"

  if (isTRUE(require_analysis)) {
    ctx$analysis <- load_published_analysis(
      root = root,
      snapshot_id = ctx$snapshot_id,
      analysis_dir = if (nzchar(env_ad)) env_ad else NULL,
      source_mode = an_mode,
      require_notebooks = FALSE,
      verify_snapshot_chain = TRUE
    )
  } else if (nzchar(env_ad) || (!ctx$is_test_mode && has_ptr)) {
    # Якщо analysis bundle передано чи опубліковано — перевіряємо суворо (помилка не маскується під NULL)
    ctx$analysis <- load_published_analysis(
      root = root,
      snapshot_id = ctx$snapshot_id,
      analysis_dir = if (nzchar(env_ad)) env_ad else NULL,
      source_mode = an_mode,
      require_notebooks = FALSE,
      verify_snapshot_chain = TRUE
    )
  } else {
    ctx$analysis <- NULL
  }
  banner <- if (ctx$is_test_mode) {
    sprintf("TEST DATA — NOT RESEARCH RESULTS | snapshot: %s | N = %d (база аналізу %d)",
            ctx$snapshot_id, nrow(ctx$games), sum(ctx$games$in_analysis_base %in% TRUE))
  } else {
    sprintf("RESEARCH SNAPSHOT: %s | дата відліку: %s | протокол: %s | N = %d (база аналізу %d)",
            ctx$snapshot_id, ctx$manifest$collection_period$reference_date,
            ctx$protocol$version %||% "v1.0",
            nrow(ctx$games), sum(ctx$games$in_analysis_base %in% TRUE))
  }
  cat(banner, "\n")
  ctx
}

nb_caption <- function(ctx, note = NULL) {
  prefix <- if (isTRUE(ctx$is_test_mode)) {
    paste0("TEST DATA (NOT RESEARCH) | ", ctx$snapshot_id)
  } else {
    paste0("Джерело: Steam API | ", ctx$snapshot_id, " (", ctx$manifest$collection_period$reference_date, ")")
  }
  if (!is.null(note) && nzchar(note)) paste0(prefix, " · ", note) else prefix
}

# Акуратний HTML-вивід таблиць для Jupyter/Quarto без перетворення чисел до округлення вихідних об'єктів.
nb_table <- function(df, caption = NULL, digits = 3L, note = NULL, max_rows = 40L) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) {
    msg <- paste0("<div style='padding:8px 12px;border-left:3px solid #94A3B8;background:#F8FAFC;color:#475569;'>",
                  "Таблиця порожня або недостатньо даних", if (!is.null(caption)) paste0(": ", caption) else "", ".</div>")
    if (requireNamespace("IRdisplay", quietly = TRUE) && isTRUE(getOption("jupyter.in_kernel", FALSE))) {
      IRdisplay::display_html(msg)
    } else {
      cat(caption %||% "Порожня таблиця", "\n")
    }
    return(invisible(df))
  }

  out <- utils::head(df, max_rows)
  is_p_col <- grepl("p_val|^p$|p_holm", names(out), ignore.case = TRUE)
  for (j in seq_along(out)) {
    v <- out[[j]]
    if (is_p_col[j] && is.numeric(v)) {
      out[[j]] <- fmt_pval(v)
    } else if (is.integer(v)) {
      out[[j]] <- fmt_int(v)
    } else if (is.numeric(v)) {
      out[[j]] <- ifelse(is.na(v) | !is.finite(v), "—", formatC(v, format = "f", digits = digits, big.mark = " "))
    } else if (is.logical(v)) {
      out[[j]] <- ifelse(is.na(v), "NA", ifelse(v, "Так", "Ні"))
    } else {
      ch <- as.character(v)
      out[[j]] <- ifelse(is.na(ch) | !nzchar(ch), "—", ch)
    }
  }

  if (requireNamespace("knitr", quietly = TRUE)) {
    k_html <- as.character(knitr::kable(out, format = "html", row.names = FALSE, escape = TRUE,
                                        table.attr = "class='steam-tbl'"))
    css <- paste0(
      "<style>",
      ".steam-wrap{margin:8px 0 14px 0;font-family:system-ui,-apple-system,Segoe UI,Roboto,sans-serif;}",
      ".steam-cap{font-weight:600;color:#0F172A;margin-bottom:6px;font-size:13.5px;}",
      "table.steam-tbl{border-collapse:collapse;width:100%;font-size:12.5px;font-variant-numeric:tabular-nums;}",
      "table.steam-tbl th{background:#F1F5F9;color:#0F172A;text-align:left;padding:6px 10px;border-bottom:2px solid #CBD5E1;}",
      "table.steam-tbl td{padding:5px 10px;border-bottom:1px solid #E2E8F0;color:#1E293B;}",
      "table.steam-tbl tr:nth-child(even) td{background:#F8FAFC;}",
      ".steam-note{font-size:11.5px;color:#475569;margin-top:4px;}",
      "</style>"
    )
    cap_html <- if (!is.null(caption) && nzchar(caption)) sprintf("<div class='steam-cap'>%s</div>", caption) else ""
    trunc_note <- if (nrow(df) > max_rows) sprintf("Показано %d із %d рядків.", max_rows, nrow(df)) else NULL
    full_note <- paste(c(note, trunc_note), collapse = " ")
    note_html <- if (nzchar(full_note)) sprintf("<div class='steam-note'>%s</div>", full_note) else ""
    html <- paste0(css, "<div class='steam-wrap'>", cap_html, k_html, note_html, "</div>")
    if (requireNamespace("IRdisplay", quietly = TRUE) && isTRUE(getOption("jupyter.in_kernel", FALSE))) {
      IRdisplay::display_html(html)
      return(invisible(df))
    }
  }
  print(as.data.frame(out), row.names = FALSE)
  invisible(df)
}

# Безпечний guard перед статистиками/графіками (§14).
nb_has_data <- function(df, cols = NULL, min_n = 1L, require_var_col = NULL) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) < min_n) return(FALSE)
  if (!is.null(cols)) {
    if (!all(cols %in% names(df))) return(FALSE)
    keep <- rep(TRUE, nrow(df))
    for (c in cols) {
      v <- df[[c]]
      ok_c <- !is.na(v)
      if (is.numeric(v)) ok_c <- ok_c & is.finite(v)
      keep <- keep & ok_c
    }
    if (sum(keep) < min_n) return(FALSE)
    df <- df[keep, , drop = FALSE]
  }
  if (!is.null(require_var_col)) {
    for (c in require_var_col) {
      v <- df[[c]]
      v <- v[!is.na(v)]
      if (length(unique(v)) < 2L) return(FALSE)
    }
  }
  TRUE
}

nb_safe_summary <- function(x, label = "var") {
  v <- x[!is.na(x) & is.finite(x)]
  if (!length(v)) {
    return(data.frame(Змінна = label, N = 0L, Середнє = NA_real_, SD = NA_real_,
                      Мін = NA_real_, Медіана = NA_real_, P95 = NA_real_, Макс = NA_real_,
                      stringsAsFactors = FALSE))
  }
  data.frame(
    Змінна = label,
    N = length(v),
    Середнє = mean(v),
    SD = if (length(v) > 1L) stats::sd(v) else NA_real_,
    Мін = min(v),
    Медіана = stats::median(v),
    P95 = unname(stats::quantile(v, 0.95)),
    Макс = max(v),
    stringsAsFactors = FALSE
  )
}
