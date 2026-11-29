# Універсальний пошук ігор Steam (AppID, URL, звичайний текст, повна пагінація, cursor, фільтрація типів).
# Не використовує захардкоджених списків ігор чи евристик ключових слів.

SEARCH_COL_ORDER <- c(
  "appid", "name", "type", "developer", "release_year", "current_players",
  "currency", "initial_price", "final_price", "discount_percent",
  "price_state", "in_research_sample", "source", "fetched_utc", "is_stale"
)

parse_steam_query <- function(raw_q) {
  q <- trimws(as.character(raw_q %||% ""))
  if (!nzchar(q)) return(list(kind = "empty", raw = "", appid = NA_integer_, text = ""))

  # Перевірка Steam Store / Steam Index URL: .../app/<id>/...
  m_url <- regexec("https?://[^/]+/app/([0-9]+)", q, ignore.case = TRUE)
  p_url <- regmatches(q, m_url)[[1]]
  if (length(p_url) >= 2L) {
    aid <- suppressWarnings(as.integer(p_url[2]))
    if (!is.na(aid) && aid > 0L) {
      return(list(kind = "appid", raw = q, appid = aid, text = as.character(aid)))
    }
  }

  if (grepl("^[0-9]{1,9}$", q)) {
    aid <- suppressWarnings(as.integer(q))
    if (!is.na(aid) && aid > 0L) {
      return(list(kind = "appid", raw = q, appid = aid, text = q))
    }
  }

  list(kind = "text", raw = q, appid = NA_integer_, text = q)
}

# Ліниве читання компактного каталогу AppID із snapshot/raw/catalog.csv без завантаження зайвих полів.
load_local_catalog_index <- function(root = project_root(), snapshot_dir = NULL, snapshot_games = NULL) {
  base_ids <- if (!is.null(snapshot_games) && nrow(snapshot_games) > 0L) as.integer(snapshot_games$appid) else integer()
  cat_path <- NULL
  if (!is.null(snapshot_dir) && file.exists(file.path(snapshot_dir, "raw", "catalog.csv"))) {
    cat_path <- file.path(snapshot_dir, "raw", "catalog.csv")
  } else if (file.exists(file.path(root, "data", "raw", "main", "catalog.csv"))) {
    cat_path <- file.path(root, "data", "raw", "main", "catalog.csv")
  }

  if (is.null(cat_path)) {
    if (!length(base_ids)) {
      return(data.frame(appid = integer(), name = character(), in_research_sample = logical(), stringsAsFactors = FALSE))
    }
    return(data.frame(
      appid = as.integer(snapshot_games$appid),
      name = as.character(snapshot_games$name),
      in_research_sample = rep(TRUE, nrow(snapshot_games)),
      stringsAsFactors = FALSE
    ))
  }

  cat_df <- readr::read_csv(
    cat_path,
    col_select = dplyr::any_of(c("appid", "name")),
    col_types = readr::cols_only(appid = readr::col_integer(), name = readr::col_character()),
    show_col_types = FALSE
  )
  cat_df <- cat_df[!is.na(cat_df$appid) & !is.na(cat_df$name) & nzchar(cat_df$name), , drop = FALSE]
  cat_df <- cat_df[!duplicated(cat_df$appid), , drop = FALSE]
  cat_df$in_research_sample <- cat_df$appid %in% base_ids
  cat_df
}

project_snapshot_search_rows <- function(df, fetched_utc = NA_character_) {
  if (is.null(df) || nrow(df) == 0L) return(data.frame())
  n <- nrow(df)
  f_scalar <- if (length(fetched_utc) >= 1L) as.character(fetched_utc[1]) else NA_character_
  obs_u <- if ("collected_details_utc" %in% names(df)) as.character(df$collected_details_utc) else rep(f_scalar, n)
  ps_vec <- if ("price_status" %in% names(df)) as.character(df$price_status) else rep(NA_character_, n)
  is_f_vec <- if ("is_free" %in% names(df)) (df$is_free %in% TRUE) else rep(FALSE, n)
  tp_vec <- if ("type" %in% names(df)) as.character(df$type) else rep("game", n)
  dev_vec <- if ("developer_main" %in% names(df)) as.character(df$developer_main) else rep("", n)
  dsc_vec <- if ("discount_percent" %in% names(df)) suppressWarnings(as.integer(df$discount_percent)) else rep(NA_integer_, n)

  data.frame(
    appid = as.integer(df$appid),
    name = as.character(df$name),
    type = ifelse(is.na(tp_vec) | !nzchar(tp_vec), "game", tp_vec),
    developer = ifelse(is.na(dev_vec), "", dev_vec),
    release_year = suppressWarnings(as.integer(format(df$release_date, "%Y"))),
    current_players = suppressWarnings(as.numeric(df$current_players)),
    currency = ifelse((ps_vec %in% c("paid", "free")) | is_f_vec | is.finite(df$price_usd), "USD", NA_character_),
    initial_price = suppressWarnings(as.numeric(df$price_usd)),
    final_price = suppressWarnings(as.numeric(df$price_final_usd)),
    discount_percent = dsc_vec,
    price_state = ifelse(is_f_vec, "free_to_play",
                         ifelse(is.na(df$price_usd), "missing_price", "paid")),
    in_research_sample = TRUE,
    source = "research_sample",
    fetched_utc = obs_u,
    is_stale = FALSE,
    stringsAsFactors = FALSE
  )
}

project_catalog_placeholder_rows <- function(df, currency = NA_character_) {
  if (is.null(df) || nrow(df) == 0L) return(data.frame())
  data.frame(
    appid = as.integer(df$appid),
    name = as.character(df$name),
    type = "unknown",
    developer = "",
    release_year = NA_integer_,
    current_players = NA_real_,
    currency = rep(NA_character_, nrow(df)),
    initial_price = NA_real_,
    final_price = NA_real_,
    discount_percent = NA_integer_,
    price_state = "unknown",
    in_research_sample = isTRUE(df$in_research_sample) | (df$in_research_sample %in% TRUE),
    source = "local_catalog",
    fetched_utc = NA_character_,
    is_stale = FALSE,
    stringsAsFactors = FALSE
  )
}

# Підтягує метадані з вже закешованих /v1/apps/{id} профілів без мережевих запитів (0 квоти).
hydrate_page_from_app_cache <- function(runtime, page_df) {
  if (is.null(page_df) || nrow(page_df) == 0L) return(page_df)
  for (i in seq_len(nrow(page_df))) {
    aid <- page_df$appid[i]
    if (is.na(aid) || aid <= 0L) next
    ck <- intel_cache_key("steamidx", sprintf("/v1/apps/%d", aid), list())
    hit <- intel_cache_get(ck, cache_dir = runtime$cache_dir, ttl_seconds = INTEL_CACHE_TTLS[["app"]], allow_stale = TRUE)
    if (isTRUE(hit$hit) && !is.null(hit$data$data)) {
      d <- hit$data$data
      if (identical(page_df$type[i], "unknown") && !is.null(d$type) && nzchar(as.character(d$type))) {
        page_df$type[i] <- as.character(d$type)
      }
      if ((is.na(page_df$developer[i]) || !nzchar(page_df$developer[i])) && length(d$developers)) {
        page_df$developer[i] <- paste(as.character(unlist(d$developers)), collapse = ", ")
      }
      if (is.na(page_df$release_year[i]) && !is.null(d$releaseDate) && nzchar(as.character(d$releaseDate))) {
        page_df$release_year[i] <- suppressWarnings(as.integer(substr(as.character(d$releaseDate), 1L, 4L)))
      }
    }
  }
  page_df
}

# Дотягує тип, ціну, знижку та онлайн для видимих рядків local_catalog поточної сторінки (1 кешований batch-запит).
enrich_search_page_steamidx <- function(runtime, page_df, currency = "USD") {
  if (is.null(page_df) || nrow(page_df) == 0L) return(page_df)

  loc_idx <- which(page_df$source == "local_catalog" & !is.na(page_df$appid) & page_df$appid > 0L)
  if (length(loc_idx)) {
    need_ids <- utils::head(unique(as.integer(page_df$appid[loc_idx])), 20L)
    b_res <- steamidx_batch_apps(runtime, need_ids, currency = currency)
    if (isTRUE(b_res$ok) && !is.null(b_res$df) && nrow(b_res$df) > 0L) {
      bd <- b_res$df
      for (k in seq_len(nrow(bd))) {
        aid <- bd$appid[k]
        m <- which(page_df$appid == aid)
        if (!length(m)) next
        if (nzchar(bd$name[k])) page_df$name[m] <- bd$name[k]
        if (nzchar(bd$type[k])) page_df$type[m] <- bd$type[k]
        page_df$current_players[m] <- bd$current_players[k]
        page_df$currency[m] <- bd$currency[k]
        page_df$initial_price[m] <- bd$initial_price[k]
        page_df$final_price[m] <- bd$final_price[k]
        page_df$discount_percent[m] <- bd$discount_percent[k]
        page_df$price_state[m] <- bd$price_state[k]
        page_df$source[m] <- "steamidx"
        page_df$fetched_utc[m] <- bd$fetched_utc[k] %||% b_res$fetched_utc
        page_df$is_stale[m] <- isTRUE(b_res$is_stale)
      }
    }
  }

  hydrate_page_from_app_cache(runtime, page_df)
}

# Повертає компактний індекс фактично закешованих поза-вибіркових елементів (без ліміту 500 і без сканування 200k).
list_cached_outside_by_type <- function(runtime, base_ids, type_filter = "all", currency = "USD") {
  cdir <- runtime$cache_dir
  if (is.null(cdir) || !dir.exists(cdir)) return(data.frame())
  files <- list.files(cdir, pattern = "\\.rds$", full.names = TRUE)
  if (!length(files)) return(data.frame())

  now_ep <- as.numeric(Sys.time())
  app_ttl <- as.numeric(if (exists("INTEL_CACHE_TTLS", inherits = TRUE)) (INTEL_CACHE_TTLS[["app"]] %||% 21600) else 21600)
  rows <- list()
  for (fp in files) {
    rec <- tryCatch(readRDS(fp), error = function(e) NULL)
    if (is.null(rec) || !is.list(rec) || is.null(rec$data)) next
    ep <- as.character(rec$endpoint %||% "")
    if (identical(rec$provider, "steamidx") && grepl("^/v1/apps/[0-9]+$", ep)) {
      d <- rec$data$data
      if (is.null(d) || is.null(d$appId)) next
      aid <- suppressWarnings(as.integer(d$appId))
      if (is.na(aid) || aid <= 0L || (aid %in% base_ids)) next
      tp <- as.character(d$type %||% "unknown")
      if (!identical(type_filter, "all") && !identical(tolower(tp), tolower(type_filter))) next
      f_ep <- suppressWarnings(as.numeric(rec$fetched_epoch %||% NA_real_))
      stale_flag <- !(is.finite(f_ep) && (now_ep - f_ep) <= app_ttl)
      pl <- d$players %||% list()
      rows[[length(rows) + 1L]] <- data.frame(
        appid = aid,
        name = as.character(d$name %||% paste("App", aid)),
        type = tp,
        developer = if (length(d$developers)) paste(as.character(unlist(d$developers)), collapse = ", ") else "",
        release_year = if (!is.null(d$releaseDate) && nzchar(as.character(d$releaseDate))) suppressWarnings(as.integer(substr(as.character(d$releaseDate), 1L, 4L))) else NA_integer_,
        current_players = suppressWarnings(as.numeric(pl$current %||% NA_real_)),
        currency = if (isTRUE(d$isFree)) toupper(currency) else NA_character_,
        initial_price = if (isTRUE(d$isFree)) 0 else NA_real_,
        final_price = if (isTRUE(d$isFree)) 0 else NA_real_,
        discount_percent = if (isTRUE(d$isFree)) 0L else NA_integer_,
        price_state = if (isTRUE(d$isFree)) "free_to_play" else "unknown",
        in_research_sample = FALSE,
        source = "steamidx",
        fetched_utc = as.character(rec$fetched_utc %||% NA_character_),
        is_stale = stale_flag,
        stringsAsFactors = FALSE
      )
    }
  }
  out <- if (length(rows)) do.call(rbind, rows) else data.frame()
  if (nrow(out) > 0L) {
    out <- out[order(-ifelse(is.na(out$current_players), -1, out$current_players), out$appid), , drop = FALSE]
    out <- out[!duplicated(out$appid), , drop = FALSE]
    rownames(out) <- NULL
  }
  out
}

# Підтримка послідовної віддаленої пагінації /v1/search із TTL, обмеженням числа сесій та відновленням після помилки.
fetch_remote_search_pages <- function(runtime, query_text, currency = "USD", target_min_items = 50L,
                                      max_extra_pages = 1L, session_ttl_sec = 600, max_sessions = 40L) {
  if (is.null(runtime$search_sessions)) runtime$search_sessions <- new.env(parent = emptyenv())
  skey <- sha256_text(paste(query_text, toupper(currency), sep = "::"))
  now_ep <- as.numeric(Sys.time())

  st <- if (exists(skey, envir = runtime$search_sessions, inherits = FALSE)) {
    cand <- get(skey, envir = runtime$search_sessions, inherits = FALSE)
    if (is.finite(cand$fetched_epoch %||% NA_real_) && (now_ep - cand$fetched_epoch) <= session_ttl_sec) cand else NULL
  } else NULL

  if (is.null(st)) {
    st <- list(
      items = data.frame(), next_cursor = NULL, seen_cursors = character(0),
      initialized = FALSE, source = "steamidx", status = "ok", message = NULL,
      fetched_utc = NA_character_, fetched_epoch = now_ep, last_access_epoch = now_ep, is_stale = FALSE
    )
  } else {
    st$last_access_epoch <- now_ep
  }

  if (!isTRUE(st$initialized)) {
    r1 <- steamidx_search(runtime, query_text, currency = currency, limit = 50L, cursor = NULL)
    st$source <- r1$source %||% "steamidx"
    st$status <- r1$status
    st$message <- r1$message
    st$fetched_utc <- r1$fetched_utc
    st$fetched_epoch <- now_ep
    st$is_stale <- isTRUE(r1$is_stale)
    if (isTRUE(r1$ok)) {
      # Лише успішний запит переводить сесію в initialized = TRUE; при помилці повтор дозволений!
      st$initialized <- TRUE
      st$items <- r1$items[!duplicated(r1$items$appid), , drop = FALSE]
      st$next_cursor <- r1$next_cursor
    }
  } else {
    pulls <- 0L
    while (nrow(st$items) < target_min_items && !is.null(st$next_cursor) && nzchar(st$next_cursor) && pulls < max_extra_pages) {
      cur_tok <- st$next_cursor
      if (cur_tok %in% st$seen_cursors) {
        st$next_cursor <- NULL
        break
      }
      pulls <- pulls + 1L

      rk <- steamidx_search(runtime, query_text, currency = currency, limit = 50L, cursor = cur_tok)
      st$status <- rk$status
      st$message <- rk$message
      st$fetched_utc <- rk$fetched_utc %||% st$fetched_utc
      st$is_stale <- st$is_stale || isTRUE(rk$is_stale)
      if (!isTRUE(rk$ok)) {
        # Зберігаємо вже отримані сторінки і не зациклюємо cursor при тимчасовій помилці
        break
      }
      st$seen_cursors <- c(st$seen_cursors, cur_tok)
      if (nrow(rk$items) > 0L) {
        new_rows <- rk$items[!(rk$items$appid %in% st$items$appid), , drop = FALSE]
        if (nrow(new_rows) > 0L) st$items <- rbind(st$items, new_rows)
      }
      nxt <- rk$next_cursor
      if (is.null(nxt) || !nzchar(nxt) || identical(nxt, cur_tok) || (nxt %in% st$seen_cursors)) {
        st$next_cursor <- NULL
        break
      }
      st$next_cursor <- nxt
      if (nrow(rk$items) == 0L) break
    }
  }

  assign(skey, st, envir = runtime$search_sessions)

  # Обмежуємо кількість активних пошукових сесій у пам'яті (видаляємо найдавнішу)
  skeys <- ls(runtime$search_sessions, all.names = TRUE)
  if (length(skeys) > max_sessions) {
    acc <- vapply(skeys, function(k) {
      rec <- get(k, envir = runtime$search_sessions, inherits = FALSE)
      as.numeric(rec$last_access_epoch %||% rec$fetched_epoch %||% 0)
    }, numeric(1))
    rm_k <- names(sort(acc))[seq_len(length(skeys) - max_sessions)]
    rm(list = rm_k, envir = runtime$search_sessions)
  }

  st
}

# Універсальний пошук по локальному каталогу + Steam Index + резервному Steam API за AppID/URL.
search_steam_catalog <- function(runtime, query, snapshot_games = NULL, catalog_df = NULL,
                                 type_filter = "all", scope_filter = "all",
                                 currency = "USD", page = 1L, page_size = 20L) {
  parsed <- parse_steam_query(query)
  base_ids <- if (!is.null(snapshot_games) && nrow(snapshot_games) > 0L) as.integer(snapshot_games$appid) else integer()
  psize <- max(1L, as.integer(page_size))
  cur_page_req <- max(1L, as.integer(page))
  api_status <- list(used_remote = FALSE, source = "local", status = "ok", message = NULL,
                     has_more_remote = FALSE, coverage_note = NULL)

  rows_list <- list()

  # 1. Порожній запит: чесна робота без жодних захардкоджених списків ігор чи ключових слів
  if (identical(parsed$kind, "empty")) {
    snap_ord <- if (!is.null(snapshot_games) && nrow(snapshot_games) > 0L) {
      s <- snapshot_games[order(-ifelse(is.na(snapshot_games$total_reviews), -1, snapshot_games$total_reviews), snapshot_games$appid), , drop = FALSE]
      if (!identical(type_filter, "all")) {
        s <- s[tolower(as.character(s$type %||% "game")) == tolower(type_filter), , drop = FALSE]
      }
      s
    } else data.frame()

    if (identical(scope_filter, "research_only")) {
      total_n <- nrow(snap_ord)
      n_pages <- max(1L, as.integer(ceiling(total_n / psize)))
      cur_page <- min(cur_page_req, n_pages)
      page_df <- if (total_n > 0L) {
        i1 <- (cur_page - 1L) * psize + 1L
        i2 <- min(total_n, cur_page * psize)
        project_snapshot_search_rows(snap_ord[i1:i2, , drop = FALSE])
      } else data.frame()
      return(list(
        query_kind = parsed$kind, total_matches = total_n, page = cur_page, total_pages = n_pages,
        items = page_df, all_items = page_df, api = api_status
      ))
    }

    out_cat <- if (!is.null(catalog_df) && nrow(catalog_df) > 0L) {
      catalog_df[!(catalog_df$in_research_sample %in% TRUE), , drop = FALSE]
    } else data.frame()

    if (identical(scope_filter, "outside_only")) {
      if (!identical(type_filter, "all")) {
        cand_df <- list_cached_outside_by_type(runtime, base_ids, type_filter = type_filter, currency = currency)
        api_status$coverage_note <- sprintf(
          "Локальний індекс каталогу (%s позицій поза вибіркою) не містить поля типу (type = unknown). Показано %d фактично закешованих позицій із типом '%s'; для пошуку по всьому Steam введіть назву.",
          format(nrow(out_cat), big.mark = " ", trim = TRUE), nrow(cand_df), type_filter
        )
        total_n <- nrow(cand_df)
        n_pages <- max(1L, as.integer(ceiling(total_n / psize)))
        cur_page <- min(cur_page_req, n_pages)
        page_df <- if (total_n > 0L) {
          i1 <- (cur_page - 1L) * psize + 1L
          i2 <- min(total_n, cur_page * psize)
          cand_df[i1:i2, , drop = FALSE]
        } else data.frame()
        return(list(
          query_kind = parsed$kind, total_matches = total_n, page = cur_page, total_pages = n_pages,
          items = page_df, all_items = page_df, api = api_status
        ))
      }

      total_n <- nrow(out_cat)
      n_pages <- max(1L, as.integer(ceiling(total_n / psize)))
      cur_page <- min(cur_page_req, n_pages)
      page_df <- if (total_n > 0L) {
        i1 <- (cur_page - 1L) * psize + 1L
        i2 <- min(total_n, cur_page * psize)
        raw_p <- project_catalog_placeholder_rows(out_cat[i1:i2, , drop = FALSE])
        api_status$used_remote <- steamidx_has_key()
        api_status$source <- if (steamidx_has_key()) "steamidx+local_catalog" else "local_catalog"
        enrich_search_page_steamidx(runtime, raw_p, currency = currency)
      } else data.frame()
      return(list(
        query_kind = parsed$kind, total_matches = total_n, page = cur_page, total_pages = n_pages,
        items = page_df, all_items = page_df, api = api_status
      ))
    }

    # scope_filter == "all" при порожньому запиті:
    # Усі релевантні позиції вибірки + або увесь зовнішній каталог (type=all), або фактично закешовані зовнішні записи (type!=all)
    cached_ext <- if (!identical(type_filter, "all")) {
      list_cached_outside_by_type(runtime, base_ids, type_filter = type_filter, currency = currency)
    } else data.frame()

    if (!identical(type_filter, "all") && nrow(out_cat) > 0L) {
      api_status$coverage_note <- sprintf(
        "Для неперевіреного зовнішнього каталогу (%s позицій поза 10k) тип застосунку невідомий (type = unknown). Показано: %s з наукової вибірки та %d із кешу із типом '%s'. Введіть текст запиту для пошуку по всьому Steam.",
        format(nrow(out_cat), big.mark = " ", trim = TRUE),
        format(nrow(snap_ord), big.mark = " ", trim = TRUE),
        nrow(cached_ext), type_filter
      )
    }

    n_snap <- nrow(snap_ord)
    use_raw_out <- identical(type_filter, "all") && nrow(out_cat) > 0L
    ext_n <- if (use_raw_out) nrow(out_cat) else nrow(cached_ext)
    total_n <- n_snap + ext_n
    n_pages <- max(1L, as.integer(ceiling(total_n / psize)))
    cur_page <- min(cur_page_req, n_pages)
    page_df <- if (total_n > 0L) {
      i1 <- (cur_page - 1L) * psize + 1L
      i2 <- min(total_n, cur_page * psize)
      parts <- list()
      if (i1 <= n_snap && n_snap > 0L) {
        parts[[length(parts) + 1L]] <- project_snapshot_search_rows(snap_ord[i1:min(i2, n_snap), , drop = FALSE])
      }
      if (ext_n > 0L && i2 > n_snap) {
        c1 <- max(1L, i1 - n_snap)
        c2 <- i2 - n_snap
        if (use_raw_out) {
          parts[[length(parts) + 1L]] <- project_catalog_placeholder_rows(out_cat[c1:c2, , drop = FALSE])
        } else {
          parts[[length(parts) + 1L]] <- cached_ext[c1:c2, , drop = FALSE]
        }
      }
      res_p <- do.call(rbind, parts)
      rownames(res_p) <- NULL
      if (any(res_p$source == "local_catalog")) {
        api_status$used_remote <- steamidx_has_key()
      }
      enrich_search_page_steamidx(runtime, res_p, currency = currency)
    } else data.frame()

    return(list(
      query_kind = parsed$kind, total_matches = total_n, page = cur_page, total_pages = n_pages,
      items = page_df, all_items = page_df, api = api_status
    ))
  } else if (identical(parsed$kind, "appid")) {
    # 2. Прямий пошук за AppID або URL: без підміни валюти чи цінника
    aid <- parsed$appid
    in_sample <- aid %in% base_ids
    api_status$used_remote <- TRUE

    prof_res <- steamidx_app_details(runtime, aid)
    if (!isTRUE(prof_res$ok)) {
      prof_res <- steam_live_fetch_profile(runtime, aid)
    }
    if (isTRUE(prof_res$ok)) {
      pr <- prof_res$profile
      api_status$source <- prof_res$source
      api_status$status <- prof_res$status
      cp_df <- if (identical(prof_res$source, "steamidx")) {
        r_p <- steamidx_current_prices(runtime, aid, currencies = currency)
        if (isTRUE(r_p$ok)) r_p$df else data.frame()
      } else {
        prof_res$prices_df %||% data.frame()
      }

      has_price_row <- nrow(cp_df) > 0L
      actual_cur <- if (has_price_row && !is.na(cp_df$currency[1]) && nzchar(cp_df$currency[1])) {
        as.character(cp_df$currency[1])
      } else if (isTRUE(pr$is_free)) {
        toupper(currency)
      } else {
        NA_character_
      }
      if (has_price_row && !is.na(actual_cur) && !identical(toupper(actual_cur), toupper(currency))) {
        api_status$coverage_note <- sprintf(
          "Запитана валюта %s недоступна у резервному провайдері; показано фактичну валюту джерела (%s) без підміни.",
          toupper(currency), actual_cur
        )
      }

      ini_p <- if (has_price_row) cp_df$initial_price[1] else if (isTRUE(pr$is_free)) 0 else NA_real_
      fin_p <- if (has_price_row) cp_df$final_price[1] else if (isTRUE(pr$is_free)) 0 else NA_real_
      disc_p <- if (has_price_row) cp_df$discount_percent[1] else if (isTRUE(pr$is_free)) 0L else NA_integer_
      p_st <- if (has_price_row) cp_df$price_state[1] else if (isTRUE(pr$is_free)) "free_to_play" else "missing_price"

      rows_list[[1L]] <- data.frame(
        appid = aid,
        name = pr$name,
        type = pr$type %||% "unknown",
        developer = paste(pr$developers %||% character(0), collapse = ", "),
        release_year = suppressWarnings(as.integer(substr(pr$release_date %||% "", 1L, 4L))),
        current_players = pr$current_players,
        currency = actual_cur,
        initial_price = ini_p,
        final_price = fin_p,
        discount_percent = disc_p,
        price_state = p_st,
        in_research_sample = in_sample,
        source = prof_res$source,
        fetched_utc = prof_res$fetched_utc %||% NA_character_,
        is_stale = isTRUE(prof_res$is_stale),
        stringsAsFactors = FALSE
      )
    } else {
      api_status$status <- prof_res$status
      api_status$message <- prof_res$message
      if (in_sample) {
        s_row <- snapshot_games[snapshot_games$appid == aid, , drop = FALSE][1, , drop = FALSE]
        rows_list[[1L]] <- project_snapshot_search_rows(s_row)
      }
    }
  } else {
    # 3. Текстовий пошук: звичайний текст (fixed = TRUE), без обрізання на 60 і з курсорною пагінацією API
    q_txt <- parsed$text
    q_low <- tolower(q_txt)

    if (!identical(scope_filter, "research_only")) {
      api_status$used_remote <- TRUE
      target_cnt <- cur_page_req * psize
      rem <- fetch_remote_search_pages(runtime, q_txt, currency = currency, target_min_items = target_cnt)
      api_status$source <- rem$source %||% "steamidx"
      api_status$status <- rem$status
      api_status$message <- rem$message
      api_status$has_more_remote <- !is.null(rem$next_cursor) && nzchar(rem$next_cursor)
      if (nrow(rem$items) > 0L) {
        it <- rem$items
        it$in_research_sample <- it$appid %in% base_ids
        it$is_stale <- isTRUE(rem$is_stale)
        rows_list[[length(rows_list) + 1L]] <- it[, SEARCH_COL_ORDER, drop = FALSE]
      }
    }

    # Повні збіги в 10k-вибірці (без ліміту 60 і без regex)
    if (!identical(scope_filter, "outside_only") && !is.null(snapshot_games) && nrow(snapshot_games) > 0L) {
      idx_s <- which(grepl(q_low, tolower(as.character(snapshot_games$name)), fixed = TRUE))
      if (length(idx_s)) {
        rows_list[[length(rows_list) + 1L]] <- project_snapshot_search_rows(snapshot_games[idx_s, , drop = FALSE])
      }
    }

    # Повні збіги в локальному каталозі AppID (без ліміту 60 і без regex)
    if (!identical(scope_filter, "research_only") && !is.null(catalog_df) && nrow(catalog_df) > 0L) {
      pool_cat <- if (identical(scope_filter, "outside_only")) {
        catalog_df[!(catalog_df$in_research_sample %in% TRUE), , drop = FALSE]
      } else catalog_df
      idx_c <- which(grepl(q_low, tolower(as.character(pool_cat$name)), fixed = TRUE))
      if (length(idx_c)) {
        rows_list[[length(rows_list) + 1L]] <- project_catalog_placeholder_rows(pool_cat[idx_c, , drop = FALSE])
      }
    }
  }

  combined <- if (length(rows_list)) do.call(rbind, rows_list) else data.frame()
  if (nrow(combined) > 0L) {
    # Стабільний порядок і дедуплікація ДО пагінації: steamidx > steam_api > research_sample > local_catalog
    prio <- ifelse(combined$source == "steamidx", 1L,
            ifelse(combined$source == "steam_api", 2L,
            ifelse(combined$source == "research_sample", 3L, 4L)))
    combined <- combined[order(prio, -ifelse(is.na(combined$current_players), -1, combined$current_players), combined$appid), , drop = FALSE]
    combined <- combined[!duplicated(combined$appid), , drop = FALSE]

    # Підтягуємо закешовані типи перед фільтрацією типу, але ніколи не підмінюємо unknown як game
    if (!identical(type_filter, "all")) {
      combined <- hydrate_page_from_app_cache(runtime, combined)
      if (any(combined$type == "unknown") && !identical(scope_filter, "research_only")) {
        api_status$coverage_note <- "Локальні неперевірені записи каталогу з типом 'unknown' не включаються у вузький фільтр типу без метаданих API."
      }
      combined <- combined[tolower(combined$type) == tolower(type_filter), , drop = FALSE]
    }
    if (identical(scope_filter, "research_only")) {
      combined <- combined[combined$in_research_sample %in% TRUE, , drop = FALSE]
    } else if (identical(scope_filter, "outside_only")) {
      combined <- combined[!(combined$in_research_sample %in% TRUE), , drop = FALSE]
    }
    rownames(combined) <- NULL
  }

  total_n <- nrow(combined)
  n_pages <- max(1L, as.integer(ceiling(total_n / psize)))
  cur_page <- min(cur_page_req, n_pages)
  page_df <- if (total_n > 0L) {
    i1 <- (cur_page - 1L) * psize + 1L
    i2 <- min(total_n, cur_page * psize)
    sub_p <- combined[i1:i2, , drop = FALSE]
    if (any(sub_p$source == "local_catalog")) {
      sub_p <- enrich_search_page_steamidx(runtime, sub_p, currency = currency)
    } else {
      sub_p <- hydrate_page_from_app_cache(runtime, sub_p)
    }
    sub_p
  } else combined

  list(
    query_kind = parsed$kind,
    total_matches = total_n,
    page = cur_page,
    total_pages = n_pages,
    has_more_remote = isTRUE(api_status$has_more_remote),
    items = page_df,
    all_items = combined,
    api = api_status
  )
}
