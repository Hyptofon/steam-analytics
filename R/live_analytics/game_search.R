# Універсальний пошук ігор Steam (AppID, URL, назва, частковий збіг, пагінація, фільтрація типів).
# Поєднує швидкий локальний індекс (10k вибірка + catalog.csv) із живим Steam Index Search та Steam API fallback.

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

  # Чистий числовий AppID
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

project_snapshot_search_rows <- function(df) {
  if (is.null(df) || nrow(df) == 0L) return(data.frame())
  data.frame(
    appid = as.integer(df$appid),
    name = as.character(df$name),
    type = as.character(df$type %||% "game"),
    developer = as.character(df$developer_main %||% ""),
    release_year = suppressWarnings(as.integer(format(df$release_date, "%Y"))),
    current_players = suppressWarnings(as.numeric(df$current_players)),
    currency = "USD",
    initial_price = suppressWarnings(as.numeric(df$price_usd)),
    final_price = suppressWarnings(as.numeric(df$price_final_usd)),
    discount_percent = suppressWarnings(as.integer(df$discount_percent %||% 0L)),
    price_state = ifelse(df$is_free %in% TRUE, "free_to_play",
                         ifelse(is.na(df$price_usd), "missing_price", "paid")),
    in_research_sample = TRUE,
    source = "research_sample",
    stringsAsFactors = FALSE
  )
}

project_catalog_placeholder_rows <- function(df, currency = "USD") {
  if (is.null(df) || nrow(df) == 0L) return(data.frame())
  data.frame(
    appid = as.integer(df$appid),
    name = as.character(df$name),
    type = "unknown",
    developer = "",
    release_year = NA_integer_,
    current_players = NA_real_,
    currency = toupper(currency),
    initial_price = NA_real_,
    final_price = NA_real_,
    discount_percent = NA_integer_,
    price_state = "unknown",
    in_research_sample = isTRUE(df$in_research_sample) | (df$in_research_sample %in% TRUE),
    source = "local_catalog",
    stringsAsFactors = FALSE
  )
}

# Дотягує тип, ціну, знижку та онлайн для видимих рядків local_catalog (1 batch-запит)
# та підставляє розробника/рік із локального кешу /v1/apps/{id}, якщо гра вже відкривалась (0 мережевих запитів).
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
      }
    }
  }

  # Дотягуємо developer / release_year із вже закешованих /v1/apps/{id} профілів без зайвих HTTP-запитів
  miss_idx <- which((is.na(page_df$developer) | !nzchar(page_df$developer) | is.na(page_df$release_year)) & !is.na(page_df$appid))
  for (i in miss_idx) {
    aid <- page_df$appid[i]
    ck <- intel_cache_key("steamidx", sprintf("/v1/apps/%d", aid), list())
    hit <- intel_cache_get(ck, cache_dir = runtime$cache_dir, ttl_seconds = INTEL_CACHE_TTLS[["app"]], allow_stale = TRUE)
    if (isTRUE(hit$hit) && !is.null(hit$data$data)) {
      d <- hit$data$data
      if ((!nzchar(page_df$developer[i]) || is.na(page_df$developer[i])) && length(d$developers)) {
        page_df$developer[i] <- paste(as.character(unlist(d$developers)), collapse = ", ")
      }
      if (is.na(page_df$release_year[i]) && !is.null(d$releaseDate) && nzchar(as.character(d$releaseDate))) {
        page_df$release_year[i] <- suppressWarnings(as.integer(substr(as.character(d$releaseDate), 1L, 4L)))
      }
    }
  }

  page_df
}

# Універсальний пошук по локальному каталогу + Steam Index + резервному Steam API за AppID/URL.
search_steam_catalog <- function(runtime, query, snapshot_games = NULL, catalog_df = NULL,
                                 type_filter = "all", scope_filter = "all",
                                 currency = "USD", page = 1L, page_size = 20L) {
  parsed <- parse_steam_query(query)
  base_ids <- if (!is.null(snapshot_games) && nrow(snapshot_games) > 0L) as.integer(snapshot_games$appid) else integer()
  api_status <- list(used_remote = FALSE, source = "local", status = "ok", message = NULL)

  rows_list <- list()

  # 1. Якщо введено порожній запит -> показуємо ПОВНУ вибірку / каталог без штучних обмежень у 100–120 рядків,
  # матеріалізуючи та збагачуючи лише 20 рядків поточної сторінки.
  if (identical(parsed$kind, "empty")) {
    psize <- max(1L, as.integer(page_size))
    snap_ord <- if (!is.null(snapshot_games) && nrow(snapshot_games) > 0L) {
      s <- snapshot_games[order(-ifelse(is.na(snapshot_games$total_reviews), -1, snapshot_games$total_reviews)), , drop = FALSE]
      if (!identical(type_filter, "all")) {
        s <- s[tolower(as.character(s$type %||% "game")) == tolower(type_filter), , drop = FALSE]
      }
      s
    } else data.frame()

    if (identical(scope_filter, "research_only")) {
      total_n <- nrow(snap_ord)
      n_pages <- max(1L, as.integer(ceiling(total_n / psize)))
      cur_page <- max(1L, min(as.integer(page), n_pages))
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

    if (identical(scope_filter, "outside_only") || (!identical(scope_filter, "research_only") && type_filter %in% c("dlc", "demo", "tool"))) {
      if (type_filter %in% c("dlc", "demo", "tool")) {
        hint_q <- switch(type_filter, dlc = "Soundtrack", demo = "Demo", tool = "Dedicated Server", type_filter)
        s_res <- steamidx_search(runtime, hint_q, currency = currency, limit = 40L)
        api_status$used_remote <- TRUE
        api_status$source <- s_res$source %||% "steamidx"
        api_status$status <- s_res$status
        api_status$message <- s_res$message
        feat_df <- if (isTRUE(s_res$ok) && nrow(s_res$items) > 0L) {
          it <- s_res$items
          it$in_research_sample <- it$appid %in% base_ids
          it <- it[tolower(it$type) == tolower(type_filter), , drop = FALSE]
          if (identical(scope_filter, "outside_only")) {
            it <- it[!(it$in_research_sample %in% TRUE), , drop = FALSE]
          }
          it <- it[order(-ifelse(is.na(it$current_players), -1, it$current_players)), , drop = FALSE]
          it[, c(
            "appid", "name", "type", "developer", "release_year", "current_players",
            "currency", "initial_price", "final_price", "discount_percent",
            "price_state", "in_research_sample", "source"
          ), drop = FALSE]
        } else data.frame()

        total_n <- nrow(feat_df)
        n_pages <- max(1L, as.integer(ceiling(total_n / psize)))
        cur_page <- max(1L, min(as.integer(page), n_pages))
        page_df <- if (total_n > 0L) {
          i1 <- (cur_page - 1L) * psize + 1L
          i2 <- min(total_n, cur_page * psize)
          feat_df[i1:i2, , drop = FALSE]
        } else data.frame()

        return(list(
          query_kind = parsed$kind, total_matches = total_n, page = cur_page, total_pages = n_pages,
          items = page_df, all_items = feat_df, api = api_status
        ))
      }

      featured_ids <- c(
        730L, 570L, 1091500L, 1245620L, 271590L, 377160L, 1086940L, 1172470L,
        252490L, 413150L, 292030L, 1145360L, 367520L, 105600L, 892970L, 2358720L,
        1623730L, 553850L, 230410L, 440L, 550L, 620L, 400L, 220L, 240L
      )
      ext_ids <- utils::head(setdiff(featured_ids, base_ids), 20L)
      feat_df <- data.frame()
      if (length(ext_ids) > 0L) {
        b_res <- steamidx_batch_apps(runtime, ext_ids, currency = currency)
        api_status$used_remote <- TRUE
        api_status$source <- "steamidx"
        api_status$status <- b_res$status
        api_status$message <- b_res$message
        if (isTRUE(b_res$ok) && nrow(b_res$df) > 0L) {
          bd <- b_res$df
          feat_df <- data.frame(
            appid = as.integer(bd$appid),
            name = as.character(bd$name),
            type = as.character(bd$type %||% "game"),
            developer = "",
            release_year = NA_integer_,
            current_players = suppressWarnings(as.numeric(bd$current_players)),
            currency = as.character(bd$currency %||% toupper(currency)),
            initial_price = suppressWarnings(as.numeric(bd$initial_price)),
            final_price = suppressWarnings(as.numeric(bd$final_price)),
            discount_percent = suppressWarnings(as.integer(bd$discount_percent %||% 0L)),
            price_state = as.character(bd$price_state %||% "unknown"),
            in_research_sample = FALSE,
            source = "steamidx",
            stringsAsFactors = FALSE
          )
          feat_df <- feat_df[order(-ifelse(is.na(feat_df$current_players), -1, feat_df$current_players)), , drop = FALSE]
          if (!identical(type_filter, "all")) {
            feat_df <- feat_df[tolower(feat_df$type) == tolower(type_filter), , drop = FALSE]
          }
        }
      }
      out_cat <- if (!is.null(catalog_df) && nrow(catalog_df) > 0L && identical(type_filter, "all")) {
        used_f <- if (nrow(feat_df)) feat_df$appid else integer(0)
        catalog_df[!(catalog_df$in_research_sample %in% TRUE) & !(catalog_df$appid %in% used_f), , drop = FALSE]
      } else data.frame()

      n_feat <- nrow(feat_df)
      total_n <- n_feat + nrow(out_cat)
      n_pages <- max(1L, as.integer(ceiling(total_n / psize)))
      cur_page <- max(1L, min(as.integer(page), n_pages))
      page_df <- if (total_n > 0L) {
        i1 <- (cur_page - 1L) * psize + 1L
        i2 <- min(total_n, cur_page * psize)
        parts <- list()
        if (i1 <= n_feat && n_feat > 0L) {
          parts[[length(parts) + 1L]] <- feat_df[i1:min(i2, n_feat), , drop = FALSE]
        }
        if (i2 > n_feat && nrow(out_cat) > 0L) {
          c1 <- max(1L, i1 - n_feat)
          c2 <- i2 - n_feat
          parts[[length(parts) + 1L]] <- project_catalog_placeholder_rows(out_cat[c1:c2, , drop = FALSE], currency = currency)
        }
        res_p <- do.call(rbind, parts)
        rownames(res_p) <- NULL
        enrich_search_page_steamidx(runtime, res_p, currency = currency)
      } else data.frame()

      return(list(
        query_kind = parsed$kind, total_matches = total_n, page = cur_page, total_pages = n_pages,
        items = page_df, all_items = page_df, api = api_status
      ))
    }

    # scope_filter == "all": уся 10k-вибірка впорядкована за відгуками + увесь зовнішній каталог Steam
    out_cat <- if (!is.null(catalog_df) && nrow(catalog_df) > 0L && identical(type_filter, "all")) {
      catalog_df[!(catalog_df$in_research_sample %in% TRUE), , drop = FALSE]
    } else data.frame()
    n_snap <- nrow(snap_ord)
    total_n <- n_snap + nrow(out_cat)
    n_pages <- max(1L, as.integer(ceiling(total_n / psize)))
    cur_page <- max(1L, min(as.integer(page), n_pages))
    page_df <- if (total_n > 0L) {
      i1 <- (cur_page - 1L) * psize + 1L
      i2 <- min(total_n, cur_page * psize)
      parts <- list()
      if (i1 <= n_snap && n_snap > 0L) {
        parts[[length(parts) + 1L]] <- project_snapshot_search_rows(snap_ord[i1:min(i2, n_snap), , drop = FALSE])
      }
      if (i2 > n_snap && nrow(out_cat) > 0L) {
        c1 <- max(1L, i1 - n_snap)
        c2 <- i2 - n_snap
        parts[[length(parts) + 1L]] <- project_catalog_placeholder_rows(out_cat[c1:c2, , drop = FALSE], currency = currency)
      }
      res_p <- do.call(rbind, parts)
      rownames(res_p) <- NULL
      if (any(res_p$source == "local_catalog")) {
        res_p <- enrich_search_page_steamidx(runtime, res_p, currency = currency)
      }
      res_p
    } else data.frame()

    return(list(
      query_kind = parsed$kind, total_matches = total_n, page = cur_page, total_pages = n_pages,
      items = page_df, all_items = page_df, api = api_status
    ))
  } else if (identical(parsed$kind, "appid")) {
    # 2. Прямий пошук за AppID або URL: спочатку локально, далі Steam Index / Steam API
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
      } else prof_res$prices_df %||% data.frame()

      ini_p <- if (nrow(cp_df) > 0L) cp_df$initial_price[1] else if (isTRUE(pr$is_free)) 0 else NA_real_
      fin_p <- if (nrow(cp_df) > 0L) cp_df$final_price[1] else if (isTRUE(pr$is_free)) 0 else NA_real_
      disc_p <- if (nrow(cp_df) > 0L) cp_df$discount_percent[1] else 0L
      p_st <- if (nrow(cp_df) > 0L) cp_df$price_state[1] else if (isTRUE(pr$is_free)) "free_to_play" else "missing_price"

      rows_list[[1L]] <- data.frame(
        appid = aid,
        name = pr$name,
        type = pr$type %||% "unknown",
        developer = paste(pr$developers %||% character(0), collapse = ", "),
        release_year = suppressWarnings(as.integer(substr(pr$release_date %||% "", 1L, 4L))),
        current_players = pr$current_players,
        currency = toupper(currency),
        initial_price = ini_p,
        final_price = fin_p,
        discount_percent = disc_p,
        price_state = p_st,
        in_research_sample = in_sample,
        source = prof_res$source,
        stringsAsFactors = FALSE
      )
    } else {
      api_status$status <- prof_res$status
      api_status$message <- prof_res$message
      if (in_sample) {
        s_row <- snapshot_games[snapshot_games$appid == aid, , drop = FALSE][1, , drop = FALSE]
        rows_list[[1L]] <- data.frame(
          appid = aid, name = s_row$name, type = s_row$type %||% "game",
          developer = s_row$developer_main %||% "",
          release_year = suppressWarnings(as.integer(format(s_row$release_date, "%Y"))),
          current_players = s_row$current_players, currency = "USD",
          initial_price = s_row$price_usd, final_price = s_row$price_final_usd,
          discount_percent = s_row$discount_percent %||% 0L,
          price_state = ifelse(s_row$is_free %in% TRUE, "free_to_play", "paid"),
          in_research_sample = TRUE, source = "research_sample", stringsAsFactors = FALSE
        )
      }
    }
  } else {
    # 3. Текстовий запит: Steam Index Search + локальний індекс (202k catalog + 10k snapshot)
    q_txt <- parsed$text
    if (!identical(scope_filter, "research_only")) {
      api_status$used_remote <- TRUE
      rem <- steamidx_search(runtime, q_txt, currency = currency, limit = 40L)
      api_status$source <- rem$source %||% "steamidx"
      api_status$status <- rem$status
      api_status$message <- rem$message
      if (isTRUE(rem$ok) && nrow(rem$items) > 0L) {
        it <- rem$items
        it$in_research_sample <- it$appid %in% base_ids
        rows_list[[length(rows_list) + 1L]] <- it[, c(
          "appid", "name", "type", "developer", "release_year", "current_players",
          "currency", "initial_price", "final_price", "discount_percent",
          "price_state", "in_research_sample", "source"
        ), drop = FALSE]
      }
    }

    # Зіставлення з 10k snapshot (пропускаємо, якщо обрано "Лише поза вибіркою")
    if (!identical(scope_filter, "outside_only") && !is.null(snapshot_games) && nrow(snapshot_games) > 0L) {
      idx_s <- which(grepl(q_txt, snapshot_games$name, ignore.case = TRUE, fixed = FALSE))
      if (length(idx_s)) {
        sub_s <- utils::head(snapshot_games[idx_s, , drop = FALSE], 60L)
        rows_list[[length(rows_list) + 1L]] <- data.frame(
          appid = as.integer(sub_s$appid),
          name = as.character(sub_s$name),
          type = as.character(sub_s$type %||% "game"),
          developer = as.character(sub_s$developer_main %||% ""),
          release_year = suppressWarnings(as.integer(format(sub_s$release_date, "%Y"))),
          current_players = suppressWarnings(as.numeric(sub_s$current_players)),
          currency = "USD",
          initial_price = suppressWarnings(as.numeric(sub_s$price_usd)),
          final_price = suppressWarnings(as.numeric(sub_s$price_final_usd)),
          discount_percent = suppressWarnings(as.integer(sub_s$discount_percent %||% 0L)),
          price_state = ifelse(sub_s$is_free %in% TRUE, "free_to_play",
                               ifelse(is.na(sub_s$price_usd), "missing_price", "paid")),
          in_research_sample = TRUE,
          source = "research_sample",
          stringsAsFactors = FALSE
        )
      }
    }

    # Додатковий локальний пошук по повному каталогу AppID (якщо офлайн або потрібні рідкісні ігри поза вибіркою)
    if (!identical(scope_filter, "research_only") && !is.null(catalog_df) && nrow(catalog_df) > 0L) {
      pool_cat <- if (identical(scope_filter, "outside_only")) {
        catalog_df[!(catalog_df$in_research_sample %in% TRUE), , drop = FALSE]
      } else catalog_df
      idx_c <- which(grepl(q_txt, pool_cat$name, ignore.case = TRUE))
      if (length(idx_c)) {
        sub_c <- utils::head(pool_cat[idx_c, , drop = FALSE], 60L)
        rows_list[[length(rows_list) + 1L]] <- data.frame(
          appid = as.integer(sub_c$appid),
          name = as.character(sub_c$name),
          type = "unknown",
          developer = "",
          release_year = NA_integer_,
          current_players = NA_real_,
          currency = toupper(currency),
          initial_price = NA_real_,
          final_price = NA_real_,
          discount_percent = NA_integer_,
          price_state = "unknown",
          in_research_sample = sub_c$in_research_sample,
          source = "local_catalog",
          stringsAsFactors = FALSE
        )
      }
    }
  }

  combined <- if (length(rows_list)) do.call(rbind, rows_list) else data.frame()
  if (nrow(combined) > 0L) {
    # Пріоритет дедуплікації за джерелом: steamidx > research_sample > local_catalog
    prio <- ifelse(combined$source == "steamidx", 1L, ifelse(combined$source == "steam_api", 2L, ifelse(combined$source == "research_sample", 3L, 4L)))
    combined <- combined[order(prio, -ifelse(is.na(combined$current_players), -1, combined$current_players)), , drop = FALSE]
    combined <- combined[!duplicated(combined$appid), , drop = FALSE]

    if (!identical(type_filter, "all")) {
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
  n_pages <- max(1L, as.integer(ceiling(total_n / max(1L, page_size))))
  cur_page <- max(1L, min(as.integer(page), n_pages))
  page_df <- if (total_n > 0L) {
    i1 <- (cur_page - 1L) * page_size + 1L
    i2 <- min(total_n, cur_page * page_size)
    combined[i1:i2, , drop = FALSE]
  } else combined

  if (nrow(page_df) > 0L) {
    page_df <- enrich_search_page_steamidx(runtime, page_df, currency = currency)
  }

  list(
    query_kind = parsed$kind,
    total_matches = total_n,
    page = cur_page,
    total_pages = n_pages,
    items = page_df,
    all_items = combined,
    api = api_status
  )
}
