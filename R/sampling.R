# Відбір: детермінована перестановка впорядкованого каталогу; вибірка = префікс перестановки.
#
# Чому так: (1) перший розмір пілоту (1 000) і головний збір — той самий префікс, тому пілот не
# «підглядає» в окрему вибірку; (2) критерій зупинки (кількість валідних ігор із відгуками) технічний і не
# залежить від ціни чи кількості відгуків; (3) порядок відтворюється з seed і хеша каталогу;
# (4) жодного RNG-стану користувача не змінюється.

make_sample_order <- function(catalog_apps, seed) {
  ids <- sort(unique(as.integer(catalog_apps$appid)))
  if (length(ids) == 0) stop("Каталог порожній: нічого відбирати.", call. = FALSE)
  perm <- with_local_seed(seed, sample.int(length(ids)))
  data.frame(rank = seq_along(ids), appid = ids[perm])
}

catalog_fingerprint <- function(catalog_apps) {
  sha256_text(paste(sort(unique(as.integer(catalog_apps$appid))), collapse = ","))
}

sample_prefix <- function(order, n) {
  order$appid[seq_len(min(n, nrow(order)))]
}

# Базова сумісність (збережено для зворотної сумісності тестів).
check_order_compat <- function(meta, catalog_apps, seed) {
  list(same_seed = identical(as.numeric(meta$seed), as.numeric(seed)),
       same_catalog = identical(meta$catalog_sha256, catalog_fingerprint(catalog_apps)))
}

# Повна семантична сумісність при resume і створенні snapshot (P0-03).
check_collection_compat <- function(meta, catalog_apps, cfg) {
  ord <- check_order_compat(meta, catalog_apps, cfg$seed)
  mismatches <- character()
  if (!ord$same_seed) mismatches <- c(mismatches, sprintf("seed (%s -> %s)", meta$seed, cfg$seed))
  if (!ord$same_catalog) mismatches <- c(mismatches, "catalog_sha256 (каталог AppID змінився)")

  same_semantic <- TRUE
  if (!is.null(meta$semantic_config_sha256)) {
    cur_hash <- semantic_config_sha256(cfg)
    if (!identical(meta$semantic_config_sha256, cur_hash)) {
      same_semantic <- FALSE
      cur_sem <- semantic_config(cfg)
      old_sem <- meta$semantic_config
      if (is.list(old_sem)) {
        for (nm in names(cur_sem)) {
          if (!identical(to_json(old_sem[[nm]]), to_json(cur_sem[[nm]]))) {
            mismatches <- c(mismatches, paste0("semantic_config$", nm))
          }
        }
      } else {
        mismatches <- c(mismatches, "semantic_config_sha256")
      }
    }
  } else if (!is.null(meta$schema_version) && !identical(as.character(meta$schema_version), as.character(cfg$schema_version))) {
    same_semantic <- FALSE
    mismatches <- c(mismatches, sprintf("schema_version (%s -> %s)", meta$schema_version, cfg$schema_version))
  }

  list(
    ok = ord$same_seed && ord$same_catalog && same_semantic,
    same_seed = ord$same_seed,
    same_catalog = ord$same_catalog,
    same_semantic_config = same_semantic,
    mismatches = mismatches
  )
}
