# Відбір: детермінована перестановка впорядкованого каталогу; вибірка = префікс перестановки.
#
# Чому так: (1) перший розмір пілоту (1 000) і головний збір — той самий префікс, тому пілот не
# «підглядає» в окрему вибірку; (2) критерій зупинки (кількість валідних ігор) технічний і не залежить
# від ціни чи відгуків; (3) порядок відтворюється з seed і хеша каталогу; (4) жодного RNG-стану
# користувача не змінюється.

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

# Чи можна безпечно продовжувати з наявним порядком: каталог і seed не змінились.
check_order_compat <- function(meta, catalog_apps, seed) {
  list(same_seed = identical(as.numeric(meta$seed), as.numeric(seed)),
       same_catalog = identical(meta$catalog_sha256, catalog_fingerprint(catalog_apps)))
}
