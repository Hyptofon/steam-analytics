# Перевірка середовища перед probe і збором. Нічого не завантажує з мережі.
# Запуск із кореня проєкту:   Rscript scripts/check_environment.R
# Код виходу 0 — усе потрібне є; 1 — є критичні проблеми (FAIL).

rows <- list()
add <- function(item, status, detail) rows[[length(rows) + 1]] <<- data.frame(item = item, status = status, detail = detail, stringsAsFactors = FALSE)

# 1. R і локаль
rv <- getRversion()
add("Версія R", if (rv >= "4.2.0") "OK" else "FAIL", paste0(as.character(rv), " (потрібно ≥ 4.2.0; рекомендовано ≥ 4.3)"))
utf8 <- l10n_info()[["UTF-8"]]
add("UTF-8 локаль", if (isTRUE(utf8)) "OK" else "WARN",
    if (isTRUE(utf8)) "UTF-8" else "не UTF-8: українські назви можуть показуватись некоректно (на Windows потрібен R ≥ 4.2)")

# 2. Каталог проєкту
root <- tryCatch({ source(file.path("R", "utils.R"), encoding = "UTF-8"); project_root() }, error = function(e) NULL)
add("Корінь проєкту", if (is.null(root)) "FAIL" else "OK", if (is.null(root)) "запустіть із каталогу, де є config/collection.yml" else basename(root))

# 3. Пакети збору і тестів
need <- c("httr2", "jsonlite", "yaml", "digest", "readr", "dplyr", "tibble")
opt <- c("testthat", "webfakes", "withr")
for (p in need) add(paste("Пакет", p), if (requireNamespace(p, quietly = TRUE)) "OK" else "FAIL",
                   if (requireNamespace(p, quietly = TRUE)) as.character(packageVersion(p)) else paste0("install.packages(\"", p, "\")"))
for (p in opt) add(paste("Пакет (тести)", p), if (requireNamespace(p, quietly = TRUE)) "OK" else "WARN",
                  if (requireNamespace(p, quietly = TRUE)) as.character(packageVersion(p)) else "потрібен лише для запуску тестів")

# 4. Конфігурація
if (!is.null(root) && requireNamespace("yaml", quietly = TRUE)) {
  res <- tryCatch({ for (f in c("config.R", "logging.R")) source(file.path(root, "R", f), encoding = "UTF-8"); load_config(file.path(root, "config", "collection.yml")); NULL },
                  error = function(e) conditionMessage(e))
  add("config/collection.yml", if (is.null(res)) "OK" else "FAIL", if (is.null(res)) "прочитано, структуру перевірено" else res)
}

# 5. Ключ Steam API: лише факт наявності й довжина, НІКОЛИ значення
key <- Sys.getenv("STEAM_API_KEY", "")
add("STEAM_API_KEY", if (nzchar(key)) "OK" else "WARN",
    if (nzchar(key)) sprintf("задано (довжина %d)", nchar(key)) else "не задано: каталог не збиратиметься (див. README)")
if (nzchar(key) && !grepl("^[0-9A-Fa-f]{32}$", key)) {
  add("Формат ключа", "WARN", "очікується 32 шістнадцяткові символи; перевірте, що в .Renviron немає лапок і пробілів")
}

# 6. Права запису
if (!is.null(root)) {
  for (d in c("data/raw", "data/snapshots", "logs", "outputs/probe")) {
    path <- file.path(root, d)
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
    ok <- tryCatch({ f <- tempfile(tmpdir = path); writeLines("x", f); file.remove(f) }, error = function(e) FALSE, warning = function(w) FALSE)
    add(paste("Запис у", d), if (isTRUE(ok)) "OK" else "FAIL", if (isTRUE(ok)) "дозволено" else "немає прав запису")
  }
  # 7. Секрети не потраплять у git
  if (nzchar(Sys.which("git"))) {
    ign <- suppressWarnings(system2("git", c("-C", shQuote(root), "check-ignore", "-q", ".Renviron"), stdout = FALSE, stderr = FALSE))
    add(".Renviron ігнорується git", if (identical(ign, 0L)) "OK" else "WARN",
        if (identical(ign, 0L)) "так" else "перевірте .gitignore (або це не git-репозиторій)")
  }
}

res <- do.call(rbind, rows)
for (i in seq_len(nrow(res))) cat(sprintf("%-5s %-28s %s\n", res$status[i], res$item[i], res$detail[i]))
n_fail <- sum(res$status == "FAIL"); n_warn <- sum(res$status == "WARN")
cat(sprintf("\nFAIL: %d, WARN: %d\n", n_fail, n_warn))
quit(status = if (n_fail > 0) 1L else 0L)
