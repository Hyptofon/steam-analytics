# Завантажує всі базові модулі проєкту (окрім chart_theme.R і notebook_helpers.R, які потрібні лише візуалізації та Notebook).
# Використання зі скриптів: source("R/load_all.R") з кореня проєкту (або будь-якого підкаталогу).
local({
  d <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  repeat {
    if (file.exists(file.path(d, "config", "collection.yml"))) break
    parent <- dirname(d)
    if (identical(parent, d)) stop("Не знайдено config/collection.yml: запускайте з каталогу проєкту.", call. = FALSE)
    d <- parent
  }
  r_dir <- file.path(d, "R")
  files <- sort(list.files(r_dir, pattern = "\\.R$", full.names = TRUE))
  files <- files[!basename(files) %in% c("load_all.R", "chart_theme.R", "notebook_helpers.R", "utils.R")]
  source(file.path(r_dir, "utils.R"), encoding = "UTF-8")
  for (f in files) source(f, encoding = "UTF-8")
})
