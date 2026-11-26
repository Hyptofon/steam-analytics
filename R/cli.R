# Мінімальний розбір аргументів командного рядка: --key=value і --flag.
parse_cli <- function(args = commandArgs(trailingOnly = TRUE)) {
  out <- list()
  for (a in args) {
    if (grepl("^--[^=]+=", a)) out[[sub("^--([^=]+)=.*$", "\\1", a)]] <- sub("^--[^=]+=(.*)$", "\\1", a)
    else if (grepl("^--", a)) out[[sub("^--", "", a)]] <- TRUE
    else out[[length(out) + 1L]] <- a
  }
  out
}

cli_get <- function(opts, name, default = NULL) if (!is.null(opts[[name]])) opts[[name]] else default
