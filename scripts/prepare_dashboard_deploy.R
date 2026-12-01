# Run from the repository root. The output is a standalone shinyapps.io app.
source(file.path("R", "load_all.R"), encoding = "UTF-8")
source(file.path("dashboard", "R", "helpers.R"), encoding = "UTF-8")
source(file.path("R", "live_analytics", "game_search.R"), encoding = "UTF-8")

root <- project_root()
target <- cli_get(parse_cli(), "out-dir", file.path(root, "outputs", "delivery", "shinyapps-dashboard"))
if (file.exists(target)) {
  stop("Choose a new deployment folder with --out-dir.", call. = FALSE)
}

ctx <- dashboard_load_published_context(root)
if (!isTRUE(ctx$ok)) stop("Cannot export the published dashboard view: ", ctx$reason, call. = FALSE)

game_fields <- c(
  "appid", "name", "type", "in_analysis_base", "release_date", "release_year", "age_years",
  "price_usd", "price_final_usd", "price_status", "discount_percent", "is_free",
  "total_reviews", "total_positive", "total_negative", "positive_share", "current_players",
  "genres", "mode_group", "platform_windows", "platform_mac", "platform_linux",
  "coming_soon", "developer_main", "publisher_main", "collected_details_utc",
  grep("^genre_", names(ctx$games), value = TRUE)
)
games <- ctx$games[, game_fields, drop = FALSE]
catalog <- load_local_catalog_index(root, snapshot_dir = ctx$snapshot_dir, snapshot_games = games)
if (!any(!catalog$in_research_sample)) {
  stop("The public game index has no titles outside the research sample.", call. = FALSE)
}
reference_date <- ctx$analysis$key_results$reference_date
stopifnot(nrow(games) > 0L, !anyDuplicated(games$appid), !is.na(as.Date(reference_date)))

if (!dir.create(target, recursive = TRUE, showWarnings = FALSE)) {
  stop("Cannot create the deployment folder.", call. = FALSE)
}
copy_app_files <- function(files, relative = files) {
  for (i in seq_along(files)) {
    to <- file.path(target, relative[[i]])
    dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(file.path(root, files[[i]]), to)) {
      stop("Cannot copy ", files[[i]], call. = FALSE)
    }
  }
}

runtime <- c("R/load_all.R", "R/utils.R", "R/chart_theme.R", "R/cleaning.R",
             "R/config.R", "R/logging.R", "R/api_client.R")
for (dir in c("R/live_analytics", "R/providers", "R/storage", "dashboard/modules", "dashboard/R")) {
  runtime <- c(runtime, list.files(dir, pattern = "\\.R$", full.names = TRUE))
}
copy_app_files(c(runtime, "config/collection.yml"))
copy_app_files("dashboard/app.R", "app.R")
assets <- list.files("dashboard/www", recursive = TRUE, full.names = TRUE)
copy_app_files(assets, sub("^dashboard/", "", gsub("\\\\", "/", assets)))
dir.create(file.path(target, "data"))
saveRDS(list(reference_date = reference_date, games = games, catalog = catalog),
        file.path(target, "data", "dashboard-view.rds"), version = 3L)
cat("Prepared:", normalizePath(target, winslash = "/"), "\n",
    nrow(games), "research games and", nrow(catalog), "catalog entries.\n")
