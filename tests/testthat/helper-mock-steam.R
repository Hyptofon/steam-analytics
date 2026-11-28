# Локальний mock-сервер Steam для тестів. УСІ дані синтетичні (див. fixtures/README.md).
# Структура відповідей відтворює документовану (appdetails, GetAppReviews, GetNumberOfCurrentPlayers,
# IStoreService/GetAppList). Це перевіряє НАШ код, а не поведінку реального Steam.

appid_unit <- function(appid, salt = "") {
  hash_unit(paste(appid, salt))
}

synthetic_appdetails <- function(appid) {
  u <- function(s) appid_unit(appid, s)
  is_free <- appid %% 5 == 0
  year <- 2006 + floor(u("year") * 17)
  cats <- list(list(id = 2L, description = "Single-player"))
  if (u("mp") > 0.6) cats[[length(cats) + 1]] <- list(id = 1L, description = "Multi-player")
  if (u("coop") > 0.8) cats[[length(cats) + 1]] <- list(id = 9L, description = "Co-op")
  genres <- list(list(id = "1", description = "Action"))
  if (u("indie") > 0.45) genres[[length(genres) + 1]] <- list(id = "23", description = "Indie")
  if (u("rpg") > 0.7) genres[[length(genres) + 1]] <- list(id = "3", description = "RPG")
  data <- list(
    type = "game", name = paste("Synthetic Game", appid), steam_appid = appid,
    required_age = 0L, is_free = is_free,
    dlc = if (u("dlc") > 0.7) as.list(appid + 1:3) else NULL,
    developers = list(paste("Dev", appid %% 97)),
    publishers = list(paste("Pub", appid %% 53)),
    platforms = list(windows = TRUE, mac = u("mac") > 0.7, linux = u("lin") > 0.75),
    categories = cats, genres = genres,
    release_date = list(coming_soon = FALSE, date = sprintf("%d Jul, %d", 1 + appid %% 27, year)),
    supported_languages = "English<strong>*</strong>, French, German",
    recommendations = if (u("rec") > 0.4) list(total = as.integer(floor(10^(1 + 4 * u("rec2"))))) else NULL,
    achievements = if (u("ach") > 0.3) list(total = as.integer(floor(1 + 60 * u("ach2")))) else NULL,
    metacritic = if (u("mc") > 0.85) list(score = as.integer(55 + floor(40 * u("mc2")))) else NULL
  )
  if (!is_free) {
    cents <- as.integer(99 * floor(1 + 60 * u("price")) + 0L)
    disc <- if (u("disc") > 0.7) as.integer(10 * floor(1 + 7 * u("disc2"))) else 0L
    final <- as.integer(round(cents * (100 - disc) / 100))
    data$price_overview <- list(currency = "USD", initial = cents, final = final,
                                discount_percent = disc,
                                initial_formatted = "", final_formatted = sprintf("$%.2f", final / 100))
  }
  data[vapply(data, is.null, logical(1))] <- NULL
  data
}

synthetic_review_summary <- function(appid) {
  u <- function(s) appid_unit(appid, s)
  total <- if (u("none") < 0.1) 0L else as.integer(floor(10^(3.5 * u("n"))))
  pos <- as.integer(round(total * (0.4 + 0.55 * u("share"))))
  list(num_reviews = 0L, review_score = if (total > 0) as.integer(1 + floor(8 * u("sc"))) else 0L,
       review_score_desc = if (total > 0) "Mostly Positive" else "No user reviews",
       total_positive = pos, total_negative = total - pos, total_reviews = total)
}

mock_steam_app <- function() {
  # Сервер працює в окремому R-процесі, де немає наших функцій: переносимо потрібні
  # генератори у фрейм цієї функції (він серіалізується разом з обробниками).
  env <- environment()
  for (nm in c("%||%", "hash_unit", "appid_unit", "synthetic_appdetails", "synthetic_review_summary")) {
    f <- get(nm, envir = parent.env(environment()), inherits = TRUE)
    environment(f) <- env
    assign(nm, f, envir = env)
  }
  app <- webfakes::new_app()
  app$locals$hits <- list()
  hit <- function(app, key) {
    n <- (app$locals$hits[[key]] %||% 0L) + 1L
    app$locals$hits[[key]] <- n
    n
  }
  # Спільна поведінка «поганих» appid; повертає TRUE, якщо відповідь уже надіслано.
  special <- function(app, res, appid, kind) {
    n <- hit(app, paste(kind, appid, sep = "_"))
    if (appid == 900001L && n <= 2) { res$set_status(429)$set_header("Retry-After", "3")$send("slow down"); return(TRUE) }
    if (appid == 900002L && n <= 2) { res$set_status(500)$send("oops"); return(TRUE) }
    if (appid == 900003L) { res$set_status(500)$send("oops"); return(TRUE) }
    if (appid == 900004L) { res$set_status(200)$set_header("Content-Type", "application/json")$send("<html>not json</html>"); return(TRUE) }
    if (appid == 900005L) { res$set_status(404)$send("nope"); return(TRUE) }
    if (appid == 900006L || (appid >= 900020L && appid <= 900030L)) { res$set_status(403)$send("forbidden"); return(TRUE) }
    if (appid == 900008L) { res$set_status(429)$set_header("Retry-After", "100000")$send("later"); return(TRUE) }
    FALSE
  }

  app$get("/__hits/:key", function(req, res) {
    res$send_json(list(n = app$locals$hits[[req$params$key]] %||% 0L), auto_unbox = TRUE)
  })

  app$get("/api/appdetails", function(req, res) {
    appid <- as.integer(req$query$appids)
    if (special(app, res, appid, "details")) return()
    if (appid == 900007L) {
      body <- list(list(success = FALSE)); names(body) <- appid
    } else {
      data <- synthetic_appdetails(appid)
      if (appid == 900009L) data[c("genres", "categories", "release_date", "platforms")] <- NULL
      if (appid == 900010L) data$type <- "dlc"
      if (appid == 900011L) data$release_date <- list(coming_soon = TRUE, date = "Coming soon")
      if (appid == 900012L) {
        data[c("genres", "categories", "platforms")] <- NULL
        data$release_date <- list(coming_soon = FALSE, date = "Missing")
      }
      if (appid == 900013L) {
        data$is_free <- "no"
        data$release_date <- list(coming_soon = "false", date = "12 Jul, 2020")
      }
      if (appid == 900014L) {
        data$platforms <- list(windows = TRUE, mac = NULL, linux = NULL)
      }
      body <- list(list(success = TRUE, data = data)); names(body) <- appid
    }
    res$send_json(body, auto_unbox = TRUE, null = "null")
  })

  review_body <- function(appid) {
    list(success = 1L, query_summary = synthetic_review_summary(appid), reviews = list(), cursor = "*")
  }
  app$get("/appreviews/:appid", function(req, res) {
    appid <- as.integer(req$params$appid)
    if (special(app, res, appid, "reviews")) return()
    res$send_json(review_body(appid), auto_unbox = TRUE)
  })
  app$get("/IUserReviewsService/GetAppReviews/v1/", function(req, res) {
    inp <- jsonlite::fromJSON(req$query$input_json, simplifyVector = FALSE)
    appid <- as.integer(inp$appid)
    if (special(app, res, appid, "reviews")) return()
    body <- list(query_summary = synthetic_review_summary(appid), reviews = list(), cursor = "*",
                 total_matching = synthetic_review_summary(appid)$total_reviews)
    res$send_json(list(response = body), auto_unbox = TRUE)
  })

  app$get("/ISteamUserStats/GetNumberOfCurrentPlayers/v1/", function(req, res) {
    appid <- as.integer(req$query$appid)
    if (special(app, res, appid, "players")) return()
    cnt <- as.integer(floor(10^(3.2 * appid_unit(appid, "players"))))
    body <- if (appid_unit(appid, "nostats") < 0.05) list(response = list(result = 42L))
            else list(response = list(player_count = cnt, result = 1L))
    res$send_json(body, auto_unbox = TRUE)
  })

  app$get("/ISteamUserStats/GetGlobalAchievementPercentagesForApp/v2/", function(req, res) {
    gid <- as.integer(req$query$gameid)
    ach <- lapply(1:3, function(i) list(name = paste0("ACH_", i), percent = round(100 * appid_unit(gid, i), 1)))
    res$send_json(list(achievementpercentages = list(achievements = ach)), auto_unbox = TRUE)
  })

  # Каталог: appid 1..N кроком 10, сторінки за last_appid/max_results; потребує key.
  app$get("/IStoreService/GetAppList/v1/", function(req, res) {
    if (!nzchar(req$query$key %||% "")) { res$set_status(403)$send("Forbidden"); return() }
    inp <- if (!is.null(req$query$input_json)) jsonlite::fromJSON(req$query$input_json) else list()
    last <- as.integer(inp$last_appid %||% 0L)
    maxr <- as.integer(inp$max_results %||% 50000L)
    all_ids <- seq(10L, 5000L, by = 10L)
    rest <- all_ids[all_ids > last]
    page <- utils::head(rest, maxr)
    apps <- lapply(page, function(i) list(appid = i, name = paste("Synthetic Game", i),
                                          last_modified = 1700000000L, price_change_number = 1L))
    body <- list(apps = apps, have_more_results = length(rest) > length(page),
                 last_appid = if (length(page)) page[length(page)] else last)
    res$send_json(list(response = body), auto_unbox = TRUE)
  })
  app
}

# Конфіг для тестів: швидкі інтервали, мок-хости, віртуальний годинник.
test_config <- function(base_url = "http://127.0.0.1:1", ...) {
  cfg <- load_config(file.path(project_root(), "config", "collection.yml"))
  cfg$hosts$web_api <- base_url
  cfg$hosts$store <- base_url
  for (s in names(cfg$rate_limits)) cfg$rate_limits[[s]]$min_interval_seconds <- 1
  cfg$http$timeout_seconds <- 5
  over <- list(...)
  for (nm in names(over)) cfg[[nm]] <- over[[nm]]
  cfg
}

# Контекст із віртуальним годинником: sleep() лише зсуває час і запам'ятовує паузи.
virtual_context <- function(cfg, key = "TESTKEY-0123456789") {
  state <- new.env()
  state$t <- 1780272000   # 2026-06-01 UTC: реалістичні дати в тестах
  state$sleeps <- numeric()
  ctx <- new_http_context(
    cfg, key = key,
    clock = function() state$t,
    sleep = function(s) { state$sleeps <- c(state$sleeps, s); state$t <- state$t + s },
    now_time = function() as.POSIXct(state$t, origin = "1970-01-01", tz = "UTC")
  )
  ctx$vstate <- state
  ctx
}
