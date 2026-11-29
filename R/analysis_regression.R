# Модуль регресійного аналізу (M1–M3, M3F, H3 неоднорідність), втрат вибірки,
# практичної інтерпретації та діагностики. Відповідає протоколу REPLICATION_PROTOCOL.md §11.

GENRE_MODEL_COLS <- c("genre_action", "genre_adventure", "genre_casual", "genre_rpg",
                      "genre_simulation", "genre_strategy", "genre_sports", "genre_racing",
                      "genre_mmo", "genre_early_access")

# Прозора таблиця втрат спостережень при формуванні спільної регресійної вибірки (вимога §6.3).
build_regression_loss_table <- function(games) {
  n0 <- nrow(games)
  s1 <- games$in_analysis_base %in% TRUE
  s2 <- s1 & (games$price_status %in% "paid") & !is.na(games$price_usd) & is.finite(games$price_usd) & (games$price_usd > 0)
  s3 <- s2 & !is.na(games$age_years) & is.finite(games$age_years)
  s4 <- s3 & !is.na(games$genre_indie) & (games$mode_group %in% c("single", "multi", "both"))
  s5 <- s4 & !is.na(games$n_platforms)
  genre_ok <- rep(TRUE, n0)
  for (col in GENRE_MODEL_COLS) {
    if (col %in% names(games)) genre_ok <- genre_ok & !is.na(games[[col]])
  }
  s6 <- s5 & genre_ok
  s_m3f <- s1 & (games$price_status %in% c("paid", "free")) & !is.na(games$is_free) &
           !is.na(games$price_usd) & is.finite(games$price_usd) &
           !is.na(games$age_years) & is.finite(games$age_years) &
           !is.na(games$genre_indie) & (games$mode_group %in% c("single", "multi", "both")) &
           !is.na(games$n_platforms) & genre_ok

  steps <- c(
    "Усі записи snapshot",
    "База аналізу (валідна випущена гра + ok відгуки)",
    "Платні ігри з відомою ціною USD > 0",
    "+ Відома розібрана дата випуску (age_years)",
    "+ Відомі тег Indie та режим гри (single/multi/both)",
    "+ Повна інформація про платформи (Windows/Mac/Linux)",
    "Спільна регресійна вибірка M1–M3, H3 (усі контролі відомі)",
    "Розширена вибірка M3F (платні + безкоштовні is_free)"
  )
  counts <- c(n0, sum(s1), sum(s2), sum(s3), sum(s4), sum(s5), sum(s6), sum(s_m3f))
  prev <- c(n0, counts[1:6], sum(s1))
  data.frame(
    step = steps,
    n_remaining = as.integer(counts),
    n_excluded = as.integer(c(0L, prev[2:7] - counts[2:7], sum(s1) - sum(s_m3f))),
    stringsAsFactors = FALSE
  )
}

prepare_regression_sample <- function(games, include_free = FALSE) {
  ok <- (games$in_analysis_base %in% TRUE) &
        !is.na(games$total_reviews) & is.finite(games$total_reviews) & (games$total_reviews >= 0) &
        !is.na(games$price_usd) & is.finite(games$price_usd) &
        !is.na(games$age_years) & is.finite(games$age_years) &
        !is.na(games$genre_indie) &
        (games$mode_group %in% c("single", "multi", "both")) &
        !is.na(games$n_platforms)
  if (!include_free) {
    ok <- ok & (games$price_status %in% "paid") & (games$price_usd > 0)
  } else {
    ok <- ok & (games$price_status %in% c("paid", "free")) & !is.na(games$is_free)
  }
  for (col in GENRE_MODEL_COLS) {
    if (col %in% names(games)) ok <- ok & !is.na(games[[col]])
  }
  df <- games[ok, , drop = FALSE]
  df$Y <- log1p(df$total_reviews)
  df$P <- log1p(df$price_usd)
  df$P_final <- log1p(df$price_final_usd)
  df$indie <- as.integer(df$genre_indie)
  df$is_free_num <- as.integer(df$is_free %in% TRUE)
  present_modes <- intersect(c("single", "multi", "both"), unique(df$mode_group))
  df$mode_group <- factor(df$mode_group, levels = present_modes)
  df$developer_cluster <- ifelse(is.na(df$developer_main) | !nzchar(df$developer_main),
                                 paste0("NA_APP_", df$appid), df$developer_main)
  df
}

active_genre_cols <- function(df) {
  cols <- intersect(GENRE_MODEL_COLS, names(df))
  cols[vapply(cols, function(c) length(unique(df[[c]])) > 1L, logical(1))]
}

build_m3_terms <- function(df, include_free = FALSE, include_indie = TRUE, include_mode = TRUE,
                           age_spec = c("spline3", "linear", "year_fe"), extra_terms = character()) {
  age_spec <- match.arg(age_spec)
  terms <- c("P")
  if (include_free && length(unique(df$is_free_num)) > 1L) terms <- c(terms, "is_free_num")
  if (age_spec == "spline3") {
    n_u <- length(unique(df$age_years))
    if (n_u >= 5L) terms <- c(terms, "splines::ns(age_years, df = 3)")
    else if (n_u > 1L) terms <- c(terms, "age_years")
  } else if (age_spec == "linear") {
    if (length(unique(df$age_years)) > 1L) terms <- c(terms, "age_years")
  } else if (age_spec == "year_fe") {
    if ("release_year_f" %in% names(df) && length(unique(df$release_year_f)) > 1L) terms <- c(terms, "release_year_f")
  }
  if (include_indie && length(unique(df$indie)) > 1L) terms <- c(terms, "indie")
  if (include_mode && length(unique(df$mode_group)) > 1L) terms <- c(terms, "mode_group")
  terms <- c(terms, active_genre_cols(df))
  if (length(unique(df$n_platforms)) > 1L) terms <- c(terms, "n_platforms")
  c(terms, extra_terms)
}

check_model_identifiability <- function(fit, data, focus_terms = "P") {
  cf <- stats::coef(fit)
  X <- tryCatch(stats::model.matrix(fit), error = function(e) NULL)
  rank_x <- if (!is.null(X)) qr(X)$rank else NA_integer_
  ncol_x <- if (!is.null(X)) ncol(X) else NA_integer_
  aliased <- names(cf)[is.na(cf)]
  reasons <- character()

  if (stats::nobs(fit) < 5L) reasons <- c(reasons, "замало спостережень (N < 5)")
  if (stats::df.residual(fit) <= 0L) reasons <- c(reasons, "відсутні залишкові ступені свободи (df.residual <= 0)")
  if (length(unique(data$Y)) <= 1L || !is.finite(stats::sd(data$Y)) || stats::sd(data$Y) == 0) {
    reasons <- c(reasons, "нульова варіація цільової змінної Y")
  }
  if (!is.na(rank_x) && !is.na(ncol_x) && rank_x < ncol_x) {
    reasons <- c(reasons, sprintf("неповний ранг матриці моделі (%d < %d; лінійна залежність предикторів)", rank_x, ncol_x))
  }
  for (ft in focus_terms) {
    if (!ft %in% names(cf) || is.na(cf[[ft]]) || !is.finite(cf[[ft]])) {
      reasons <- c(reasons, sprintf("головний коефіцієнт '%s' не оцінюється (NA/aliased)", ft))
    }
  }
  if ("P" %in% names(data) && (length(unique(data$P)) <= 1L || stats::sd(data$P) == 0)) {
    reasons <- c(reasons, "константна цінова змінна P")
  }

  list(
    ok = length(reasons) == 0L,
    rank = rank_x,
    ncol = ncol_x,
    df_residual = stats::df.residual(fit),
    aliased_terms = aliased,
    reason = if (length(reasons)) paste(reasons, collapse = "; ") else "OK"
  )
}

empty_coef_row <- function(model_name, se_type, term = "P", n = 0L, status = "FAILED", reason = "") {
  data.frame(
    model = model_name, se_type = se_type, term = term,
    estimate = NA_real_, std_error = NA_real_, ci_low = NA_real_, ci_high = NA_real_,
    statistic = NA_real_, p_value = NA_real_, n = as.integer(n),
    r2 = NA_real_, adj_r2 = NA_real_,
    model_status = status, status_reason = reason,
    stringsAsFactors = FALSE
  )
}

extract_vcov_summary <- function(fit, vcov_mat, model_name, se_type, data = NULL, focus_terms = "P") {
  id_chk <- if (!is.null(data)) check_model_identifiability(fit, data, focus_terms = focus_terms) else list(ok = TRUE, reason = "OK")
  if (!id_chk$ok) {
    return(empty_coef_row(model_name, se_type, term = focus_terms[1], n = stats::nobs(fit),
                          status = "FAILED", reason = id_chk$reason))
  }
  if (is.null(vcov_mat) || !is.matrix(vcov_mat) || any(!is.finite(diag(vcov_mat))) || any(diag(vcov_mat) < 0)) {
    return(empty_coef_row(model_name, se_type, term = focus_terms[1], n = stats::nobs(fit),
                          status = "FAILED", reason = "нескінченна або від'ємна матриця коваріації"))
  }
  ct <- tryCatch(lmtest::coeftest(fit, vcov. = vcov_mat), error = function(e) NULL)
  if (is.null(ct)) {
    return(empty_coef_row(model_name, se_type, term = focus_terms[1], n = stats::nobs(fit),
                          status = "FAILED", reason = "помилка coeftest"))
  }
  z <- stats::qnorm(0.975)
  est <- ct[, "Estimate"]
  se <- ct[, "Std. Error"]
  pval <- ct[, "Pr(>|t|)"]
  sm <- summary(fit)
  bad_f <- any(!is.finite(est[intersect(focus_terms, names(est))])) ||
           any(!is.finite(se[intersect(focus_terms, names(se))])) ||
           any(se[intersect(focus_terms, names(se))] <= 0)
  data.frame(
    model = model_name,
    se_type = se_type,
    term = rownames(ct),
    estimate = unname(est),
    std_error = unname(se),
    ci_low = unname(est - z * se),
    ci_high = unname(est + z * se),
    statistic = unname(ct[, "t value"]),
    p_value = unname(pval),
    n = stats::nobs(fit),
    r2 = sm$r.squared,
    adj_r2 = sm$adj.r.squared,
    model_status = if (bad_f) "FAILED" else "SUCCESS",
    status_reason = if (bad_f) "нескінченна або нульова стандартна похибка" else "OK",
    stringsAsFactors = FALSE
  )
}

safe_vcov_hc3 <- function(fit) {
  tryCatch({
    v <- sandwich::vcovHC(fit, type = "HC3")
    if (any(!is.finite(v)) || any(diag(v) < 0)) NULL else v
  }, error = function(e) NULL)
}

safe_vcov_cl <- function(fit, data) {
  n_cl <- length(unique(data$developer_cluster))
  if (n_cl < 2L) return(NULL)
  tryCatch({
    v <- sandwich::vcovCL(fit, cluster = data$developer_cluster, type = "HC1")
    if (any(!is.finite(v)) || any(diag(v) < 0)) NULL else v
  }, error = function(e) NULL)
}

# Практична інтерпретація цінового контрасту від ціни a до b (у USD) на шкалі log1p.
# Примітка (B1): exp(delta_Y) дорівнює умовному множнику геометричного середнього (1 + total_reviews)
# за фіксованих контрольних характеристик, а не зміні арифметичного середнього, прогнозу продажів
# чи причинному ефекту підвищення ціни.
interpret_price_contrast <- function(fit, vcov_mat, a, b, data = NULL, term = "P") {
  stopifnot(is.numeric(a), is.numeric(b), a >= 0, b >= 0)
  cf <- stats::coef(fit)
  if (!term %in% names(cf) || is.na(cf[[term]]) || is.null(vcov_mat) || !term %in% rownames(vcov_mat)) {
    return(data.frame(price_a = a, price_b = b, delta_P = log1p(b) - log1p(a),
                      delta_Y = NA_real_, ci_low_Y = NA_real_, ci_high_Y = NA_real_,
                      ratio_1p = NA_real_, ratio_ci_low = NA_real_, ratio_ci_high = NA_real_,
                      in_data_range = NA, status = "FAILED", stringsAsFactors = FALSE))
  }
  dp <- log1p(b) - log1p(a)
  est <- cf[[term]] * dp
  se <- sqrt(vcov_mat[term, term]) * abs(dp)
  z <- stats::qnorm(0.975)
  ci_l <- est - z * se
  ci_h <- est + z * se
  in_range <- if (!is.null(data) && nrow(data) > 0L) {
    rng <- range(data$price_usd, na.rm = TRUE)
    a >= rng[1] && a <= rng[2] && b >= rng[1] && b <= rng[2]
  } else NA
  data.frame(
    price_a = a,
    price_b = b,
    delta_P = dp,
    delta_Y = unname(est),
    ci_low_Y = unname(ci_l),
    ci_high_Y = unname(ci_h),
    ratio_1p = unname(exp(est)),
    ratio_ci_low = unname(exp(ci_l)),
    ratio_ci_high = unname(exp(ci_h)),
    in_data_range = in_range,
    status = if (is.finite(est) && is.finite(se)) "SUCCESS" else "FAILED",
    stringsAsFactors = FALSE
  )
}

age_term_for <- function(df) {
  n_u_age <- length(unique(df$age_years))
  if (n_u_age >= 5L) "splines::ns(age_years, df = 3)" else if (n_u_age > 1L) "age_years" else NULL
}

build_m1_formula <- function() {
  stats::as.formula("Y ~ P")
}

build_m2_formula <- function(df) {
  m2_terms <- c("P", age_term_for(df),
                if (length(unique(df$indie)) > 1L) "indie",
                if (length(unique(df$mode_group)) > 1L) "mode_group")
  stats::reformulate(m2_terms, response = "Y")
}

build_m3_formula <- function(df, include_free = FALSE) {
  stats::reformulate(build_m3_terms(df, include_free = include_free), response = "Y")
}

build_h3_formula <- function(df) {
  has_both_indie <- length(unique(df$indie)) >= 2L
  h3_terms <- c(if (has_both_indie) "P * indie" else "P", age_term_for(df),
                if (length(unique(df$mode_group)) > 1L) "mode_group")
  stats::reformulate(h3_terms, response = "Y")
}

fit_core_models <- function(games) {
  loss_tbl <- build_regression_loss_table(games)
  df <- prepare_regression_sample(games, include_free = FALSE)
  df_all <- prepare_regression_sample(games, include_free = TRUE)
  if (nrow(df) < 30L) stop("Замало спостережень у спільній вибірці регресії (N < 30).", call. = FALSE)
  if (length(unique(df$P)) <= 1L || stats::sd(df$P) == 0) {
    stop("Цінова змінна P є константою у вибірці регресії: оцінити нахил неможливо.", call. = FALSE)
  }
  if (length(unique(df$Y)) <= 1L || stats::sd(df$Y) == 0) {
    stop("Цільова змінна Y є константою у вибірці регресії: оцінити модель неможливо.", call. = FALSE)
  }

  f_m1 <- build_m1_formula()
  f_m2 <- build_m2_formula(df)
  f_m3 <- build_m3_formula(df, include_free = FALSE)
  f_m3f <- build_m3_formula(df_all, include_free = TRUE)

  m1 <- stats::lm(f_m1, data = df)
  m2 <- stats::lm(f_m2, data = df)
  m3 <- stats::lm(f_m3, data = df)
  m3f <- stats::lm(f_m3f, data = df_all)

  # Порівняння однаковості вибірки M1-M3
  stopifnot(identical(stats::nobs(m1), stats::nobs(m2)),
            identical(stats::nobs(m2), stats::nobs(m3)))

  # H3: M2 + indie * P (тільки якщо є обидві групи Indie / Non-Indie)
  has_both_indie <- length(unique(df$indie)) >= 2L
  f_h3 <- build_h3_formula(df)
  h3 <- stats::lm(f_h3, data = df)

  v_m1 <- safe_vcov_hc3(m1)
  v_m2 <- safe_vcov_hc3(m2)
  v_m3 <- safe_vcov_hc3(m3)
  v_m3_cl <- safe_vcov_cl(m3, df)
  v_m3f <- safe_vcov_hc3(m3f)

  tab_main <- rbind(
    extract_vcov_summary(m1, v_m1, "M1", "HC3", df),
    extract_vcov_summary(m2, v_m2, "M2", "HC3", df),
    extract_vcov_summary(m3, v_m3, "M3", "HC3", df),
    extract_vcov_summary(m3, v_m3_cl, "M3_CL", "Cluster(developer)", df),
    extract_vcov_summary(m3f, v_m3f, "M3F", "HC3", df_all)
  )

  # Контраст H3: пряма оцінка взаємодії P:indie (HC3)
  v_h3 <- safe_vcov_hc3(h3)
  h3_id <- check_model_identifiability(h3, df, focus_terms = c("P", if (has_both_indie) "P:indie"))
  z <- stats::qnorm(0.975)
  h3_status <- "INSUFFICIENT_DATA"
  h3_reason <- "Відсутні обидві групи Indie/Non-Indie"
  h3_contrast <- data.frame(group = character(), estimate = numeric(), std_error = numeric(),
                            ci_low = numeric(), ci_high = numeric(), p_value = numeric(),
                            n = integer(), status = character(), reason = character(), stringsAsFactors = FALSE)

  if (has_both_indie && h3_id$ok && !is.null(v_h3) && all(c("P", "P:indie") %in% rownames(v_h3))) {
    cf_h3 <- stats::coef(h3)
    b_non <- cf_h3[["P"]]
    se_non <- sqrt(v_h3["P", "P"])
    b_diff <- cf_h3[["P:indie"]]
    se_diff <- sqrt(v_h3["P:indie", "P:indie"])
    b_ind <- b_non + b_diff
    v_ind <- v_h3["P", "P"] + v_h3["P:indie", "P:indie"] + 2 * v_h3["P", "P:indie"]
    se_ind <- if (is.finite(v_ind) && v_ind >= 0) sqrt(v_ind) else NA_real_
    p_diff <- lmtest::coeftest(h3, vcov. = v_h3)["P:indie", "Pr(>|t|)"]
    if (all(is.finite(c(b_non, se_non, b_diff, se_diff, b_ind, se_ind, p_diff)))) {
      h3_status <- "SUCCESS"
      h3_reason <- "OK"
      h3_contrast <- data.frame(
        group = c("Non-Indie slope", "Indie slope", "Contrast (Indie - Non-Indie)"),
        estimate = c(b_non, b_ind, b_diff),
        std_error = c(se_non, se_ind, se_diff),
        ci_low = c(b_non - z * se_non, b_ind - z * se_ind, b_diff - z * se_diff),
        ci_high = c(b_non + z * se_non, b_ind + z * se_ind, b_diff + z * se_diff),
        p_value = c(NA_real_, NA_real_, p_diff),
        n = nrow(df),
        status = "SUCCESS",
        reason = "OK",
        stringsAsFactors = FALSE
      )
    } else {
      h3_status <- "FAILED"
      h3_reason <- "Нескінченні оцінки або стандартні похибки контрасту H3"
    }
  } else if (has_both_indie) {
    h3_status <- "FAILED"
    h3_reason <- h3_id$reason
  }

  # Декілька прозорих цінових контрастів M3 у межах спостережуваного діапазону
  rng_p <- range(df$price_usd, na.rm = TRUE)
  contrast_pairs <- list(c(4.99, 9.99), c(9.99, 19.99), c(19.99, 39.99))
  contrasts <- do.call(rbind, lapply(contrast_pairs, function(ab) {
    interpret_price_contrast(m3, v_m3, ab[1], ab[2], data = df)
  }))

  list(
    df = df,
    df_all = df_all,
    loss_table = loss_tbl,
    formulas = list(M1 = f_m1, M2 = f_m2, M3 = f_m3, M3F = f_m3f, H3 = f_h3),
    models = list(M1 = m1, M2 = m2, M3 = m3, M3F = m3f, H3 = h3),
    vcovs = list(M1 = v_m1, M2 = v_m2, M3 = v_m3, M3_CL = v_m3_cl, M3F = v_m3f, H3 = v_h3),
    table = tab_main,
    h3_contrast = h3_contrast,
    h3_status = h3_status,
    h3_reason = h3_reason,
    price_contrasts = contrasts,
    price_range_usd = rng_p
  )
}

run_m3_diagnostics <- function(m3, df) {
  id_chk <- check_model_identifiability(m3, df, focus_terms = "P")
  if (!id_chk$ok) {
    summary_fail <- data.frame(
      check = "Identifiability / rank",
      statistic = NA_real_,
      p_value = NA_real_,
      threshold = "повний ранг і скінченні оцінки",
      status = "FAILED",
      detail = id_chk$reason,
      stringsAsFactors = FALSE
    )
    gvif_fail <- data.frame(
      term = NA_character_, gvif = NA_real_, df = NA_real_,
      gvif_scaled = NA_real_, high_collinearity = NA,
      status = "FAILED", detail = id_chk$reason,
      stringsAsFactors = FALSE
    )
    return(list(status = "FAILED", reason = id_chk$reason, summary = summary_fail,
                gvif = gvif_fail, residuals = data.frame()))
  }

  n <- stats::nobs(m3)
  p <- length(stats::coef(m3))

  # GVIF із явною обробкою aliased/малої кількості термів
  n_rhs_terms <- length(attr(stats::terms(m3), "term.labels"))
  gvif_tab <- if (n_rhs_terms < 2L) {
    data.frame(term = attr(stats::terms(m3), "term.labels"), gvif = 1, df = 1,
               gvif_scaled = 1, high_collinearity = FALSE,
               status = "NOT_APPLICABLE", detail = "Менше 2 предикторів у моделі",
               stringsAsFactors = FALSE)
  } else {
    vif_err <- NULL
    vif_raw <- tryCatch(car::vif(m3), error = function(e) { vif_err <<- conditionMessage(e); NULL })
    if (is.null(vif_raw)) {
      data.frame(term = "MODEL", gvif = NA_real_, df = NA_real_,
                 gvif_scaled = NA_real_, high_collinearity = NA,
                 status = "FAILED", detail = vif_err %||% "car::vif() завершився помилкою",
                 stringsAsFactors = FALSE)
    } else if (is.matrix(vif_raw)) {
      sc <- vif_raw[, "GVIF^(1/(2*Df))"]
      data.frame(term = rownames(vif_raw), gvif = unname(vif_raw[, "GVIF"]), df = unname(vif_raw[, "Df"]),
                 gvif_scaled = unname(sc), high_collinearity = unname(sc > 2.24),
                 status = "SUCCESS", detail = "OK", stringsAsFactors = FALSE)
    } else {
      sc <- sqrt(vif_raw)
      data.frame(term = names(vif_raw), gvif = unname(vif_raw), df = 1,
                 gvif_scaled = unname(sc), high_collinearity = unname(sc > 2.24),
                 status = "SUCCESS", detail = "OK", stringsAsFactors = FALSE)
    }
  }

  bp_err <- NULL
  bp <- tryCatch(lmtest::bptest(m3), error = function(e) { bp_err <<- conditionMessage(e); NULL })
  rst_err <- NULL
  rst <- tryCatch(lmtest::resettest(m3, power = 2:3, type = "fitted"), error = function(e) { rst_err <<- conditionMessage(e); NULL })

  cooks <- stats::cooks.distance(m3)
  lev <- stats::hatvalues(m3)
  cook_thr <- 4 / n
  lev_thr <- 2 * p / n

  f_lin_age <- stats::reformulate(build_m3_terms(df, age_spec = "linear"), response = "Y")
  m3_lin_age <- tryCatch(stats::lm(f_lin_age, data = df), error = function(e) NULL)
  an_age <- if (!is.null(m3_lin_age)) tryCatch(stats::anova(m3_lin_age, m3), error = function(e) NULL) else NULL

  m3_sp_price <- tryCatch({
    rhs <- c("splines::ns(P, df = 3)", setdiff(build_m3_terms(df), "P"))
    stats::lm(stats::reformulate(rhs, response = "Y"), data = df)
  }, error = function(e) NULL)
  an_price <- if (!is.null(m3_sp_price)) tryCatch(stats::anova(m3, m3_sp_price), error = function(e) NULL) else NULL

  max_gvif <- if (any(gvif_tab$status == "SUCCESS")) max(gvif_tab$gvif_scaled, na.rm = TRUE) else NA_real_
  gvif_st <- if (any(gvif_tab$status == "FAILED")) "FAILED" else if (all(gvif_tab$status == "NOT_APPLICABLE")) "NOT_APPLICABLE" else "SUCCESS"

  summary_tab <- data.frame(
    check = c("Breusch-Pagan (heteroskedasticity)",
              "Ramsey RESET (functional form, power 2:3)",
              "Nonlinearity of age (ns df=3 vs linear)",
              "Nonlinearity of log1p(price) (ns df=3 vs linear)",
              "Cook's distance > 4/n",
              "Leverage > 2p/n",
              "Max GVIF^(1/(2*df)) > 2.24"),
    statistic = c(if (!is.null(bp)) unname(bp$statistic) else NA_real_,
                  if (!is.null(rst)) unname(rst$statistic) else NA_real_,
                  if (!is.null(an_age) && nrow(an_age) >= 2L) an_age$F[2] else NA_real_,
                  if (!is.null(an_price) && nrow(an_price) >= 2L) an_price$F[2] else NA_real_,
                  sum(cooks > cook_thr, na.rm = TRUE),
                  sum(lev > lev_thr, na.rm = TRUE),
                  max_gvif),
    p_value = c(if (!is.null(bp)) bp$p.value else NA_real_,
                if (!is.null(rst)) rst$p.value else NA_real_,
                if (!is.null(an_age) && nrow(an_age) >= 2L) an_age$`Pr(>F)`[2] else NA_real_,
                if (!is.null(an_price) && nrow(an_price) >= 2L) an_price$`Pr(>F)`[2] else NA_real_,
                NA_real_, NA_real_, NA_real_),
    threshold = c("p < 0.05 -> робастні SE обов'язкові",
                  "p < 0.05 -> можлива нелінійність специфікації",
                  "p < 0.05 -> виправданий сплайн віку",
                  "p < 0.05 -> можлива нелінійність P",
                  sprintf("4/n = %.5f (%d ігор)", cook_thr, sum(cooks > cook_thr, na.rm = TRUE)),
                  sprintf("2p/n = %.5f (%d ігор)", lev_thr, sum(lev > lev_thr, na.rm = TRUE)),
                  "2.24 (VIF = 5)"),
    status = c(if (!is.null(bp)) "SUCCESS" else "FAILED",
               if (!is.null(rst)) "SUCCESS" else "FAILED",
               if (!is.null(an_age) && nrow(an_age) >= 2L && is.finite(an_age$F[2])) "SUCCESS" else "NOT_APPLICABLE",
               if (!is.null(an_price) && nrow(an_price) >= 2L && is.finite(an_price$F[2])) "SUCCESS" else "NOT_APPLICABLE",
               if (all(is.na(cooks))) "FAILED" else "SUCCESS",
               if (all(is.na(lev))) "FAILED" else "SUCCESS",
               gvif_st),
    detail = c(bp_err %||% "OK", rst_err %||% "OK",
               if (!is.null(an_age) && nrow(an_age) >= 2L && is.finite(an_age$F[2])) "OK" else "не порівняно (замало унікальних значень віку)",
               if (!is.null(an_price) && nrow(an_price) >= 2L && is.finite(an_price$F[2])) "OK" else "не порівняно (замало унікальних цін)",
               "OK", "OK",
               if (gvif_st == "SUCCESS") "OK" else gvif_tab$detail[1]),
    stringsAsFactors = FALSE
  )

  resid_df <- data.frame(
    appid = df$appid,
    fitted = stats::fitted(m3),
    resid = stats::resid(m3),
    std_resid = stats::rstandard(m3),
    cooks_d = cooks,
    leverage = lev,
    stringsAsFactors = FALSE
  )

  overall_st <- if (any(summary_tab$status == "FAILED")) "PARTIAL_FAILED" else "SUCCESS"
  list(status = overall_st, reason = if (overall_st == "SUCCESS") "OK" else "Є невдалі діагностичні перевірки",
       summary = summary_tab, gvif = gvif_tab, residuals = resid_df)
}

# Post-hoc розвідувальні перевірки специфікації (HC3/Cluster-робастні тести нелінійності,
# згладжена крива P у межах спостережуваного діапазону, деталізація кластерів і топ-10 Cook's D).
# Не змінює первинні підтверджувальні моделі M1-M3 та вердикти H2.
run_posthoc_exploratory_diagnostics <- function(core_res, diag_res) {
  df <- core_res$df
  m3 <- core_res$models$M3
  n <- if (!is.null(df)) nrow(df) else 0L

  dev_raw <- if (!is.null(df)) df$developer_main else character()
  n_na_dev <- sum(is.na(dev_raw) | !nzchar(dev_raw))
  n_named_dev <- length(unique(dev_raw[!is.na(dev_raw) & nzchar(dev_raw)]))
  cl_tab <- if (!is.null(df) && n > 0L) table(df$developer_cluster) else integer()

  # Топ-10 впливових спостережень за відстанню Кука
  rd <- if (!is.null(diag_res)) diag_res$residuals else NULL
  top_infl <- if (!is.null(rd) && nrow(rd) > 0L && n > 0L) {
    ord <- rd[order(-rd$cooks_d), , drop = FALSE]
    tk <- utils::head(ord, 10L)
    meta_cols <- intersect(c("appid", "name", "price_usd", "total_reviews", "age_years", "genre_indie", "mode_group"), names(df))
    tk <- merge(tk, df[, meta_cols, drop = FALSE], by = "appid", all.x = TRUE, sort = FALSE)
    tk <- tk[order(-tk$cooks_d), , drop = FALSE]
    tk$cook_threshold_4n <- 4 / n
    tk$ratio_to_4n <- tk$cooks_d / (4 / n)
    rownames(tk) <- NULL
    tk
  } else {
    data.frame(appid = integer(), fitted = numeric(), resid = numeric(), std_resid = numeric(),
               cooks_d = numeric(), leverage = numeric(), cook_threshold_4n = numeric(),
               ratio_to_4n = numeric(), stringsAsFactors = FALSE)
  }

  # Явний реєстр очікуваних post-hoc перевірок: жоден збій не губиться мовчки (J8)
  expected_checks <- list(
    list(id = "price_nl_hc3", check = "Price nonlinearity ns(P, df=3) vs P", se_type = "HC3"),
    list(id = "price_nl_cl",  check = "Price nonlinearity ns(P, df=3) vs P", se_type = "Cluster(developer)"),
    list(id = "age_nl_hc3",   check = "Age nonlinearity ns(age, df=3) vs linear", se_type = "HC3"),
    list(id = "reset_hc3",    check = "Heteroskedastic-robust RESET (fitted^2, fitted^3)", se_type = "HC3"),
    list(id = "reset_cl",     check = "Cluster-robust RESET (fitted^2, fitted^3)", se_type = "Cluster(developer)")
  )
  spec_map <- stats::setNames(lapply(expected_checks, function(e) {
    data.frame(
      check_id = e$id, check = e$check, se_type = e$se_type,
      f_stat = NA_real_, df1 = NA_integer_, df2 = NA_integer_,
      p_value = NA_real_, r2_m3 = NA_real_, r2_alt = NA_real_,
      status = "NOT_APPLICABLE", note = "Не виконано через відсутні або недостатні дані",
      stringsAsFactors = FALSE
    )
  }), vapply(expected_checks, function(e) e$id, character(1)))

  set_spec <- function(id, status, note, stat = NA_real_, df_num = NA_integer_, df_den = NA_integer_,
                       p_val = NA_real_, r2_lin = NA_real_, r2_alt = NA_real_) {
    row <- spec_map[[id]]
    row$f_stat <- as.numeric(stat)
    row$df1 <- as.integer(df_num)
    row$df2 <- as.integer(df_den)
    row$p_value <- as.numeric(p_val)
    row$r2_m3 <- as.numeric(r2_lin)
    row$r2_alt <- as.numeric(r2_alt)
    row$status <- as.character(status)
    row$note <- as.character(note)
    spec_map[[id]] <<- row
  }

  run_wald_safe <- function(id, m_base, m_alt, vcov_fn, r2_lin, r2_alt, ok_note) {
    err_msg <- NULL
    wt <- tryCatch(
      lmtest::waldtest(m_base, m_alt, vcov = vcov_fn),
      error = function(e) { err_msg <<- conditionMessage(e); NULL }
    )
    if (is.null(wt) || nrow(wt) < 2L || !is.finite(wt$F[2]) || !is.finite(wt$`Pr(>F)`[2])) {
      set_spec(id, "FAILED", paste("Помилка Wald-тесту:", err_msg %||% "нескінченний результат"),
               r2_lin = r2_lin, r2_alt = r2_alt)
    } else {
      set_spec(id, "SUCCESS", ok_note,
               stat = wt$F[2], df_num = wt$Df[2], df_den = wt$Res.Df[2],
               p_val = wt$`Pr(>F)`[2], r2_lin = r2_lin, r2_alt = r2_alt)
    }
  }

  r2_m3 <- tryCatch(summary(m3)$r.squared, error = function(e) NA_real_)
  curve_df <- data.frame(
    P = numeric(), price_usd = numeric(), y_linear = numeric(),
    ci_linear_low = numeric(), ci_linear_high = numeric(),
    y_spline = numeric(), ci_spline_low = numeric(), ci_spline_high = numeric(),
    n_support_band = integer(), stringsAsFactors = FALSE
  )
  ref_matches_n <- NA_integer_
  ref_desc <- NA_character_

  if (is.null(m3) || !identical(stats::nobs(m3), n) || n < 10L) {
    for (id in names(spec_map)) set_spec(id, "NOT_APPLICABLE", "Модель M3 відсутня або не відповідає N")
  } else {
    # 1. Нелінійність ціни ns(P, df=3) + крива прогнозу
    if (length(unique(df$P)) < 6L) {
      set_spec("price_nl_hc3", "NOT_APPLICABLE", "Замало унікальних значень P (< 6)", r2_lin = r2_m3)
      set_spec("price_nl_cl", "NOT_APPLICABLE", "Замало унікальних значень P (< 6)", r2_lin = r2_m3)
    } else {
      ns_p <- splines::ns(df$P, df = 3L)
      res_p <- qr.resid(qr(cbind(1, df$P)), ns_p)
      qr_p <- qr(res_p)
      if (qr_p$rank < 2L) {
        set_spec("price_nl_hc3", "NOT_APPLICABLE", "Ранг нелінійних компонент P < 2", r2_lin = r2_m3)
        set_spec("price_nl_cl", "NOT_APPLICABLE", "Ранг нелінійних компонент P < 2", r2_lin = r2_m3)
      } else {
        q_p <- qr.Q(qr_p)[, 1:2, drop = FALSE]
        df_w <- df; df_w$p_nl1 <- q_p[, 1]; df_w$p_nl2 <- q_p[, 2]
        err_sp <- NULL
        m3_sp <- tryCatch(stats::lm(stats::update(core_res$formulas$M3, . ~ . + p_nl1 + p_nl2), data = df_w),
                          error = function(e) { err_sp <<- conditionMessage(e); NULL })
        if (is.null(m3_sp) || !identical(stats::nobs(m3_sp), n)) {
          set_spec("price_nl_hc3", "FAILED", paste("Помилка оцінки сплайна P:", err_sp %||% "nobs mismatch"), r2_lin = r2_m3)
          set_spec("price_nl_cl", "FAILED", paste("Помилка оцінки сплайна P:", err_sp %||% "nobs mismatch"), r2_lin = r2_m3)
        } else {
          r2_sp <- summary(m3_sp)$r.squared
          run_wald_safe("price_nl_hc3", m3, m3_sp, function(x) sandwich::vcovHC(x, type = "HC3"),
                        r2_m3, r2_sp, "Post-hoc Wald test на тій самій вибірці")
          if (length(unique(df_w$developer_cluster)) >= 2L) {
            run_wald_safe("price_nl_cl", m3, m3_sp, function(x) sandwich::vcovCL(x, cluster = df_w$developer_cluster, type = "HC1"),
                          r2_m3, r2_sp, "Post-hoc Wald test на тій самій вибірці")
          } else {
            set_spec("price_nl_cl", "NOT_APPLICABLE", "Менше 2 кластерів розробників", r2_lin = r2_m3, r2_alt = r2_sp)
          }

          # Крива прогнозу у межах спостережуваного діапазону на задокументованому референс-профілі
          m3_sp_nat <- tryCatch(stats::lm(stats::reformulate(c("splines::ns(P, df = 3)", setdiff(build_m3_terms(df), "P")), response = "Y"), data = df),
                                error = function(e) NULL)
          v_lin <- safe_vcov_hc3(m3)
          v_spn <- if (!is.null(m3_sp_nat)) safe_vcov_hc3(m3_sp_nat) else NULL
          if (!is.null(m3_sp_nat) && !is.null(v_lin) && !is.null(v_spn)) {
            p_grid <- seq(min(df$P), max(df$P), length.out = 50L)
            ref <- df[rep(1L, length(p_grid)), , drop = FALSE]
            ref$P <- p_grid
            ref$price_usd <- expm1(p_grid)
            ref$age_years <- stats::median(df$age_years, na.rm = TRUE)
            ref$indie <- as.integer(stats::median(df$indie, na.rm = TRUE) >= 0.5)
            mode_top <- names(sort(table(df$mode_group), decreasing = TRUE))[1]
            ref$mode_group <- factor(mode_top, levels = levels(df$mode_group))
            for (gc in GENRE_MODEL_COLS) if (gc %in% names(ref)) ref[[gc]] <- mean(df[[gc]] %in% TRUE) >= 0.5
            ref$n_platforms <- round(stats::median(df$n_platforms, na.rm = TRUE))

            match_mask <- (df$indie == ref$indie[1]) & (as.character(df$mode_group) == as.character(ref$mode_group[1])) & (df$n_platforms == ref$n_platforms[1])
            for (gc in intersect(GENRE_MODEL_COLS, names(df))) {
              match_mask <- match_mask & ((df[[gc]] %in% TRUE) == (ref[[gc]][1] %in% TRUE))
            }
            ref_matches_n <- as.integer(sum(match_mask))
            ref_desc <- sprintf("indie=%d; mode=%s; n_platforms=%d; age=%.2f; точний збіг контролів у даних: %d/%d ігор",
                                ref$indie[1], as.character(ref$mode_group[1]), as.integer(ref$n_platforms[1]),
                                ref$age_years[1], ref_matches_n, n)

            X_l <- stats::model.matrix(stats::delete.response(stats::terms(m3)), ref)
            X_s <- stats::model.matrix(stats::delete.response(stats::terms(m3_sp_nat)), ref)
            y_l <- as.numeric(stats::predict(m3, newdata = ref))
            y_s <- as.numeric(stats::predict(m3_sp_nat, newdata = ref))
            if (!identical(colnames(X_s), names(stats::coef(m3_sp_nat))) || !identical(colnames(X_s), colnames(v_spn))) {
              stop("Помилка узгодження матриці дизайну та vcov для сплайн-прогнозу P.", call. = FALSE)
            }
            se_l <- sqrt(pmax(0, diag(X_l %*% v_lin %*% t(X_l))))
            se_s <- sqrt(pmax(0, diag(X_s %*% v_spn %*% t(X_s))))
            n_supp <- vapply(p_grid, function(pg) sum(abs(df$P - pg) <= 0.25), integer(1))
            curve_df <- data.frame(
              P = p_grid,
              price_usd = expm1(p_grid),
              y_linear = y_l,
              ci_linear_low = y_l - 1.96 * se_l,
              ci_linear_high = y_l + 1.96 * se_l,
              y_spline = y_s,
              ci_spline_low = y_s - 1.96 * se_s,
              ci_spline_high = y_s + 1.96 * se_s,
              n_support_band = n_supp,
              stringsAsFactors = FALSE
            )
          }
        }
      }
    }

    # 2. Нелінійність віку ns(age, df=3) vs linear
    if (length(unique(df$age_years)) < 6L) {
      set_spec("age_nl_hc3", "NOT_APPLICABLE", "Замало унікальних значень віку (< 6)", r2_lin = r2_m3)
    } else {
      ns_a <- splines::ns(df$age_years, df = 3L)
      res_a <- qr.resid(qr(cbind(1, df$age_years)), ns_a)
      qr_a <- qr(res_a)
      if (qr_a$rank < 2L) {
        set_spec("age_nl_hc3", "NOT_APPLICABLE", "Ранг нелінійних компонент віку < 2", r2_lin = r2_m3)
      } else {
        q_a <- qr.Q(qr_a)[, 1:2, drop = FALSE]
        df_wa <- df; df_wa$a_nl1 <- q_a[, 1]; df_wa$a_nl2 <- q_a[, 2]
        rhs_lin_age <- build_m3_terms(df_wa, age_spec = "linear")
        err_a <- NULL
        m3_lin_a <- tryCatch(stats::lm(stats::reformulate(rhs_lin_age, response = "Y"), data = df_wa), error = function(e) { err_a <<- conditionMessage(e); NULL })
        m3_sp_a  <- tryCatch(stats::lm(stats::reformulate(c(rhs_lin_age, "a_nl1", "a_nl2"), response = "Y"), data = df_wa), error = function(e) { err_a <<- conditionMessage(e); NULL })
        if (is.null(m3_lin_a) || is.null(m3_sp_a)) {
          set_spec("age_nl_hc3", "FAILED", paste("Помилка оцінки вікової нелінійності:", err_a %||% "NULL model"))
        } else {
          run_wald_safe("age_nl_hc3", m3_lin_a, m3_sp_a, function(x) sandwich::vcovHC(x, type = "HC3"),
                        summary(m3_lin_a)$r.squared, r2_m3, "Post-hoc Wald test на тій самій вибірці")
        }
      }
    }

    # 3. Робастні тести RESET (fitted^2, fitted^3)
    df_rst <- df
    df_rst$fit_sq <- stats::fitted(m3)^2
    df_rst$fit_cu <- stats::fitted(m3)^3
    err_rst <- NULL
    m3_rst <- tryCatch(stats::lm(stats::update(core_res$formulas$M3, . ~ . + fit_sq + fit_cu), data = df_rst),
                       error = function(e) { err_rst <<- conditionMessage(e); NULL })
    if (is.null(m3_rst)) {
      set_spec("reset_hc3", "FAILED", paste("Помилка розширеної моделі RESET:", err_rst %||% "NULL"), r2_lin = r2_m3)
      set_spec("reset_cl", "FAILED", paste("Помилка розширеної моделі RESET:", err_rst %||% "NULL"), r2_lin = r2_m3)
    } else {
      r2_rst <- summary(m3_rst)$r.squared
      run_wald_safe("reset_hc3", m3, m3_rst, function(x) sandwich::vcovHC(x, type = "HC3"),
                    r2_m3, r2_rst, "Post-hoc робастний RESET")
      if (length(unique(df_rst$developer_cluster)) >= 2L) {
        run_wald_safe("reset_cl", m3, m3_rst, function(x) sandwich::vcovCL(x, cluster = df_rst$developer_cluster, type = "HC1"),
                      r2_m3, r2_rst, "Post-hoc кластерно-робастний RESET")
      } else {
        set_spec("reset_cl", "NOT_APPLICABLE", "Менше 2 кластерів розробників", r2_lin = r2_m3, r2_alt = r2_rst)
      }
    }
  }

  cluster_summary <- data.frame(
    n_obs = as.integer(n),
    n_clusters = as.integer(length(cl_tab)),
    n_named_developers = as.integer(n_named_dev),
    n_na_developer_apps = as.integer(n_na_dev),
    n_singletons = as.integer(sum(cl_tab == 1L)),
    n_multi_clusters = as.integer(sum(cl_tab > 1L)),
    max_cluster_size = as.integer(if (length(cl_tab)) max(cl_tab) else 0L),
    q99_cluster_size = as.numeric(if (length(cl_tab)) stats::quantile(as.numeric(cl_tab), 0.99, names = FALSE) else 0),
    ref_profile_exact_matches = as.integer(ref_matches_n),
    ref_profile_desc = as.character(ref_desc %||% ""),
    stringsAsFactors = FALSE
  )

  spec_tests <- do.call(rbind, spec_map)
  rownames(spec_tests) <- NULL

  list(
    spec_tests = spec_tests,
    price_curve = curve_df,
    cluster_summary = cluster_summary,
    top_influential = top_infl
  )
}
