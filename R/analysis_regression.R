# Модуль регресійного аналізу (M1–M3, M3F, H3 неоднорідність) і діагностики.
# Відповідає протоколу REPLICATION_PROTOCOL.md §11.

GENRE_MODEL_COLS <- c("genre_action", "genre_adventure", "genre_casual", "genre_rpg",
                      "genre_simulation", "genre_strategy", "genre_sports", "genre_racing",
                      "genre_mmo", "genre_early_access")

prepare_regression_sample <- function(games, include_free = FALSE) {
  ok <- (games$in_analysis_base %in% TRUE) &
        !is.na(games$price_usd) &
        !is.na(games$age_years) &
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
    if (length(unique(df$release_year_f)) > 1L) terms <- c(terms, "release_year_f")
  }
  if (include_indie && length(unique(df$indie)) > 1L) terms <- c(terms, "indie")
  if (include_mode && length(unique(df$mode_group)) > 1L) terms <- c(terms, "mode_group")
  terms <- c(terms, active_genre_cols(df))
  if (length(unique(df$n_platforms)) > 1L) terms <- c(terms, "n_platforms")
  c(terms, extra_terms)
}

extract_vcov_summary <- function(fit, vcov_mat, model_name, se_type) {
  ct <- lmtest::coeftest(fit, vcov. = vcov_mat)
  z <- stats::qnorm(0.975)
  est <- ct[, "Estimate"]
  se <- ct[, "Std. Error"]
  pval <- ct[, "Pr(>|t|)"]
  sm <- summary(fit)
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
    stringsAsFactors = FALSE
  )
}

fit_core_models <- function(games) {
  df <- prepare_regression_sample(games, include_free = FALSE)
  df_all <- prepare_regression_sample(games, include_free = TRUE)
  if (nrow(df) < 30L) stop("Замало спостережень у вибірці регресії (N < 30).", call. = FALSE)

  n_u_age <- length(unique(df$age_years))
  age_term <- if (n_u_age >= 5L) "splines::ns(age_years, df = 3)" else "age_years"

  f_m1 <- stats::as.formula("Y ~ P")
  m2_terms <- c("P", age_term, if (length(unique(df$indie)) > 1L) "indie",
                if (length(unique(df$mode_group)) > 1L) "mode_group")
  f_m2 <- stats::reformulate(m2_terms, response = "Y")
  f_m3 <- stats::reformulate(build_m3_terms(df, include_free = FALSE), response = "Y")
  f_m3f <- stats::reformulate(build_m3_terms(df_all, include_free = TRUE), response = "Y")

  m1 <- stats::lm(f_m1, data = df)
  m2 <- stats::lm(f_m2, data = df)
  m3 <- stats::lm(f_m3, data = df)
  m3f <- stats::lm(f_m3f, data = df_all)

  # H3: M2 + indie * P
  h3_terms <- c("P * indie", age_term, if (length(unique(df$mode_group)) > 1L) "mode_group")
  f_h3 <- stats::reformulate(h3_terms, response = "Y")
  h3 <- stats::lm(f_h3, data = df)

  vc_hc3 <- function(m) sandwich::vcovHC(m, type = "HC3")
  vc_cl <- function(m, d) sandwich::vcovCL(m, cluster = d$developer_cluster, type = "HC1")

  tab_main <- rbind(
    extract_vcov_summary(m1, vc_hc3(m1), "M1", "HC3"),
    extract_vcov_summary(m2, vc_hc3(m2), "M2", "HC3"),
    extract_vcov_summary(m3, vc_hc3(m3), "M3", "HC3"),
    extract_vcov_summary(m3, vc_cl(m3, df), "M3_CL", "Cluster(developer)"),
    extract_vcov_summary(m3f, vc_hc3(m3f), "M3F", "HC3")
  )

  # Контраст H3: нахил Non-Indie, Indie і різниця нахилів (indie × P)
  v_h3 <- vc_hc3(h3)
  cf_h3 <- stats::coef(h3)
  z <- stats::qnorm(0.975)
  h3_contrast <- if ("P:indie" %in% names(cf_h3)) {
    b_non <- cf_h3[["P"]]
    se_non <- sqrt(v_h3["P", "P"])
    b_diff <- cf_h3[["P:indie"]]
    se_diff <- sqrt(v_h3["P:indie", "P:indie"])
    b_ind <- b_non + b_diff
    se_ind <- sqrt(v_h3["P", "P"] + v_h3["P:indie", "P:indie"] + 2 * v_h3["P", "P:indie"])
    p_diff <- lmtest::coeftest(h3, vcov. = v_h3)["P:indie", "Pr(>|t|)"]
    data.frame(
      group = c("Non-Indie slope", "Indie slope", "Contrast (Indie - Non-Indie)"),
      estimate = c(b_non, b_ind, b_diff),
      std_error = c(se_non, se_ind, se_diff),
      ci_low = c(b_non - z * se_non, b_ind - z * se_ind, b_diff - z * se_diff),
      ci_high = c(b_non + z * se_non, b_ind + z * se_ind, b_diff + z * se_diff),
      p_value = c(NA_real_, NA_real_, p_diff),
      n = nrow(df),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(group = character(), estimate = numeric(), std_error = numeric(),
               ci_low = numeric(), ci_high = numeric(), p_value = numeric(), n = integer())
  }

  list(df = df, df_all = df_all, models = list(M1 = m1, M2 = m2, M3 = m3, M3F = m3f, H3 = h3),
       table = tab_main, h3_contrast = h3_contrast)
}

run_m3_diagnostics <- function(m3, df) {
  n <- stats::nobs(m3)
  p <- length(stats::coef(m3))

  # GVIF
  vif_raw <- tryCatch(car::vif(m3), error = function(e) NULL)
  gvif_tab <- if (is.null(vif_raw)) {
    data.frame(term = character(), gvif = numeric(), df = numeric(), gvif_scaled = numeric(), high_collinearity = logical())
  } else if (is.matrix(vif_raw)) {
    sc <- vif_raw[, "GVIF^(1/(2*Df))"]
    data.frame(term = rownames(vif_raw), gvif = vif_raw[, "GVIF"], df = vif_raw[, "Df"],
               gvif_scaled = unname(sc), high_collinearity = unname(sc > 2.24), stringsAsFactors = FALSE)
  } else {
    sc <- sqrt(vif_raw)
    data.frame(term = names(vif_raw), gvif = unname(vif_raw), df = 1,
               gvif_scaled = unname(sc), high_collinearity = unname(sc > 2.24), stringsAsFactors = FALSE)
  }

  bp <- tryCatch(lmtest::bptest(m3), error = function(e) list(statistic = NA_real_, p.value = NA_real_))
  rst <- tryCatch(lmtest::resettest(m3, power = 2:3, type = "fitted"), error = function(e) list(statistic = NA_real_, p.value = NA_real_))

  cooks <- stats::cooks.distance(m3)
  lev <- stats::hatvalues(m3)
  cook_thr <- 4 / n
  lev_thr <- 2 * p / n

  # Нелінійність віку та ціни
  f_lin_age <- stats::reformulate(build_m3_terms(df, age_spec = "linear"), response = "Y")
  m3_lin_age <- stats::lm(f_lin_age, data = df)
  an_age <- tryCatch(stats::anova(m3_lin_age, m3), error = function(e) NULL)

  m3_sp_price <- tryCatch({
    rhs <- c("splines::ns(P, df = 3)", setdiff(build_m3_terms(df), "P"))
    stats::lm(stats::reformulate(rhs, response = "Y"), data = df)
  }, error = function(e) NULL)
  an_price <- if (!is.null(m3_sp_price)) tryCatch(stats::anova(m3, m3_sp_price), error = function(e) NULL) else NULL

  summary_tab <- data.frame(
    check = c("Breusch-Pagan (heteroskedasticity)",
              "Ramsey RESET (functional form, power 2:3)",
              "Nonlinearity of age (ns df=3 vs linear)",
              "Nonlinearity of log1p(price) (ns df=3 vs linear)",
              "Cook's distance > 4/n",
              "Leverage > 2p/n",
              "Max GVIF^(1/(2*df)) > 2.24"),
    statistic = c(unname(bp$statistic), unname(rst$statistic),
                  if (!is.null(an_age)) an_age$F[2] else NA_real_,
                  if (!is.null(an_price)) an_price$F[2] else NA_real_,
                  sum(cooks > cook_thr, na.rm = TRUE),
                  sum(lev > lev_thr, na.rm = TRUE),
                  if (nrow(gvif_tab)) max(gvif_tab$gvif_scaled, na.rm = TRUE) else NA_real_),
    p_value = c(bp$p.value, rst$p.value,
                if (!is.null(an_age)) an_age$`Pr(>F)`[2] else NA_real_,
                if (!is.null(an_price)) an_price$`Pr(>F)`[2] else NA_real_,
                NA_real_, NA_real_, NA_real_),
    threshold = c("p < 0.05 -> робастні SE обов'язкові",
                  "p < 0.05 -> можлива нелінійність специфікації",
                  "p < 0.05 -> виправданий сплайн віку",
                  "p < 0.05 -> можлива нелінійність P",
                  sprintf("4/n = %.5f (%d ігор)", cook_thr, sum(cooks > cook_thr, na.rm = TRUE)),
                  sprintf("2p/n = %.5f (%d ігор)", lev_thr, sum(lev > lev_thr, na.rm = TRUE)),
                  "2.24 (VIF = 5)"),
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

  list(summary = summary_tab, gvif = gvif_tab, residuals = resid_df)
}
