# Модуль перевірок стійкості (R1–R10), стратифікованого плацебо та фінальних вердиктів.
# Відповідає протоколу REPLICATION_PROTOCOL.md §11 і уточненням §14 (v1.0.2).

H2_MANDATORY_SPECS <- c("R1", "R3", "R4a", "R4b", "R4c", "R5a", "R5b", "R5c", "R6", "R9")

planned_robustness_registry <- function() {
  specs <- list(
    list(id = "M3_base", obj = "Базова повна специфікація (орієнтир)", chg = "M3 на повній вибірці (HC3)", req = FALSE, h2 = FALSE, cond = FALSE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "M3_on_R1_sample", obj = "Відокремити зміну вибірки від зміни ціни", chg = "Базова M3 на підмножині з відомою price_final_usd", req = FALSE, h2 = FALSE, cond = TRUE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "R1", obj = "Стійкість до поточної ціни зі знижкою", chg = "Ціна зі знижкою log1p(price_final_usd)", req = TRUE, h2 = TRUE, cond = FALSE, sc = "OLS log1p(reviews) ~ log1p(price_final)", cmp = TRUE),
    list(id = "R3", obj = "Роль топ-1% екстремально популярних хітів", chg = "Без верхнього 1% за total_reviews", req = TRUE, h2 = TRUE, cond = FALSE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "R4a", obj = "Чутливість до лінійного кодування віку", chg = "Вік як лінійна змінна (замість ns df=3)", req = TRUE, h2 = TRUE, cond = FALSE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "R4b", obj = "Чутливість до фіксованих ефектів року релізу", chg = "Фіксовані ефекти року випуску", req = TRUE, h2 = TRUE, cond = FALSE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "M3_on_R4c_sample", obj = "Відокремити зміну вибірки від точності дати", chg = "Базова M3 на підмножині release_precision='day'", req = FALSE, h2 = FALSE, cond = TRUE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "R4c", obj = "Стійкість за виключення неточних дат (місяць/рік)", chg = "Лише ігри з точною датою (precision='day')", req = TRUE, h2 = TRUE, cond = FALSE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "R5a", obj = "Вплив контролів: мінімальний контроль віку", chg = "Контролі: лише вік", req = TRUE, h2 = TRUE, cond = FALSE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "R5b", obj = "Вплив контролів: вік + Indie", chg = "Контролі: вік + Indie", req = TRUE, h2 = TRUE, cond = FALSE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "R5c", obj = "Вплив контролів: модель M2", chg = "Контролі: M2 (вік + Indie + режим)", req = TRUE, h2 = TRUE, cond = FALSE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "M3_on_R5e_sample", obj = "Відокремити зміну вибірки від контролю мов", chg = "Базова M3 на підмножині з відомою supported_languages_n", req = FALSE, h2 = FALSE, cond = TRUE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "R5e", obj = "Приклад потенційно поганого контролю (локалізація)", chg = "M3 + log1p(supported_languages_n)", req = FALSE, h2 = FALSE, cond = TRUE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "R6", obj = "Лічильна альтернатива без log1p цілі", chg = "Negative Binomial на сирих total_reviews", req = TRUE, h2 = TRUE, cond = FALSE, sc = "NB log-mean (інша шкала, не порівнювати з OLS напряму)", cmp = FALSE),
    list(id = "R7_Indie", obj = "Оцінка в підгрупі Indie", chg = "Лише Indie (M3 без indie)", req = FALSE, h2 = FALSE, cond = TRUE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "R7_Non-Indie", obj = "Оцінка в підгрупі Non-Indie", chg = "Лише Non-Indie (M3 без indie)", req = FALSE, h2 = FALSE, cond = TRUE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "R8_single", obj = "Оцінка в підгрупі Single-player", chg = "Режим 'single' (M3 без mode_group)", req = FALSE, h2 = FALSE, cond = TRUE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "R8_multi", obj = "Оцінка в підгрупі Multiplayer", chg = "Режим 'multi' (M3 без mode_group)", req = FALSE, h2 = FALSE, cond = TRUE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "R8_both", obj = "Оцінка в підгрупі Both", chg = "Режим 'both' (M3 без mode_group)", req = FALSE, h2 = FALSE, cond = TRUE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "R9", obj = "Стійкість невизначеності до кластеризації", chg = "M3 із кластерними SE за developer_main", req = TRUE, h2 = TRUE, cond = FALSE, sc = "OLS log1p(reviews) ~ log1p(price)", cmp = TRUE),
    list(id = "R10", obj = "Чутливість до фільтрів відгуків", chg = "Альтернативні фільтри відгуків (offtopic/steam_purchase)", req = FALSE, h2 = FALSE, cond = TRUE, sc = "Окрема колекція (якщо зібрано)", cmp = TRUE)
  )
  do.call(rbind, lapply(specs, function(s) {
    data.frame(
      spec_id = s$id, objective = s$obj, changed = s$chg,
      required = s$req, h2_mandatory = s$h2, conditional = s$cond,
      scale = s$sc, scale_comparable_ols = s$cmp,
      stringsAsFactors = FALSE
    )
  }))
}

make_robust_row <- function(reg_row, n = NA_integer_, exec_status = "NOT_RUN",
                            estimate = NA_real_, std_error = NA_real_,
                            ci_low = NA_real_, ci_high = NA_real_, p_value = NA_real_,
                            est_method = NA_character_, warnings_text = NA_character_,
                            error_reason = NA_character_) {
  verdict <- if (exec_status != "SUCCESS") {
    switch(exec_status,
           FAILED = "ПОМИЛКА ВИКОНАННЯ",
           INSUFFICIENT_DATA = "НЕДОСТАТНЬО ДАНИХ",
           NOT_APPLICABLE = "НЕ ВИКОНАНО",
           NOT_RUN = "НЕ ВИКОНАНО",
           exec_status)
  } else if (!all(is.finite(c(estimate, std_error, ci_low, ci_high)))) {
    exec_status <- "FAILED"
    error_reason <- error_reason %||% "Нескінченні оцінки або ДІ"
    "ПОМИЛКА ВИКОНАННЯ"
  } else if (estimate > 0 && ci_low > 0) {
    "позитивний (ДІ > 0)"
  } else if (estimate < 0 && ci_high < 0) {
    "від'ємний (ДІ < 0)"
  } else {
    "ДІ охоплює 0"
  }

  data.frame(
    spec_id = reg_row$spec_id,
    objective = reg_row$objective,
    changed = reg_row$changed,
    required = reg_row$required,
    h2_mandatory = reg_row$h2_mandatory,
    scale = reg_row$scale,
    scale_comparable_ols = reg_row$scale_comparable_ols,
    n = as.integer(n),
    exec_status = exec_status,
    est_method = est_method %||% NA_character_,
    estimate = unname(estimate),
    std_error = unname(std_error),
    ci_low = unname(ci_low),
    ci_high = unname(ci_high),
    p_value = unname(p_value),
    verdict = verdict,
    warnings_text = warnings_text %||% NA_character_,
    error_reason = error_reason %||% NA_character_,
    stringsAsFactors = FALSE
  )
}

run_ols_spec <- function(reg_row, formula_obj, data, term = "P", se_kind = c("HC3", "Cluster(developer)"), min_n = 30L) {
  se_kind <- match.arg(se_kind)
  if (is.null(data) || nrow(data) < min_n) {
    return(make_robust_row(reg_row, n = if (is.null(data)) 0L else nrow(data),
                           exec_status = "INSUFFICIENT_DATA",
                           error_reason = sprintf("N = %d < мінімум %d", if (is.null(data)) 0L else nrow(data), min_n)))
  }
  warns <- character()
  err_msg <- NULL
  fit <- tryCatch(
    withCallingHandlers(
      stats::lm(formula_obj, data = data),
      warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") }
    ),
    error = function(e) { err_msg <<- conditionMessage(e); NULL }
  )
  w_str <- if (length(warns)) paste(unique(warns), collapse = "; ") else NA_character_
  if (is.null(fit)) {
    return(make_robust_row(reg_row, n = nrow(data), exec_status = "FAILED",
                           warnings_text = w_str, error_reason = err_msg %||% "Помилка lm()"))
  }
  id_chk <- check_model_identifiability(fit, data, focus_terms = term)
  if (!id_chk$ok) {
    return(make_robust_row(reg_row, n = nrow(data), exec_status = "FAILED",
                           warnings_text = w_str, error_reason = id_chk$reason))
  }
  vc <- if (se_kind == "HC3") safe_vcov_hc3(fit) else safe_vcov_cl(fit, data)
  if (is.null(vc) || !term %in% rownames(vc)) {
    return(make_robust_row(reg_row, n = nrow(data), exec_status = "FAILED",
                           warnings_text = w_str,
                           error_reason = paste("Не вдалося обчислити коваріаційну матрицю", se_kind)))
  }
  ct <- tryCatch(lmtest::coeftest(fit, vcov. = vc), error = function(e) NULL)
  if (is.null(ct) || !term %in% rownames(ct)) {
    return(make_robust_row(reg_row, n = nrow(data), exec_status = "FAILED",
                           warnings_text = w_str, error_reason = "Не вдалося отримати coeftest"))
  }
  est <- ct[term, "Estimate"]
  se <- ct[term, "Std. Error"]
  if (!is.finite(est) || !is.finite(se) || se <= 0) {
    return(make_robust_row(reg_row, n = nrow(data), exec_status = "FAILED",
                           warnings_text = w_str, error_reason = "Нескінченна або нульова стандартна похибка"))
  }
  z <- stats::qnorm(0.975)
  p_col <- grep("^Pr\\(>\\|", colnames(ct), value = TRUE)[1]
  make_robust_row(
    reg_row, n = stats::nobs(fit), exec_status = "SUCCESS",
    estimate = est, std_error = se, ci_low = est - z * se, ci_high = est + z * se,
    p_value = ct[term, p_col], est_method = paste0("OLS + ", se_kind),
    warnings_text = w_str
  )
}

# Negative Binomial із суворим контролем збіжності, theta, попереджень та кластерних SE (вимога §6.1).
fit_nb_robustness <- function(reg_row, df, nb_terms, term = "P") {
  if (is.null(df) || nrow(df) < 30L) {
    return(make_robust_row(reg_row, n = if (is.null(df)) 0L else nrow(df),
                           exec_status = "INSUFFICIENT_DATA",
                           error_reason = "Замало спостережень для Negative Binomial"))
  }
  if (length(unique(df$total_reviews)) <= 1L || max(df$total_reviews, na.rm = TRUE) <= 0) {
    return(make_robust_row(reg_row, n = nrow(df), exec_status = "INSUFFICIENT_DATA",
                           error_reason = "Нульова варіація або всі total_reviews == 0"))
  }
  if (length(unique(df$developer_cluster)) < 2L) {
    return(make_robust_row(reg_row, n = nrow(df), exec_status = "INSUFFICIENT_DATA",
                           error_reason = "Менше 2 кластерів developer_main"))
  }

  f_nb <- stats::reformulate(nb_terms, response = "total_reviews")
  warns <- character()
  err_msg <- NULL
  m_nb <- tryCatch(
    withCallingHandlers(
      MASS::glm.nb(f_nb, data = df, control = stats::glm.control(maxit = 100)),
      warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") }
    ),
    error = function(e) { err_msg <<- conditionMessage(e); NULL }
  )
  w_str <- if (length(warns)) paste(unique(warns), collapse = "; ") else NA_character_

  if (is.null(m_nb)) {
    return(make_robust_row(reg_row, n = nrow(df), exec_status = "FAILED",
                           warnings_text = w_str, error_reason = err_msg %||% "Помилка glm.nb()"))
  }
  if (!isTRUE(m_nb$converged)) {
    return(make_robust_row(reg_row, n = stats::nobs(m_nb), exec_status = "FAILED",
                           warnings_text = w_str, error_reason = "Negative Binomial не досягла збіжності (converged=FALSE)"))
  }
  if (is.null(m_nb$theta) || !is.finite(m_nb$theta) || m_nb$theta <= 0) {
    return(make_robust_row(reg_row, n = stats::nobs(m_nb), exec_status = "FAILED",
                           warnings_text = w_str, error_reason = "Некоректне або нескінченне значення theta"))
  }
  cf <- stats::coef(m_nb)
  if (!term %in% names(cf) || !is.finite(cf[[term]]) || stats::df.residual(m_nb) <= 0L) {
    return(make_robust_row(reg_row, n = stats::nobs(m_nb), exec_status = "FAILED",
                           warnings_text = w_str, error_reason = "Коефіцієнт P не оцінюється або df.residual <= 0"))
  }
  if (!identical(stats::nobs(m_nb), nrow(df))) {
    return(make_robust_row(reg_row, n = stats::nobs(m_nb), exec_status = "FAILED",
                           warnings_text = w_str, error_reason = "Кількість рядків моделі не збігається з кластерами"))
  }

  vc_err <- NULL
  vc_nb <- tryCatch(
    sandwich::vcovCL(m_nb, cluster = df$developer_cluster, type = "HC1"),
    error = function(e) { vc_err <<- conditionMessage(e); NULL }
  )
  if (is.null(vc_nb) || !term %in% rownames(vc_nb) || any(!is.finite(diag(vc_nb))) || any(diag(vc_nb) <= 0)) {
    return(make_robust_row(reg_row, n = stats::nobs(m_nb), exec_status = "FAILED",
                           warnings_text = w_str,
                           error_reason = paste("Не вдалося обчислити кластерні SE (vcovCL):", vc_err %||% "непридатна коваріація")))
  }

  ct <- tryCatch(lmtest::coeftest(m_nb, vcov. = vc_nb), error = function(e) NULL)
  if (is.null(ct) || !term %in% rownames(ct)) {
    return(make_robust_row(reg_row, n = stats::nobs(m_nb), exec_status = "FAILED",
                           warnings_text = w_str, error_reason = "Помилка coeftest для Negative Binomial"))
  }
  est <- ct[term, "Estimate"]
  se <- ct[term, "Std. Error"]
  z <- stats::qnorm(0.975)
  p_col <- grep("^Pr\\(>\\|", colnames(ct), value = TRUE)[1]
  make_robust_row(
    reg_row, n = stats::nobs(m_nb), exec_status = "SUCCESS",
    estimate = est, std_error = se, ci_low = est - z * se, ci_high = est + z * se,
    p_value = ct[term, p_col],
    est_method = sprintf("NB (theta=%.2f) + Cluster(developer)", m_nb$theta),
    warnings_text = w_str
  )
}

run_robustness_suite <- function(games, core_res) {
  reg <- planned_robustness_registry()
  row_for <- function(id) reg[reg$spec_id == id, , drop = FALSE]
  df <- core_res$df
  out <- list()

  out[[length(out) + 1L]] <- run_ols_spec(row_for("M3_base"), core_res$formulas$M3, df, "P", "HC3")

  # R1 + парна базова M3 на тій самій підмножині
  df_r1 <- df[!is.na(df$P_final) & is.finite(df$P_final), , drop = FALSE]
  if (nrow(df_r1) < nrow(df)) {
    out[[length(out) + 1L]] <- run_ols_spec(row_for("M3_on_R1_sample"),
                                            stats::reformulate(build_m3_terms(df_r1), response = "Y"), df_r1, "P", "HC3")
  }
  out[[length(out) + 1L]] <- run_ols_spec(
    row_for("R1"),
    stats::reformulate(c("P_final", setdiff(build_m3_terms(df_r1), "P")), response = "Y"),
    df_r1, term = "P_final", se_kind = "HC3"
  )

  # R3: без верхнього 1 %
  q99 <- stats::quantile(df$total_reviews, 0.99, na.rm = TRUE)
  df_r3 <- df[df$total_reviews <= q99, , drop = FALSE]
  out[[length(out) + 1L]] <- run_ols_spec(row_for("R3"), stats::reformulate(build_m3_terms(df_r3), response = "Y"), df_r3, "P", "HC3")

  # R4a / R4b / R4c
  out[[length(out) + 1L]] <- run_ols_spec(row_for("R4a"), stats::reformulate(build_m3_terms(df, age_spec = "linear"), response = "Y"), df, "P", "HC3")

  df_r4b <- df[!is.na(df$release_date), , drop = FALSE]
  yrs <- format(df_r4b$release_date, "%Y")
  yr_tab <- table(yrs)
  rare_yrs <- names(yr_tab[yr_tab < 10])
  if (length(rare_yrs) > 0 && length(unique(yrs)) > length(rare_yrs) + 1L) yrs[yrs %in% rare_yrs] <- "other"
  df_r4b$release_year_f <- factor(yrs)
  out[[length(out) + 1L]] <- run_ols_spec(row_for("R4b"), stats::reformulate(build_m3_terms(df_r4b, age_spec = "year_fe"), response = "Y"), df_r4b, "P", "HC3")

  df_r4c <- df[df$release_precision == "day", , drop = FALSE]
  if (nrow(df_r4c) < nrow(df)) {
    out[[length(out) + 1L]] <- run_ols_spec(row_for("M3_on_R4c_sample"),
                                            stats::reformulate(build_m3_terms(df_r4c), response = "Y"), df_r4c, "P", "HC3")
  }
  out[[length(out) + 1L]] <- run_ols_spec(row_for("R4c"), stats::reformulate(build_m3_terms(df_r4c), response = "Y"), df_r4c, "P", "HC3")

  # R5a, R5b, R5c, R5e
  age_sp <- if (length(unique(df$age_years)) >= 5L) "splines::ns(age_years, df = 3)" else if (length(unique(df$age_years)) > 1L) "age_years" else NULL
  out[[length(out) + 1L]] <- run_ols_spec(row_for("R5a"), stats::reformulate(c("P", age_sp), response = "Y"), df, "P", "HC3")
  out[[length(out) + 1L]] <- run_ols_spec(row_for("R5b"), stats::reformulate(c("P", age_sp, if (length(unique(df$indie)) > 1L) "indie"), response = "Y"), df, "P", "HC3")
  out[[length(out) + 1L]] <- run_ols_spec(row_for("R5c"), core_res$formulas$M2, df, "P", "HC3")

  df_lang <- df[!is.na(df$supported_languages_n) & is.finite(df$supported_languages_n), , drop = FALSE]
  if (nrow(df_lang) >= 30L && length(unique(df_lang$supported_languages_n)) > 1L) {
    if (nrow(df_lang) < nrow(df)) {
      out[[length(out) + 1L]] <- run_ols_spec(row_for("M3_on_R5e_sample"),
                                              stats::reformulate(build_m3_terms(df_lang), response = "Y"), df_lang, "P", "HC3")
    }
    out[[length(out) + 1L]] <- run_ols_spec(row_for("R5e"),
                                            stats::reformulate(build_m3_terms(df_lang, extra_terms = "log1p(supported_languages_n)"), response = "Y"),
                                            df_lang, "P", "HC3")
  } else {
    out[[length(out) + 1L]] <- make_robust_row(row_for("R5e"), n = nrow(df_lang), exec_status = "INSUFFICIENT_DATA",
                                               error_reason = "Недостатньо варіації supported_languages_n")
  }

  # R6: Negative Binomial
  out[[length(out) + 1L]] <- fit_nb_robustness(row_for("R6"), df, build_m3_terms(df))

  # R7: Indie / Non-Indie
  for (ind_val in c(1L, 0L)) {
    lbl <- if (ind_val == 1L) "Indie" else "Non-Indie"
    sub <- df[df$indie == ind_val, , drop = FALSE]
    out[[length(out) + 1L]] <- run_ols_spec(row_for(paste0("R7_", lbl)),
                                            stats::reformulate(build_m3_terms(sub, include_indie = FALSE), response = "Y"),
                                            sub, "P", "HC3", min_n = 30L)
  }

  # R8: режими гри (мінімум N >= 100 за протоколом §11)
  for (mg in c("single", "multi", "both")) {
    sub <- df[as.character(df$mode_group) == mg, , drop = FALSE]
    out[[length(out) + 1L]] <- run_ols_spec(row_for(paste0("R8_", mg)),
                                            stats::reformulate(build_m3_terms(sub, include_mode = FALSE), response = "Y"),
                                            sub, "P", "HC3", min_n = 100L)
  }

  # R9: кластеризовані SE за developer_main
  out[[length(out) + 1L]] <- run_ols_spec(row_for("R9"), core_res$formulas$M3, df, "P", "Cluster(developer)")

  # R10: умовна перевірка
  out[[length(out) + 1L]] <- make_robust_row(row_for("R10"), n = NA_integer_, exec_status = "NOT_APPLICABLE",
                                             error_reason = "Окрема підвибірка альтернативних фільтрів не збиралася (за умовою §11)")

  tab <- do.call(rbind, out)
  rownames(tab) <- NULL
  tab
}

# Стратифікована перестановка (діагностична симуляція, 10 страт: квінтиль віку × Indie) на базі M2.
run_placebo_permutation <- function(df, seed, n_iter = 1000L) {
  if (is.null(df) || nrow(df) < 30L || length(unique(df$P)) <= 1L) {
    return(list(status = "INSUFFICIENT_DATA", method = "stratified_permutation_diagnostic",
                observed_beta = NA_real_, n_iter = 0L, n_valid_iters = 0L, n_failed_iters = 0L,
                n_strata = 0L, n_nondegenerate_strata = 0L,
                seed = as.integer(seed) + 1L, perm_betas = numeric(),
                perm_mean = NA_real_, perm_sd = NA_real_, perm_q025 = NA_real_, perm_q975 = NA_real_,
                empirical_p = NA_real_,
                assumption_note = "Недостатньо спостережень для діагностики."))
  }

  n_u_age <- length(unique(df$age_years))
  age_term <- if (n_u_age >= 5L) "splines::ns(age_years, df = 3)" else if (n_u_age > 1L) "age_years" else NULL
  m2_terms <- c("P", age_term, if (length(unique(df$indie)) > 1L) "indie",
                if (length(unique(df$mode_group)) > 1L) "mode_group")
  f_m2 <- stats::reformulate(m2_terms, response = "Y")
  X <- stats::model.matrix(f_m2, data = df)
  y <- df$Y
  p_col <- which(colnames(X) == "P")
  if (length(p_col) != 1L) {
    stop("У матриці M2 для плацебо відсутній стовпець P.", call. = FALSE)
  }
  fit_obs <- stats::lm.fit(X, y)
  b_obs <- unname(fit_obs$coefficients[p_col])

  n_q <- min(5L, max(1L, length(unique(df$age_years))))
  age_q <- if (n_q > 1L) dplyr::ntile(df$age_years, n_q) else rep(1L, nrow(df))
  strata_idx <- split(seq_len(nrow(df)), interaction(age_q, df$indie, drop = TRUE))
  nondeg <- sum(vapply(strata_idx, function(idx) length(idx) > 1L && length(unique(X[idx, p_col])) > 1L, logical(1)))

  perm_betas <- with_local_seed(as.integer(seed) + 1L, {
    out <- rep(NA_real_, n_iter)
    Xp <- X
    p_vec <- X[, p_col]
    for (k in seq_len(n_iter)) {
      p_perm <- p_vec
      for (idx in strata_idx) {
        if (length(idx) > 1L) p_perm[idx] <- p_vec[idx[sample.int(length(idx))]]
      }
      Xp[, p_col] <- p_perm
      b_k <- tryCatch(unname(stats::lm.fit(Xp, y)$coefficients[p_col]), error = function(e) NA_real_)
      if (is.finite(b_k)) out[k] <- b_k
    }
    out
  })

  valid <- perm_betas[is.finite(perm_betas)]
  n_valid <- length(valid)
  n_failed <- n_iter - n_valid
  emp_p <- if (n_valid > 0L && is.finite(b_obs)) (1 + sum(abs(valid) >= abs(b_obs))) / (1 + n_valid) else NA_real_

  list(
    status = if (n_valid == n_iter && is.finite(b_obs) && nondeg > 0L) "SUCCESS" else "FAILED",
    method = "stratified_permutation_diagnostic",
    observed_beta = b_obs,
    n_iter = n_iter,
    n_valid_iters = n_valid,
    n_failed_iters = n_failed,
    n_strata = length(strata_idx),
    n_nondegenerate_strata = nondeg,
    seed = as.integer(seed) + 1L,
    perm_betas = valid,
    perm_mean = if (n_valid > 0L) mean(valid) else NA_real_,
    perm_sd = if (n_valid > 1L) stats::sd(valid) else NA_real_,
    perm_q025 = if (n_valid > 0L) unname(stats::quantile(valid, 0.025)) else NA_real_,
    perm_q975 = if (n_valid > 0L) unname(stats::quantile(valid, 0.975)) else NA_real_,
    empirical_p = emp_p,
    assumption_note = paste(
      "Діагностична симуляція перестановки ціни в межах страт (квінтиль віку × Indie).",
      "Не зберігає структуру ігрових режимів та кластерів developer_main,",
      "тому не є універсальним тестом умовної незалежності або доказом причинності."
    )
  )
}

# Явна детермінована таблиця рішень H2 за протоколом v1.0.2 (Owner-approved до фінального аналізу):
# розрізняє M2, M3, технічний збій vs наукову недостатність даних, повноту 10 обов'язкових перевірок,
# стійкість знаку, стійкість 95% ДІ та обернений зв'язок.
evaluate_h2_decision <- function(m2_ok, m3_ok, m2_sig_pos, m3_sig_pos, m3_sig_neg,
                                 all_req_executed, all_pos_sign, all_ci_pos, any_sig_pos_req,
                                 m2_failed = !m2_ok, m3_failed = !m3_ok,
                                 any_req_failed = FALSE, m2_sig_neg = FALSE) {
  if (!m2_ok || !m3_ok) {
    if (isTRUE(m2_failed) || isTRUE(m3_failed)) {
      return("Не оцінено (помилка базових моделей M2/M3)")
    }
    return("Недостатньо доказів (M2/M3 науково не оцінювані)")
  }
  if (!all_req_executed) {
    if (isTRUE(any_req_failed)) {
      return("Недостатньо доказів (технічний збій обов'язкових перевірок)")
    }
    return("Недостатньо доказів (неповний набір обов'язкових перевірок)")
  }
  if (m3_sig_neg) {
    return("Обернений зв'язок")
  }
  if (m2_sig_pos && m3_sig_pos && all_pos_sign && all_ci_pos) {
    return("Підтверджена")
  }
  if (m3_sig_pos) {
    # Покриває: (а) M2 незначуща або значуще від'ємна при позитивно значущій M3;
    # (б) бодай 1 обов'язкова перевірка має знак <= 0 або ДІ охоплює 0.
    return("Частково підтверджена")
  }
  if (m2_sig_pos && !m3_sig_pos) {
    return("Частково підтверджена")
  }
  if (any_sig_pos_req) {
    return("Частково підтверджена")
  }
  # M3 охоплює 0, жодна обов'язкова перевірка не має ДІ > 0 (вкл. випадок коли M2 значуще від'ємна або незначуща)
  "Не підтверджена"
}

build_hypothesis_verdicts <- function(rep_a, rep_summary_a, core_res, rob_tab, placebo_res) {
  # Перевірка унікальності spec_id і повноти обов'язкових перевірок H2
  if (is.null(rob_tab) || nrow(rob_tab) == 0L) {
    stop("Таблиця стійкості (rob_tab) порожня.", call. = FALSE)
  }
  if (anyDuplicated(rob_tab$spec_id) > 0L) {
    stop("У таблиці стійкості продубльовані spec_id: ",
         paste(unique(rob_tab$spec_id[duplicated(rob_tab$spec_id)]), collapse = ", "), call. = FALSE)
  }

  tab <- core_res$table
  m2_p <- tab[tab$model == "M2" & tab$term == "P", , drop = FALSE]
  m3_p <- tab[tab$model == "M3" & tab$term == "P", , drop = FALSE]

  m2_ok <- nrow(m2_p) == 1L && identical(m2_p$model_status, "SUCCESS") &&
           all(is.finite(c(m2_p$estimate, m2_p$ci_low, m2_p$ci_high)))
  m3_ok <- nrow(m3_p) == 1L && identical(m3_p$model_status, "SUCCESS") &&
           all(is.finite(c(m3_p$estimate, m3_p$ci_low, m3_p$ci_high)))
  m2_failed <- nrow(m2_p) != 1L || identical(m2_p$model_status, "FAILED") || (!m2_ok && !identical(m2_p$model_status, "INSUFFICIENT_DATA"))
  m3_failed <- nrow(m3_p) != 1L || identical(m3_p$model_status, "FAILED") || (!m3_ok && !identical(m3_p$model_status, "INSUFFICIENT_DATA"))

  m2_sig_pos <- m2_ok && m2_p$estimate > 0 && m2_p$ci_low > 0
  m2_sig_neg <- m2_ok && m2_p$estimate < 0 && m2_p$ci_high < 0
  m3_sig_pos <- m3_ok && m3_p$estimate > 0 && m3_p$ci_low > 0
  m3_sig_neg <- m3_ok && m3_p$estimate < 0 && m3_p$ci_high < 0

  # Реєстр обов'язкових перевірок H2
  req_rows <- rob_tab[match(H2_MANDATORY_SPECS, rob_tab$spec_id), , drop = FALSE]
  missing_specs <- H2_MANDATORY_SPECS[is.na(req_rows$spec_id)]
  valid_exec <- !is.na(req_rows$spec_id) &
                (req_rows$exec_status %in% "SUCCESS") &
                is.finite(req_rows$estimate) &
                is.finite(req_rows$ci_low) &
                is.finite(req_rows$ci_high)

  n_present_ok <- sum(valid_exec)
  n_req_total <- length(H2_MANDATORY_SPECS)
  any_req_failed <- any(!is.na(req_rows$spec_id) & (req_rows$exec_status %in% "FAILED"))
  all_req_executed <- length(missing_specs) == 0L && (n_present_ok == n_req_total)
  all_pos_sign <- all_req_executed && all(req_rows$estimate > 0)
  all_ci_pos <- all_req_executed && all(req_rows$ci_low > 0)
  any_sig_pos_req <- any(valid_exec & req_rows$ci_low > 0)
  any_sign_flip <- any(valid_exec & req_rows$estimate <= 0)

  # Логіка вердикту H2 за єдиною таблицею рішень протоколу v1.0.2
  h2_verdict <- evaluate_h2_decision(
    m2_ok = m2_ok, m3_ok = m3_ok,
    m2_sig_pos = m2_sig_pos, m3_sig_pos = m3_sig_pos, m3_sig_neg = m3_sig_neg,
    all_req_executed = all_req_executed, all_pos_sign = all_pos_sign,
    all_ci_pos = all_ci_pos, any_sig_pos_req = any_sig_pos_req,
    m2_failed = m2_failed, m3_failed = m3_failed,
    any_req_failed = any_req_failed, m2_sig_neg = m2_sig_neg
  )

  h2_result <- sprintf(
    "M2: b=%s [%s; %s]; M3: b=%s [%s; %s]; обов'язкових успішно: %d/%d (>0: %d, ДІ>0: %d)",
    if (m2_ok) sprintf("%.3f", m2_p$estimate) else "NA",
    if (m2_ok) sprintf("%.3f", m2_p$ci_low) else "NA",
    if (m2_ok) sprintf("%.3f", m2_p$ci_high) else "NA",
    if (m3_ok) sprintf("%.3f", m3_p$estimate) else "NA",
    if (m3_ok) sprintf("%.3f", m3_p$ci_low) else "NA",
    if (m3_ok) sprintf("%.3f", m3_p$ci_high) else "NA",
    n_present_ok, n_req_total,
    sum(valid_exec & req_rows$estimate > 0),
    sum(valid_exec & req_rows$ci_low > 0)
  )
  if (length(missing_specs) > 0L) {
    h2_result <- paste0(h2_result, " | відсутні: ", paste(missing_specs, collapse = ", "))
  }

  # Логіка H3: пряма оцінка контрасту взаємодії P:indie
  h3_c <- core_res$h3_contrast
  h3_diff <- if (!is.null(h3_c) && nrow(h3_c) > 0L) h3_c[h3_c$group == "Contrast (Indie - Non-Indie)", , drop = FALSE] else data.frame()
  h3_ok <- identical(core_res$h3_status %||% "SUCCESS", "SUCCESS") &&
           nrow(h3_diff) == 1L &&
           all(is.finite(c(h3_diff$estimate, h3_diff$ci_low, h3_diff$ci_high, h3_diff$p_value)))

  h3_verdict <- if (!h3_ok) {
    paste0("Не оцінено (", core_res$h3_reason %||% "недостатньо даних або помилка взаємодії", ")")
  } else if (h3_diff$ci_low > 0 || h3_diff$ci_high < 0) {
    "Підтверджена (неоднорідність виявлена)"
  } else {
    "Не підтверджена (ДІ контрасту охоплює 0)"
  }

  data.frame(
    hypothesis = c("H1", "H2", "H3"),
    expectation = c(
      "Позитивний зв'язок ціни й total_reviews у 6 групах Table 4 (Rizani et al., 2023)",
      "Серед платних ігор позитивний зв'язок зберігається в M2, M3 (HC3) і всіх обов'язкових перевірках стійкості",
      "Двостороння відмінність нахилу log1p(price) між Indie та Non-Indie (контраст взаємодії M2 + indie*P)"
    ),
    result = c(
      sprintf("%d/6 груп підтверджено (p_holm < 0.05, стабільні V1-V4); протилежних: %d; неповних: %d",
              rep_summary_a$n_confirmed, rep_summary_a$n_opposite, rep_summary_a$n_insufficient),
      h2_result,
      if (h3_ok) sprintf("Контраст Indie - Non-Indie: %.3f [%.3f; %.3f], p=%.4f",
                         h3_diff$estimate, h3_diff$ci_low, h3_diff$ci_high, h3_diff$p_value)
      else core_res$h3_reason %||% "Не оцінено"
    ),
    verdict = c(rep_summary_a$overall_verdict, h2_verdict, h3_verdict),
    explanation = c(
      rep_summary_a$note,
      sprintf("Плацебо-діагностика (N=%d валідних/%d ітерацій, %d страт): b_obs=%s, емпіричне p=%s.",
              placebo_res$n_valid_iters %||% placebo_res$n_iter, placebo_res$n_iter,
              placebo_res$n_strata %||% 0L,
              if (is.finite(placebo_res$observed_beta)) sprintf("%.3f", placebo_res$observed_beta) else "NA",
              if (is.finite(placebo_res$empirical_p)) sprintf("%.4f", placebo_res$empirical_p) else "NA"),
      "Оцінено прямий контраст взаємодії в M2 (HC3); напрям відмінності трактується як розвідувальний."
    ),
    stringsAsFactors = FALSE
  )
}
