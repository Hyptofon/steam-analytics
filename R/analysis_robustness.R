# Модуль перевірок стійкості (R1–R10), стратифікованого плацебо та фінальних вердиктів.
# Відповідає протоколу REPLICATION_PROTOCOL.md §11.

extract_p_row <- function(spec_id, changed, fit, vcov_mat, term = "P", scale_note = "OLS log1p(reviews) ~ log1p(price)",
                          n_override = NULL) {
  ct <- lmtest::coeftest(fit, vcov. = vcov_mat)
  z <- stats::qnorm(0.975)
  est <- ct[term, "Estimate"]
  se <- ct[term, "Std. Error"]
  ci_l <- est - z * se
  ci_h <- est + z * se
  p_col <- grep("^Pr\\(>\\|", colnames(ct), value = TRUE)[1]
  p <- ct[term, p_col]
  verdict <- if (est > 0 && ci_l > 0) "позитивний (ДІ > 0)"
             else if (est < 0 && ci_h < 0) "від'ємний (ДІ < 0)"
             else "ДІ охоплює 0"
  data.frame(
    spec_id = spec_id,
    changed = changed,
    scale = scale_note,
    n = n_override %||% stats::nobs(fit),
    estimate = unname(est),
    std_error = unname(se),
    ci_low = unname(ci_l),
    ci_high = unname(ci_h),
    p_value = unname(p),
    verdict = verdict,
    stringsAsFactors = FALSE
  )
}

run_robustness_suite <- function(games, core_res) {
  df <- core_res$df
  m3 <- core_res$models$M3
  hc3 <- function(m) sandwich::vcovHC(m, type = "HC3")
  cl <- function(m, d) sandwich::vcovCL(m, cluster = d$developer_cluster, type = "HC1")
  rows <- list()

  # Базова M3 для орієнтира
  rows[[length(rows) + 1L]] <- extract_p_row("M3_base", "Базова модель M3 (HC3)", m3, hc3(m3))

  # R1: базова ціна -> ціна зі знижкою
  df_r1 <- df[!is.na(df$P_final), , drop = FALSE]
  f_r1 <- stats::reformulate(c("P_final", setdiff(build_m3_terms(df_r1), "P")), response = "Y")
  m_r1 <- stats::lm(f_r1, data = df_r1)
  rows[[length(rows) + 1L]] <- extract_p_row("R1", "Ціна зі знижкою log1p(price_final_usd)", m_r1, hc3(m_r1), term = "P_final")

  # R3: без верхнього 1 % за total_reviews
  q99 <- stats::quantile(df$total_reviews, 0.99, na.rm = TRUE)
  df_r3 <- df[df$total_reviews <= q99, , drop = FALSE]
  m_r3 <- stats::lm(stats::reformulate(build_m3_terms(df_r3), response = "Y"), data = df_r3)
  rows[[length(rows) + 1L]] <- extract_p_row("R3", "Без верхнього 1% за total_reviews", m_r3, hc3(m_r3))

  # R4a: лінійний вік
  m_r4a <- stats::lm(stats::reformulate(build_m3_terms(df, age_spec = "linear"), response = "Y"), data = df)
  rows[[length(rows) + 1L]] <- extract_p_row("R4a", "Вік як лінійна змінна (замість ns df=3)", m_r4a, hc3(m_r4a))

  # R4b: фіксовані ефекти року випуску
  df_r4b <- df[!is.na(df$release_date), , drop = FALSE]
  yrs <- format(df_r4b$release_date, "%Y")
  yr_tab <- table(yrs)
  rare_yrs <- names(yr_tab[yr_tab < 10])
  if (length(rare_yrs) > 0 && length(unique(yrs)) > length(rare_yrs) + 1L) {
    yrs[yrs %in% rare_yrs] <- "other"
  }
  df_r4b$release_year_f <- factor(yrs)
  m_r4b <- stats::lm(stats::reformulate(build_m3_terms(df_r4b, age_spec = "year_fe"), response = "Y"), data = df_r4b)
  rows[[length(rows) + 1L]] <- extract_p_row("R4b", "Фіксовані ефекти року випуску", m_r4b, hc3(m_r4b))

  # R4c: лише ігри з точністю дати "day"
  df_r4c <- df[df$release_precision == "day", , drop = FALSE]
  if (nrow(df_r4c) >= 30L) {
    m_r4c <- stats::lm(stats::reformulate(build_m3_terms(df_r4c), response = "Y"), data = df_r4c)
    rows[[length(rows) + 1L]] <- extract_p_row("R4c", "Лише ігри з точною датою (precision='day')", m_r4c, hc3(m_r4c))
  }

  # R5: набори контролів
  m_r5a <- stats::lm(stats::reformulate(c("P", if (length(unique(df$age_years)) >= 5L) "splines::ns(age_years, df = 3)" else "age_years"), response = "Y"), data = df)
  rows[[length(rows) + 1L]] <- extract_p_row("R5a", "Контролі: лише вік", m_r5a, hc3(m_r5a))

  m_r5b <- stats::lm(stats::reformulate(c("P", if (length(unique(df$age_years)) >= 5L) "splines::ns(age_years, df = 3)" else "age_years",
                                          if (length(unique(df$indie)) > 1L) "indie"), response = "Y"), data = df)
  rows[[length(rows) + 1L]] <- extract_p_row("R5b", "Контролі: вік + Indie", m_r5b, hc3(m_r5b))

  rows[[length(rows) + 1L]] <- extract_p_row("R5c", "Контролі: M2 (вік + Indie + режим)", core_res$models$M2, hc3(core_res$models$M2))

  df_lang <- df[!is.na(df$supported_languages_n), , drop = FALSE]
  if (nrow(df_lang) >= 30L && length(unique(df_lang$supported_languages_n)) > 1L) {
    m_r5e <- stats::lm(stats::reformulate(build_m3_terms(df_lang, extra_terms = "log1p(supported_languages_n)"), response = "Y"), data = df_lang)
    rows[[length(rows) + 1L]] <- extract_p_row("R5e", "M3 + log1p(supported_languages_n) [потенційно поганий контроль]", m_r5e, hc3(m_r5e))
  }

  # R6: Negative Binomial на сирій кількості total_reviews (окрема шкала!)
  nb_terms <- build_m3_terms(df)
  f_nb <- stats::reformulate(nb_terms, response = "total_reviews")
  m_nb <- tryCatch(suppressWarnings(MASS::glm.nb(f_nb, data = df, control = stats::glm.control(maxit = 100))), error = function(e) NULL)
  if (!is.null(m_nb)) {
    vc_nb <- tryCatch(cl(m_nb, df), error = function(e) stats::vcov(m_nb))
    rows[[length(rows) + 1L]] <- extract_p_row("R6", "Negative Binomial на сирих total_reviews (кластерні SE)",
                                               m_nb, vc_nb, scale_note = "NB log-mean (інша шкала, не порівнювати з OLS напряму)")
  }

  # R7: окремо Indie / Non-Indie
  for (ind_val in c(1L, 0L)) {
    lbl <- if (ind_val == 1L) "Indie" else "Non-Indie"
    sub <- df[df$indie == ind_val, , drop = FALSE]
    if (nrow(sub) >= 30L) {
      m_sub <- stats::lm(stats::reformulate(build_m3_terms(sub, include_indie = FALSE), response = "Y"), data = sub)
      rows[[length(rows) + 1L]] <- extract_p_row(paste0("R7_", lbl), paste0("Лише ", lbl, " (M3 без indie)"), m_sub, hc3(m_sub))
    }
  }

  # R8: окремо за режимами (за достатнього N >= 100)
  for (mg in levels(df$mode_group)) {
    sub <- df[df$mode_group == mg, , drop = FALSE]
    if (nrow(sub) >= 100L) {
      m_sub <- stats::lm(stats::reformulate(build_m3_terms(sub, include_mode = FALSE), response = "Y"), data = sub)
      rows[[length(rows) + 1L]] <- extract_p_row(paste0("R8_", mg), paste0("Режим '", mg, "' (M3 без mode_group)"), m_sub, hc3(m_sub))
    }
  }

  # R9: кластеризовані SE за developer_main
  rows[[length(rows) + 1L]] <- extract_p_row("R9", "M3 із кластерними SE за developer_main", m3, cl(m3, df))

  # R10: умовна перевірка альтернативних фільтрів відгуків
  r10_row <- data.frame(
    spec_id = "R10", changed = "Альтернативні фільтри відгуків (offtopic/steam_purchase_only)",
    scale = "Не виконано (окрема колекція R10 не збиралась, за умовою протоколу §11)",
    n = NA_integer_, estimate = NA_real_, std_error = NA_real_, ci_low = NA_real_, ci_high = NA_real_,
    p_value = NA_real_, verdict = "НЕ ВИКОНАНО", stringsAsFactors = FALSE
  )

  tab <- do.call(rbind, rows)
  tab <- rbind(tab, r10_row)
  rownames(tab) <- NULL
  tab
}

# Стратифікована перестановка (10 страт: квінтиль віку × Indie) на базі M2.
run_placebo_permutation <- function(df, seed, n_iter = 1000L) {
  n_u_age <- length(unique(df$age_years))
  age_term <- if (n_u_age >= 5L) "splines::ns(age_years, df = 3)" else "age_years"
  m2_terms <- c("P", age_term, if (length(unique(df$indie)) > 1L) "indie",
                if (length(unique(df$mode_group)) > 1L) "mode_group")
  f_m2 <- stats::reformulate(m2_terms, response = "Y")
  X <- stats::model.matrix(f_m2, data = df)
  y <- df$Y
  p_col <- which(colnames(X) == "P")
  fit_obs <- stats::lm.fit(X, y)
  b_obs <- unname(fit_obs$coefficients[p_col])

  age_q <- dplyr::ntile(df$age_years, min(5L, max(1L, length(unique(df$age_years)))))
  strata_idx <- split(seq_len(nrow(df)), interaction(age_q, df$indie, drop = TRUE))

  perm_betas <- with_local_seed(as.integer(seed) + 1L, {
    out <- numeric(n_iter)
    Xp <- X
    p_vec <- X[, p_col]
    for (k in seq_len(n_iter)) {
      p_perm <- p_vec
      for (idx in strata_idx) {
        if (length(idx) > 1L) p_perm[idx] <- p_vec[idx[sample.int(length(idx))]]
      }
      Xp[, p_col] <- p_perm
      out[k] <- unname(stats::lm.fit(Xp, y)$coefficients[p_col])
    }
    out
  })

  emp_p <- (1 + sum(abs(perm_betas) >= abs(b_obs))) / (1 + n_iter)
  list(
    observed_beta = b_obs,
    n_iter = n_iter,
    seed = as.integer(seed) + 1L,
    perm_betas = perm_betas,
    perm_mean = mean(perm_betas),
    perm_sd = stats::sd(perm_betas),
    perm_q025 = unname(stats::quantile(perm_betas, 0.025)),
    perm_q975 = unname(stats::quantile(perm_betas, 0.975)),
    empirical_p = emp_p
  )
}

build_hypothesis_verdicts <- function(rep_a, rep_summary_a, core_res, rob_tab, placebo_res) {
  tab <- core_res$table
  m2_p <- tab[tab$model == "M2" & tab$term == "P", ]
  m3_p <- tab[tab$model == "M3" & tab$term == "P", ]
  h3_c <- core_res$h3_contrast
  h3_diff <- h3_c[h3_c$group == "Contrast (Indie - Non-Indie)", ]

  # H2: обов'язкові перевірки R1, R3, R4a, R4b, R4c, R5a..R5c, R6, R9 мають позитивний знак і M2/M3 ДІ > 0
  req_ids <- c("R1", "R3", "R4a", "R4b", "R4c", "R5a", "R5b", "R5c", "R6", "R9")
  req_sub <- rob_tab[rob_tab$spec_id %in% req_ids & !is.na(rob_tab$estimate), , drop = FALSE]
  all_pos_sign <- nrow(req_sub) > 0 && all(req_sub$estimate > 0)
  all_ci_pos <- nrow(req_sub) > 0 && all(req_sub$ci_low > 0)
  m2_sig_pos <- nrow(m2_p) == 1 && m2_p$estimate > 0 && m2_p$ci_low > 0
  m3_sig_pos <- nrow(m3_p) == 1 && m3_p$estimate > 0 && m3_p$ci_low > 0
  m3_sig_neg <- nrow(m3_p) == 1 && m3_p$ci_high < 0

  h2_verdict <- if (m3_sig_neg) {
    "Обернений зв'язок"
  } else if (m2_sig_pos && m3_sig_pos && all_pos_sign) {
    "Підтверджена"
  } else if (m3_sig_pos && !all_pos_sign) {
    "Частково підтверджена"
  } else if (m2_sig_pos && !m3_sig_pos) {
    "Частково підтверджена"
  } else if (!m3_sig_pos && !any(req_sub$ci_low > 0)) {
    "Не підтверджена"
  } else {
    "Частково підтверджена"
  }

  h3_verdict <- if (nrow(h3_diff) == 1 && (h3_diff$ci_low > 0 || h3_diff$ci_high < 0)) {
    "Підтверджена (неоднорідність виявлена)"
  } else {
    "Не підтверджена (ДІ контрасту охоплює 0)"
  }

  data.frame(
    hypothesis = c("H1", "H2", "H3"),
    expectation = c(
      "Позитивний зв'язок ціни й total_reviews у 6 групах Table 4 (Rizani et al., 2023)",
      "Серед платних ігор позитивний зв'язок зберігається в M2 та M3 (HC3) і в перевірках стійкості",
      "Двостороння відмінність нахилу log1p(price) між Indie та Non-Indie (контраст M2 + indie*P)"
    ),
    result = c(
      sprintf("%d/6 груп підтверджено (p_holm < 0.05, стабільні V1-V4); протилежних: %d",
              rep_summary_a$n_confirmed, rep_summary_a$n_opposite),
      sprintf("M2: b=%.3f [%.3f; %.3f]; M3: b=%.3f [%.3f; %.3f]; R-перевірки >0: %d/%d",
              m2_p$estimate, m2_p$ci_low, m2_p$ci_high,
              m3_p$estimate, m3_p$ci_low, m3_p$ci_high,
              sum(req_sub$estimate > 0), nrow(req_sub)),
      if (nrow(h3_diff) == 1) sprintf("Контраст Indie - Non-Indie: %.3f [%.3f; %.3f], p=%.4f",
                                      h3_diff$estimate, h3_diff$ci_low, h3_diff$ci_high, h3_diff$p_value)
      else "Не оцінено (відсутні обидві групи)"
    ),
    verdict = c(rep_summary_a$overall_verdict, h2_verdict, h3_verdict),
    explanation = c(
      rep_summary_a$note,
      sprintf("Плацебо (N=%d перестановок): b_obs=%.3f, емпіричне p=%.4f",
              placebo_res$n_iter, placebo_res$observed_beta, placebo_res$empirical_p),
      "Оцінено взаємодію в M2 (HC3); напрям відмінності трактується як розвідувальний."
    ),
    stringsAsFactors = FALSE
  )
}
