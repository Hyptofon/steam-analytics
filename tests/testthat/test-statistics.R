# Юніт- і контрактні тести для статистичних модулів (реплікація Table 4, M1-M3, M3F, H3, діагностика, стійкість, плацебо).
# Дані синтетичні з відомими параметрами, виключно для перевірки математичної коректності коду.

make_synth_games <- function(n = 600L, seed = 42L) {
  with_local_seed(seed, {
    indie <- stats::rbinom(n, 1, 0.55) == 1
    mode_group <- sample(c("single", "multi", "both"), n, replace = TRUE, prob = c(0.45, 0.25, 0.30))
    is_free <- stats::rbinom(n, 1, 0.2) == 1
    age_years <- stats::runif(n, 0.2, 12.0)
    price_usd <- ifelse(is_free, 0, round(stats::runif(n, 1.99, 59.99), 2))
    price_final_usd <- ifelse(is_free, 0, round(price_usd * sample(c(1, 0.8, 0.5), n, replace = TRUE), 2))
    n_plat <- sample(1:3, n, replace = TRUE)
    act <- stats::rbinom(n, 1, 0.4) == 1
    adv <- stats::rbinom(n, 1, 0.3) == 1
    rpg <- stats::rbinom(n, 1, 0.25) == 1
    ea <- stats::rbinom(n, 1, 0.15) == 1
    dev <- paste0("Dev_", sample(1:150, n, replace = TRUE))

    # Задана структура залежності: позитивний нахил по log1p(price) + ефект віку й indie
    mu <- 2.2 + 0.65 * log1p(price_usd) + 0.20 * log1p(age_years) - 0.35 * as.numeric(indie) -
          0.20 * log1p(price_usd) * as.numeric(indie) + stats::rnorm(n, 0, 0.8)
    total_reviews <- pmax(0L, as.integer(round(expm1(pmax(0, mu)))))

    data.frame(
      appid = seq_len(n),
      name = paste("Game", seq_len(n)),
      type = "game",
      in_analysis_base = TRUE,
      price_status = ifelse(is_free, "free", "paid"),
      is_free = is_free,
      price_usd = price_usd,
      price_final_usd = price_final_usd,
      release_date = as.Date("2026-06-01") - as.integer(round(age_years * 365.25)),
      release_precision = rep("day", n),
      age_years = age_years,
      developer_main = dev,
      n_platforms = n_plat,
      mode_group = mode_group,
      supported_languages_n = sample(1:15, n, replace = TRUE),
      total_reviews = total_reviews,
      genre_indie = indie,
      genre_action = act,
      genre_adventure = adv,
      genre_casual = rep(FALSE, n),
      genre_rpg = rpg,
      genre_simulation = rep(FALSE, n),
      genre_strategy = rep(FALSE, n),
      genre_sports = rep(FALSE, n),
      genre_racing = rep(FALSE, n),
      genre_mmo = rep(FALSE, n),
      genre_early_access = ea,
      stringsAsFactors = FALSE
    )
  })
}

test_that("реплікація Table 4: формула ДІ Фішера/Бонетта-Райта, поправка Холма, групи і вердикти", {
  g <- make_synth_games(1600L, seed = 101L)
  tab <- compute_replication_table4(g, "A_all", min_n = 100L)
  expect_equal(nrow(tab), 6L)
  expect_true(all(tab$v1_ci_low < tab$v1_spearman & tab$v1_spearman < tab$v1_ci_high))
  expect_equal(tab$v1_p_holm, stats::p.adjust(tab$v1_p, method = "holm"))
  expect_true(all(tab$v1_spearman > 0))
  sum_v <- summarize_replication_verdict(tab)
  expect_true(sum_v$overall_verdict %in% c("Повне підтвердження", "Часткове підтвердження"))

  # Група з N < 200 позначається як недостатньо даних
  tab_small <- compute_replication_table4(g[1:120, ], "A_all", min_n = 200L)
  expect_true(all(tab_small$group_verdict == "недостатньо даних"))
  expect_equal(summarize_replication_verdict(tab_small)$overall_verdict, "Невизначене")
})

test_that("регресія M1-M3, M3F, H3 контраст та діагностика відтворюються й виявляють нахил", {
  g <- make_synth_games(600L, seed = 202L)
  core <- fit_core_models(g)
  expect_true(all(c("M1", "M2", "M3", "M3F", "H3") %in% names(core$models)))
  m3_p <- core$table[core$table$model == "M3" & core$table$term == "P", ]
  expect_gt(m3_p$estimate, 0.25)
  expect_gt(m3_p$ci_low, 0)
  expect_equal(stats::nobs(core$models$M1), stats::nobs(core$models$M3))   # спільна вибірка

  # H3 контраст: закладено -0.20 * indie * P
  hc <- core$h3_contrast
  diff_row <- hc[hc$group == "Contrast (Indie - Non-Indie)", ]
  expect_lt(diff_row$estimate, 0)

  diag <- run_m3_diagnostics(core$models$M3, core$df)
  expect_equal(nrow(diag$summary), 7L)
  expect_gt(nrow(diag$gvif), 3L)
  expect_equal(nrow(diag$residuals), nrow(core$df))
})

test_that("стійкість R1-R10, плацебо-перестановка (seed) і таблиця вердиктів", {
  g <- make_synth_games(500L, seed = 303L)
  core <- fit_core_models(g)
  rob <- run_robustness_suite(g, core)
  expect_true(all(c("M3_base", "R1", "R3", "R4a", "R4b", "R4c", "R5a", "R5b", "R5c", "R5e", "R9", "R10") %in% rob$spec_id))
  expect_equal(rob$verdict[rob$spec_id == "R10"], "НЕ ВИКОНАНО")
  expect_gt(rob$estimate[rob$spec_id == "R1"], 0)

  pl1 <- run_placebo_permutation(core$df, seed = 99L, n_iter = 100L)
  pl2 <- run_placebo_permutation(core$df, seed = 99L, n_iter = 100L)
  expect_equal(pl1$perm_betas, pl2$perm_betas)     # детермінованість
  expect_lt(abs(pl1$perm_mean), 0.1)               # нульовий розподіл біля 0
  expect_lt(pl1$empirical_p, 0.05)                 # справжній нахил далеко від нульового розподілу

  rep_a <- compute_replication_table4(g, "A_all", min_n = 20L)
  ver <- build_hypothesis_verdicts(rep_a, summarize_replication_verdict(rep_a), core, rob, pl1)
  expect_equal(ver$hypothesis, c("H1", "H2", "H3"))
  expect_equal(ver$verdict[ver$hypothesis == "H2"], "Підтверджена")
})
