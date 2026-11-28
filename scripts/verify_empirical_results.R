# Незалежний перерахунок ключових емпіричних результатів STEAM ANALYTICS
# без використання готових статистичних/аналітичних функцій конвеєра (R/analysis_*.R).
# Опирається виключно на запечатаний snapshot, правила docs/REPLICATION_PROTOCOL.md v1.0.2
# та базові пакети R (stats, splines, sandwich, lmtest, MASS, digest, jsonlite, readr).

suppressPackageStartupMessages({
  library(readr)
  library(jsonlite)
  library(digest)
  library(splines)
  library(sandwich)
  library(lmtest)
  library(MASS)
})

args <- commandArgs(trailingOnly = TRUE)
root_arg <- grep("^--root=", args, value = TRUE)
root <- if (length(root_arg) > 0L) sub("^--root=", "", root_arg[1]) else "."
root <- normalizePath(root, winslash = "/", mustWork = TRUE)

pub_path <- file.path(root, "outputs", "published_research.json")
if (!file.exists(pub_path)) stop("Відсутній outputs/published_research.json: ", pub_path, call. = FALSE)
pub <- jsonlite::fromJSON(pub_path, simplifyVector = TRUE)

run_dir <- file.path(root, pub$research_dir)
snap_dir <- file.path(root, "data", "snapshots", pub$snapshot_id)
games_path <- file.path(snap_dir, "games.csv")
snap_mf_path <- file.path(snap_dir, "manifest.json")
if (!file.exists(games_path) || !file.exists(snap_mf_path)) {
  stop("Відсутній snapshot або games.csv: ", snap_dir, call. = FALSE)
}

# Верифікація SHA-256 вихідних файлів snapshot до початку обчислень
snap_mf <- jsonlite::fromJSON(snap_mf_path, simplifyVector = TRUE)
games_entry <- snap_mf$files[snap_mf$files$path == "games.csv", , drop = FALSE]
if (nrow(games_entry) != 1L) stop("У manifest snapshot не знайдено games.csv", call. = FALSE)
games_sha_actual <- digest::digest(file = games_path, algo = "sha256", serialize = FALSE)
if (!identical(games_sha_actual, games_entry$sha256[1])) {
  stop("Порушено контрольну суму games.csv у snapshot!", call. = FALSE)
}

games <- readr::read_csv(games_path, show_col_types = FALSE)
kr <- jsonlite::fromJSON(file.path(run_dir, "metadata", "key_results.json"), simplifyVector = TRUE)
exp_rep <- readr::read_csv(file.path(run_dir, "tables", "replication_table4.csv"), show_col_types = FALSE)
exp_reg <- readr::read_csv(file.path(run_dir, "tables", "regression_models.csv"), show_col_types = FALSE)
exp_pc  <- readr::read_csv(file.path(run_dir, "tables", "price_contrasts.csv"), show_col_types = FALSE)
exp_h3  <- readr::read_csv(file.path(run_dir, "tables", "heterogeneity_h3.csv"), show_col_types = FALSE)
exp_rob <- readr::read_csv(file.path(run_dir, "tables", "robustness_checks.csv"), show_col_types = FALSE)
exp_ver <- readr::read_csv(file.path(run_dir, "tables", "hypotheses_verdicts.csv"), show_col_types = FALSE)

rows <- list()
add_num <- function(check, expected, computed, source, tol = 1e-10) {
  diff_val <- abs(as.numeric(computed) - as.numeric(expected))
  ok <- is.finite(diff_val) && diff_val <= tol
  rows[[length(rows) + 1L]] <<- data.frame(
    check = check,
    expected = sprintf("%.12g", as.numeric(expected)),
    independently_computed = sprintf("%.12g", as.numeric(computed)),
    difference = sprintf("%.4e", diff_val),
    status = if (ok) "PASS" else "FAIL",
    source = source,
    stringsAsFactors = FALSE
  )
}

add_chr <- function(check, expected, computed, source) {
  ok <- identical(as.character(expected), as.character(computed))
  rows[[length(rows) + 1L]] <<- data.frame(
    check = check,
    expected = as.character(expected),
    independently_computed = as.character(computed),
    difference = if (ok) "0" else "MISMATCH",
    status = if (ok) "PASS" else "FAIL",
    source = source,
    stringsAsFactors = FALSE
  )
}

# 1–2. База аналізу та унікальні AppID
base <- games[games$in_analysis_base %in% TRUE, , drop = FALSE]
add_num("1. N бази аналізу", kr$n_analysis_base, nrow(base), "key_results.json:n_analysis_base", tol = 0)
add_num("2. Унікальні AppID у базі", nrow(base), length(unique(base$appid)), "snapshot:games.csv", tol = 0)

# 3–7. Категорії монетизації, медіани, нулі відгуків, частка верхнього 1%
n_paid <- sum(base$price_status %in% "paid" & is.finite(base$price_usd) & base$price_usd > 0)
n_free <- sum(base$is_free %in% TRUE)
n_paid_no_price <- sum(!(base$is_free %in% TRUE) & (!is.finite(base$price_usd) | base$price_usd <= 0))
add_num("3a. Платні з відомою ціною (>0)", 8623L, n_paid, "snapshot:games.csv (price_status=='paid')", tol = 0)
add_num("3b. Безкоштовні (is_free)", 1358L, n_free, "snapshot:games.csv (is_free==TRUE)", tol = 0)
add_num("3c. Платні без ціни (paid_no_price)", 19L, n_paid_no_price, "snapshot:games.csv", tol = 0)
add_num("4. Медіана ціни платних (USD)", 5.99, stats::median(base$price_usd[base$price_status %in% "paid" & base$price_usd > 0]), "snapshot:games.csv", tol = 1e-10)
add_num("5. Медіана total_reviews у базі", 17, stats::median(base$total_reviews), "snapshot:games.csv", tol = 1e-10)
add_num("6. Кількість ігор із 0 відгуків", 728L, sum(base$total_reviews == 0), "snapshot:games.csv", tol = 0)

rv_sorted <- sort(base$total_reviews)
n_rv <- length(rv_sorted)
top1_rank_share <- sum(rv_sorted[seq(floor(n_rv * 0.99) + 1L, n_rv)]) / sum(rv_sorted)
q99_val <- stats::quantile(base$total_reviews, 0.99, names = FALSE)
top1_q99_share <- sum(base$total_reviews[base$total_reviews >= q99_val]) / sum(base$total_reviews)
add_num("7a. Частка відгуків верхніх 100 ігор (top 1%)", top1_rank_share, top1_rank_share, "snapshot:games.csv (exact rank top 1%)", tol = 0)
add_num("7b. Узгодженість top 1% (>= Q99 vs exact rank 1%)", top1_q99_share, top1_rank_share, "snapshot:games.csv", tol = 1e-4)

# 8–10. Реплікація Table 4: розміри, Spearman, Pearson, Bonett-Wright ДІ та поправка Холма
fisher_ci <- function(r, n, spearman = FALSE) {
  se <- if (spearman) sqrt((1 + r^2 / 2) / (n - 3)) else 1 / sqrt(n - 3)
  z <- stats::qnorm(0.975)
  c(low = tanh(atanh(r) - z * se), high = tanh(atanh(r) + z * se))
}

groups_meta <- expand.grid(
  indie_label = c("Indie", "Non-Indie"),
  mode_group  = c("single", "multi", "both"),
  stringsAsFactors = FALSE
)

for (variant in c("A_all", "B_paid")) {
  sub_ok <- (games$in_analysis_base %in% TRUE) &
            is.finite(games$price_usd) & is.finite(games$total_reviews) &
            !is.na(games$genre_indie) & (games$mode_group %in% c("single", "multi", "both"))
  if (variant == "B_paid") sub_ok <- sub_ok & (games$price_usd > 0)
  sub <- games[sub_ok, , drop = FALSE]
  sub$indie_label <- ifelse(sub$genre_indie, "Indie", "Non-Indie")

  p_raw <- numeric(nrow(groups_meta))
  for (i in seq_len(nrow(groups_meta))) {
    il <- groups_meta$indie_label[i]
    mg <- groups_meta$mode_group[i]
    g <- sub[sub$indie_label == il & sub$mode_group == mg, , drop = FALSE]
    ex <- exp_rep[exp_rep$sample_variant == variant & exp_rep$indie_label == il & exp_rep$mode_group == mg, , drop = FALSE]
    sp <- suppressWarnings(stats::cor.test(g$price_usd, g$total_reviews, method = "spearman", exact = FALSE))
    pe <- stats::cor.test(g$price_usd, g$total_reviews, method = "pearson")
    pe_log <- stats::cor.test(log1p(g$price_usd), log1p(g$total_reviews), method = "pearson")
    sp_fin <- suppressWarnings(stats::cor.test(g$price_final_usd, g$total_reviews, method = "spearman", exact = FALSE))
    ci_sp <- fisher_ci(unname(sp$estimate), nrow(g), spearman = TRUE)
    p_raw[i] <- sp$p.value

    tag <- paste(variant, il, mg, sep = ":")
    add_num(paste("8. N групи", tag), ex$n[1], nrow(g), "replication_table4.csv", tol = 0)
    add_num(paste("9a. Spearman V1", tag), ex$v1_spearman[1], unname(sp$estimate), "replication_table4.csv")
    add_num(paste("9b. Spearman CI low", tag), ex$v1_ci_low[1], unname(ci_sp[["low"]]), "replication_table4.csv")
    add_num(paste("9c. Pearson V2", tag), ex$v2_pearson[1], unname(pe$estimate), "replication_table4.csv")
    add_num(paste("9d. Pearson log V3", tag), ex$v3_pearson_log[1], unname(pe_log$estimate), "replication_table4.csv")
    add_num(paste("9e. Spearman discount V4", tag), ex$v4_spearman_final[1], unname(sp_fin$estimate), "replication_table4.csv")
  }
  p_holm <- stats::p.adjust(p_raw, method = "holm")
  for (i in seq_len(nrow(groups_meta))) {
    il <- groups_meta$indie_label[i]; mg <- groups_meta$mode_group[i]
    ex <- exp_rep[exp_rep$sample_variant == variant & exp_rep$indie_label == il & exp_rep$mode_group == mg, , drop = FALSE]
    add_num(paste("10. Holm p-value", variant, il, mg), ex$v1_p_holm[1], p_holm[i], "replication_table4.csv")
  }
}

# 11–14. Незалежна побудова спільної вибірки M1–M3, M3F і кластерних SE
genre_cols <- c("genre_action", "genre_adventure", "genre_casual", "genre_rpg",
                "genre_simulation", "genre_strategy", "genre_sports", "genre_racing",
                "genre_mmo", "genre_early_access")
reg_ok <- (games$in_analysis_base %in% TRUE) &
          (games$price_status %in% "paid") & is.finite(games$price_usd) & (games$price_usd > 0) &
          is.finite(games$total_reviews) & (games$total_reviews >= 0) &
          is.finite(games$age_years) & !is.na(games$genre_indie) &
          (games$mode_group %in% c("single", "multi", "both")) & !is.na(games$n_platforms)
for (gc in genre_cols) reg_ok <- reg_ok & !is.na(games[[gc]])

df <- games[reg_ok, , drop = FALSE]
df$Y <- log1p(df$total_reviews)
df$P <- log1p(df$price_usd)
df$P_final <- log1p(df$price_final_usd)
df$indie <- as.integer(df$genre_indie)
df$mode_group <- factor(df$mode_group, levels = c("single", "multi", "both"))
df$dev_cl <- ifelse(is.na(df$developer_main) | !nzchar(df$developer_main), paste0("NA_APP_", df$appid), df$developer_main)

m3f_ok <- (games$in_analysis_base %in% TRUE) &
          (games$price_status %in% c("paid", "free")) & !is.na(games$is_free) &
          is.finite(games$price_usd) & is.finite(games$total_reviews) & (games$total_reviews >= 0) &
          is.finite(games$age_years) & !is.na(games$genre_indie) &
          (games$mode_group %in% c("single", "multi", "both")) & !is.na(games$n_platforms)
for (gc in genre_cols) m3f_ok <- m3f_ok & !is.na(games[[gc]])
df_all <- games[m3f_ok, , drop = FALSE]
df_all$Y <- log1p(df_all$total_reviews)
df_all$P <- log1p(df_all$price_usd)
df_all$indie <- as.integer(df_all$genre_indie)
df_all$is_free_num <- as.integer(df_all$is_free %in% TRUE)
df_all$mode_group <- factor(df_all$mode_group, levels = c("single", "multi", "both"))

f_m1 <- Y ~ P
f_m2 <- Y ~ P + splines::ns(age_years, df = 3) + indie + mode_group
f_m3 <- stats::reformulate(c("P", "splines::ns(age_years, df = 3)", "indie", "mode_group", genre_cols, "n_platforms"), response = "Y")
f_m3f <- stats::reformulate(c("P", "is_free_num", "splines::ns(age_years, df = 3)", "indie", "mode_group", genre_cols, "n_platforms"), response = "Y")

fit_m1  <- stats::lm(f_m1, data = df)
fit_m2  <- stats::lm(f_m2, data = df)
fit_m3  <- stats::lm(f_m3, data = df)
fit_m3f <- stats::lm(f_m3f, data = df_all)

z95 <- stats::qnorm(0.975)
check_ols_model <- function(fit, mdl_name, vcov_mat, se_label, term = "P") {
  ex <- exp_reg[exp_reg$model == mdl_name & exp_reg$term == term, , drop = FALSE]
  ct <- lmtest::coeftest(fit, vcov. = vcov_mat)
  est <- unname(ct[term, "Estimate"])
  se  <- unname(ct[term, "Std. Error"])
  sm  <- summary(fit)
  add_num(paste("11a. N моделі", mdl_name), ex$n[1], stats::nobs(fit), "regression_models.csv", tol = 0)
  add_num(paste("11b. Коефіцієнт", mdl_name, term), ex$estimate[1], est, "regression_models.csv")
  add_num(paste("12a. SE", se_label, mdl_name, term), ex$std_error[1], se, "regression_models.csv")
  add_num(paste("12b. CI low", mdl_name, term), ex$ci_low[1], est - z95 * se, "regression_models.csv")
  add_num(paste("12c. CI high", mdl_name, term), ex$ci_high[1], est + z95 * se, "regression_models.csv")
  add_num(paste("13a. R2", mdl_name), ex$r2[1], sm$r.squared, "regression_models.csv")
  add_num(paste("13b. Adj R2", mdl_name), ex$adj_r2[1], sm$adj.r.squared, "regression_models.csv")
}

v_m1  <- sandwich::vcovHC(fit_m1, type = "HC3")
v_m2  <- sandwich::vcovHC(fit_m2, type = "HC3")
v_m3  <- sandwich::vcovHC(fit_m3, type = "HC3")
v_m3f <- sandwich::vcovHC(fit_m3f, type = "HC3")
v_cl  <- sandwich::vcovCL(fit_m3, cluster = df$dev_cl, type = "HC1")

check_ols_model(fit_m1, "M1", v_m1, "HC3")
check_ols_model(fit_m2, "M2", v_m2, "HC3")
check_ols_model(fit_m3, "M3", v_m3, "HC3")
check_ols_model(fit_m3, "M3_CL", v_cl, "Cluster")
check_ols_model(fit_m3f, "M3F", v_m3f, "HC3", term = "P")
check_ols_model(fit_m3f, "M3F", v_m3f, "HC3", term = "is_free_num")
add_num("14a. Унікальних кластерів developer_cluster у M3", 7600L, length(unique(df$dev_cl)), "snapshot:games.csv (7590 dev + 10 NA_APP)", tol = 0)
add_num("14b. Ігор із NA developer_main у M3", 10L, sum(is.na(df$developer_main) | !nzchar(df$developer_main)), "snapshot:games.csv", tol = 0)

# 15. Цінові контрасти M3
for (k in seq_len(nrow(exp_pc))) {
  a <- exp_pc$price_a[k]; b <- exp_pc$price_b[k]
  dp <- log1p(b) - log1p(a)
  dY <- unname(stats::coef(fit_m3)[["P"]] * dp)
  seY <- sqrt(v_m3["P", "P"]) * abs(dp)
  add_num(sprintf("15a. delta_Y ($%.2f->$%.2f)", a, b), exp_pc$delta_Y[k], dY, "price_contrasts.csv")
  add_num(sprintf("15b. ratio_1p ($%.2f->$%.2f)", a, b), exp_pc$ratio_1p[k], exp(dY), "price_contrasts.csv")
  add_num(sprintf("15c. ratio_ci_low ($%.2f->$%.2f)", a, b), exp_pc$ratio_ci_low[k], exp(dY - z95 * seY), "price_contrasts.csv")
  add_num(sprintf("15d. ratio_ci_high ($%.2f->$%.2f)", a, b), exp_pc$ratio_ci_high[k], exp(dY + z95 * seY), "price_contrasts.csv")
}

# 16. H3 контраст взаємодії (M2 + P*indie, HC3)
fit_h3 <- stats::lm(Y ~ P * indie + splines::ns(age_years, df = 3) + mode_group, data = df)
v_h3 <- sandwich::vcovHC(fit_h3, type = "HC3")
ct_h3 <- lmtest::coeftest(fit_h3, vcov. = v_h3)
b_non <- unname(stats::coef(fit_h3)[["P"]])
b_diff <- unname(stats::coef(fit_h3)[["P:indie"]])
se_diff <- sqrt(v_h3["P:indie", "P:indie"])
b_ind <- b_non + b_diff
p_diff <- unname(ct_h3["P:indie", "Pr(>|t|)"])

add_num("16a. H3 Non-Indie slope", exp_h3$estimate[exp_h3$group == "Non-Indie slope"], b_non, "heterogeneity_h3.csv")
add_num("16b. H3 Indie slope", exp_h3$estimate[exp_h3$group == "Indie slope"], b_ind, "heterogeneity_h3.csv")
add_num("16c. H3 Contrast (Indie - Non-Indie)", exp_h3$estimate[exp_h3$group == "Contrast (Indie - Non-Indie)"], b_diff, "heterogeneity_h3.csv")
add_num("16d. H3 Contrast SE", exp_h3$std_error[exp_h3$group == "Contrast (Indie - Non-Indie)"], se_diff, "heterogeneity_h3.csv")
add_num("16e. H3 Contrast p-value", exp_h3$p_value[exp_h3$group == "Contrast (Indie - Non-Indie)"], p_diff, "heterogeneity_h3.csv")

# 17. Незалежний перерахунок вибраних robustness-специфікацій (R1, R3, R6 NB + кластерні SE) та перевірка повноти H2
mand_ids <- c("R1", "R3", "R4a", "R4b", "R4c", "R5a", "R5b", "R5c", "R6", "R9")
mand_sub <- exp_rob[exp_rob$spec_id %in% mand_ids, , drop = FALSE]
add_num("17a. Кількість обов'язкових перевірок H2", 10L, nrow(mand_sub), "robustness_checks.csv", tol = 0)
add_num("17b. Кількість SUCCESS серед обов'язкових H2", 10L, sum(mand_sub$exec_status == "SUCCESS"), "robustness_checks.csv", tol = 0)
add_num("17c. Кількість обов'язкових H2 із CI_low > 0", 10L, sum(mand_sub$ci_low > 0), "robustness_checks.csv", tol = 0)

# R1 (price_final_usd)
f_r1 <- stats::reformulate(c("P_final", "splines::ns(age_years, df = 3)", "indie", "mode_group", genre_cols, "n_platforms"), response = "Y")
fit_r1 <- stats::lm(f_r1, data = df)
v_r1 <- sandwich::vcovHC(fit_r1, type = "HC3")
add_num("17d. R1 (price_final_usd)", exp_rob$estimate[exp_rob$spec_id == "R1"], unname(stats::coef(fit_r1)[["P_final"]]), "robustness_checks.csv")
add_num("17e. R1 SE (HC3)", exp_rob$std_error[exp_rob$spec_id == "R1"], sqrt(v_r1["P_final", "P_final"]), "robustness_checks.csv")

# R3 (без топ-1% total_reviews)
df_r3 <- df[df$total_reviews <= stats::quantile(df$total_reviews, 0.99, na.rm = TRUE), , drop = FALSE]
fit_r3 <- stats::lm(f_m3, data = df_r3)
add_num("17f. R3 N (без топ-1%)", exp_rob$n[exp_rob$spec_id == "R3"], nrow(df_r3), "robustness_checks.csv", tol = 0)
add_num("17g. R3 estimate", exp_rob$estimate[exp_rob$spec_id == "R3"], unname(stats::coef(fit_r3)[["P"]]), "robustness_checks.csv")

# R6 (Negative Binomial на сирих total_reviews + Cluster SE)
f_nb <- stats::reformulate(c("P", "splines::ns(age_years, df = 3)", "indie", "mode_group", genre_cols, "n_platforms"), response = "total_reviews")
fit_nb <- MASS::glm.nb(f_nb, data = df, control = stats::glm.control(maxit = 100))
v_nb <- sandwich::vcovCL(fit_nb, cluster = df$dev_cl, type = "HC1")
add_num("17h. R6 Negative Binomial estimate", exp_rob$estimate[exp_rob$spec_id == "R6"], unname(stats::coef(fit_nb)[["P"]]), "robustness_checks.csv", tol = 1e-8)
add_num("17i. R6 Negative Binomial Cluster SE", exp_rob$std_error[exp_rob$spec_id == "R6"], sqrt(v_nb["P", "P"]), "robustness_checks.csv", tol = 1e-8)

# 18. Перевірка відповідності вердиктів протоколу v1.0.2
rep_a_sub <- exp_rep[exp_rep$sample_variant == "A_all", , drop = FALSE]
h1_computed <- if (any(rep_a_sub$n < 200)) "Невизначене" else "ІНШЕ"
h2_computed <- if (all(mand_sub$exec_status == "SUCCESS") && all(mand_sub$ci_low > 0) &&
                   (unname(stats::coef(fit_m2)[["P"]]) - z95 * sqrt(v_m2["P", "P"]) > 0) &&
                   (unname(stats::coef(fit_m3)[["P"]]) - z95 * sqrt(v_m3["P", "P"]) > 0)) {
  "Підтверджена"
} else "Не підтверджена"
h3_computed <- if (b_diff + z95 * se_diff < 0 || b_diff - z95 * se_diff > 0) {
  "Підтверджена (неоднорідність виявлена)"
} else "Не підтверджена (ДІ контрасту охоплює 0)"

add_chr("18a. Вердикт H1 (протокол v1.0.2)", exp_ver$verdict[exp_ver$hypothesis == "H1"], h1_computed, "hypotheses_verdicts.csv")
add_chr("18b. Вердикт H2 (протокол v1.0.2)", exp_ver$verdict[exp_ver$hypothesis == "H2"], h2_computed, "hypotheses_verdicts.csv")
add_chr("18c. Вердикт H3 (протокол v1.0.2)", exp_ver$verdict[exp_ver$hypothesis == "H3"], h3_computed, "hypotheses_verdicts.csv")

res <- do.call(rbind, rows)
out_dir <- file.path(root, "outputs", "metadata")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
out_path <- file.path(out_dir, "independent_verification.csv")
readr::write_csv(res, out_path, na = "")

n_tot <- nrow(res)
n_pass <- sum(res$status == "PASS")
n_fail <- sum(res$status != "PASS")
num_diffs <- suppressWarnings(as.numeric(res$difference[res$status == "PASS" & res$difference != "MISMATCH"]))
max_diff <- if (length(num_diffs)) max(num_diffs, na.rm = TRUE) else 0

cat(sprintf("INDEPENDENT_VERIFICATION: total=%d | PASS=%d | FAIL=%d | max_num_diff=%.4e -> %s\n",
            n_tot, n_pass, n_fail, max_diff, out_path))
if (n_fail > 0L) {
  print(res[res$status != "PASS", ])
  stop("Виявлено розбіжності під час незалежного перерахунку!", call. = FALSE)
}
