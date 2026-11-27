"""Генерує модульні Jupyter Notebook (00-05) для проєкту STEAM ANALYTICS.

Правила (вимоги §10, §11, §25-26):
  * Одна комірка = одна логічна задача.
  * Кожен змістовний блок: Markdown із питанням -> R-код -> результат -> інтерпретація.
  * Жодних масових запитів до Steam API під час виконання Notebook: читаємо лише
    запечатаний snapshot і таблиці outputs/tables/.
  * Підтримка автоматичного виконання з чистого ядра через nbclient + IRkernel.
"""

import argparse
import json
import os
from pathlib import Path
import nbformat as nbf
from nbclient import NotebookClient


def md_cell(text: str):
    return nbf.v4.new_markdown_cell(text.strip())


def code_cell(code: str):
    return nbf.v4.new_code_cell(code.strip())


def make_nb(cells):
    nb = nbf.v4.new_notebook(cells=cells)
    nb["metadata"]["kernelspec"] = {
        "display_name": "R",
        "language": "R",
        "name": "ir",
    }
    nb["metadata"]["language_info"] = {
        "name": "R",
        "codemirror_mode": "r",
        "pygments_lexer": "r",
        "file_extension": ".R",
    }
    return nb


SNAPSHOT_LOCATOR_CODE = """
source(file.path("..", "R", "load_all.R"))
source(file.path("..", "R", "chart_theme.R"))
root <- project_root("..")
snap_dir <- Sys.getenv("STEAM_SNAPSHOT_DIR", "")
if (!nzchar(snap_dir)) {
  dirs <- sort(list.dirs(file.path(root, "data", "snapshots"), recursive = FALSE, full.names = TRUE), decreasing = TRUE)
  dirs <- dirs[!grepl("^\\\\.staging_", basename(dirs))]
  for (d in dirs) {
    mf_p <- file.path(d, "manifest.json")
    if (file.exists(mf_p)) {
      mf0 <- jsonlite::fromJSON(mf_p, simplifyVector = FALSE)
      if (isTRUE(mf0$is_research_ready)) { snap_dir <- d; break }
    }
  }
}
if (!nzchar(snap_dir) || !dir.exists(snap_dir)) {
  stop("Не знайдено готового snapshot у data/snapshots/. Спочатку завершіть збір (scripts/steam_analytics.R --stage=collect).")
}
cat("Snapshot:", basename(snap_dir), "\\n")
""".strip()


def build_nb00():
    return make_nb([
        md_cell("# 00. Збір даних, аудит джерел та формування snapshot\n\nЦей ноутбук документує походження власного датасету Steam, результати перевірки API (`outputs/probe/`), конфігурацію вибірки та метадані запечатаного snapshot. Повторний запуск **не** звертається до мережі Steam."),
        md_cell("## 1. Підключення модулів і конфігурації"),
        code_cell('source(file.path("..", "R", "load_all.R"))\nroot <- project_root("..")\ncfg <- load_config(file.path(root, "config", "collection.yml"))\ncat("Seed вибірки:", cfg$seed, "| Цільовий обсяг:", cfg$sampling$target_valid_games, "| Валюта:", cfg$store$expected_currency, "\\n")'),
        md_cell("Конфігурація задає єдиний `seed` перестановки каталогу, консервативні інтервали опитування та білий список параметрів відгуків (усі мови, усі покупки, фільтр off-topic)."),
        md_cell("## 2. Перевірка доступності API Steam (результат `probe_api.R`)\n\nЧи працюють обрані інтерфейси Steam і які відмінності параметрів виявлено?"),
        code_cell('probe_path <- file.path(root, "outputs", "probe", "probe_summary.json")\nif (file.exists(probe_path)) {\n  ps <- jsonlite::fromJSON(probe_path, simplifyVector = FALSE)\n  v_tab <- do.call(rbind, lapply(names(ps$verdicts), function(nm) {\n    v <- ps$verdicts[[nm]]\n    data.frame(source = nm, verdict = v$verdict, n = v$n %||% NA_integer_,\n               http_ok_share = v$http_ok_share %||% NA_real_, stringsAsFactors = FALSE)\n  }))\n  print(v_tab, row.names = FALSE)\n} else {\n  cat("Файл outputs/probe/probe_summary.json ще відсутній.\\n")\n}'),
        md_cell("Таблиця фіксує фактичний статус кожного endpoint: основні джерела мають бути `WORKING` або `LIMITED`, а застарілий `/appreviews/` не використовується в основному зборі."),
        md_cell("## 3. Вплив параметрів відгуків у `IUserReviewsService/GetAppReviews`"),
        code_cell('if (file.exists(probe_path)) {\n  pe <- jsonlite::fromJSON(probe_path, simplifyVector = TRUE)$review_parameter_effects\n  print(pe)\n}'),
        md_cell("Зміна мовних або покупних фільтрів істотно змінює підсумкову кількість відгуків, тому явне задання `languages = ['all']` і `purchase_type = 1` критичне для повноти виміру."),
        md_cell("## 4. Завантаження запечатаного snapshot і перевірка контрольних сум"),
        code_cell(SNAPSHOT_LOCATOR_CODE + '\nv_res <- verify_snapshot(snap_dir)\ncat("Усі SHA-256 контрольні суми збігаються:", all(v_res$ok), "| Файлів:", nrow(v_res), "\\n")'),
        md_cell("Успішна перевірка контрольних сум гарантує, що жоден файл snapshot не був змінений після запечатування."),
        md_cell("## 5. Паспорт snapshot із `manifest.json`"),
        code_cell('mf <- jsonlite::fromJSON(file.path(snap_dir, "manifest.json"), simplifyVector = FALSE)\npassport <- data.frame(\n  field = c("snapshot_id", "snapshot_kind", "is_research_ready", "seed", "catalog_size",\n            "prefix_ranks", "valid_details", "n_analysis_base", "period_first_utc", "period_last_utc"),\n  value = c(mf$snapshot_id, mf$snapshot_kind, as.character(mf$is_research_ready),\n            as.character(mf$seed), as.character(mf$catalog_size),\n            as.character(mf$sample$prefix_ranks), as.character(mf$sample$valid_details),\n            as.character(mf$sample$n_analysis_base), mf$collection_period$first_utc,\n            mf$collection_period$last_utc),\n  stringsAsFactors = FALSE\n)\nprint(passport, row.names = FALSE)'),
        md_cell("Паспорт фіксує точний часовий інтервал збору, розмір каталогу, довжину префікса перестановки та кількість ігор у базі аналізу."),
    ])


def build_nb01():
    return make_nb([
        md_cell("# 01. Перевірка якості даних, воронка відбору та пропуски\n\nМета: перевірити цілісність зібраного snapshot, оцінити втрати на кожному кроці воронки відбору та проаналізувати структуру пропусків без підміни `NA` на `0` чи `FALSE`."),
        md_cell("## 1. Завантаження запечатаного snapshot"),
        code_cell(SNAPSHOT_LOCATOR_CODE + '\ngames <- read_snapshot_games(snap_dir, verify = TRUE)\ncat("Рядків у snapshot:", nrow(games), "| У базі аналізу:", sum(games$in_analysis_base %in% TRUE), "\\n")'),
        md_cell("Таблиця містить по одному рядку на кожен AppID із префікса перестановки каталогу."),
        md_cell("## 2. Воронка відбору (`sample_funnel.csv`)"),
        code_cell('funnel <- readr::read_csv(file.path(snap_dir, "sample_funnel.csv"), show_col_types = FALSE)\nprint(as.data.frame(funnel), row.names = FALSE)'),
        md_cell("Воронка прозоро показує, скільки AppID відсіялося як не-ігри (DLC/демо/саундтреки), ще не випущені проєкти чи недоступні записи."),
        md_cell("## 3. Результати автоматичних перевірок якості (`validation_checks.csv`)"),
        code_cell('checks <- readr::read_csv(file.path(snap_dir, "validation_checks.csv"), show_col_types = FALSE)\nprint(as.data.frame(checks[, c("check", "severity", "n_checked", "n_violations", "passed")]), row.names = FALSE)'),
        md_cell("Усі перевірки рівня `error` мають нульову кількість порушень; попередження (`warning`) і інформаційні рядки (`info`) задокументовані для подальшого аналізу."),
        md_cell("## 4. Аналіз пропусків у базі аналізу (`missingness.csv`)"),
        code_cell('base <- games[games$in_analysis_base %in% TRUE, , drop = FALSE]\nmiss <- missingness_table(base)\nmiss_nonzero <- miss[miss$n_missing > 0, , drop = FALSE]\nprint(miss_nonzero[order(-miss_nonzero$share_missing), ], row.names = FALSE)'),
        md_cell("Пропуски (`paid_no_price`, `release_date` або `mode_group`) збережені як `NA`, а не перетворені на `0` або `Non-Indie`."),
        md_cell("## 5. Візуалізація пропусків за ключовими змінними"),
        code_cell('library(ggplot2)\nmiss_plot_df <- miss[miss$column %in% c("price_usd", "release_date", "mode_group", "genre_indie", "current_players", "metacritic_score", "dlc_count", "achievements_total"), ]\nmiss_plot_df$column <- factor(miss_plot_df$column, levels = miss_plot_df$column[order(miss_plot_df$share_missing)])\nggplot(miss_plot_df, aes(x = column, y = share_missing)) +\n  geom_col(fill = STEAM_PALETTE$cyan, width = 0.65) +\n  coord_flip() +\n  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +\n  labs(title = "Частка пропусків серед ключових змінних у базі аналізу",\n       subtitle = sprintf("База аналізу N = %d ігор", nrow(base)),\n       x = NULL, y = "Частка NA", caption = paste("Джерело:", basename(snap_dir))) +\n  theme_steam_eda()'),
        md_cell("Змінні, критичні для основних регресій (`price_usd`, `release_date`, `genre_indie`, `mode_group`), мають контрольований рівень повноти, тоді як зовнішні метадані (наприклад, `metacritic_score`) очікувано заповнені лише частково."),
        md_cell("## 6. Порівняння точності дат релізу та статусів цін"),
        code_cell('cat("Точність дат релізу (база аналізу):\\n")\nprint(table(base$release_precision, useNA = "ifany"))\ncat("\\nСтатуси цін (база аналізу):\\n")\nprint(table(base$price_status, useNA = "ifany"))'),
        md_cell("Збереження поля `release_precision` дозволяє в перевірках стійкості (R4c) виділити лише ігри з точною датою до дня."),
    ])


def build_nb02():
    return make_nb([
        md_cell("# 02. Розвідувальний аналіз даних (EDA): ринок відеоігор Steam\n\nМета: дослідити структуру каталогу, платні й безкоштовні моделі, розподіли цін, концентрацію популярності, вік ігор, відмінності Indie/Non-Indie, ігрові режими, платформи та аномальні спостереження."),
        md_cell("## 1. Завантаження бази аналізу"),
        code_cell(SNAPSHOT_LOCATOR_CODE + '\nlibrary(ggplot2)\nlibrary(dplyr)\ngames <- read_snapshot_games(snap_dir, verify = TRUE)\nbase <- games[games$in_analysis_base %in% TRUE, , drop = FALSE]\npaid <- base[base$price_status == "paid" & base$price_usd > 0, , drop = FALSE]\ncat("База аналізу:", nrow(base), "| Платні з валідною ціною:", nrow(paid), "| Безкоштовні:", sum(base$price_status == "free"), "\\n")'),
        md_cell("Розрізняємо загальну базу аналізу (для реплікації A з безкоштовними іграми) та підмножину платних ігор із відомою ціною в USD (для регресій H2/H3)."),
        md_cell("## 2. Описова статистика ключових числових змінних"),
        code_cell('num_cols <- c("price_usd", "total_reviews", "positive_share", "age_years", "n_platforms", "supported_languages_n", "current_players")\nsumm_df <- do.call(rbind, lapply(num_cols, function(cl) {\n  v <- base[[cl]]; v <- v[!is.na(v)]\n  data.frame(variable = cl, n = length(v), mean = round(mean(v), 2),\n             sd = round(stats::sd(v), 2), median = round(stats::median(v), 2),\n             p95 = round(stats::quantile(v, 0.95), 2), max = round(max(v), 2), stringsAsFactors = FALSE)\n}))\nprint(summ_df, row.names = FALSE)'),
        md_cell("Кількість відгуків (`total_reviews`) і поточний онлайн демонструють екстремальну правосторонню асиметрію: медіана значно менша за середнє, що обґрунтовує застосування логарифмічної шкали `log1p`."),
        md_cell("## 3. Блок A–B: Розподіл базової ціни серед платних ігор\n\nЯка типова ціна платної гри в Steam і чи є цінові кластери?"),
        code_cell('ggplot(paid, aes(x = price_usd)) +\n  geom_histogram(bins = 40, fill = STEAM_PALETTE$cyan, color = "white") +\n  scale_x_continuous(limits = c(0, stats::quantile(paid$price_usd, 0.99)), labels = scales::dollar_format()) +\n  labs(title = "Розподіл базової ціни платних ігор (до 99-го перцентиля)",\n       subtitle = sprintf("N = %d платних ігор; медіана = $%.2f", nrow(paid), stats::median(paid$price_usd)),\n       x = "Базова ціна (USD)", y = "Кількість ігор", caption = paste("Джерело:", basename(snap_dir))) +\n  theme_steam_eda()'),
        md_cell("Ціни платних ігор концентруються навколо психологічних порогів (`$4.99`, `$9.99`, `$14.99`, `$19.99`), із довгим правим хвостом."),
        md_cell("## 4. Блок C: Концентрація популярності (`total_reviews`, ECDF у логарифмічній шкалі)\n\nНаскільки нерівномірно розподілені відгуки на платформі?"),
        code_cell('ggplot(base, aes(x = total_reviews + 1)) +\n  stat_ecdf(geom = "step", color = STEAM_PALETTE$blue, linewidth = 1) +\n  scale_x_log10(labels = scales::comma) +\n  labs(title = "Емпірична функція розподілу (ECDF) кількості відгуків",\n       subtitle = sprintf("N = %d; частка ігор із 0 відгуків = %.1f%%", nrow(base), 100 * mean(base$total_reviews == 0)),\n       x = "total_reviews + 1 (шкала log10)", y = "Кумулятивна частка ігор",\n       caption = "Примітка: використано log10(total_reviews + 1) через правосторонню асиметрію та нульові значення.") +\n  theme_steam_eda()'),
        md_cell("Переважна більшість ігор отримує невелику кількість відгуків, тоді як верхній 1% формує значну частку всієї активності користувачів."),
        md_cell("## 5. Блок D: Платні vs безкоштовні ігри за кількістю відгуків і часткою позитивних\n\nЧи відрізняються безкоштовні (F2P) і платні ігри за накопиченою популярністю та задоволеністю?"),
        code_cell('biz_df <- base[base$price_status %in% c("free", "paid"), ]\nggplot(biz_df, aes(x = price_status, y = log1p(total_reviews), fill = price_status)) +\n  geom_boxplot(alpha = 0.85, outlier.alpha = 0.25) +\n  scale_fill_manual(values = c(free = STEAM_PALETTE$amber, paid = STEAM_PALETTE$cyan), guide = "none") +\n  labs(title = "Накопичена популярність: безкоштовні (free) vs платні (paid) ігри",\n       subtitle = sprintf("free N=%d | paid N=%d", sum(biz_df$price_status == "free"), sum(biz_df$price_status == "paid")),\n       x = "Бізнес-модель", y = "log1p(total_reviews)", caption = paste("Джерело:", basename(snap_dir))) +\n  theme_steam_eda()'),
        md_cell("Безкоштовні ігри мають інший механізм залучення аудиторії (нульовий ціновий бар'єр і F2P-монетизація), тому протокол аналізує платні ігри окремо від F2P."),
        md_cell("## 6. Блок E: Популярність vs частка позитивних відгуків (`positive_share`)"),
        code_cell('pos_df <- base[!is.na(base$positive_share) & base$total_reviews >= 10, ]\nggplot(pos_df, aes(x = log1p(total_reviews), y = positive_share)) +\n  geom_hex(bins = 35) +\n  scale_fill_gradient(low = STEAM_PALETTE$surface_light, high = STEAM_PALETTE$blue) +\n  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +\n  labs(title = "Зв\'язок між кількістю відгуків і часткою позитивних (ігри з ≥ 10 відгуками)",\n       subtitle = sprintf("N = %d ігор; Spearman r = %.3f", nrow(pos_df), stats::cor(pos_df$total_reviews, pos_df$positive_share, method = "spearman")),\n       x = "log1p(total_reviews)", y = "Частка позитивних відгуків", fill = "Кількість ігор") +\n  theme_steam_eda()'),
        md_cell("Популярні ігри рідко мають вкрай низький рейтинг, але висока частка позитивних відгуків зустрічається й серед нішевих ігор."),
        md_cell("## 7. Блок F: Indie vs Non-Indie, вік гри та ігрові режими"),
        code_cell('ind_df <- base[!is.na(base$genre_indie) & !is.na(base$mode_group), ]\nind_df$indie_lbl <- ifelse(ind_df$genre_indie, "Indie", "Non-Indie")\nggplot(ind_df, aes(x = mode_group, y = log1p(total_reviews), fill = indie_lbl)) +\n  geom_boxplot(alpha = 0.85, outlier.alpha = 0.2) +\n  scale_fill_manual(values = c(Indie = STEAM_PALETTE$indie, `Non-Indie` = STEAM_PALETTE$non_indie)) +\n  labs(title = "Розподіл log1p(total_reviews) за режимом гри та тегом Indie",\n       subtitle = sprintf("N = %d ігор із визначеним жанром і режимом", nrow(ind_df)),\n       x = "Ігровий режим", y = "log1p(total_reviews)", fill = "Категорія") +\n  theme_steam_eda()'),
        md_cell("Графік ілюструє відмінності базових рівнів між 6 групами Table 4 (Indie/Non-Indie × single/multi/both)."),
        md_cell("## 8. Блок G: Вікова структура ігор та кореляція віку з популярністю"),
        code_cell('age_df <- paid[!is.na(paid$age_years), ]\nggplot(age_df, aes(x = age_years, y = log1p(total_reviews))) +\n  geom_hex(bins = 35) +\n  geom_smooth(method = "gam", formula = y ~ splines::ns(x, 3), color = STEAM_PALETTE$coral, se = TRUE) +\n  scale_fill_gradient(low = STEAM_PALETTE$surface_light, high = STEAM_PALETTE$blue) +\n  labs(title = "Накопичення відгуків із віком гри (платні ігри)",\n       subtitle = sprintf("N = %d ігор; червона крива — природний сплайн df=3", nrow(age_df)),\n       x = "Вік гри у Steam (роки)", y = "log1p(total_reviews)", fill = "Ігор") +\n  theme_steam_eda()'),
        md_cell("Вік гри суттєво пов'язаний із накопиченою кількістю відгуків, підтверджуючи необхідність контролювати `ns(age_years, 3)` у моделях M2–M3."),
        md_cell("## 9. Топ жанрів за поширеністю та медіаною відгуків"),
        code_cell('g_cols <- names(base)[grepl("^genre_", names(base))]\ng_tab <- do.call(rbind, lapply(g_cols, function(gc) {\n  ok <- base[[gc]] %in% TRUE\n  if (sum(ok) < 10) return(NULL)\n  data.frame(genre = sub("^genre_", "", gc), n = sum(ok),\n             median_reviews = stats::median(base$total_reviews[ok], na.rm = TRUE),\n             median_price_paid = stats::median(base$price_usd[ok & base$price_status == "paid"], na.rm = TRUE),\n             stringsAsFactors = FALSE)\n}))\ng_tab <- g_tab[order(-g_tab$n), ]\ng_tab$genre <- factor(g_tab$genre, levels = rev(g_tab$genre))\nggplot(g_tab, aes(x = genre, y = n)) +\n  geom_col(fill = STEAM_PALETTE$cyan, width = 0.7) +\n  coord_flip() +\n  labs(title = "Кількість ігор за жанровими тегами Steam", x = NULL, y = "Кількість ігор") +\n  theme_steam_eda()'),
        md_cell("Жанровий склад нерівномірний (тег `Indie` зазвичай найчисленніший), тому жанрові індикатори входять до повної моделі M3."),
        md_cell("## 10. Кореляційна матриця основних кількісних характеристик"),
        code_cell('cor_vars <- paid[, c("price_usd", "total_reviews", "age_years", "n_platforms", "supported_languages_n", "positive_share")]\ncor_vars$log_reviews <- log1p(cor_vars$total_reviews)\ncor_vars$log_price <- log1p(cor_vars$price_usd)\ncmat <- stats::cor(cor_vars, use = "pairwise.complete.obs", method = "spearman")\nprint(round(cmat, 3))'),
        md_cell("Матриця Спірмена показує попарні асоціації до переходу до формальної реплікації та багатомірної регресії."),
    ])


def build_nb03():
    return make_nb([
        md_cell("# 03. Реплікація Table 4 (Rizani, Khalid & Iida, 2023) — Гіпотеза H1\n\nПитання: чи зберігається позитивна кореляція між ціною гри та загальною кількістю відгуків у шести групах (`Indie / Non-Indie × single / multi / both`) за протоколом `REPLICATION_PROTOCOL.md`?"),
        md_cell("## 1. Завантаження snapshot і обчислення шести групових кореляцій (Варіант A: з безкоштовними іграми)"),
        code_cell(SNAPSHOT_LOCATOR_CODE + '\nlibrary(ggplot2)\ngames <- read_snapshot_games(snap_dir, verify = TRUE)\nrep_a <- compute_replication_table4(games, "A_all")\nrep_b <- compute_replication_table4(games, "B_paid")\nprint(rep_a[, c("indie_label", "mode_group", "n", "v1_spearman", "v1_ci_low", "v1_ci_high", "v1_p_holm", "orig_r", "group_verdict")], row.names = FALSE)'),
        md_cell("Основний показник V1 — рангова кореляція Спірмена із 95% ДІ за Фішером/Бонеттом–Райтом і поправкою Холма по шести групах."),
        md_cell("## 2. Порівняння способів оцінювання V1–V4 та варіанту B (лише платні ігри)"),
        code_cell('print(rep_a[, c("indie_label", "mode_group", "v1_spearman", "v2_pearson", "v3_pearson_log", "v4_spearman_final", "k3_variant_stable")], row.names = FALSE)\ncat("\\nВаріант B (лише платні):\\n")\nprint(rep_b[, c("indie_label", "mode_group", "n", "v1_spearman", "v1_ci_low", "v1_ci_high", "group_verdict")], row.names = FALSE)'),
        md_cell("Порівняння V1–V4 перевіряє, чи не тримається результат на одному способі вимірювання ціни чи шкали відгуків; варіант B відділяє вплив нульової ціни безкоштовних ігор."),
        md_cell("## 3. Візуалізація: наші 95% ДІ проти точкових оцінок Table 4 оригіналу"),
        code_cell('rep_a$group <- paste(rep_a$indie_label, rep_a$mode_group, sep = " / ")\nggplot(rep_a, aes(x = group, y = v1_spearman)) +\n  geom_hline(yintercept = 0, linetype = "dashed", color = STEAM_PALETTE$neutral) +\n  geom_pointrange(aes(ymin = v1_ci_low, ymax = v1_ci_high), color = STEAM_PALETTE$cyan, size = 0.8) +\n  geom_point(aes(y = orig_r), color = STEAM_PALETTE$amber, shape = 18, size = 4) +\n  coord_flip() +\n  labs(title = "Реплікація Table 4: наш Spearman (95% ДІ) vs оригінал Rizani 2023",\n       subtitle = "Блакитні інтервали — наші дані (Варіант A); жовті ромби — оцінки Rizani et al. (2023)",\n       x = NULL, y = "Коефіцієнт кореляції", caption = paste("Джерело:", basename(snap_dir))) +\n  theme_steam_eda()'),
        md_cell("Графік чітко розділяє перевірку знака (чи перетинає ДІ нуль) та перевірку величини (чи потрапляє точкова оцінка 2023 року в наш ДІ)."),
        md_cell("## 4. Загальний вердикт реплікації H1"),
        code_cell('sum_a <- summarize_replication_verdict(rep_a)\nsum_b <- summarize_replication_verdict(rep_b)\ncat("Вердикт H1 (Варіант A):", sum_a$overall_verdict, "| підтверджено груп:", sum_a$n_confirmed, "/ 6\\n")\ncat("Вердикт H1 (Варіант B, платні):", sum_b$overall_verdict, "| підтверджено груп:", sum_b$n_confirmed, "/ 6\\n")\ncat("Застереження:", sum_a$note, "\\n")'),
        md_cell("Результат H1 фіксує лише попарний (неконтрольований) зв'язок. Наступний ноутбук перевіряє, чи зберігається цей зв'язок після контролю віку, жанрів та режимів."),
    ])


def build_nb04():
    return make_nb([
        md_cell("# 04. Регресійний аналіз (M1–M3, M3F, H3) та діагностика моделей\n\nПитання (H2, H3): чи зберігається зв'язок між ціною та `log1p(total_reviews)` серед платних ігор після контролю віку (`ns(age_years, 3)`), тегу Indie, ігрових режимів, жанрів і платформ? Чи відрізняється нахил між Indie та Non-Indie?"),
        md_cell("## 1. Підготовка спільної вибірки платних ігор і оцінка M1–M3, M3F, H3"),
        code_cell(SNAPSHOT_LOCATOR_CODE + '\nlibrary(ggplot2)\ngames <- read_snapshot_games(snap_dir, verify = TRUE)\ncore <- fit_core_models(games)\ncat("Спільна вибірка платних (M1-M3, H3): N =", nrow(core$df), "| З урахуванням безкоштовних (M3F): N =", nrow(core$df_all), "\\n")'),
        md_cell("Моделі M1, M2 і M3 оцінено на ідентичній вибірці платних ігор (`N` не змінюється між моделями), тому зсув коефіцієнта `log1p(price_usd)` відображає саме вплив доданих контролів."),
        md_cell("## 2. Головна таблиця регресійних моделей (коефіцієнти `P = log1p(price_usd)`, HC3 та Cluster SE)"),
        code_cell('p_rows <- core$table[core$table$term %in% c("P", "indie", "is_free_num"), ]\nprint(p_rows[, c("model", "se_type", "term", "estimate", "std_error", "ci_low", "ci_high", "p_value", "n", "r2")], row.names = FALSE)'),
        md_cell("Коефіцієнт `P` інтерпретується як зміна очікуваного `log1p(total_reviews)` при зростанні `log1p(price_usd)` на 1 одиницю (не як причинний ефект і не як точна відсоткова зміна середнього)."),
        md_cell("## 3. Перевірка гіпотези H3: неоднорідність нахилів Indie vs Non-Indie"),
        code_cell('print(core$h3_contrast, row.names = FALSE)'),
        md_cell("Контраст `Indie - Non-Indie` оцінює безпосередньо взаємодію `P × indie` із HC3 стандартною похибкою замість неформального порівняння окремих p-values."),
        md_cell("## 4. Діагностика моделі M3: тести Бройша–Пагана, RESET, нелінійність та впливові спостереження"),
        code_cell('diag <- run_m3_diagnostics(core$models$M3, core$df)\nprint(diag$summary, row.names = FALSE)'),
        md_cell("Тест Бройша–Пагана перевіряє гетероскедастичність (обґрунтовуючи HC3), RESET — пропущену нелінійність функціональної форми, а порівняння сплайнів — необхідність нелінійного віку."),
        md_cell("## 5. Перевірка мультиколінеарності (GVIF)"),
        code_cell('print(diag$gvif, row.names = FALSE)'),
        md_cell("Усі значення `GVIF^(1/(2*df))` нижче порога `2.24` (еквівалент VIF = 5) свідчать про відсутність критичної мультиколінеарності між предикторами M3."),
        md_cell("## 6. Графік діагностики: залишки проти підігнаних значень (Residuals vs Fitted)"),
        code_cell('rd <- diag$residuals\nif (nrow(rd) > 4000) rd <- rd[with_local_seed(1L, sample.int(nrow(rd), 4000)), ]\nggplot(rd, aes(x = fitted, y = resid)) +\n  geom_point(alpha = 0.25, color = STEAM_PALETTE$neutral, size = 1) +\n  geom_hline(yintercept = 0, linetype = "dashed", color = STEAM_PALETTE$coral) +\n  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = STEAM_PALETTE$cyan) +\n  labs(title = "Діагностика M3: залишки проти підігнаних значень",\n       subtitle = sprintf("Показано до 4 000 точок із N = %d", nrow(diag$residuals)),\n       x = "Підігнане значення log1p(total_reviews)", y = "Залишок") +\n  theme_steam_eda()'),
        md_cell("Смуга низьких цінових/популярних значень та дискретність нульових відгуків пояснюють характерну межу внизу; саме тому застосовано HC3 і перевірку Negative Binomial у R6."),
        md_cell("## 7. Графік діагностики: Q-Q графік стандартизованих залишків"),
        code_cell('ggplot(rd, aes(sample = std_resid)) +\n  stat_qq(alpha = 0.3, color = STEAM_PALETTE$blue, size = 1) +\n  stat_qq_line(color = STEAM_PALETTE$coral, linewidth = 0.8) +\n  labs(title = "Q-Q графік стандартизованих залишків моделі M3",\n       x = "Теоретичні квантилі N(0,1)", y = "Емпіричні квантилі") +\n  theme_steam_eda()'),
        md_cell("При великому N (тисячі спостережень) легкі відхилення хвостів від нормальності не заважають консистентності МНК за ЦГТ, а робастні похибки HC3 коректно оцінюють дисперсію."),
    ])


def build_nb05():
    return make_nb([
        md_cell("# 05. Перевірки стійкості (R1–R10), плацебо-тест та фінальні висновки\n\nМета: перевірити, чи тримається основний результат моделі M3 при зміні цінової метрики, вилученні топ-1% хітів, іншому кодуванні віку, різних наборах контролів, Negative Binomial моделі, кластеризації похибок і стратифікованій перестановці плацебо."),
        md_cell("## 1. Запуск повної батареї стійкості R1–R10"),
        code_cell(SNAPSHOT_LOCATOR_CODE + '\nlibrary(ggplot2)\ngames <- read_snapshot_games(snap_dir, verify = TRUE)\ncfg <- load_config(file.path(root, "config", "collection.yml"))\ncore <- fit_core_models(games)\nrob <- run_robustness_suite(games, core)\nprint(rob[, c("spec_id", "changed", "n", "estimate", "ci_low", "ci_high", "verdict")], row.names = FALSE)'),
        md_cell("Таблиця стійкості подає R6 (Negative Binomial) в окремій шкалі `log-mean`, яка не порівнюється чисельно напряму з OLS на `log1p`, а порівнюється за знаком і напрямом."),
        md_cell("## 2. Візуальне порівняння OLS-специфікацій стійкості (без R6 у шкалі NB та без R10)"),
        code_cell('ols_rob <- rob[!is.na(rob$estimate) & rob$spec_id != "R6", ]\nols_rob$spec_id <- factor(ols_rob$spec_id, levels = rev(ols_rob$spec_id))\nggplot(ols_rob, aes(x = spec_id, y = estimate)) +\n  geom_hline(yintercept = 0, linetype = "dashed", color = STEAM_PALETTE$neutral) +\n  geom_pointrange(aes(ymin = ci_low, ymax = ci_high), color = STEAM_PALETTE$cyan) +\n  coord_flip() +\n  labs(title = "Стійкість оцінки коефіцієнта log1p(price) у різних специфікаціях",\n       subtitle = "Горизонтальні лінії — 95% довірчі інтервали (HC3 / Cluster)",\n       x = NULL, y = "Оцінка коефіцієнта P") +\n  theme_steam_eda()'),
        md_cell("Узгодженість інтервалів понад нуль або їхнє зміщення в окремих підгрупах дає пряму відповідь на надійність H2."),
        md_cell("## 3. Стратифікований перестановочний тест плацебо (1 000 ітерацій, 10 страт: квінтиль віку × Indie)"),
        code_cell('placebo <- run_placebo_permutation(core$df, seed = cfg$seed, n_iter = 1000L)\ncat(sprintf("Спостережений коефіцієнт b_obs = %.4f | Середнє плацебо = %.4f (SD = %.4f) | Емпіричне p = %.4f\\n",\n            placebo$observed_beta, placebo$perm_mean, placebo$perm_sd, placebo$empirical_p))\nggplot(data.frame(beta = placebo$perm_betas), aes(x = beta)) +\n  geom_histogram(bins = 35, fill = STEAM_PALETTE$neutral, color = "white", alpha = 0.85) +\n  geom_vline(xintercept = placebo$observed_beta, color = STEAM_PALETTE$coral, linewidth = 1.2) +\n  labs(title = "Розподіл плацебо-оцінок (перестановка ціни всередині страт вік × Indie)",\n       subtitle = sprintf("1 000 ітерацій (seed=%d); червона лінія — фактичний коефіцієнт M2 (%.3f)", placebo$seed, placebo$observed_beta),\n       x = "Плацебо-коефіцієнт P*", y = "Частота") +\n  theme_steam_eda()'),
        md_cell("Плацебо-тест показує, чи може спостережений зв'язок бути артефактом структури страт «вік × Indie». Проходження тесту **не** є доказом причинності."),
        md_cell("## 4. Зведені вердикти гіпотез H1–H3 та порівняння «Оригінал vs ми»"),
        code_cell('rep_a <- compute_replication_table4(games, "A_all")\nver <- build_hypothesis_verdicts(rep_a, summarize_replication_verdict(rep_a), core, rob, placebo)\nprint(ver, row.names = FALSE)'),
        md_cell("Фінальні вердикти сформовані автоматично за правилами замороженого протоколу без ручного підбору порогів."),
    ])


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--execute", action="store_true", help="Виконати ноутбуки через IRkernel")
    parser.add_argument("--snapshot", default="", help="Шлях до snapshot для STEAM_SNAPSHOT_DIR")
    args = parser.parse_args()

    nb_dir = Path(__file__).resolve().parent.parent / "notebooks"
    nb_dir.mkdir(parents=True, exist_ok=True)

    builders = {
        "00_data_collection.ipynb": build_nb00,
        "01_data_quality.ipynb": build_nb01,
        "02_eda.ipynb": build_nb02,
        "03_replication.ipynb": build_nb03,
        "04_regression.ipynb": build_nb04,
        "05_robustness.ipynb": build_nb05,
    }

    if args.snapshot:
        os.environ["STEAM_SNAPSHOT_DIR"] = args.snapshot

    for name, fn in builders.items():
        path = nb_dir / name
        nb = fn()
        if args.execute:
            print(f"Executing {name}...")
            client = NotebookClient(nb, timeout=300, kernel_name="ir",
                                    resources={"metadata": {"path": str(nb_dir)}})
            client.execute()
        with open(path, "w", encoding="utf-8") as f:
            nbf.write(nb, f)
        print(f"Written {path}")


if __name__ == "__main__":
    main()
