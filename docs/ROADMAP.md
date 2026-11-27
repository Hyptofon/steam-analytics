# Roadmap

Статуси: `PENDING` · `IN_PROGRESS` · `BLOCKED` · `PENDING_ACCEPTANCE` · `COMPLETED`.
Оновлено: **2026-11-27** (після незалежного аудиту, виправлень P0/P1, перевірки на Windows та реального probe безключових API).

## Шлюзи (точки, де потрібна дія користувача або погодження)

| Шлюз | Умова | Хто | Блокує |
|---|---|---|---|
| G1 | Додавання `STEAM_API_KEY` у `.Renviron` і повний запуск `.\scripts\run.ps1 --stage=probe` (каталог + 100 ігор) | користувач (`STEAM_API_KEY`) | `catalog`, заморозка протоколу v1.0 |
| G2 | Заморозка `docs/REPLICATION_PROTOCOL.md` v1.0 датованим git-комітом **до** перегляду результатів основного snapshot | виконавець (після G1) | основний збір і аналіз |
| G3 | Пілот (1 000 AppID): технічний огляд доступності полів і швидкості. **Ціна–популярність на пілоті не оцінюється** | авто-етап (`--stage=collect`) | основний збір |
| G4 | Основний збір (≈ 10 000 ігор) і sealed snapshot | авто-етап (`--stage=collect`) | фінальний аналіз на реальних даних |
| G5 | План слайдів із фактичними заголовками-твердженнями погоджено користувачем | користувач | збирання презентації (`M7`) |

## M0 — Requirements & Research Foundation — `COMPLETED`

- [x] Методичку й промпт прочитано повністю (`docs/REQUIREMENTS.md`).
- [x] Повні тексти та бібліографію перевірено (`docs/LITERATURE_REVIEW.md`, Crossref API → `reports/references.bib`).
- [x] Незалежний аудит попередньої реалізації виконано (`docs/INDEPENDENT_AUDIT.md`).

## M1 — API Feasibility — `IN_PROGRESS` (безключові endpoints: `WORKING`, каталог: `BLOCKED` без ключа)

- [x] Реальний probe безключових Steam API виконано (`outputs/probe/probe_summary.json`, 150 запитів): `appdetails` = `WORKING`, `reviews_service` = `WORKING`, `players` = `WORKING`, `achievements` = `WORKING`, `reviews_legacy` = `UNAVAILABLE` (HTML замість JSON).
- [x] Перевірка середовища Windows (R 4.6.1, Quarto 1.11.9, CRAN, IRkernel) — пройдена (`FAIL: 0`).
- [ ] Повний 100-ігровий probe з каталогом `IStoreService/GetAppList/v1/` — `BLOCKED` (відсутній `STEAM_API_KEY` у `.Renviron`).

## M2 — Data Pipeline — `COMPLETED` (усі P0/P1 виправлено)

- [x] Виправлено всі підтверджені P0/P1 дефекти (`P0-01..P0-03`, `P1-04..P1-10`): строгий критерій бази аналізу, багатоджерельна перевірка snapshot, семантична сумісність, персистентний `http_state.json`, розділення статусів 403/`schema_error`, парсинг `Mon DD, YYYY` / ISO дат, збереження `NA` замість `FALSE`/`0`, векторизація `O(N)` (40 000 записів за `15.89 с`).
- [x] Єдиний запуск `scripts/steam_analytics.R` і Windows PowerShell launcher `scripts/run.ps1`.
- [x] Встановлено всі залежності та створено реальний `renv.lock` (`renv::snapshot()`).
- [x] Усі `74` тести (`332` перевірки) на mock і статистиці пройдено (`0` помилок).

## M3 — Research Protocol & Dataset — `IN_PROGRESS`

- [x] Чернетка протоколу v0.1 (`docs/REPLICATION_PROTOCOL.md`), словник даних (`docs/DATA_DICTIONARY.md`), походження даних (`docs/DATA_PROVENANCE.md`).
- [ ] Заморозка протоколу v1.0 після повного G1 probe (шлюз G2).
- [ ] Пілот (1 000), основний збір (≈ 10 000) і sealed snapshot (шлюзи G3, G4) — чекає на `STEAM_API_KEY`.

## M4 — Exploratory Data Analysis — `IN_PROGRESS` (код готовий, чекає реальний snapshot)

- [x] Дизайн-система (`docs/DESIGN.md`, `R/chart_theme.R`).
- [x] Ноутбуки `notebooks/00_data_collection.ipynb`, `01_data_quality.ipynb`, `02_eda.ipynb` створено й перевірено на ізольованому тимчасовому snapshot через `IRkernel`.
- [ ] Виконання з фінальними результатами на реальному Steam snapshot.

## M5 — Replication & Regression — `IN_PROGRESS` (код і тести готові, чекає реальний snapshot)

- [x] Модулі `R/analysis_replication.R`, `R/analysis_regression.R`, `scripts/run_analysis.R` + юніт-тести (`test-statistics.R`).
- [x] Ноутбуки `03_replication.ipynb`, `04_regression.ipynb` створено й перевірено на ізольованому тимчасовому snapshot.
- [ ] Фінальні оцінки на реальному Steam snapshot.

## M6 — Robustness & Scientific Conclusions — `IN_PROGRESS` (код і тести готові, чекає реальний snapshot)

- [x] Модуль `R/analysis_robustness.R` (R1–R10, стратифікована перестановка 1 000 ітерацій, вердикти H1–H3) + `05_robustness.ipynb` (перевірено на ізольованому snapshot).
- [ ] Фінальні таблиці та вердикти на реальному Steam snapshot.

## M7 — Report & Presentation — `IN_PROGRESS` (шаблон звіту готовий)

- [x] Quarto-звіт `reports/report.qmd` із 17 розділами та `references.bib` (динамічно читає згенеровані таблиці).
- [ ] Збирання `reports/Report.html` на реальних таблицях.
- [ ] План слайдів презентації з реальними числами на погодження (шлюз G5) → `presentation/presentation.qmd` + `presentation/defense_notes.md`.

## M8 — Interactive Dashboard — `IN_PROGRESS` (код готовий і перевірений headless)

- [x] `dashboard/app.R` (`Steam Analytics — Market Explorer`: Overview, Market, Popularity, Game Explorer, Research; Research Mode + Live Mode).
- [ ] Перевірка з реальним snapshot і візуальна інспекція в браузері.

## M9 — Final Validation & Delivery — `PENDING`

Прогін `--stage=analyze` → `--stage=render` на реальному snapshot, перевірка HTML/слайдів у браузері (1280×720, 1920×1080), підсумкове закриття матриці.
