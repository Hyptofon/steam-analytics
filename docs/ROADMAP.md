# Roadmap

Статуси: `PENDING` · `IN_PROGRESS` · `BLOCKED` · `PENDING_ACCEPTANCE` · `COMPLETED`.
Оновлено: **2026-11-28** (після незалежного аудиту **PRE-DATA QUALITY GATE** на гілці `feature/pre-data-quality-gate`; базовий збір даних G4 триває в `E:\steam-analytics`).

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

## M1 — API Feasibility — `COMPLETED`

- [x] Реальний probe безключових Steam API виконано (`outputs/probe/probe_summary.json`): `appdetails`, `reviews_service`, `players`, `achievements` = `WORKING`; застарілий `reviews_legacy` = `UNAVAILABLE` (HTML замість JSON).
- [x] Перевірка середовища Windows (R 4.6.1, Quarto 1.11.9, CRAN, IRkernel, `nbclient`) — пройдена (`FAIL: 0`).
- [x] Повний G1 probe із каталогом `IStoreService/GetAppList/v1/` (`202 668` застосунків) + 100 ігор виконано; проміжні обмеження `STEAM_API_KEY` знято.

## M2 — Data Pipeline — `COMPLETED` (усі P0/P1 Quality Gate виправлено)

- [x] Виправлено всі підтверджені дефекти P0/P1 початкового аудиту (`docs/INDEPENDENT_AUDIT.md`) та **PRE-DATA QUALITY GATE** (`R/api_client.R` rolling 24h, `collection.lock`, `terminal_reason`, строгий `coming_soon = FALSE`, частковий NA `n_platforms`, розширення `validate_games()`, `recheck_collection.R`).
- [x] Єдиний запуск `scripts/steam_analytics.R` і Windows PowerShell launcher `scripts/run.ps1`.
- [x] Встановлено всі залежності та підтверджено відтворюваність `renv.lock` (`136` пакетів, `renv::hydrate()` у ізольовану бібліотеку).
- [x] Усі `81` тест (`391` перевірка) на mock, цілісності даних і статистиці пройдено (`0` помилок, `0` попереджень).

## M3 — Research Protocol & Dataset — `IN_PROGRESS`

- [x] Протокол дослідження заморожено до збору основної вибірки: `v1.0` та `v1.0.1` (`docs/REPLICATION_PROTOCOL.md §14`) із SHA-256 блокуванням у `config/protocol_lock.json` (шлюз G2).
- [x] Пілотний етап G3 (1 000 AppID) виконано (`scripts/recheck_collection.R` підготовлено для строгої перевірки).
- [ ] Основний збір `G4` (10 000 валідних ігор у базі аналізу) і sealed `research` snapshot — **триває локально у робочій директорії колектора**.

## M4 — Exploratory Data Analysis — `IN_PROGRESS` (код і тестовий E2E готові, чекає G4 snapshot)

- [x] Дизайн-система (`docs/DESIGN.md`, `R/chart_theme.R`, `R/notebook_helpers.R` з HTML `nb_table()`, `fmt_pval()`, `coord_cartesian`).
- [x] Канонічні ноутбуки `notebooks/00_data_collection.ipynb`, `01_data_quality.ipynb`, `02_eda.ipynb` (усі 7 EDA-блоків, включно з відсутніми опційними полями) перевірено через `IRkernel` + `nbclient` на ізольованому тестовому snapshot.
- [ ] Фінальне виконання на реальному Steam snapshot (G4).

## M5 — Replication & Regression — `IN_PROGRESS` (код і тести готові, чекає G4 snapshot)

- [x] Модулі `R/analysis_replication.R` (`n_v1..n_v4`, Bonett-Wright/Spearman/Pearson, zero-sd/ties), `R/analysis_regression.R` (`M1–M3`, `M3F`, `H3`, GVIF/HC3/CL, таблиця втрат, явні статуси), `scripts/run_analysis.R` + юніт-тести (`test-statistics.R`, `test-quality-gate.R`).
- [x] Канонічні ноутбуки `03_replication.ipynb`, `04_regression.ipynb` (без передчасних висновків) перевірено на ізольованому тестовому snapshot.
- [ ] Фінальні оцінки на реальному Steam snapshot (G4).

## M6 — Robustness & Scientific Conclusions — `IN_PROGRESS` (код і тести готові, чекає G4 snapshot)

- [x] Модуль `R/analysis_robustness.R` (`H2_MANDATORY_SPECS`, `planned_robustness_registry()`, парні `M3_on_R1/R4c/R5e_sample`, строгий `fit_nb_robustness()`, діагностичне плацебо, жорсткі вердикти H1–H3) + `05_robustness.ipynb` (перевірено на ізольованому snapshot).
- [ ] Фінальні таблиці та вердикти на реальному Steam snapshot (G4).

## M7 — Report & Presentation — `IN_PROGRESS` (шаблон звіту й test-mode перевірені, чекає G4 snapshot і G5)

- [x] Quarto-звіт `reports/report.qmd` із 17 розділами, `references.bib` і жорстким зв'язуванням із `load_published_analysis()` (`outputs/published_research.json`) + ізольований `--stage=render --test-mode` (`Test_Report.html`).
- [ ] Збирання `reports/Report.html` на реальних опублікованих таблицях (G4).
- [ ] План слайдів презентації з реальними числами на погодження (шлюз G5) → `presentation/presentation.qmd` + `presentation/defense_notes.md`.

## M8 — Interactive Dashboard — `IN_PROGRESS` (код оновлено, перевіряється у браузері)

- [x] `dashboard/app.R` (`Steam Analytics — Market Explorer`: Overview, Market, Popularity, Game Explorer, Research; суворе розмежування Research/Test режимів, `include_na`, кнопка Reset, блокування технічних fallback).
- [x] Перевірка тестового режиму у headless + візуальна QA у браузері (1280×720, 1920×1080).
- [ ] Фінальна перевірка Research Mode на реальному G4 snapshot.

## M9 — Final Validation & Delivery — `PENDING`

Прогін `--stage=analyze` → `--stage=render` на реальному snapshot, перевірка HTML/слайдів у браузері (1280×720, 1920×1080), підсумкове закриття матриці.
