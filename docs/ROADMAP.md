# Roadmap

Статуси: `PENDING` · `IN_PROGRESS` · `BLOCKED` · `PENDING_ACCEPTANCE` · `COMPLETED`.
Оновлено: **2026-11-29** (фінальний академічний реліз: перевірка 9 повних текстів літератури включно з 4 forward-цитуваннями, read-only оновлення звіту й 6 ноутбуків без зміни запечатаного bundle `20261128T195336Z_d3a272`, перехід на 14+8 презентацію з R Plotly та офлайн-MathJax на гілці `feat/final-academic-release`).

## Шлюзи (точки, де потрібна дія користувача або погодження)

| Шлюз | Умова | Хто | Блокує |
|---|---|---|---|
| G1 | Додавання `STEAM_API_KEY` у `.Renviron` і повний запуск `.\scripts\run.ps1 --stage=probe` (каталог + 100 ігор) — **CLOSED** | користувач (`STEAM_API_KEY`) | `catalog`, заморозка протоколу v1.0 |
| G2 | Заморозка `docs/REPLICATION_PROTOCOL.md` v1.0–v1.0.2 датованим git-комітом **до** перегляду результатів основного snapshot — **CLOSED** | виконавець / власник | основний збір і аналіз |
| G3 | Пілот (1 000 AppID): технічний огляд доступності полів і швидкості — **CLOSED** | авто-етап (`--stage=collect`) | основний збір |
| G4 | Основний збір (10 000 ігор) і sealed snapshot `snapshot_20261128_a7799fb0` — **CLOSED** | авто-етап (`--stage=collect` / `create_snapshot.R`) | фінальний аналіз на реальних даних |
| G5 | План слайдів (`docs/PRESENTATION_PLAN.md`, 14 основних + 8 backup) погоджено й реалізовано — **CLOSED** | користувач / фінальний етап | генерація фінальної презентації (`M7`) |

## M0 — Requirements & Research Foundation — `COMPLETED`

- [x] Методичку й промпт прочитано повністю (`docs/REQUIREMENTS.md`).
- [x] Повні тексти та бібліографію перевірено (`docs/LITERATURE_REVIEW.md`, Crossref API → `reports/references.bib`).
- [x] Незалежний аудит попередньої реалізації виконано (`docs/INDEPENDENT_AUDIT.md`).

## M1 — API Feasibility — `COMPLETED`

- [x] Реальний probe безключових Steam API виконано (`outputs/probe/probe_summary.json`): `appdetails`, `reviews_service`, `players`, `achievements` = `WORKING`; застарілий `reviews_legacy` = `UNAVAILABLE` (HTML замість JSON).
- [x] Перевірка середовища Windows (R 4.6.1, Quarto 1.11.9, CRAN, IRkernel, `nbclient`) — пройдена (`FAIL: 0`).
- [x] Повний G1 probe із каталогом `IStoreService/GetAppList/v1/` (`202 668` застосунків) + 100 ігор виконано; проміжні обмеження `STEAM_API_KEY` знято.

## M2 — Data Pipeline — `COMPLETED`

- [x] `COMPLETED`: усунено всі підтверджені дефекти P0/P1 початкового аудиту, Quality Gate і Final Pre-Data Acceptance (`docs/INDEPENDENT_AUDIT.md`); PR #1 злито у `main` (`a91c22d`).
- [x] `COMPLETED`: відтворюваність середовища (`renv.lock` на `142` пакети, `renv::status()` без розбіжностей, ізольоване CRAN-встановлення, `requirements-notebooks.txt`, `scripts/run_e2e_qa.R`).
- [x] `COMPLETED`: `86` тестів (`466` перевірок, `0` помилок, `0` попереджень), включно з 2-процесним міжпроцесним блокуванням і 10k offline stress-тестом.

## M3 — Research Protocol & Dataset — `COMPLETED`

- [x] `COMPLETED` (`G2` / `v1.0.2`): протокол `docs/REPLICATION_PROTOCOL.md` (`v1.0.2`) погоджено Owner після завершення збору та ДО фінального аналізу й зафіксовано SHA-256 замком `config/protocol_lock.json` (`c0cb6f3710...`).
- [x] `COMPLETED` (`G3`): пілот (1 000 AppID); `scripts/recheck_collection.R` пройдено (`0` помилок, `4` попередження).
- [x] `COMPLETED` (`G4`): сирий збір (`14 429` префікс → `10 000 / 10 000` у базі аналізу, `9 999 / 10 000` з онлайном) запечатано у `snapshot_20261128_a7799fb0` (SHA-256 `aad1080bd1...`).

## M4 — Exploratory Data Analysis — `COMPLETED`

- [x] `COMPLETED`: дизайн-система (`docs/DESIGN.md`, `R/chart_theme.R`, `R/notebook_helpers.R`), канонічні `00_data_collection.ipynb`, `01_data_quality.ipynb`, `02_eda.ipynb` виконано на реальному `10 000`-ігровому snapshot (`20261128T173251Z_0ae4a3`) і перевірено в браузері.

## M5 — Replication & Regression — `COMPLETED`

- [x] `COMPLETED`: `03_replication.ipynb` (`H1`: `Невизначене` — `4/6` у `A_all`, усі `6/6` позитивні у `B_paid`) та `04_regression.ipynb` (`M3 = 0.930 [0.862; 0.999]`, `MDE = 0.0976`, `H3 p < 0.0001`, діагностика без підвибірки > 4 000) виконано на `10 000`-ігровому snapshot.

## M6 — Robustness & Scientific Conclusions — `COMPLETED`

- [x] `COMPLETED`: `05_robustness.ipynb` (`H2`: `Підтверджена`, `10/10` обов'язкових `SUCCESS` & `CI > 0`, `R6 NB = 1.439`, плацебо `p = 0.0010` на 1 000 ітераціях) виконано та запечатано.

## M7 — Report & Presentation — `COMPLETED`

- [x] `COMPLETED`: офіційний `reports/Report.html` (`2 552 393` B, SHA-256 `90d3ea221c87...`) згенеровано на `snapshot_20261128_a7799fb0` (`20261128T195336Z_d3a272`, `PUBLISHED`), доповнено запечатаною post-hoc діагностикою (`7 600` кластерів, F2P breakdown, `ns(P, df=3)` із `predict()`, явний 5-позиційний реєстр `posthoc_spec_tests.csv`, Cook's `ratio_4n`) і перевірено в браузері (`1280×720`).
- [x] `COMPLETED`: погоджено й оновлено план фінальної презентації (14 основних слайдів `S01–S14` + 8 резервних `B01–B08`, R Plotly + офлайн MathJax, без `.fragment` затримок) у [`docs/PRESENTATION_PLAN.md`](PRESENTATION_PLAN.md).
- [x] `COMPLETED`: згенеровано [`presentation/presentation.qmd`](../presentation/presentation.qmd) → `presentation/presentation.html` (`14` основних + `8` візуальних backup, `0` зовнішніх запитів), [`presentation/defense_notes.md`](../presentation/defense_notes.md), [`presentation/defense_qa.md`](../presentation/defense_qa.md) та 12-колонковий [`outputs/metadata/presentation_sources.csv`](../outputs/metadata/presentation_sources.csv); живий браузерний перегляд фінальної збірки — `DEFERRED_TO_OWNER`.

## M8 — Interactive Dashboard — `COMPLETED`

- [x] `COMPLETED`: базовий `dashboard/app.R` (`outputs/published_research.json`, `20261128T195336Z_d3a272`, `N = 10 000`, `M3 N = 8 598`).
- [x] `COMPLETED` (V2 upgrade): **STEAM INTELLIGENCE PLATFORM** (`dashboard/` + `R/storage/`, `R/providers/`, `R/live_analytics/`, `docs/DASHBOARD_V2.md`): 4 модульні робочі простори (`Market Overview`, `Game Explorer`, `Game Intelligence`, `Comparison Lab`), інтеграція Steam Index API v1 + резервний Steam API + атомарний TTL кеш, ізоляція зафіксованої вибірки, юніт-тести `test-dashboard-v2.R` (PR #4 злито у `main`).

## M9 — Final Validation & Delivery — `PENDING_ACCEPTANCE`

- [x] `COMPLETED`: незмінний запечатаний пакет `20261128T195336Z_d3a272`, незалежний перерахунок [`scripts/verify_empirical_results.R`](../scripts/verify_empirical_results.R) (`256/256 PASS`), read-only виконання `6/6` ноутбуків у `outputs/delivery/executed_notebooks/`, цільові тести [`tests/testthat/test-v2-audit-and-presentation.R`](../tests/testthat/test-v2-audit-and-presentation.R) (`38/38 PASS`) і `outputs/metadata/delivery_manifest.json`.
- [ ] `PENDING_ACCEPTANCE`: відкритий фінальний PR (`feat/final-academic-release` → `main`) для фінального прийняття та візуального огляду Owner (`DEFERRED_TO_OWNER`).
