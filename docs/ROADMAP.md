# Roadmap

Статуси: `PENDING` · `IN_PROGRESS` · `BLOCKED` · `PENDING_ACCEPTANCE` · `COMPLETED`.
Оновлено: **2026-11-28** (після фінального аналізу, публікації звіту та браузерного QA на реальному 10 000-ігровому snapshot на гілці `feat/real-data-analysis-report`; очікує лише погодження плану презентації G5).

## Шлюзи (точки, де потрібна дія користувача або погодження)

| Шлюз | Умова | Хто | Блокує |
|---|---|---|---|
| G1 | Додавання `STEAM_API_KEY` у `.Renviron` і повний запуск `.\scripts\run.ps1 --stage=probe` (каталог + 100 ігор) — **CLOSED** | користувач (`STEAM_API_KEY`) | `catalog`, заморозка протоколу v1.0 |
| G2 | Заморозка `docs/REPLICATION_PROTOCOL.md` v1.0–v1.0.2 датованим git-комітом **до** перегляду результатів основного snapshot — **CLOSED** | виконавець / власник | основний збір і аналіз |
| G3 | Пілот (1 000 AppID): технічний огляд доступності полів і швидкості — **CLOSED** | авто-етап (`--stage=collect`) | основний збір |
| G4 | Основний збір (10 000 ігор) і sealed snapshot `snapshot_20261128_a7799fb0` — **CLOSED** | авто-етап (`--stage=collect` / `create_snapshot.R`) | фінальний аналіз на реальних даних |
| G5 | План слайдів (`docs/PRESENTATION_PLAN.md`) із фактичними заголовками-твердженнями погоджено користувачем — **OPEN** | користувач | генерація фінальної презентації (`M7`) |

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

## M7 — Report & Presentation — `IN_PROGRESS` (звіт `PUBLISHED`, презентація чекає `G5`)

- [x] `COMPLETED`: офіційний `reports/Report.html` (`2 451 276` B, SHA-256 `35c324f3cd...`) згенеровано на `snapshot_20261128_a7799fb0`, опубліковано в `outputs/published_research.json` (`20261128T173251Z_0ae4a3`, `PUBLISHED`) і перевірено в браузері (`1280×720`, `1920×1080`).
- [x] `COMPLETED`: підготовлено детальний план 11-слайдової презентації в [`docs/PRESENTATION_PLAN.md`](PRESENTATION_PLAN.md) із реальними цифрами.
- [ ] `BLOCKED` (`G5`): очікує схвалення плану `docs/PRESENTATION_PLAN.md` користувачем перед генерацією `presentation/presentation.qmd` + `presentation/defense_notes.md`.

## M8 — Interactive Dashboard — `COMPLETED`

- [x] `COMPLETED`: `dashboard/app.R` у `Research Mode` (`outputs/published_research.json`, `snapshot_20261128_a7799fb0`, `N = 10 000`, `M3 N = 8 598`) перевірено в безголовому браузері на `1280×720` та `1920×1080` (`0` помилок консолі/мережі, усунено обрізання на 1280px).

## M9 — Final Validation & Delivery — `IN_PROGRESS`

- [x] `COMPLETED`: реальний цикл `--stage=analyze` → `--stage=render`, верифікація `verify_analysis_bundle()`, HTML-перевірка звіту, ноутбуків і Dashboard.
- [ ] `PENDING`: генерація фінальної презентації Reveal.js після схвалення шлюзу `G5`.
