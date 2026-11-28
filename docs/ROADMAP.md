# Roadmap

Статуси: `PENDING` · `IN_PROGRESS` · `BLOCKED` · `PENDING_ACCEPTANCE` · `COMPLETED`.
Оновлено: **2026-11-28** (після фінального pre-data acceptance етапу на гілці `feature/pre-data-quality-gate`, PR #1; активний збір даних `G4` триває в `E:\steam-analytics`).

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

## M2 — Data Pipeline — `PENDING_ACCEPTANCE` (код, блокування, тести й E2E `VERIFIED`; чекає на acceptance review PR #1 та фініш активного колектора)

- [x] `IMPLEMENTED` + `VERIFIED`: усунено всі підтверджені дефекти P0/P1 початкового аудиту, Quality Gate і Final Pre-Data Acceptance (`docs/INDEPENDENT_AUDIT.md`): OS-атомарний `acquire_dir_lock()`, спільний rolling 24h `http_budget_shared.json`, pre-request резервування бюджету, опційний `players`, чесна перевірка legacy-записів (`11c261b`), повний ланцюг `validate_snapshot_provenance()` + `verify_analysis_bundle()`, розділення `candidate` / `published` / `test`.
- [x] `VERIFIED`: відтворюваність середовища (`renv.lock` на `142` пакети, `renv::status()` без розбіжностей, ізольоване CRAN-встановлення, `requirements-notebooks.txt`, `scripts/run_e2e_qa.R`).
- [x] `VERIFIED`: `85` тестів (`437` перевірок, `0` помилок, `0` попереджень), включно з 2-процесним міжпроцесним блокуванням і 10k offline stress-тестом.
- [ ] `PENDING_ACCEPTANCE`: незалежний acceptance review PR #1 та злиття у `main` після безпечного завершення поточного колектора.

## M3 — Research Protocol & Dataset — `IN_PROGRESS`

- [x] `COMPLETED` (`G2`): протокол `v1.0` / `v1.0.1` (`docs/REPLICATION_PROTOCOL.md`) зафіксовано SHA-256 замком `config/protocol_lock.json` до збору основної вибірки.
- [ ] `PENDING_OWNER`: методологічне погодження єдиної таблиці H2 та різниці `v1.0` vs `v1.0.1` (`docs/PROPOSED_PROTOCOL_V1_0_2_DIFF.md`).
- [x] `COMPLETED` (`G3`): пілот (1 000 AppID); `scripts/recheck_collection.R` готовий для суворого read-only приймання після зупинки колектора.
- [ ] `IN_PROGRESS` (`G4`): основний збір (`10 000` валідних ігор у базі аналізу; триває на реальному колекторі, ~9 661 / 10 000 на момент read-only огляду) та створення запечатаного `research` snapshot.

## M4 — Exploratory Data Analysis — `IN_PROGRESS` (`VERIFIED` у test/stress режимі, чекає `G4`)

- [x] `IMPLEMENTED` + `VERIFIED`: дизайн-система (`docs/DESIGN.md`, `R/chart_theme.R`, `R/notebook_helpers.R`), канонічні `00_data_collection.ipynb`, `01_data_quality.ipynb`, `02_eda.ipynb` (19 графіків EDA з блоками H1–H5, перевірено в `IRkernel` на E2E, деградованих all-NA полях і 10k stress-тесті).
- [ ] `PENDING`: фінальне виконання на реальному Steam snapshot (`G4`).

## M5 — Replication & Regression — `IN_PROGRESS` (`VERIFIED` у test/stress режимі, чекає `G4`)

- [x] `IMPLEMENTED` + `VERIFIED`: `R/analysis_replication.R`, спільні формули `R/analysis_regression.R`, модульний `03_replication.ipynb` та `04_regression.ipynb` (повний набір Q-Q та Cook's D без підвибірки > 4 000), перевірено на 10k stress-тесті й E2E.
- [ ] `PENDING`: фінальні оцінки на реальному Steam snapshot (`G4`).

## M6 — Robustness & Scientific Conclusions — `IN_PROGRESS` (`VERIFIED` у test/stress режимі, чекає `G4` і рішення по H2)

- [x] `IMPLEMENTED` + `VERIFIED`: `R/analysis_robustness.R` (`H2_MANDATORY_SPECS`, `evaluate_h2_decision()`, парні підмножини, строгий `fit_nb_robustness()`, плацебо-симуляція), модульний `05_robustness.ipynb` (перевірено на 10k stress-тесті й E2E).
- [ ] `PENDING`: фінальні таблиці та вердикти на реальному Steam snapshot (`G4`).

## M7 — Report & Presentation — `IN_PROGRESS` (шаблон і test-mode `VERIFIED`, чекає `G4` та `G5`)

- [x] `IMPLEMENTED` + `VERIFIED`: `reports/report.qmd` із 17 розділами (`published` / `candidate` / `test`), ізольований `--stage=render --test-mode` (`Test_Report.html`) перевірений у браузері (`1280×720`, `1920×1080`).
- [ ] `PENDING`: генерація офіційного `reports/Report.html` на реальному `G4` snapshot та promotion у `published_research.json`.
- [ ] `BLOCKED` (`G5`): план слайдів презентації з реальними числами на погодження → `presentation/presentation.qmd` + `presentation/defense_notes.md`.

## M8 — Interactive Dashboard — `IN_PROGRESS` (`VERIFIED` у браузері в Test Mode, чекає `G4`)

- [x] `IMPLEMENTED` + `VERIFIED`: `dashboard/app.R` (`Research Mode` жорстко читає лише `outputs/published_research.json`; виправлено KPI-обгортання, flexbox висоту, округлення DataTable), візуально перевірено в браузері (`1280×720`, `1920×1080`, 0 помилок консолі/мережі).
- [ ] `PENDING`: фінальна перевірка `Research Mode` на реальному опублікованому дослідженні `G4`.

## M9 — Final Validation & Delivery — `PENDING`

Прогін `--stage=analyze` → `--stage=render` на реальному snapshot, перевірка HTML/слайдів у браузері (1280×720, 1920×1080), підсумкове закриття матриці.
