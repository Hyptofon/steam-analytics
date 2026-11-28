# Валідація

Дата останнього прогону: **2026-11-28** · середовище: **Windows (x86_64-w64-mingw32), R 4.6.1, UTF-8 локаль, Quarto 1.11.9, Jupyter `nbclient` + `IRkernel` (Python 3.14.0)**, пакети зафіксовані в `renv.lock` (`142` пакети, `renv::status(library = .libPaths()[1])` без розбіжностей; обмеження: окрема локальна `renv/library` проєкту порожня, а чистий CRAN-тест у порожню бібліотеку перевіряв 4 базові пакети `digest`, `jsonlite`, `yaml`, `uuid`, а не повне відновлення всіх 142 пакетів із нуля; Python-залежності у `requirements-notebooks.txt`).

## 0. Що підтверджено, а що ні

| Підтверджено (фактично перевірено) | **Не** підтверджено / обмеження |
|---|---|
| Запечатаний реальний snapshot `snapshot_20261128_a7799fb0` (`complete`, `14 429` рядків префікса, `10 000 / 10 000` у базі аналізу, `9 999 / 10 000` з онлайном; `recheck_collection.R` = `0` помилок, `4` попередження; `verify_snapshot.R` = `TRUE`, SHA-256 `manifest.json` `aad1080bd191f31cb8b89db57007df89e0512747b9e73c8a88d2db9108b664fb`) | Повне чисте `renv::restore()` усіх 142 залежностей із нуля на окремій чистій машині (перевірено активне `.libPaths()[1]` + вибірковий CRAN-тест 4 пакетів) |
| Опублікований реальний дослідницький пакет `20261128T173251Z_0ae4a3` (`lifecycle_state = PUBLISHED`, `verify_analysis_bundle(..., expected_mode="research", require_notebooks=TRUE, require_report=TRUE, verify_snapshot_chain=TRUE)` = `TRUE`; `reports/Report.html`: `2 451 276` B, SHA-256 `35c324f3cdfc74df902a92cb7ac82b77cd968d5eebba7a6ca4ae3c07e1350219`) | Фінальна презентація Reveal.js (`presentation/presentation.qmd`) — **чекає схвалення плану `docs/PRESENTATION_PLAN.md` (шлюз G5)** |
| Браузерне візуальне й функціональне QA (`1280×720` та `1920×1080`): Shiny Dashboard у `Research Mode` (вкладки Overview, Market, Popularity, Game Explorer, Research; інтерактивні фільтри і скидання; відсутність обрізання міток/таблиць при `1280px`), `reports/Report.html` (HTTP 200, 0 MathJax/console/HTTP помилок, 5 графіків, 15 таблиць) та 6 HTML-переглядів виконаних ноутбуків (`00–05`) | Перевірка `R10` (альтернативні фільтри відгуків) має статус `NOT_APPLICABLE` (окремі фільтри не збиралися за умовою §11 протоколу `v1.0.2`) |
| Повний набір автотестів `scripts/run_tests.R` та перевірка середовища `--stage=doctor` (`FAIL: 0, WARN: 0`, протокол `v1.0.2` SHA-256 `c0cb6f3710fe2018a3526cd2316bf8de1cd99c36af55e341d0e30f7d907513d7` = `OK`) | Перевірка зовнішніх API у тестовому наборі ізольована моками; реальний збір підтверджено безпосередньо на `data/raw/main` (`10 000` ігор) |
| Канонічний ізольований E2E (`scripts/run_e2e_qa.R`: `E2E_QA_REPRO_OK`), ізольований research publication failure E2E (`ISOLATED_RESEARCH_PUB_AND_FAILURE_OK`) та 10k offline synthetic stress test (`STRESS_10K_OK`) | |

## 1. Фінальний дослідницький прогін і автотести

- **Опублікований запуск (`outputs/published_research.json`):** `snapshot_20261128_a7799fb0` → `20261128T173251Z_0ae4a3` (коміт `5f8a03e9d968e4f5395244590277701314ce5e86`, `lifecycle_state = PUBLISHED`).
- **Перевірка відтворюваності статистичних таблиць:** порівняння всіх ключових CSV (`replication_table4.csv`, `regression_models.csv`, `robustness_checks.csv`, `heterogeneity_h3.csv`, `hypotheses_verdicts.csv`, `placebo_permutations.csv`, `price_contrasts.csv`, `diagnostics_summary.csv`) між першим запуском `20261128T171134Z_0b03a7` та фіналізованим запуском підтвердило бітову ідентичність оцінок (`seed = 20261126` / `20261127`).
- **Набір тестів `scripts/run_tests.R`:** перевірено після фінальних змін коду (**86 тестів, 466 перевірок, 0 збоїв, 0 пропущено, 0 попереджень** у 10 тестових файлах).

## 2. Незалежний аудит

Первинний аудит та результати **FINAL PRE-DATA ACCEPTANCE & RESEARCH READINESS** (`feature/pre-data-quality-gate`) задокументовано у [`docs/INDEPENDENT_AUDIT.md`](INDEPENDENT_AUDIT.md).
