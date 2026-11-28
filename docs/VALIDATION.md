# Валідація

Дата останнього прогону: **2026-11-28** · середовище: **Windows (x86_64-w64-mingw32), R 4.6.1, UTF-8 локаль, Quarto 1.11.9, Jupyter `nbclient` + `IRkernel` (Python 3.14.0)**, пакети зафіксовані в `renv.lock` (`142` пакети, `renv::status(library = .libPaths()[1])` без розбіжностей; обмеження: окрема локальна `renv/library` проєкту порожня, а чистий CRAN-тест у порожню бібліотеку перевіряв 4 базові пакети `digest`, `jsonlite`, `yaml`, `uuid`, а не повне відновлення всіх 142 пакетів із нуля; Python-залежності у `requirements-notebooks.txt`).

## 0. Що підтверджено, а що ні

| Підтверджено (фактично перевірено) | **Не** підтверджено / обмеження |
|---|---|
| Запечатаний реальний snapshot `snapshot_20261128_a7799fb0` (`complete`, `14 429` рядків префікса, `10 000 / 10 000` у базі аналізу, `9 999 / 10 000` з онлайном; `recheck_collection.R` = `0` помилок, `4` попередження; `verify_snapshot.R` = `TRUE`, SHA-256 `manifest.json` `aad1080bd191f31cb8b89db57007df89e0512747b9e73c8a88d2db9108b664fb`) | Повне чисте `renv::restore()` усіх 142 залежностей із нуля на окремій чистій машині (перевірено активне `.libPaths()[1]` + вибірковий CRAN-тест 4 пакетів) |
| Опублікований реальний дослідницький пакет `20261128T175918Z_31d74f` (`lifecycle_state = PUBLISHED`, `verify_analysis_bundle(..., expected_mode="research", require_notebooks=TRUE, require_report=TRUE, verify_snapshot_chain=TRUE)` = `TRUE`; `reports/Report.html`: `2 552 113` B, SHA-256 `7326e8658882...`) | Остаточне прийняття фінального PR `feat/final-scientific-review-presentation` незалежним рев'ювером на GitHub |
| Фінальна презентація Reveal.js (`presentation/presentation.qmd` → `presentation/presentation.html`: `4 453 250` B, SHA-256 `2cadedddc12d...`, `22` слайди = `12` основних + `10` backup, `12` блоків `<aside class="notes">`, `0` зовнішніх HTTP-посилань), сценарій `presentation/defense_notes.md` (`1 263` слів тексту доповіді / `1 404` токенів із заголовками), `presentation/defense_qa.md` (30 питань, 14 термінів) та реєстр `outputs/metadata/presentation_sources.csv` (`50` записів) | Перевірка `R10` (альтернативні фільтри відгуків) має статус `NOT_APPLICABLE` (окремі фільтри не збиралися за умовою §11 протоколу `v1.0.2`) |
| Браузерне візуальне й функціональне QA (`1280×720` та `1920×1080`): `presentation/presentation.html` (усі 22 слайди й усі 8 ggplot PNG без обрізання країв та накладень), Shiny Dashboard (`Research Mode` на `20261128T175918Z_31d74f`), `reports/Report.html` (`7/7` рисунків, таблиці `tbl-f2p-breakdown`, `tbl-posthoc-spec`, `tbl-cooks`) та 6 HTML-переглядів виконаних ноутбуків (`00–05`) | Перевірка зовнішніх API у тестовому наборі ізольована моками; реальний збір підтверджено безпосередньо на `data/raw/main` (`10 000` ігор) |
| Незалежний числовий перерахунок напряму з `games.csv` (`scripts/verify_empirical_results.R` → `outputs/metadata/independent_verification.csv`): **`167 / 167 PASS`**, `0 FAIL`, `max_num_diff = 2.2204e-16` (включно з `7 600` кластерами `M3`: `7 590` іменованих розробників + `10` `NA_APP_*`) | |
| Повний набір автотестів `scripts/run_tests.R` (`86` тестів, `466` перевірок, `0` помилок, `0` попереджень) та `--stage=doctor` (`FAIL: 0, WARN: 0`, протокол `v1.0.2` SHA-256 `c0cb6f3710fe2018a3526cd2316bf8de1cd99c36af55e341d0e30f7d907513d7` = `OK`) | |
| Канонічний ізольований E2E (`scripts/run_e2e_qa.R`: `E2E_QA_REPRO_OK`), ізольований research publication failure E2E (`ISOLATED_RESEARCH_PUB_AND_FAILURE_OK`) та 10k offline synthetic stress test (`STRESS_10K_OK`) | |

## 1. Фінальний дослідницький прогін і автотести

- **Опублікований запуск (`outputs/published_research.json`):** `snapshot_20261128_a7799fb0` → `20261128T175918Z_31d74f` (коміт `2725aef3be1b87ab56891b322dbb026065040d8d`, `lifecycle_state = PUBLISHED`).
- **Перевірка відтворюваності статистичних таблиць:** побайтова перевірка всіх 9 первинних CSV (`replication_table4.csv`, `regression_models.csv`, `robustness_checks.csv`, `heterogeneity_h3.csv`, `hypotheses_verdicts.csv`, `placebo_permutations.csv`, `price_contrasts.csv`, `diagnostics_summary.csv`, `diagnostics_gvif.csv`) між `20261128T173251Z_0ae4a3` та `20261128T175918Z_31d74f` підтвердила `100%` ідентичність первинних результатів; додаткова post-hoc діагностика винесена в окремі `posthoc_*.csv`.
- **Набір тестів `scripts/run_tests.R`:** перевірено (**86 тестів, 466 перевірок, 0 збоїв, 0 пропущено, 0 попереджень** у 10 тестових файлах).

## 2. Незалежний аудит

Первинний аудит та результати **FINAL PRE-DATA ACCEPTANCE & RESEARCH READINESS** (`feature/pre-data-quality-gate`) задокументовано у [`docs/INDEPENDENT_AUDIT.md`](INDEPENDENT_AUDIT.md).
