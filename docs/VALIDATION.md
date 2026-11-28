# Валідація

Дата останнього прогону: **2026-11-28** · середовище: **Windows (x86_64-w64-mingw32), R 4.6.1, UTF-8 локаль, Quarto 1.11.9, Jupyter `nbclient` + `IRkernel` (Python 3.14.0)**, пакети зафіксовані в `renv.lock` (`142` пакети, `renv::status()` без розбіжностей + ізольований CRAN-тест встановлення у порожню бібліотеку успішний; Python-залежності у `requirements-notebooks.txt`).

## 0. Що підтверджено, а що ні

| Підтверджено (фактично перевірено) | **Не** підтверджено (очікує завершення основного збору G4) |
|---|---|
| Повний набір тестів `scripts/run_tests.R`: **85 тестів, 437 перевірок, 0 збоїв, 0 пропущено, 0 попереджень** (включно з P0/P1, статистикою, `test-quality-gate.R` та `test-acceptance-matrix.R`) | Основний збір `G4` (`10 000` валідних ігор) і sealed `research` snapshot — **триває у локальному каталозі колектора** |
| Канонічний ізольований E2E-прогін (`scripts/run_e2e_qa.R`, `--test-mode` на 140 mock-іграх): `E2E_QA_REPRO_OK`, блокування `incomplete_technical` у Research Mode, виконання всіх 6 ізольованих копій Notebook (`00..05.ipynb`) у `IRkernel` без мутації канонічних `.ipynb` (`lifecycle_state = NOTEBOOKS_COMPLETED`), ізольований рендеринг `Test_Report.html` | Фінальні емпіричні оцінки H1–H3, фінальна регресія та `reports/Report.html` / `outputs/published_research.json` на реальному 10k snapshot |
| 10k offline synthetic stress test (`STRESS_10K_OK`): `N_base=10000`, `N_paid_reg=7950`, `N_resid=7950`, `analyze+6_notebooks_time=65.44s`, `peak_Vcells_Mb=133.8`, `R6 status: SUCCESS` (NB `theta=0.36` + Cluster by `developer`), збереження всіх діагностичних викидів (`N > 4000`) | Фінальна презентація Reveal.js (`presentation/`) та текст захисту (шлюз G5 після G4) |
| Реальний G1 probe (`outputs/probe/probe_summary.json`): каталог `IStoreService/GetAppList/v1/` (`202 668` застосунків) та безключові `appdetails`, `reviews_service`, `players`, `achievements` (`WORKING`); `reviews_legacy` = `UNAVAILABLE` | |
| Перевірка `--stage=doctor` в ізольованому worktree: `FAIL: 0, WARN: 1` (лише очікувана відсутність `.Renviron` у worktree); замок протоколу `v1.0.1` (`SHA-256: 132b6e9960...`) = `OK` | |
| Візуальна QA-перевірка у браузері (`1280×720` та `1920×1080`) ізольованого Shiny Dashboard, `Test_Report.html` та HTML-прев'ю Notebook (`02_eda.html` з 19 графіками, `04_regression.html`, `05_robustness.html`): `0` помилок консолі/HTTP, коректне 2-рядкове перенесення мітки часу в 4-й KPI-картці, підтверджене очищення Research Mode | |

## 1. Результат прогону `scripts/run_tests.R`

Останній прогін на фінальному коді якості gate: **85 тестів, 437 перевірок, 0 збоїв, 0 пропущено, 0 попереджень** у `10` тестових файлах (`test-acceptance-matrix.R`, `test-api_client.R`, `test-audit-fixes.R`, `test-cleaning.R`, `test-endpoints.R`, `test-probe.R`, `test-quality-gate.R`, `test-snapshot.R`, `test-statistics.R`, `test-storage-sampling.R`).

## 2. Незалежний аудит

Первинний аудит та результати **FINAL PRE-DATA ACCEPTANCE & RESEARCH READINESS** (`feature/pre-data-quality-gate`) задокументовано у [`docs/INDEPENDENT_AUDIT.md`](INDEPENDENT_AUDIT.md).
