# Валідація

Дата останнього прогону: **2026-11-28** · середовище: **Windows (x86_64-w64-mingw32), R 4.6.1, UTF-8 локаль, Quarto 1.11.9, Jupyter `nbclient` + `IRkernel` (Python 3.14.0)**, пакети зафіксовані в `renv.lock` (`142` пакети, `renv::status(library = .libPaths()[1])` без розбіжностей; обмеження: окрема локальна `renv/library` проєкту порожня, а чистий CRAN-тест у порожню бібліотеку перевіряв 4 базові пакети `digest`, `jsonlite`, `yaml`, `uuid`, а не повне відновлення всіх 142 пакетів із нуля; Python-залежності у `requirements-notebooks.txt`).

## 0. Що підтверджено, а що ні

| Підтверджено (фактично перевірено) | **Не** підтверджено / обмеження |
|---|---|
| Повний набір тестів `scripts/run_tests.R`: **86 тестів, 466 перевірок, 0 збоїв, 0 пропущено, 0 попереджень** у `10` файлах (включно з `B1–B8`, `v1.0.2` H2 матрицею, 2-процесним блокуванням і Windows `tasklist`-фіксом) | Фінальний sealed `research` snapshot і результати на реальній вибірці (`E:\steam-analytics\data\raw\main`, `10 000` ігор) — **виконуються в етапах E–O** |
| Канонічний ізольований E2E (`scripts/run_e2e_qa.R`): `E2E_QA_REPRO_OK`, блокування `incomplete_technical`, виконання всіх 6 Notebook у `IRkernel` (`00..05.ipynb`), рендеринг `Test_Report.html` і запечатування `REPORT_COMPLETED` у bundle без мутації канонічних `.ipynb` | Повне чисте `renv::restore()` усіх 142 залежностей із нуля на окремій чистій машині (перевірено активне `.libPaths()[1]` + вибірковий CRAN-тест 4 пакетів) |
| Ізольований research publication E2E (`STATS -> NOTEBOOKS -> REPORT -> PUBLISHED` + перевірки збою Quarto, збою Notebook, пошкодження таблиць, заборони `--stage=publish` без звіту і незмінності попередньої публікації) | Фінальна презентація Reveal.js (`presentation/`) — чекає погодження плану слайдів (шлюз G5) |
| 10k offline synthetic stress test (`STRESS_10K_OK`): `N_base=10000`, `N_paid_reg=7950`, `N_resid=7950`, `analyze+6_notebooks_time=65.44s`, `peak_Vcells_Mb=133.8`, `R6 status: SUCCESS` (`theta=0.36`) | |
| Перевірка `--stage=doctor` у `E:\steam-analytics`: **`FAIL: 0, WARN: 0`**, замок протоколу **`v1.0.2`** (`SHA-256: c0cb6f3710fe2018a3526cd2316bf8de1cd99c36af55e341d0e30f7d907513d7`) = `OK` | |

## 1. Результат прогону `scripts/run_tests.R`

Останній прогін на фінальному коді перед merge PR #1: **86 тестів, 466 перевірок, 0 збоїв, 0 пропущено, 0 попереджень** у `10` тестових файлах (`test-acceptance-matrix.R`, `test-api_client.R`, `test-audit-fixes.R`, `test-cleaning.R`, `test-endpoints.R`, `test-probe.R`, `test-quality-gate.R`, `test-snapshot.R`, `test-statistics.R`, `test-storage-sampling.R`).

## 2. Незалежний аудит

Первинний аудит та результати **FINAL PRE-DATA ACCEPTANCE & RESEARCH READINESS** (`feature/pre-data-quality-gate`) задокументовано у [`docs/INDEPENDENT_AUDIT.md`](INDEPENDENT_AUDIT.md).
