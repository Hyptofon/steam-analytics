# Валідація

Дата останнього прогону: **2026-11-28** · середовище: **Windows (x86_64-w64-mingw32), R 4.6.1, UTF-8 локаль, Quarto 1.11.9, Jupyter `nbclient` + `IRkernel`**, пакети зафіксовані в `renv.lock` (`136` пакетів, ізольований тест `renv::hydrate()` успішний).

## 0. Що підтверджено, а що ні

| Підтверджено (фактично перевірено) | **Не** підтверджено (очікує завершення основного збору G4) |
|---|---|
| Повний набір тестів `scripts/run_tests.R`: **81 тест, 391 перевірка, 0 помилок, 0 пропущено, 0 попереджень** (включно з P0/P1, статистикою та пакетом `test-quality-gate.R`) | Основний збір `G4` (`10 000` валідних ігор) і sealed `research` snapshot — **триває у локальному каталозі колектора** |
| Ізольований end-to-end прогін (`--test-mode` на 140 mock-іграх): блокування `incomplete_technical` у Research Mode, виконання всіх 6 Notebook (`00..05.ipynb`) у `IRkernel` (включно з деградованим тестом `02_eda.ipynb` при all-NA опційних полях) та ізольований рендеринг `Test_Report.html` | Фінальні емпіричні оцінки H1–H3, фінальна регресія та `reports/Report.html` / `outputs/published_research.json` на реальному 10k snapshot |
| Реальний G1 probe (`outputs/probe/probe_summary.json`): каталог `IStoreService/GetAppList/v1/` (`202 668` застосунків) та безключові `appdetails`, `reviews_service`, `players`, `achievements` (`WORKING`); `reviews_legacy` = `UNAVAILABLE` | Фінальна презентація Reveal.js (`presentation/`) та текст захисту (шлюз G5 після G4) |
| Перевірка `--stage=doctor` в ізольованому worktree: `FAIL: 0, WARN: 1` (лише очікувана відсутність `.Renviron` у worktree); замок протоколу `v1.0.1` (`SHA-256: 132b6e9960...`) = `OK` | |
| Візуальна QA-перевірка у браузері (`1280×720` та `1920×1080`) ізольованого Shiny Dashboard (`http://127.0.0.1:3848`), `Test_Report.html` та HTML-прев'ю Notebook (`http://127.0.0.1:3849`): `0` помилок консолі/мережі, підтверджене очищення Research Mode, коректні графіки та фільтри (залишковий дрібний нюанс: у 4-й KPI-картці Dashboard на вузькому екрані `1280px` мітка часу трохи виходить за правий край) | |

## 1. Результат прогону `scripts/run_tests.R`

| Файл | Перевірок | Збоїв | Пропущено | Попереджень |
|---|---:|---:|---:|---:|
| `test-api_client.R` | 49 | 0 | 0 | 0 |
| `test-audit-fixes.R` | 48 | 0 | 0 | 0 |
| `test-cleaning.R` | 57 | 0 | 0 | 0 |
| `test-endpoints.R` | 66 | 0 | 0 | 0 |
| `test-probe.R` | 30 | 0 | 0 | 0 |
| `test-quality-gate.R` | 55 | 0 | 0 | 0 |
| `test-snapshot.R` | 34 | 0 | 0 | 0 |
| `test-statistics.R` | 23 | 0 | 0 | 0 |
| `test-storage-sampling.R` | 29 | 0 | 0 | 0 |
| **Разом** | **391** | **0** | **0** | **0** |

## 2. Незалежний аудит

Первинний аудит та результати **PRE-DATA QUALITY GATE** (`feature/pre-data-quality-gate`) задокументовано у [`docs/INDEPENDENT_AUDIT.md`](INDEPENDENT_AUDIT.md).
