# Валідація

Дата останнього прогону: **2026-11-27** · середовище: **Windows (x86_64-w64-mingw32), R 4.6.1, UTF-8 локаль, Quarto 1.11.9**, пакети зафіксовані в `renv.lock`.

## 0. Що підтверджено, а що ні

| Підтверджено (фактично перевірено) | **Не** підтверджено (очікує `STEAM_API_KEY`) |
|---|---|
| Повний набір тестів `scripts/run_tests.R`: **74 тести, 332 перевірки, 0 помилок, 0 попереджень** (включаючи P0-01..P1-09 та математичні тести статистики) | Повний 100-ігровий probe з каталогом (`IStoreService/GetAppList` має статус `SKIPPED_NO_KEY`) |
| Бенчмарк продуктивності на 40 000 JSONL-записів: `ledger_state = 8.30 с`, `ledger_latest = 7.59 с`, разом `15.89 с` | Пілот (1 000) та основний збір (≈ 10 000) реальних даних Steam і фактична швидкість масового збору |
| Реальний probe безключових Steam API (`outputs/probe/probe_summary.json`, 150 запитів): `appdetails` (`WORKING`), `reviews_service` (`WORKING`), `players` (`WORKING`), `achievements` (`WORKING`), `reviews_legacy` (`UNAVAILABLE` — повертає HTML) | Фінальні статистичні результати дослідження та рендеринг `Report.html` / презентації на реальному snapshot |
| Перевірка Windows Launcher (`.\scripts\run.ps1 --stage=doctor`: `FAIL: 0`) | Візуальна перевірка згенерованих слайдів у браузері (після G5) |
| Прогін усіх 6 Jupyter Notebook (`00..05.ipynb`, 114 комірок) через `IRkernel` на ізольованому тимчасовому snapshot: `0` помилок | |
| Запуск Shiny Dashboard (`dashboard/app.R`) у headless-режимі: HTTP `200 OK` | |

## 1. Результат прогону `scripts/run_tests.R`

| Файл | Перевірок | Збоїв | Пропущено | Попереджень |
|---|---:|---:|---:|---:|
| `test-api_client.R` | 49 | 0 | 0 | 0 |
| `test-audit-fixes.R` | 46 | 0 | 0 | 0 |
| `test-cleaning.R` | 55 | 0 | 0 | 0 |
| `test-endpoints.R` | 66 | 0 | 0 | 0 |
| `test-probe.R` | 30 | 0 | 0 | 0 |
| `test-snapshot.R` | 34 | 0 | 0 | 0 |
| `test-statistics.R` | 23 | 0 | 0 | 0 |
| `test-storage-sampling.R` | 29 | 0 | 0 | 0 |
| **Разом** | **332** | **0** | **0** | **0** |

## 2. Незалежний аудит

Первинний незалежний аудит початкової реалізації задокументовано у [`docs/INDEPENDENT_AUDIT.md`](INDEPENDENT_AUDIT.md); усі знайдені критичні проблеми P0–P1 виправлено й покрито регресійними тестами.
