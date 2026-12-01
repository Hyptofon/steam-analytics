# Результати валідації (VALIDATION)

## Цільова фіналізація 1 грудня 2026 року

- Підтверджено незмінність 51 захищеного файла, включно зі snapshot, замком протоколу, покажчиком і файлами запечатаного запуску. Додатково Windows-launcher без Rscript у PATH перевірив усі десять записів маніфесту snapshot.
- `00`, `01`, `02`, `05` виконано проти запечатаних входів. Локальні виміри становили приблизно 7, 9, 22 та 5 секунд відповідно. `03` і `04` отримали лише оновлення Markdown зі збереженням виходів. На час впливають середовище та кеші.
- Незалежно звірено 103 записи provenance презентації та ключові змінені числа. У Chrome без мережі окремий `Report.html` показав 68 із 68 математичних фрагментів. Цільово перевірено змінені слайди на 1280×720, перемикач S07, автоматичну анімацію та перехід у резерв і назад.
- Підтверджено доступне ім’я глобального пошуку в Shiny та `9 981` із `10 000` ігор за початкових фільтрів. Вузьке переповнення Dashboard з попереднього аудиту лишається другорядним обмеженням.
- Повторний збір, повне повторне оцінювання моделей, 256 статистичних перевірок, повний test suite, чистий `renv::restore()` і новий live E2E Dashboard мають статус `NOT_RUN` в цьому циклі.

## Історія валідації 29 листопада 2026 року

Дата останнього прогону: **2026-11-29** · середовище: **Windows (x86_64-w64-mingw32), R 4.6.1, UTF-8 локаль, Quarto 1.11.9, Jupyter `nbclient` + `IRkernel` (Python 3.14.0)**, пакети зафіксовані в `renv.lock` (`142` пакети; для чистої машини потрібен ручний запуск `renv::restore()`, оскільки `.Rprofile` автоактивації відсутній; на порожній машині окремо не виконувалось — див. обмеження праворуч; Python-залежності у `requirements-notebooks.txt`).

## 1. Поточний статус перевірок

| Перевірено й підтверджено | Не пройдено або не перевірялось повністю (чесна фіксація меж) |
|---|---|
| Зібраний дослідницький snapshot `snapshot_20261128_a7799fb0` (`14 429` рядків префіксу `sample_order.csv`, `10 000` валідних випущених ігор у базі, `9 999` ок онлайн, `seed = 20261126`, `verify_snapshot.R` = `0` помилок) | Остаточне прийняття фінального PR (`feat/final-academic-release` → `main`) Owner та незалежним рев'ювером на GitHub (`PENDING_ACCEPTANCE`) |
| Опублікований реальний дослідницький пакет `20261128T195336Z_d3a272` (`lifecycle_state = PUBLISHED`, незмінний запечатаний артефакт; `verify_analysis_bundle(..., expected_mode="research", require_notebooks=TRUE, require_report=TRUE, verify_snapshot_chain=TRUE, require_posthoc=TRUE)` = `TRUE`; `M3F N = 9 953`) | Перевірка `R10` (альтернативні фільтри відгуків) має статус `NOT_APPLICABLE` (окремі фільтри не збиралися за умовою §11 протоколу `v1.0.2`) |
| Незалежний аудит-скрипт [`scripts/verify_empirical_results.R`](../scripts/verify_empirical_results.R): **`256/256 PASS` (`238` числових `max_num_diff = 2.2204e-16`, `FAIL=0`)**, включно з повною переоцінкою всіх `10` обов'язкових перевірок `H2`, матрицями рішень `H1–H3`, запечатаними `posthoc_*.csv` (`5/5 PASS`) | **Браузерний візуальний огляд перебудованої фінальної 14+8 презентації та оновленого `Report.html`:** позначено як **`DEFERRED_TO_OWNER`** (попередній браузерний прогін на `1280×720`–`2560×1440` виконувався до рефакторингу 14+8 + R Plotly) |
| Фінальна презентація Reveal.js (`presentation/presentation.qmd` → `presentation/presentation.html`: `14` основних + `8` резервних слайдів, `R Plotly` + локальний MathJax, без `.fragment` затримок, `0` зовнішніх URL), `presentation/defense_notes.md`, `presentation/defense_qa.md` (30 питань), 12-колонковий реєстр `outputs/metadata/presentation_sources.csv` та `outputs/metadata/delivery_manifest.json` | Розвідувальні тести нелінійності (`ns(P, df=3)` і `RESET` у `posthoc_spec_tests.csv`) мають post-hoc статус і не змінюють заздалегідь заморожений первинний план `M1–M3` |
| Read-only виконання `6/6` оновлених ноутбуків (`notebooks/00..05*.ipynb` → `outputs/delivery/executed_notebooks/` через `--read-only-bundle` поверх `snapshot_20261128_a7799fb0` та `20261128T195336Z_d3a272`, 0 помилок) і цільовий тестовий набір [`tests/testthat/test-v2-audit-and-presentation.R`](../tests/testthat/test-v2-audit-and-presentation.R) (**`55/55 PASS`**, включно з повною звіркою provenance `FIX-01`, read-only захистом `FIX-02`, чистим `source_commit` `FIX-03` і контрактом `FIX-04`); базовий набір `scripts/run_tests.R` на `main` після PR #3/#4 мав `91` тест (`496` перевірок) | Пряма `renv::restore()` на чистій машині без попередньо встановленої системної бібліотеки R `4.6.1` не виконувалась (`NOT_RUN`); живий E2E Shiny/Steam API на новій гілці не запускався (`Dashboard V2` перевірено статично як заморожений) |

## 2. Пов'язані артефакти фінальної доставки

- Повний паспорт контрольних сум доставки (`Report.html`, `presentation.html`, `defense_notes.md`, `presentation_sources.csv`, `delivery_manifest.json`) і незмінних запечатаних дослідницьких файлів див. у [`outputs/metadata/delivery_manifest.json`](../outputs/metadata/delivery_manifest.json).
