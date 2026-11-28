# STEAM ANALYTICS

**Анатомія успіху відеоігор: дослідження зв'язку ціни та характеристик ігор із їхньою популярністю на платформі Steam**

Фінальний проєкт з дисципліни «Аналіз та візуалізація даних у R». Автор: Войтюк Назарій Васильович, група КН-41. Увесь проєкт реалізовано на R.

> ## Поточний стан (2026-11-28, FINAL PRE-DATA ACCEPTANCE)
>
> - **Інженерна, статистична й тестова основа підготовлена до приймання (PR #1):** виконано аудит Quality Gate і Final Pre-Data Acceptance на гілці `feature/pre-data-quality-gate` (`docs/INDEPENDENT_AUDIT.md`), пройдено `85` тестів (`437` перевірок, `0` помилок), `renv.lock` (`142` пакети, `renv::status()` без розбіжностей) та `requirements-notebooks.txt` зафіксовані.
> - **Повний ланцюг походження та lifecycle:** `docs/REPLICATION_PROTOCOL.md` (`v1.0.1`) перевіряється через `config/protocol_lock.json` на всіх етапах (`validate_snapshot_provenance()`, `verify_analysis_bundle()`). Публікація в `outputs/published_research.json` відбувається лише після завершених статистики й Notebook (`STATS_COMPLETED -> NOTEBOOKS_COMPLETED -> REPORT_COMPLETED -> PUBLISHED`). Пропозиція узгодження критерію H2 винесена в `docs/PROPOSED_PROTOCOL_V1_0_2_DIFF.md` (`PENDING_OWNER`).
> - **Канонічні ноутбуки, E2E, stress test і QA:** `notebooks/00..05.ipynb` виконуються на копіях у `IRkernel` без модифікації вихідних файлів (`02_eda` розширено до 19 графіків із H1–H5; `04_regression` використовує повний Q-Q та Cook's D без підвибірки). Пройдено `scripts/run_e2e_qa.R`, 10k offline stress-тест (`65.44 с`, `N_base = 10 000`) та браузерний QA (`1280×720`, `1920×1080`).
> - **Очікує реальний датасет і acceptance:** основний збір `G4` (`10 000` ігор) триває локально в активному середовищі колектора (`E:\steam-analytics`); фінальний аналіз, `reports/Report.html` і презентація будуть виконані лише після acceptance review PR #1 та створення реального `research` snapshot.

## Дослідницьке питання

Чи зберігається на самостійно зібраних відкритих даних Steam позитивний зв'язок між ціною гри та загальною кількістю оцінок, який **Rizani, Khalid & Iida (2023)** знайшли у **Table 4** у шести групах (`Indie / Non-Indie × single / multi / both`), і наскільки він стійкий до врахування віку гри, жанрів та інших характеристик?

- **Стаття для реплікації:** Rizani M. N., Khalid M. N. A., Iida H. (2023). *Application of Meta-Gaming Concept to the Publishing Platform: Analysis of the Steam Games Platform.* Information 14(2), 110. <https://doi.org/10.3390/info14020110>
- **Результат Table 4:** Indie `0.33 / 0.35 / 0.37`; Non-Indie `0.34 / 0.36 / 0.44` (`single / multi / both`, $p < 0.05$).
- **Тип:** наближена реплікація з розширенням (оригінал не публікує дані, код та точні визначення).

## Швидкий старт (Windows PowerShell)

```powershell
Copy-Item .Renviron.example .Renviron   # вставте ваш 32-символьний STEAM_API_KEY без лапок
.\scripts\run.ps1 --stage=doctor
.\scripts\run.ps1 --stage=probe
.\scripts\run.ps1 --stage=collect
.\scripts\run.ps1 --stage=analyze
.\scripts\run.ps1 --stage=render
.\scripts\run.ps1 --stage=dashboard
```

Докладна інструкція — [`docs/RUNBOOK.md`](docs/RUNBOOK.md).

## Структура репозиторію

```text
config/                   collection.yml (параметри збору, seed=20261126) та protocol_lock.json (SHA-256 протоколу)
R/                         модулі збору, очищення, snapshot, research_context, теми (chart_theme.R) і статистики (analysis_*.R)
scripts/                   єдиний CLI (steam_analytics.R, run.ps1), execute_notebooks.R, recheck_collection.R, run_tests.R
tests/testthat/            437 перевірок (mock API, provenance, 2-процесний lock, legacy, H2 matrix, >4000 diagnostics)
notebooks/                 канонічні 00_data_collection .. 05_robustness (.ipynb, IRkernel)
reports/                   науковий Quarto-звіт (report.qmd) і перевірена бібліографія (references.bib)
dashboard/                 Shiny + bslib + Plotly «Market Explorer» (Research Mode читає лише published_research.json)
docs/                      INDEPENDENT_AUDIT, ROADMAP, PROPOSED_PROTOCOL_V1_0_2_DIFF, REQUIREMENTS, LITERATURE_REVIEW,
                           API_FEASIBILITY, RESEARCH_PLAN, REPLICATION_PROTOCOL, DATA_DICTIONARY,
                           DATA_PROVENANCE, DESIGN, RUNBOOK, VALIDATION
outputs/                   probe/ та ізольований research/<snapshot_id>/<run_id>/ + published_research.json
renv.lock                  зафіксовані версії R 4.6.1 і CRAN-пакетів (142 пакети)
requirements-notebooks.txt фіксовані версії Python-раннера Jupyter (nbformat, nbclient, jupyter_client)
data/, logs/               локально; у Git не потрапляють (.gitignore)
```

## Відтворюваність і Data Availability

- Єдиний `seed = 20261126`, стан RNG користувача не змінюється (`with_local_seed`).
- Сирий шар — append-only JSONL із SHA-256 навантаження та персистентним `http_state.json`; запечатаний snapshot перевіряється `verify_snapshot()`.
- Сирі й оброблені дані Steam (`data/`) не публікуються в Git згідно з Умовами Steam Web API (`docs/DATA_PROVENANCE.md`).
- Обмеження: спостережний дизайн (асоціація ≠ причинність), `total_reviews` ≠ продажі, ціна на момент збору, `Indie` — тег магазину.
