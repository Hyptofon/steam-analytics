# STEAM ANALYTICS

**Анатомія успіху відеоігор: дослідження зв'язку ціни та характеристик ігор із їхньою популярністю на платформі Steam**

Фінальний проєкт з дисципліни «Аналіз та візуалізація даних у R». Автор: Войтюк Назарій Васильович, група КН-41. Увесь проєкт реалізовано на R.

> ## Поточний стан (2026-11-28, PRE-DATA QUALITY GATE)
>
> - **Інженерна, статистична й тестова основа готова:** виконано аудит PRE-DATA QUALITY GATE на гілці `feature/pre-data-quality-gate` (`docs/INDEPENDENT_AUDIT.md`), пройдено `81` тест (`391` перевірку, `0` помилок), залежності (`136` пакетів) зафіксовані й перевірені через `renv.lock`.
> - **Протокол і безпека виходу зафіксовані:** `docs/REPLICATION_PROTOCOL.md` (`v1.0.1`) заблоковано за SHA-256 у `config/protocol_lock.json`; результати дослідження публікуються атомарно в `outputs/research/<snapshot_id>/<analysis_run_id>/` з покажчиком `outputs/published_research.json` (тестові запуски ізольовані й не зачіпають бойові виходи).
> - **Канонічні ноутбуки, звіт і дашборд:** `notebooks/00..05.ipynb` переведено на пряме виконання в `IRkernel` через `scripts/execute_notebooks.R` (без Python-генератора та передчасних емпіричних висновків); `reports/report.qmd` і `dashboard/app.R` перевірено на ізольованому тестовому прогоні й у браузері.
> - **Очікує реальний датасет:** основний збір `G4` (`10 000` ігор) триває локально в активному середовищі колектора; фінальний статистичний аналіз, `reports/Report.html` і презентація будуть згенеровані лише після створення й верифікації реального `research` snapshot.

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
tests/testthat/            391 перевірка (mock API, цілісність даних, P0/P1 та Quality Gate, статистика)
notebooks/                 канонічні 00_data_collection .. 05_robustness (.ipynb, IRkernel)
reports/                   науковий Quarto-звіт (report.qmd) і перевірена бібліографія (references.bib)
dashboard/                 Shiny + bslib + Plotly «Market Explorer» (Research Mode + Live Mode)
docs/                      INDEPENDENT_AUDIT, ROADMAP, REQUIREMENTS, LITERATURE_REVIEW,
                           API_FEASIBILITY, RESEARCH_PLAN, REPLICATION_PROTOCOL, DATA_DICTIONARY,
                           DATA_PROVENANCE, DESIGN, RUNBOOK, VALIDATION
outputs/                   probe/ та ізольований research/<snapshot_id>/<run_id>/ + published_research.json
renv.lock                  зафіксовані версії R 4.6.1 і CRAN-пакетів (136 пакетів)
data/, logs/               локально; у Git не потрапляють (.gitignore)
```

## Відтворюваність і Data Availability

- Єдиний `seed = 20261126`, стан RNG користувача не змінюється (`with_local_seed`).
- Сирий шар — append-only JSONL із SHA-256 навантаження та персистентним `http_state.json`; запечатаний snapshot перевіряється `verify_snapshot()`.
- Сирі й оброблені дані Steam (`data/`) не публікуються в Git згідно з Умовами Steam Web API (`docs/DATA_PROVENANCE.md`).
- Обмеження: спостережний дизайн (асоціація ≠ причинність), `total_reviews` ≠ продажі, ціна на момент збору, `Indie` — тег магазину.
