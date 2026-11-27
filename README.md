# STEAM ANALYTICS

**Анатомія успіху відеоігор: дослідження зв'язку ціни та характеристик ігор із їхньою популярністю на платформі Steam**

Фінальний проєкт з дисципліни «Аналіз та візуалізація даних у R». Автор: Войтюк Назарій Васильович, група КН-41. Увесь проєкт реалізовано на R.

> ## Поточний стан (2026-11-27)
>
> - **Аудит і інженерний конвеєр завершено:** виправлено всі виявлені проблеми P0–P1 (`docs/INDEPENDENT_AUDIT.md`), `74` тести (`332` перевірки) пройдено на Windows R 4.6.1, залежності зафіксовані в `renv.lock`.
> - **Реальні безключові API перевірено:** `appdetails`, `IUserReviewsService/GetAppReviews/v1/`, `GetNumberOfCurrentPlayers`, `GetGlobalAchievementPercentagesForApp` працюють (`WORKING`, 0 помилок), а застарілий `/appreviews/` фактично `UNAVAILABLE` (повертає HTML).
> - **Аналітичні та звітні компоненти реалізовано:** статистичні модулі (реплікація, регресія M1–M3/M3F/H3, діагностика, стійкість R1–R10, плацебо), `notebooks/00..05.ipynb` (перевірено на ізольованому тимчасовому snapshot), `reports/report.qmd`, `dashboard/app.R`, `scripts/steam_analytics.R`, `scripts/run.ps1`.
> - **Єдиний блокер до збору реального датасету:** відсутній локальний `STEAM_API_KEY` у `.Renviron` для запиту каталогу `IStoreService/GetAppList/v1/` (`SKIPPED_NO_KEY`). Через це реальний snapshot і фінальні числа дослідження ще не зібрані.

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
config/collection.yml      параметри збору (seed=20261126, інтервали, фільтри, добовий ліміт)
R/                         модулі збору, очищення, snapshot, теми (chart_theme.R) і статистики (analysis_*.R)
scripts/                   єдиний запуск (steam_analytics.R, run.ps1) та окремі CLI-утиліти
tests/testthat/            332 перевірки на mock-сервері, регресійні тести P0/P1 і статистичні тести
notebooks/                 00_data_collection .. 05_robustness (одна комірка — одна задача)
reports/                   науковий Quarto-звіт (report.qmd) і перевірена бібліографія (references.bib)
dashboard/                 Shiny + bslib + Plotly «Market Explorer» (Research Mode + Live Mode)
docs/                      INDEPENDENT_AUDIT, ROADMAP, REQUIREMENTS, LITERATURE_REVIEW,
                           API_FEASIBILITY, RESEARCH_PLAN, REPLICATION_PROTOCOL, DATA_DICTIONARY,
                           DATA_PROVENANCE, DESIGN, RUNBOOK, VALIDATION
outputs/probe/             реальний безключовий probe Steam (150 запитів)
renv.lock                  зафіксовані версії R 4.6.1 і CRAN-пакетів
data/, logs/               локально; у Git не потрапляють (.gitignore)
```

## Відтворюваність і Data Availability

- Єдиний `seed = 20261126`, стан RNG користувача не змінюється (`with_local_seed`).
- Сирий шар — append-only JSONL із SHA-256 навантаження та персистентним `http_state.json`; запечатаний snapshot перевіряється `verify_snapshot()`.
- Сирі й оброблені дані Steam (`data/`) не публікуються в Git згідно з Умовами Steam Web API (`docs/DATA_PROVENANCE.md`).
- Обмеження: спостережний дизайн (асоціація ≠ причинність), `total_reviews` ≠ продажі, ціна на момент збору, `Indie` — тег магазину.
