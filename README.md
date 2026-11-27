# STEAM ANALYTICS

**Анатомія успіху відеоігор: зв'язок ціни та характеристик ігор із їхньою популярністю на Steam**

Фінальний проєкт з дисципліни «Аналіз та візуалізація даних у R». Автор: Войтюк Назарій Ігорович, група КН-41. Усе реалізується в R.

> ## Поточний стан (2026-11-27): конвеєр готовий, даних ще немає
>
> Написано й протестовано **на синтетичних даних** код збору, очищення й snapshot, чернетку плану та протоколу, огляд літератури. **Жодного реального запиту до Steam ще не виконано**, тому в проєкті **немає ні даних, ні статистичних результатів, ні висновків**. Наступний крок залежить від вас: запустити `scripts/probe_api.R` (див. [`docs/RUNBOOK.md`](docs/RUNBOOK.md)). Деталі — у таблиці нижче та в [`docs/ROADMAP.md`](docs/ROADMAP.md).

## Дослідницьке питання

Чи зберігається на самостійно зібраних відкритих даних Steam позитивний зв'язок між ціною гри та загальною кількістю оцінок, який Rizani, Khalid & Iida (2023) знайшли у шести групах (Indie / Non-Indie × single / multi / both), і наскільки він стійкий до врахування віку гри, жанрів та інших характеристик?

- **Стаття для реплікації:** Rizani M. N., Khalid M. N. A., Iida H. (2023). *Application of Meta-Gaming Concept to the Publishing Platform: Analysis of the Steam Games Platform.* Information 14(2), 110. <https://doi.org/10.3390/info14020110>
- **Результат:** Table 4 — кореляція ціни із загальною кількістю оцінок: Indie 0,33 / 0,35 / 0,37; Non-Indie 0,34 / 0,36 / 0,44 (single / multi / both), p < 0,05.
- **Тип:** наближена реплікація з розширенням. Оригінал не публікує дані й код і не визначає ціну, Indie, режими та метод кореляції, тому точне відтворення неможливе.
- **Гіпотези:** H1 (відтворення), H2 (стійкість після контролів), H3 (неоднорідність Indie/Non-Indie, двостороння) — [`docs/RESEARCH_PLAN.md`](docs/RESEARCH_PLAN.md).

## Що зроблено, а що ні

| Частина | Стан |
|---|---|
| Матриця вимог | є, `docs/REQUIREMENTS.md` (`PENDING_ACCEPTANCE`) |
| Огляд літератури (оригінал + 4 роботи з відкритим повним текстом) | є, `docs/LITERATURE_REVIEW.md` |
| Документація API | є, `docs/API_FEASIBILITY.md`; реальні запити — **`NOT_VERIFIED`** |
| Скрипти probe й перевірки середовища | написано; **не запускались проти Steam** |
| Конвеєр збору (клієнт, ledger, відновлення, вибірка, очищення, snapshot) | написано; 263 перевірки на mock-сервері, 0 збоїв (`docs/VALIDATION.md`) |
| План і протокол реплікації | чернетка **v0.1, не заморожена**; v1.0 — після probe |
| Пілот (1 000 ігор), основний збір (≈ 10 000), snapshot | **не виконано** — чекають на вас |
| Notebook 00–05, звіт, презентація, сценарій захисту, дашборд | **не створено** — залежать від даних |
| Запуск на Windows | **не перевірено** |
| Незалежний аудит | **не виконано** |

## Дані

Власний набір, зібраний через офіційні й публічні API Steam: каталог (`IStoreService/GetAppList`), деталі (`store.steampowered.com/api/appdetails`), відгуки (`IUserReviewsService/GetAppReviews`, лише агрегати), поточна кількість гравців (`ISteamUserStats/GetNumberOfCurrentPlayers`). Не Kaggle-таблиця.

- Одиниця спостереження — гра (AppID). Вибірка — префікс детермінованої перестановки каталогу (фіксований seed), ціль ≈ 10 000 валідних ігор. Не топ-продажі, не «репрезентативна для всього Steam».
- Основна змінна — `total_reviews = позитивні + негативні` (усі мови); це **не продажі**.
- Ціна — базова, USD, регіон US; безкоштовна гра = 0, платна без ціни = NA.
- Зберігається лише структурований факт (ціна, жанри, лічильники). Тексти відгуків, ідентифікатори авторів, описи й медіа **не** зберігаються.

### Data Availability
Сирі й оброблені дані (`data/`) **не входять у git**. Умови Steam Web API дозволяють розповсюджувати дані кінцевим користувачам «via your Application»; публічне викладання повного набору **не гарантовано дозволене**. Тому публікуються код, документація й агреговані таблиці, а запечатаний snapshot передається викладачеві окремо (контрольні суми — у `manifest.json`). Даним Steam **не** присвоюється жодна ліцензія. Остаточні правила — `docs/DATA_PROVENANCE.md` (після збору).

## Швидкий старт

Повна інструкція для PowerShell — [`docs/RUNBOOK.md`](docs/RUNBOOK.md). Коротко, з кореня проєкту:

```powershell
Rscript -e "install.packages(c('httr2','jsonlite','yaml','digest','readr','dplyr','tibble','testthat','webfakes','withr'))"
Copy-Item .Renviron.example .Renviron     # вставте свій ключ Steam API, без лапок
Rscript scripts/check_environment.R
Rscript scripts/run_tests.R               # необов'язково
Rscript scripts/probe_api.R               # шлюз G1: ≈ 10–15 хв; надішліть три файли з outputs/probe/
```

**Ключ Steam API ніколи не публікуйте** (чат, коміти, скриншоти, звіти). Він живе лише в локальному `.Renviron`, який ігнорується git.

## Структура репозиторію

```
config/collection.yml      параметри збору (seed, інтервали, фільтри відгуків, вибірка)
R/                         модулі: api_client, steam_*, storage, sampling, collection,
                           cleaning, validation, snapshots, probe, pilot_review, logging, config
scripts/                   check_environment, probe_api, collect_catalog, collect_games,
                           review_pilot, create_snapshot, verify_snapshot, run_tests
tests/testthat/            тести на синтетичному mock-сервері Steam (fixtures/README.md)
docs/                      REQUIREMENTS, ROADMAP, LITERATURE_REVIEW, API_FEASIBILITY,
                           RESEARCH_PLAN, REPLICATION_PROTOCOL, RUNBOOK, VALIDATION
outputs/tables/            таблиці, створені кодом (поки лише огляд літератури)
reports/references.bib     бібліографія перевірених джерел
data/, logs/               локально; у git не потрапляють
```

Заплановано (ще немає): `notebooks/00–05`, `reports/`, `presentation/`, `dashboard/`, `docs/DATA_DICTIONARY.md`, `docs/DATA_PROVENANCE.md`, `docs/DESIGN.md`.

## Відтворюваність

- Один seed у `config/collection.yml`; RNG користувача не змінюється (`with_local_seed`).
- Сирий шар — append-only JSONL із sha256 навантаження; відновлення після будь-якої зупинки; snapshot запечатаний, `scripts/verify_snapshot.R` перевіряє контрольні суми.
- Усі числа в майбутніх звітах мають походити з таблиць, створених кодом, а не з пам'яті.
- Версії пакетів, з якими проходять тести, — у `docs/VALIDATION.md`. **`renv.lock` відсутній**: у середовищі виконавця немає доступу до CRAN. На вашому комп'ютері після встановлення пакетів виконайте `renv::init()` і закомітьте `renv.lock`.
- Мова програмування — лише R; Python, Node.js, бекенд і PostgreSQL не використовуються.

## Обмеження (коротко)

Спостережний дизайн: зв'язок ≠ причинність. Відгуки ≠ продажі. Каталог містить лише ігри, що існують зараз (виживання). Ціна — на момент збору, не на момент релізу. «Indie» — тег магазину, а не розмір студії. Реплікація наближена. Докладніше — `docs/REPLICATION_PROTOCOL.md` §15.

## Ліцензія

Ліцензію програмного коду обирає автор (файл `LICENSE` ще не додано). Вона **не** поширюється на дані Steam.
