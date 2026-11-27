# Roadmap

Статуси: `PENDING` · `IN_PROGRESS` · `BLOCKED` · `PENDING_ACCEPTANCE` · `COMPLETED`.
`COMPLETED` не ставиться, доки не пройдено обов'язкові перевірки. Станом на **2026-11-25** жоден етап не має статусу `COMPLETED`.

## Шлюзи (точки, де потрібна дія користувача або погодження)

| Шлюз | Умова | Хто | Блокує |
|---|---|---|---|
| G1 | Запуск `scripts/probe_api.R` на ПК користувача з власним `STEAM_API_KEY`; передача `outputs/probe/probe_summary.json`, `probe_fields.csv`, `probe_structure.json` (секретів не містять) | користувач | M1, заморозка протоколу, збір |
| G2 | Заморозка `docs/REPLICATION_PROTOCOL.md` v1.0 датованим git-комітом **до** перегляду статистичних результатів основного snapshot | виконавець (після G1) | M4 і далі |
| G3 | Пілот (1 000 AppID): технічний огляд доступності полів і швидкості. **Ціна–популярність на пілоті не оцінюється** | користувач запускає, виконавець оглядає | основний збір |
| G4 | Основний збір (≈10 000 валідних ігор) і `create_snapshot.R` → sealed snapshot | користувач | M4 і далі |
| G5 | План слайдів із заголовками-твердженнями погоджено користувачем | користувач | збирання презентації (M7) |

## M0 — Requirements & Research Foundation — `PENDING_ACCEPTANCE`

- [x] Методичку й промпт прочитано повністю.
- [x] Матрицю вимог сформовано (`docs/REQUIREMENTS.md`).
- [x] Оригінальну статтю відкрито й розібрано (`docs/LITERATURE_REVIEW.md` §2). Таблиця 4 підтверджена; визначення ціни, Indie, режимів і методу кореляції в статті **відсутні**.
- [x] Дослідницьке питання сформульовано (`docs/RESEARCH_PLAN.md` §1).
- [x] Огляд літератури розпочато: оригінал + 4 роботи з відкритим повним текстом.
- [x] План підготовлено (цей файл).
- [ ] Очікує прийняття користувачем (склад літератури, трактування H3).

## M1 — API Feasibility — `IN_PROGRESS` (реальний запит: `BLOCKED`)

- [x] Документацію endpoints прочитано (`docs/API_FEASIBILITY.md`): GetAppList, GetAppReviews, GetNumberOfCurrentPlayers, GetGlobalAchievementPercentagesForApp, умови використання.
- [x] Скрипти `check_environment.R`, `probe_api.R` написано.
- [ ] **Реальні запити не виконано:** пісочниця виконавця не має доступу до Steam (проксі, HTTP 403 на CONNECT). Чекаємо G1.
- [ ] Статуси WORKING / LIMITED / UNAVAILABLE для кожного endpoint — після G1.

## M2 — Data Pipeline — `IN_PROGRESS`

- [x] HTTP-клієнт: ліміт частоти, бюджет, retry + exponential backoff, `Retry-After`, 429/403/404/5xx, circuit breaker, безпечні логи.
- [x] Каталог, вибірка (перестановка з seed), деталі, відгуки, онлайн, ledger, відновлення, snapshots, очищення, валідація.
- [x] Тести `testthat` на mock-фікстурах (результат прогону — у `docs/VALIDATION.md`).
- [ ] Пілотний збір — `BLOCKED` (G1, G3).
- [ ] Збір варіантів фільтрів відгуків для умовної перевірки R10 — **не реалізовано** (потрібен окремий скрипт; протокол допускає «не виконано»).
- [ ] `renv.lock` — **немає** (CRAN недоступний у середовищі виконавця); `renv::init()` — на комп'ютері користувача.

## M3 — Research Protocol & Dataset — `IN_PROGRESS`

- [x] Чернетка протоколу v0.1 і плану (`RESEARCH_PLAN.md`, `REPLICATION_PROTOCOL.md`) — написано **до будь-яких даних**.
- [ ] Заморозка v1.0 після G1 (G2); відкриті питання — `REPLICATION_PROTOCOL.md` §13.
- [ ] Основний збір і sealed snapshot (G4).
- [ ] `DATA_DICTIONARY.md`, `DATA_PROVENANCE.md`, перевірка якості.

## M4 — Exploratory Data Analysis — `PENDING`

Notebook 00–02, EDA блоки A–G, `chart_theme.R`, `docs/DESIGN.md`.

## M5 — Replication & Regression — `PENDING`

Notebook 03–04: шість груп із таблиці 4, M1–M3, діагностика.

## M6 — Robustness & Scientific Conclusions — `PENDING`

Notebook 05: перевірки стійкості, плацебо, неоднорідність, вердикти, обмеження.

## M7 — Report & Presentation — `PENDING`

Звіт → **план слайдів (G5)** → презентація → сценарій захисту → `presentation_sources.csv` → синхронізація.

## M8 — Interactive Dashboard — `PENDING`

Починається лише після M6.

## M9 — Final Validation & Delivery — `PENDING`

Прогін усіх Notebook з чистого середовища, відтворюваність, перевірка HTML у браузері, незалежний аудит або пакет для нього, закриття матриці, чистий репозиторій.
