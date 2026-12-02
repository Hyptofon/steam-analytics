# Матриця відповідності вимогам

Проєкт: **STEAM ANALYTICS** — «Анатомія успіху відеоігор: зв'язок ціни та характеристик ігор із їхньою популярністю на Steam».
Автор: Войтюк Назарій Васильович, група АтаВДвR-11. Дисципліна: «Аналіз та візуалізація даних у R».

Джерела вимог (прочитано повністю, 2026-11-25):

1. Промпт «STEAM ANALYTICS — FINAL RESEARCH PROJECT» (45 розділів, 2759 рядків) — далі **§N**.
2. Методичка викладача «Фінальний проєкт. Як провести дослідження даних» (етапи 0–10, додатки А–В) — далі **М-N**.

Пріоритет: вимоги викладача (методичка) > припущення виконавця. Статуси — лише з набору **PENDING / IN_PROGRESS / BLOCKED / PENDING_ACCEPTANCE / COMPLETED**; `COMPLETED` ставиться тільки після фактичної перевірки.

## 0. Конфлікти й рішення

| № | Конфлікт / неоднозначність | Рішення |
|---|---|---|
| K1 | Методичка показує код на Python (`statsmodels`, `sklearn`, `plotly.express`). | Усе реалізуємо в R (`lm` + `sandwich`/`lmtest`, `MASS::glm.nb`, `plotly` для R). Мову проєкту не змінюємо (§1, §4). |
| K2 | Методичка: таблиця літератури 8–15 робіт (нове дослідження), у треку реплікації — оригінал + 3–5 робіт (М-2). | Трек реплікації + forward-перевірка: оригінал + 4 прямі forward-цитування + 4 контекстні/раніші роботи (9 перевірених повних текстів у `literature_review.csv`). |
| K3 | Методичка: доповідь 10–15 хв; лабораторна №3 була 5–7 хв. | Основний виступ ~12.4 хв (745 с планово), діапазон 10–15 (§30, §33). Формат 5–7 хв не використовуємо. |
| K4 | Промпт: перед фінальним збиранням презентації показати план слайдів і дочекатися погодження (§30; М-А). | План `docs/PRESENTATION_PLAN.md` оновлено під фінальний 14+8 формат (`S01–S14` + `B01–B08`), реалізовано з R Plotly та офлайн-MathJax. |
| K5 | Промпт: «Реальний власний датасет» + перевірка API у нашому середовищі. Первинна пісочниця не мала доступу до Steam/CRAN. | Локальний Windows-прогін виконано повністю: `probe_summary.json`, повний збір `14 429` записів префіксу, `snapshot_20261128_a7799fb0` (`N = 10 000`), запечатаний дослідницький пакет `20261128T195336Z_d3a272` (`PUBLISHED`). |
| K6 | §4: DuckDB/Parquet «де виправдано». `duckdb`/`arrow` недоступні в пісочниці, тому код не можна протестувати. | Сирий шар — append-only JSON Lines, аналітичний — CSV (≈10⁴ рядків). DuckDB/Parquet не використовуємо; рішення задокументовано в `docs/RESEARCH_PLAN.md` і може бути переглянуте. |
| K7 | §16: H3 має «попереднє спрямоване очікування», яке треба обґрунтувати літературою. | У перевіреній літературі й у таблиці 4 оригіналу (точкові оцінки без ДІ) достатнього обґрунтування напрямку немає. H3 — двостороння перевірка неоднорідності; напрямок «у Non-Indie сильніше» позначено як **розвідувальне очікування**. |

## 1. Методичка

| ID | Джерело | Вимога | Артефакт / спосіб перевірки | Етап | Статус |
|---|---|---|---|---|---|
| R-001 | М-0 | Питання одним реченням, цільова змінна й головний фактор, прогноз vs пояснення | `docs/RESEARCH_PLAN.md` §1; пояснювальний фокус у `reports/report.qmd` | M0 | COMPLETED |
| R-002 | М-1 | Мотивація: факт із числом і джерелом, механізм, напруга двох сил, кому корисно | Вступ `reports/report.qmd`; слайди 1–2 (`65.4%` відгуків у верхньому `1%` ігор бази `N = 10 000`) | M7 | COMPLETED |
| R-003 | М-2 | Оригінал + 3–5 робіт, повні тексти, колонка «Перевірено» | `docs/LITERATURE_REVIEW.md`, `outputs/tables/literature_review.csv`, `reports/references.bib` (9 перевірених повних текстів: Rizani 2023 + 4 forward-цитування + 4 контекстних) | M0, M9 | COMPLETED |
| R-004 | М-3А | Протокол реплікації **до** аналізу: результат, тип, що змінюємо, критерій успіху, що означає неуспіх | `docs/REPLICATION_PROTOCOL.md` (`v1.0.2`), SHA-256 `config/protocol_lock.json` (`c0cb6f3710...`) | M3 | COMPLETED |
| R-005 | М-4 | 2–5 гіпотез з очікуваним знаком + альтернативні пояснення + як розрізнити | Протокол §3 (H1–H3); вердикти — у `hypotheses_verdicts.csv`, звіті та слайдах | M3, M6 | COMPLETED |
| R-006 | М-5 | Паспорт даних, EDA, список вад; порівняння «Оригінал vs ми» | `docs/DATA_DICTIONARY.md`, `docs/DATA_PROVENANCE.md`, `01_data_quality.ipynb`, `02_eda.ipynb` | M3–M4 | COMPLETED |
| R-007 | М-6 | «Порівняно з чим?», рівень твердження (асоціація), рівняння, обґрунтовані контролі, план до запуску | Протокол §5; `04_regression.ipynb`, `reports/report.qmd` | M3, M5 | COMPLETED |
| R-008 | М-7 | Головна таблиця M1–M3 (коеф., ДІ, N, R²); діагностика; ≥4 перевірки стійкості (кожна змінює одну умову); плацебо; неоднорідність; показувати негативні результати | `04_regression.ipynb`, `05_robustness.ipynb`, `outputs/tables/*.csv` (`10/10` H2, `Indie/multi = -0.218`) | M5–M6 | COMPLETED |
| R-009 | М-7 | Усі числа — лише з таблиць, згенерованих кодом | `outputs/research/.../20261128T195336Z_d3a272/metadata/key_results.json`, `outputs/metadata/presentation_sources.csv` (12 колонок, покриття всіх `S01–S14` + `B01–B08`) | M7, M9 | COMPLETED |
| R-010 | М-8 | Причинна мова лише там, де дизайн дозволяє; розділ «Обмеження»; незалежна перевірка | `reports/report.qmd`; `scripts/verify_empirical_results.R` (`256/256 PASS`, `238` числових `max diff 2.22e-16`), `docs/VALIDATION.md` | M7, M9 | COMPLETED |
| R-011 | М-9 | Репозиторій + README; ноутбуки «Restart & Run All»; версії пакетів; seed; **у README — яку статтю і яку таблицю реплікуємо** | `README.md`, `renv.lock`, офлайн-виконання `00–05` у `outputs/delivery/executed_notebooks/` (`--read-only-bundle` поверх `20261128T195336Z_d3a272`) | M9 | COMPLETED |
| R-012 | М-10 | Структура Keith Head (Hook, Question, Antecedents, Value-added, Roadmap); головний результат — у вступі з числом | `reports/report.qmd` → `reports/Report.html` (рендеринг read-only проти `20261128T195336Z_d3a272`) | M7, M9 | COMPLETED |
| R-013 | М-10 | Слайди: заголовок-твердження ≥ 40 px, текст ≥ 24 px, підписи осей ≥ 20 px, лінії ≥ 3 px, речення-висновок, рядок джерела, нотатки доповідача | `presentation/presentation.qmd` (`14` основних + `8` резервних слайдів, R Plotly, локальний MathJax, без `.fragment` затримок); статичний/структурний аудит `PASS`; повторний браузерний візуальний перегляд фінальної `14+8` збірки — `DEFERRED_TO_OWNER` | M7, M9 | PARTIAL (`DEFERRED_TO_OWNER` для візуального огляду в браузері) |
| R-014 | М-Б | Підсумковий чекліст перед здачею (14 пунктів методички) | Див. таблицю у §10 нижче; технічні, наукові та звітні вимоги закрито, візуальний браузерний перегляд оновлених HTML та фінальний мердж PR #5 — на стороні власника | M9 | PENDING_ACCEPTANCE |

## 2. Промпт: дані та API (§3, §7–§14)

| ID | Джерело | Вимога | Артефакт / спосіб перевірки | Етап | Статус |
|---|---|---|---|---|---|
| R-101 | §3 | Власний датасет зі Steam API; без готового Kaggle/HF CSV | Конвеєр `R/`, `scripts/collect_catalog.R` + `scripts/collect_games.R` → `snapshot_20261128_a7799fb0` | M2–M3 | COMPLETED |
| R-102 | §7 | Практична перевірка endpoints на ≈100 різноманітних іграх; документація не доводить роботу | `scripts/probe_api.R` → `outputs/probe/probe_summary.json`; `docs/API_FEASIBILITY.md` | M1 | COMPLETED |
| R-103 | §7.1 | `IStoreService/GetAppList`: hostname, авторизація, `input_json`, пагінація, `last_appid`, `max_results`, тип застосунку | `R/steam_catalog.R` + реальний каталог `202 668` застосунків | M1–M2 | COMPLETED |
| R-104 | §7.2 | `appdetails` ізольовано в окремому модулі | `R/steam_details.R` (плюс прозора фіксація legacy-проєкції у звіті/B7) | M2 | COMPLETED |
| R-105 | §7.3 | `GetAppReviews`: `query_summary`, мови, типи покупок, фільтри, off-topic, діапазон часу; лише агрегати першого запиту; без текстів і ідентифікаторів | `R/steam_reviews.R` (`languages=all`, лише `query_summary`); протокол §4 | M2 | COMPLETED |
| R-106 | §7.4 | `GetNumberOfCurrentPlayers` як моментальний показник із часом спостереження | `R/steam_players.R` (`players_collected_at`, `9 999 / 10 000` у базі) | M2 | COMPLETED |
| R-107 | §7.5 | Досягнення — додаткове джерело, не обов'язкове | `R/steam_achievements.R` перевірено у probe (`WORKING`), у основну модель не включається | M1 | COMPLETED |
| R-108 | §8 | `STEAM_API_KEY`; `.Renviron` + `.Renviron.example`; ключ ніколи не в Git, логах, HTML, URL у файлах; не просити ключ у чаті; без обходів ліміту | `.gitignore`, редагування ключа в логах (тест), `docs/RUNBOOK.md` | M1–M2 | COMPLETED |
| R-109 | §9 | Модульний конвеєр; rate limit, ліміт запитів, retry, exponential backoff, `Retry-After`, 429/403/404/5xx, зупинка при систематичних помилках, кеш, відновлення, ідемпотентність, логи | `R/api_client.R`, `R/collection.R`; `tests/testthat/` | M2 | COMPLETED |
| R-110 | §10 | Етапи 100 → 1 000 → 5–10 тис.; фіксований каталог; випадкова вибірка з seed; збережений список AppID; критерії включення наперед; таблиця втрат каталог → … → аналітична вибірка; не Top Sellers | `R/sampling.R`, протокол §2, `sample_flow.csv` (`202 668 → 14 429 → 10 000`) | M2–M3 | COMPLETED |
| R-111 | §11 | Цільова схема змінних (ідентифікація, фінанси, популярність, характеристики, розробка, час, платформи, контент, метадані); жодних вигаданих стовпців | `docs/DATA_DICTIONARY.md`, `snapshot_20261128_a7799fb0/games.csv` | M3 | COMPLETED |
| R-112 | §12 | Незмінний запечатаний research snapshot із метаданими, контрольними сумами, seed, версією коду та ізоляція дослідницького середовища | `R/snapshots.R`, `scripts/verify_snapshot.R` (`TRUE`), `verify_analysis_bundle()` (`TRUE`), `dashboard_load_published_context()` | M2–M3 | COMPLETED |
| R-113 | §13 | Перевірки якості (унікальність AppID, типи, пропуски, від'ємні лічильники, узгодженість відгуків, ціни, дати, валюти); розрізняти 0 / NA / недоступний; ціна: один регіон, USD, base vs final | `R/data_validation.R`, `R/data_cleaning.R`, `01_data_quality.ipynb` (`0` помилок, `4` попередження) | M2–M4 | COMPLETED |
| R-114 | §14 | `DATA_DICTIONARY.md`, `DATA_PROVENANCE.md`; не присвоювати даним Steam CC BY/MIT; з'ясувати правила публікації; повний snapshot не в публічний GitHub | `.gitignore` (`data/*`), `docs/DATA_DICTIONARY.md`, `docs/DATA_PROVENANCE.md` | M3 | COMPLETED |

## 3. Промпт: наукова частина (§5, §6, §15–§17, §19–§23)

| ID | Джерело | Вимога | Артефакт / спосіб перевірки | Етап | Статус |
|---|---|---|---|---|---|
| R-201 | §5 | Прочитати повний текст оригіналу; визначити, як вимірювали популярність, ціну, Indie, режими, виключення, кореляцію, пропуски, вільні ігри, джерело відгуків, доступ до даних | `docs/LITERATURE_REVIEW.md` §2 | M0 | COMPLETED |
| R-202 | §5 | Не припускати Pearson/Spearman; обчислити обидва; не заявляти точне відтворення | Протокол §4: Spearman + Pearson у `replication_table4.csv` | M3, M5 | COMPLETED |
| R-203 | §6 | 4–6 перевірених публікацій з відкритим повним текстом, розділ/таблиця, дата перевірки, DOI | `docs/LITERATURE_REVIEW.md`, `literature_review.csv`, `reports/references.bib` | M0 | COMPLETED |
| R-204 | §15 | Протокол: 12 пунктів; критерії повного/часткового/відсутнього/невизначеного підтвердження; поправка на множинні порівняння (6 груп); окремо оцінка величини; критерії не змінювати після перегляду | `docs/REPLICATION_PROTOCOL.md` `v1.0.2` (SHA-256 збережено) | M3 | COMPLETED |
| R-205 | §16 | H1–H3, альтернативні пояснення; нерозвинене очікування позначити розвідувальним | Протокол §3 | M3 | COMPLETED |
| R-206 | §17 | `total_reviews = positive + negative`; популярність ≠ продажі; задоволеність і поточний онлайн — окремі виміри, без «Success Score» | Протокол §2; `02_eda.ipynb` блоки D–F | M3–M4 | COMPLETED |
| R-207 | §19.1 | Шість груп (Single/Multi/Both × Indie/Non-Indie): N, коефіцієнт, 95 % ДІ, p, оригінал, наш результат, вердикт | `03_replication.ipynb`; `outputs/tables/replication_table4.csv` + post-hoc F2P таблиця | M5 | COMPLETED |
| R-208 | §19.2 | M1–M3 (OLS `log1p(total_reviews)`), обґрунтування трансформацій, NB як альтернатива, без компонентів цілі в предикторах, головна таблиця на порівнюваній вибірці | `04_regression.ipynb`, `regression_models.csv` (`N = 8 598`) | M5 | COMPLETED |
| R-209 | §19.3 | Free-to-Play окремо від платних | `M3F` (`N = 9 953`: `8 598` платних + `1 355` безкоштовних) у `regression_models.csv` | M5 | COMPLETED |
| R-210 | §19.4 | Рівняння, ДІ, HC3, N, R², практична vs статистична значущість; без інтерпретації `exp(β)` як точної зміни середнього | `04_regression.ipynb`, `reports/report.qmd` (додано точну формулу геометричного середнього `1 + total_reviews`) | M5 | COMPLETED |
| R-211 | §20 | Діагностика: залишки, Q-Q, VIF (GVIF), гетероскедастичність, впливові спостереження, нелінійність, специфікація; кластеризовані SE за розробниками; пояснення людською мовою | `04_regression.ipynb`, `reports/report.qmd` (`7 600` кластерів + post-hoc `HC3/CL` RESET та нелінійна крива) | M5 | COMPLETED |
| R-212 | §21 | ≥ 4 перевірки стійкості, вибрані **до** аналізу; таблиця «Специфікація / Що змінено / N / Оцінка / ДІ / Вердикт / Інтерпретація» | `05_robustness.ipynb`, `robustness_checks.csv` (`R1–R10`) | M3, M6 | COMPLETED |
| R-213 | §22 | Плацебо (1 000 перестановок, seed) + неоднорідність Indie/Non-Indie | `05_robustness.ipynb`, `placebo_permutations.csv`, `heterogeneity_h3.csv` | M6 | COMPLETED |
| R-214 | §23 | Прогностична частина — додаткова; **не додаємо**, якщо не підсилює питання (пояснювальний фокус) | Рішення зафіксовано в `docs/RESEARCH_PLAN.md` | M3 | COMPLETED |

## 4. EDA, візуалізація, дизайн (§18, §27, §28)

| ID | Вимога | Артефакт | Етап | Статус |
|---|---|---|---|---|
| R-301 | EDA блоки A–G; кожен графік відповідає на запитання; розвідувальні знахідки позначені | `notebooks/02_eda.ipynb` | M4 | COMPLETED |
| R-302 | Дві мови візуалізації: exploratory (Notebook) і explanatory (презентація); логарифмічні шкали пояснені; без 3D, подвійних осей, обрізаних стовпчиків | `02_eda.ipynb`, `presentation/presentation.qmd` | M4, M7 | COMPLETED |
| R-303 | Дизайн-система «Scientific Gaming Editorial» без імітації Valve; `docs/DESIGN.md`; `R/chart_theme.R` | `docs/DESIGN.md`, `R/chart_theme.R` | M4 | COMPLETED |

## 5. Notebook (§25–§26)

| ID | Вимога | Артефакт | Етап | Статус |
|---|---|---|---|---|
| R-401 | Notebook 00–05: збір (без нових масових запитів при відкритті), якість, EDA, реплікація, регресія, стійкість | `notebooks/00..05*.ipynb` (динамічні підсумки без хардкоду; read-only доставка в `outputs/delivery/executed_notebooks/` + запечатана історія `20261128T195336Z_d3a272`) | M4–M9 | COMPLETED |
| R-402 | Одна комірка — одна задача; Markdown → код → результат → інтерпретація; без зайвого виводу і без `suppressWarnings()`, що ховає помилки | `00..05*.ipynb` | M4–M6 | COMPLETED |
| R-403 | Усі Notebook виконані з чистого ядра, результати збережені | `nbclient` чистий прогін (`0` R-помилок, `6/6` виконано через `execute_notebooks.R --read-only-bundle`) | M9 | COMPLETED |

## 6. Звіт, презентація, сценарій (§29–§33)

| ID | Вимога | Артефакт | Етап | Статус |
|---|---|---|---|---|
| R-501 | Quarto-звіт (анотація → література → протокол → дані й методи → результати → обговорення → обмеження → висновки → відтворюваність) + `references.bib` | `reports/report.qmd` → `reports/Report.html` (рендеринг read-only поверх `20261128T195336Z_d3a272`) | M7, M9 | COMPLETED |
| R-502 | Reveal.js 1280×720, `embed-resources: true`, 10–14 основних слайдів + backup, ≈ 12 хв, заголовки-твердження **після** отримання статистики | `presentation/presentation.qmd` → `presentation.html` (`14` основних + `8` резервних слайдів, R Plotly + локальний MathJax, без `.fragment` затримок) | M7, M9 | COMPLETED |
| R-503 | Реєстр чисел `outputs/metadata/presentation_sources.csv` (слайд, показник, значення, файл, ключ, snapshot) | `outputs/metadata/presentation_sources.csv` (12 колонок, покриття всіх `S01–S14` і `B01–B08`) | M7, M9 | COMPLETED |
| R-504 | `presentation/defense_notes.md` ≈ 1 250–1 500 слів, зв'язний текст, запитання викладача поза часом; **одне джерело** тексту зі speaker notes | `presentation/defense_script_source.R` → `defense_notes.md` (основний виступ ~745 с + `B01–B08`), `defense_qa.md` (30 питань) | M7, M9 | COMPLETED |

## 7. Dashboard (§34)

| ID | Вимога | Артефакт | Етап | Статус |
|---|---|---|---|---|
| R-601 | Dashboard V2 («STEAM INTELLIGENCE PLATFORM»): 4 простори (Market Overview, Game Explorer, Game Intelligence, Comparison Lab); фільтри; ізоляція зафіксованого дослідження; Steam Index + Steam API + TTL-кеш; атрибуція; без зміни дослідницького snapshot (наукові моделі й H1–H3 винесено в `Report.html` і `presentation.html`). | `dashboard/app.R` (`dashboard/modules/*.R`, `R/providers/*.R`, `R/live_analytics/*.R`, `tests/testthat/test-dashboard-v2.R`, `docs/DASHBOARD_V2.md`) | M8 | COMPLETED |

## 8. Відтворюваність, тести, Git, аудит, README (§35–§40)

| ID | Вимога | Артефакт / перевірка | Етап | Статус |
|---|---|---|---|---|
| R-701 | Єдине джерело результатів (код → таблиці → Notebook/звіт/слайди/сценарій/README/dashboard) | `key_results.json`, `presentation_sources.csv`, `delivery_manifest.json` | M7, M9 | COMPLETED |
| R-702 | `renv.lock`, версія R, seed, snapshot + контрольні суми, відносні шляхи | `renv.lock` (`142` пакети; ручний `renv::restore()`, без `.Rprofile` автоактивації); `verify_snapshot.R`; повне відновлення 142 пакетів на чистій ОС окремо не запускалось | M9 | COMPLETED (із зафіксованим обмеженням чистого restore) |
| R-703 | PowerShell-команди: перевірка R, залежності, ключ, probe, збір, відновлення, Notebook, звіт, презентація, dashboard | `docs/RUNBOOK.md`, `README.md` (відносні шляхи з кореня репозиторію) | M2, M9 | COMPLETED |
| R-704 | Тести API/обробки на fixtures: нормальна відповідь, відсутні поля, некоректний JSON, 429, 5xx, відновлення, повторний запуск, дублікати AppID, безпечне журналювання | `tests/testthat/` (базовий прогін після PR #3/#4: `91` тест / `496` перевірок) | M2, M8 | COMPLETED |
| R-705 | Тести даних і статистики (унікальність, схема, допустимі значення, незалежний перерахунок, відсутність витоку цілі) | `tests/testthat/test-v2-audit-and-presentation.R` (`55/55 PASS`) + `scripts/verify_empirical_results.R` (`256/256 PASS`, `max diff = 2.22e-16`) | M3–M9 | COMPLETED |
| R-706 | Перевірка HTML і слайдів у браузері (1280×720, 1920×1080), кожен слайд переглянуто | Структурно-DOM аудит перебудованої `14+8` презентації й `Report.html` пройдено (`0` зовнішніх URL, `22` `<aside class="notes">`, `14+8` ролей); живий браузерний перегляд фінальної збірки — `DEFERRED_TO_OWNER` | M7, M9 | PARTIAL (`DEFERRED_TO_OWNER` для живого браузерного огляду фінальної збірки) |
| R-707 | Незалежний аудит / фінальне прийняття PR незалежним експертом | Попередній аудит у `docs/INDEPENDENT_AUDIT.md`, незалежний перерахунок у `outputs/metadata/independent_verification.csv`, PR з `feat/final-academic-release` → `main` | M9 | PENDING_ACCEPTANCE |
| R-708 | Кореневий README (мотивація, питання, головний результат, збір, наука, структура, запуск, Data Availability, версії, порядок Notebook, посилання, dashboard, обмеження) | `README.md` | M2→M9 | COMPLETED |
| R-709 | Git: окремий репозиторій, feature-гілки, Conventional Commits, один файл — один коміт; без push/merge без погодження; не комітити ключі, кеші, дані Steam | `git log`, `.gitignore`, фінальний PR із `feat/final-academic-release` | усі | COMPLETED (фінальний PR відкрито без мерджу) |

## 9. Заборони (§43) — як контролюємо

| Заборона | Контроль |
|---|---|
| Вигадувати дані Steam / підміняти Kaggle-таблицею | Дані тільки з ledger, зібраного конвеєром; фікстури лежать у `tests/testthat/fixtures/` з README «синтетичні» |
| Вигадувати статті, DOI, результати | Кожна робота має запис «що саме прочитано» і дату; не прочитані повністю — не основні джерела |
| Підганяти під p < 0,05; змінювати гіпотези непомітно | Протокол v0.1 → v1.0 у git; зміни після перегляду даних — лише через окремий датований розділ «Відхилення від протоколу» |
| Асоціація ≠ причинність; відгуки ≠ продажі; Indie ≠ бюджет; онлайн ≠ аудиторія | Словник формулювань у протоколі §8 + перегляд тексту звіту |
| Обходити ліміти API / розкривати ключ | Адаптивне уповільнення, `Retry-After`, circuit breaker, редагування ключа в логах |
| Заявляти про перевірки, яких не було | Усі статуси — тільки за фактом; браузерний перегляд фінальної `14+8` презентації та чистий `renv::restore()` на порожній ОС чесно позначені окремо |

## 10. Додаток Б — Фінальна відповідність 14 пунктам методички викладача

| № | Пункт чекліста методички | Де в проєкті реалізовано | Перевірений доказ | Статус | Обмеження / застереження |
|---|---|---|---|---|---|
| 1 | Дослідницьке питання + мета (пояснення vs прогноз) | `docs/RESEARCH_PLAN.md`, `reports/report.qmd` §1 | Явне пояснювальне формулювання на базі `N = 10 000` (рішення без прогнозу в `RESEARCH_PLAN.md`) | `PASS` | Відгуки є накопиченим проксі популярності, а не продажами |
| 2 | Мотивація: факт із джерелом + дві протилежні сили + кому корисно | `reports/report.qmd` §1, `presentation.qmd` (`S01`, `S02`) | Топ-1% = `65.4%` відгуків; сигнал масштабу vs ціновий бар'єр | `PASS` | Описова мотивація, без каузальних обіцянок |
| 3 | Література з перевіркою повних текстів | `docs/LITERATURE_REVIEW.md`, `outputs/tables/literature_review.csv`, `reports/references.bib` | `9` перевірених повних текстів (Rizani 2023 + `4` forward-цитування + `4` контекстні; `0` parse issues) | `PASS` | Ma (2025) недоступна (`HTTP 403` Wiley), не включена до ядра; 2 forward — препринти arXiv |
| 4 | Протокол реплікації до аналізу (SHA-256) | `docs/REPLICATION_PROTOCOL.md`, `config/protocol_lock.json` | `v1.0` до збору (`2026-11-27`), `v1.0.2` до аналізу (`2026-11-28`, `pre_analysis = true`, SHA-256 `c0cb6f37...`) | `PASS` | `v1.0.2` затверджено після збору (`pre_data = false`), до фінального аналізу |
| 5 | 2–5 гіпотез + альтернативні пояснення | `docs/REPLICATION_PROTOCOL.md` §3, `reports/report.qmd`, `presentation.qmd` | `H1`, `H2`, `H3` + конфаундинг бюджету/маркетингу/F2P | `PASS` | Напрям `H3` зафіксовано як розвідувальний |
| 6 | Паспорт даних, EDA, список вад, «Оригінал vs ми» | `notebooks/00–02`, `docs/DATA_DICTIONARY.md`, `reports/report.qmd` | Воронка `202 669 → 14 429 → 10 000`; `728` нулів ≠ NA; `19` без ціни; таблиця `original_vs_us.csv` | `PASS` | Старість/видалення ігор створює ефект виживання |
| 7 | Порівняно з чим, рівняння `M1–M3`, контролі | `reports/report.qmd` §4–5, `notebooks/04_regression.ipynb`, `presentation.qmd` (`S06`, `S09`) | Послідовні `M1`, `M2`, `M3` на незмінних `N = 8 598`, F2P `M3F` (`N = 9 953`) | `PASS` | Спостережна умовна асоціація |
| 8 | Головна таблиця, діагностика, ≥4 стійкості, плацебо, неоднорідність, негативні результати | `reports/report.qmd` §5–6, `notebooks/03–05`, `outputs/research/.../tables/*.csv` | `10/10` обов'язкових перевірок `H2`; `R10 = NOT_APPLICABLE` розкрито; `H1 = Невизначена`; `7 600` кластерів | `PASS` | Значуща пост-хок нелінійність у сплайні (`R²` `30.0%` vs `31.6%`); гетероскедастичність коригується HC3/CL |
| 9 | Усі числа з коду / простежуваність | `key_results.json`, `presentation_sources.csv`, динамічні підсумки у `00–05.ipynb` та `report.qmd` | `12`-колонковий реєстр покриває всі `S01–S14` і `B01–B08`; `verify_empirical_results.R` `256/256 PASS` | `PASS` | Нечислові історичні/документальні дати не потребують обчислення |
| 10 | Чесна мова + обмеження + незалежна перевірка | `reports/report.qmd` §7–8, `scripts/verify_empirical_results.R` | `238` числових перевірок (`max diff 2.22e-16`), 3 чіткі обмеження на слайдах і у звіті | `PASS` | `verify_empirical_results.R` не охоплює презентаційний шар (`verify_presentation_provenance` перевіряє слайди) |
| 11 | Структура звіту за Keith Head | `reports/report.qmd` → `reports/Report.html` | Hook → Question → Antecedents → Value-added → Roadmap → Results → Discussion → Limits → Repro | `PASS` | Рендер `Report.html` оновлено read-only проти запечатаного bundle |
| 12 | Презентація: 10–14 слайдів, заголовки-висновки, великий шрифт, джерела, нотатки (~12 хв) | `presentation/presentation.qmd`, `presentation.html`, `defense_notes.md`, `defense_qa.md` | `14` основних (`S01–S14`) + `8` резервних (`B01–B08`), R Plotly `≥20px`, MathJax офлайн, `745` с планово | `PARTIAL` | Статичні/DOM-тести пройдені; візуальний огляд у живому браузері покладено на власника (`DEFERRED_TO_OWNER`) |
| 13 | Ноутбуки `00–05` виконані з чистого ядра без помилок | `notebooks/00–05.ipynb`, `outputs/delivery/executed_notebooks/*.ipynb` | Виконано `6/6` у режимі `--read-only-bundle` без зміни запечатаного snapshot/analysis | `PASS` | Запечатані архівні копії в `20261128T195336Z_d3a272` незмінні; доставка лежить в `outputs/delivery/` |
| 14 | Репозиторій, README, інструкція відтворення, Data Availability, тести | `README.md`, `docs/RUNBOOK.md`, `docs/DELIVERY_GUIDE.md`, `delivery_manifest.json` | Відносні шляхи, офлайн-відтворення без API-ключа, `test-v2-audit-and-presentation.R` (`55/55 PASS`), Apache-2.0 notice для MathJax | `PARTIAL` | Повний `renv::restore()` 142 пакетів на порожній машині без локальної бібліотеки окремо не виконувався |
