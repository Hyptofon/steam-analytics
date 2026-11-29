# STEAM ANALYTICS

**Анатомія успіху відеоігор: зв'язок ціни та характеристик ігор із їхньою популярністю на платформі Steam**

Університетський дослідницький проєкт із дисципліни **«Аналіз та візуалізація даних у R»**.
Автор: **Войтюк Назарій Васильович**, група **КН-41**. Мова реалізації: **R (4.6.1)**.

---

## Швидкий гід для викладача (30 секунд)

| Що перевірити | Файл / команда | Примітка |
|---|---|---|
| **Підсумковий науковий звіт** | [`reports/Report.html`](reports/Report.html) | Автономний HTML із текстом за Keith Head, рівняннями, таблицями та 9 перевіреними джерелами (`report.qmd`) |
| **Презентація для захисту (14+8)** | [`presentation/presentation.html`](presentation/presentation.html) | Reveal.js `1280×720` офлайн (R Plotly + локальний MathJax, 14 основних + 8 резервних слайдів із блокуванням переходу в резерв) |
| **Сценарій і Q&A до захисту** | [`presentation/defense_notes.md`](presentation/defense_notes.md), [`presentation/defense_qa.md`](presentation/defense_qa.md) | ~12.4 хв основного виступу (745 с планово) + 30 відповідей на запитання |
| **Ноутбуки (етапи 00–05)** | [`notebooks/`](notebooks/) + `outputs/delivery/executed_notebooks/` | Канонічний код + копії, виконані read-only проти запечатаного bundle |
| **Інтерактивний Dashboard V2** | `.\scripts\run.ps1 --stage=dashboard` | 4 робочі простори (`Market Overview`, `Game Explorer`, `Game Intelligence`, `Comparison Lab`) |
| **Незалежна звірка 256 чисел** | `Rscript scripts/verify_empirical_results.R` | Перерахунок із сирого запечатаного snapshot без імпорту функцій аналізу (`256/256 PASS`, `max diff 2.22e-16`) |
| **Паспорт доставки** | [`outputs/metadata/delivery_manifest.json`](outputs/metadata/delivery_manifest.json) | Повні SHA-256 хеші доставки, версії R/Quarto і перелік незмінних запечатаних артефактів |

> Усі команди виконуються з **кореня репозиторію** (без прив'язки до абсолютних дисків на кшталт `E:\`). Для чистого розгортання R-середовища на новій машині за потреби вручну запустіть `Rscript -e "renv::restore()"` (навмисно не додаємо `.Rprofile` автоактивації, щоб не змінювати локальне оточення).

---

## Дослідницьке питання та мотивація

Чи зберігається на самостійно зібраних відкритих даних Steam позитивний зв'язок між базовою ціною гри та загальною кількістю користувацьких відгуків, зафіксований у **Rizani, Khalid & Iida (2023)** (*Table 4*: кореляції `0.33–0.44`, $p < 0.05$), після контролю віку гри, тегу *Indie*, ігрових режимів, жанрів та платформ?

- **Чому питання неочевидне:** між ціною та накопиченою популярністю діють **дві протилежні сили** — ігри з більшим масштабом продукту й контентом частіше мають вищу базову ціну, але водночас вища ціна створює фінансовий бар'єр входу (тоді як безкоштовні `F2P` та дешеві ігри здатні охоплювати масову аудиторію). У нашому датасеті верхній **1%** ігор акумулював **65.4%** усіх відгуків.
- **Оригінальна стаття та DOI:** Rizani M. N., Khalid M. N. A., Iida H. (2023). *Application of Meta-Gaming Concept to the Publishing Platform: Analysis of the Steam Games Platform.* Information 14(2), 110. DOI: <https://doi.org/10.3390/info14020110>.
- **Тип реплікації:** наближена реплікація з розширенням на незалежному власному наборі даних (код, визначення та довірчі інтервали оригіналу не опубліковані; джерело відгуків замінено на офіційний `IUserReviewsService/GetAppReviews/v1/`).
- **Власний внесок:** (1) повністю відтворюваний власний конвеєр Steam API із SHA-256 верифікацією snapshot і bundle lifecycle; (2) розмежування реплікації з F2P (`A_all`) та платних (`B_paid`) і пояснювальна регресія на спільній вибірці; (3) розширена діагностика (у т.ч. post-hoc HC3/Cluster-робастні перевірки нелінійності), стійкість R1–R10 і плацебо-діагностика.

---

## Дані та вибірка (фактичний стан)

- **Запечатаний snapshot:** `snapshot_20261128_a7799fb0` (`complete`, `is_research_ready = TRUE`)
- **Опублікований запуск:** `20261128T195336Z_d3a272` (`lifecycle_state = PUBLISHED`, протокол `v1.0.2`, SHA-256 `c0cb6f3710fe...`, `10/10` первинних таблиць бітово еквівалентні `20261128T175918Z_31d74f`)
- **Період збору (UTC):** `2026-11-27T18:05:08Z` — `2026-11-28T11:59:53Z` (`reference_date = 2026-11-28`)
- **Воронка відбору:** каталог Steam `202 669` AppID → префікс детермінованої перестановки (`seed = 20261126`) `14 429` рангів → виключено `16` (`no_data`) та `4 413` (`coming_soon = TRUE`) → **база аналізу `10 000`** випущених ігор (`9 999 / 10 000` з онлайном).
- **Регресійна вибірка:** спільна вибірка платних ігор `M1–M3` і `H3`: **`N = 8 598`** (`7 600` кластерів `developer_cluster`: `7 590` унікальних іменованих розробників + `10` ігор із `developer_main = NA`); розширена вибірка `M3F` (+ F2P): **`N = 9 953`**.

---

## Основні наукові результати

| Гіпотеза | Суть перевірки | Результат | Вердикт (протокол `v1.0.2`) |
|---|---|---|---|
| **H1** | Наближена реплікація Table 4 (`Indie / Non-Indie × single / multi / both`) | `A_all`: `4/6` груп підтверджено, `Indie/multi` (`n = 278`) $\rho = -0.2179$ ($p_{\text{holm}} = 5.01 \times 10^{-4}$), `Non-Indie/multi` (`n = 123 < 200`). У `B_paid` усі `6/6` точкових оцінок позитивні (`0.262–0.587`), але мультиплеєрні групи нижчі за поріг `200` (`161` та `54`) | **Невизначене** |
| **H2** | Зв'язок `log1p(price_usd)` і `log1p(total_reviews)` серед платних після контролю (`M2`, `M3`, 10 обов'язкових перевірок) | **M1:** `1.0311` (`R² = 0.1251`) → **M2:** `1.0145` (`R² = 0.2699`) → **M3:** **`0.9303`** (`HC3 95% ДІ [0.8620; 0.9985]`, $p < 0.0001$, `R² = 0.3003`; `M3_CL SE = 0.0410`). `10/10` обов'язкових перевірок `SUCCESS` і ДІ > 0 (`R1 = 0.7104`, `R3 = 0.8278`, `R6 NB = 1.4391`); плацебо (`1 000` ітерацій): $p = 0.0010$ | **Підтверджена** |
| **H3** | Неоднорідність нахилу між `Indie` та `Non-Indie` (`M2 + P * indie`, HC3) | `Non-Indie slope = 1.2271`, `Indie slope = 0.9166`, **контраст `Indie − Non-Indie` = `−0.3106`** (95% ДІ `[−0.4599; −0.1613]`, $p < 0.0001$) | **Підтверджена (неоднорідність виявлена)** |

- **Практичні контрасти M3:** перехід `$4.99 → $9.99` дає умовний множник **геометричного середнього `(1 + total_reviews)`** `1.759×` (`[1.687; 1.833]`), `$9.99 → $19.99` — `1.826×`, `$19.99 → $39.99` — `1.864×` за фіксованих контролів.
- **Ключові обмеження:** спостережний дизайн (асоціація $\ne$ причинність), `total_reviews` $\ne$ продажі, ціна зафіксована на `2026-11-28`, випадкова вибірка в межах рамки відбору без видалених ігор (ефект виживання), `Indie` — тег магазину Steam, у `M3` наявна значуща нелінійність форми кривої (`M3` описує усереднений лінійний нахил), `14 413` записів `details` мають `boolean_types_valid = NA` (`legacy`), `N < 200` у мультиплеєрних групах `H1`.

---

## Структура репозиторію

```text
config/                    collection.yml (seed=20261126) і protocol_lock.json (v1.0.2 SHA-256)
R/                         модулі збору, очищення, snapshot, research_context, статистики та провайдери Dashboard V2 (storage/, providers/, live_analytics/)
scripts/                   CLI steam_analytics.R, run.ps1, run_analysis.R, execute_notebooks.R, verify_empirical_results.R, run_tests.R
tests/testthat/            автоматизовані тести (у т.ч. test-dashboard-v2.R)
notebooks/                 канонічні 00_data_collection .. 05_robustness (.ipynb, R IRkernel)
reports/                   науковий Quarto-звіт (report.qmd) і бібліографія (references.bib)
presentation/              Quarto Reveal.js презентація (presentation.qmd), сценарій захисту (defense_notes.md) і Q&A (defense_qa.md)
dashboard/                 Shiny + bslib + Plotly «STEAM INTELLIGENCE PLATFORM» (Market Overview, Game Explorer, Game Intelligence, Comparison Lab; читає published_research.json + Steam Index / Steam API on-demand)
docs/                      DASHBOARD_V2, DELIVERY_GUIDE, PRESENTATION_PLAN, REQUIREMENTS, ROADMAP, REPLICATION_PROTOCOL,
                           INDEPENDENT_AUDIT, DATA_PROVENANCE, DATA_DICTIONARY, DESIGN, RUNBOOK, LITERATURE_REVIEW, VALIDATION
outputs/                   metadata/ (independent_verification.csv, presentation_sources.csv), probe/, таблиці та ізольовані запуски
renv.lock                  версії R 4.6.1 і CRAN-пакетів (142 пакети)
requirements-notebooks.txt фіксовані версії Python-раннера Jupyter (nbformat, nbclient, jupyter_client)
data/, logs/               локальні дані та журнали (поза Git згідно .gitignore та умов Steam Web API)
```

---

## Відтворення вже зібраного дослідження (без повторних Steam API-запитів)

Для автономного перегляду та перевірки доставки **без зміни** запечатаного наукового bundle `20261128T195336Z_d3a272`:

```powershell
# 1. Перевірка середовища, Quarto, IRkernel і протокольного замка v1.0.2
.\scripts\run.ps1 --stage=doctor

# 2. Перевірка цілісності запечатаного snapshot (SHA-256)
Rscript scripts/verify_snapshot.R --snapshot=data/snapshots/snapshot_20261128_a7799fb0

# 3. Незалежний перерахунок 256 показників із першоджерела без функцій pipeline
Rscript scripts/verify_empirical_results.R

# 4. Офлайн-виконання 6 ноутбуків у нову порожню підпапку (read-only проти запечатаного bundle; не перезаписує поточні результати в outputs/delivery/executed_notebooks/)
Rscript scripts/execute_notebooks.R --read-only-bundle --snapshot=data/snapshots/snapshot_20261128_a7799fb0 --analysis-dir=outputs/research/snapshot_20261128_a7799fb0/20261128T195336Z_d3a272 --out-dir=outputs/delivery/repro_run

# 5. Повторне збирання Report.html і Reveal.js презентації (читають published_research.json read-only)
quarto render reports/report.qmd
quarto render presentation/presentation.qmd

# 6. Запуск інтерактивного Dashboard V2 (STEAM INTELLIGENCE PLATFORM)
.\scripts\run.ps1 --stage=dashboard
```

*(Додатково, лише для створення нового окремого дослідницького запуску замість запечатаного: `.\scripts\run.ps1 --stage=analyze --snapshot=data/snapshots/snapshot_20261128_a7799fb0` та `--stage=render`.)*

### Повний цикл збору з нуля (лише за потреби нового збору)

```powershell
Copy-Item .Renviron.example .Renviron   # вставте 32-символьний STEAM_API_KEY без лапок
.\scripts\run.ps1 --stage=probe
.\scripts\run.ps1 --stage=collect --max-minutes=240
```

Докладна інструкція — [`docs/RUNBOOK.md`](docs/RUNBOOK.md), гід до здачі — [`docs/DELIVERY_GUIDE.md`](docs/DELIVERY_GUIDE.md).

---

## Відтворюваність, тестування та Data Availability

- **Тестування:** базовий набір після мерджу PR #3/#4 (`scripts/run_tests.R`) мав `91` тест (`496` перевірок, `0` помилок); на фінальній релізній гілці пройдено цільовий набір [`tests/testthat/test-v2-audit-and-presentation.R`](tests/testthat/test-v2-audit-and-presentation.R) (`55/55 PASS`, включно з повною звіркою provenance і read-only захистом ноутбуків) + статичний/структурний аудит артефактів (детально в [`docs/VALIDATION.md`](docs/VALIDATION.md)).
- **Незалежний перерахунок (`scripts/verify_empirical_results.R`):** **256 / 256 перевірок `PASS`** (`FAIL = 0`, максимальна числова різниця `2.22e-16`), таблиця: [`outputs/metadata/independent_verification.csv`](outputs/metadata/independent_verification.csv).
- **Середовище та сторонні ліцензії:** `R 4.6.1`, `renv.lock` (`142` пакети; для відтворення на чистій машині потрібен ручний запуск `renv::restore()`, оскільки автоматичний `.Rprofile` навмисно відсутній — чесне обмеження повної інсталяції з нуля описано у [`docs/VALIDATION.md`](docs/VALIDATION.md)), `seed = 20261126`. Вендорений офлайн-скрипт [`presentation/assets/mathjax/tex-svg-full.js`](presentation/assets/mathjax/tex-svg-full.js) (MathJax v3 + mhchemParser 4.1.1) постачається під ліцензією **Apache-2.0** ([`presentation/assets/mathjax/LICENSE`](presentation/assets/mathjax/LICENSE)).
- **GitHub vs локальні файли та передача Steam-даних викладачу:**
  - *Доступно через GitHub:* увесь код (`R/`, `scripts/`, `dashboard/`, `tests/`), канонічні `notebooks/00..05*.ipynb`, вихідні файли звіту й презентації (`reports/report.qmd`, `presentation/`), документація (`docs/`, `README.md`), `renv.lock` та метадані (`outputs/metadata/*.{csv,json}`, `outputs/tables/literature_review.csv`).
  - *Існує лише локально (поза Git за `.gitignore`):* `.Renviron` (ключ API — ніколи не передається), `data/snapshots/snapshot_20261128_a7799fb0/`, `outputs/research/.../20261128T195336Z_d3a272/`, `outputs/published_research.json`, виконані копії `outputs/delivery/executed_notebooks/*.ipynb`, а також локально зібрані автономні `reports/Report.html` і `presentation/presentation.html`.
  - *Допустимий спосіб передачі Steam-даних викладачу:* згідно з Умовами Steam Web API ([`docs/DATA_PROVENANCE.md`](docs/DATA_PROVENANCE.md)) сирі й запечатані дані Steam не публікуються у відкритому GitHub і не отримують ліцензії CC BY/MIT; запечатаний snapshot (`snapshot_20261128_a7799fb0`) разом із локальними HTML-результатами й виконаними ноутбуками передається викладачу **приватним навчальним каналом (LMS / приватний архів курсу)** та перевіряється локально командою `scripts/verify_snapshot.R`.
