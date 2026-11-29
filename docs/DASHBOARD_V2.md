# Dashboard V2 — STEAM INTELLIGENCE PLATFORM

**STEAM INTELLIGENCE PLATFORM** (Research & Market Analytics) — друга ітерація інтерактивного Shiny-дашборду проєкту `STEAM ANALYTICS`.

## 1. Головний архітектурний принцип

Dashboard V2 **повністю прибирає старий перемикач режимів (`Live Mode / Research Mode`)** і жорстко розділяє два рівні даних:

1. **Зафіксоване університетське дослідження (Read-Only):**
   - читається лише через `dashboard_load_published_context()` з `outputs/published_research.json`;
   - працює виключно на запечатаному зрізі `snapshot_20261128_a7799fb0` (`N = 10 000` ігор, `M3 N = 8 598`) та затвердженому запуску `20261128T195336Z_d3a272` (протокол `v1.0.2`);
   - жоден пошук чи запит зовнішньої гри не змінює файли в `data/snapshots/` або `outputs/research/`.
2. **Актуальні й історичні дані ринку Steam (On-Demand Providers + TTL Cache):**
   - `Steam Index API v1` (`https://public-api.steamidx.com`, Bearer `STEAM_INDEX_API_KEY`): пошук, метадані ігор, batch-показники, регіональні ціни, історія гравців (`24h` / `7d` / `30d` / `90d` / `1y` / `all`), історія цін, історія відгуків, журнал PICS-змін, контроль квоти `/v1/usage`;
   - резервний канал без ключа Steam Index: офіційні Steam Storefront API (`appdetails`, агрегат відгуків) та Steam Web API (`GetNumberOfCurrentPlayers`) через `R/providers/steam_live_adapter.R`;
   - якщо зовнішній API тимчасово недоступний або ключ відсутній, провайдери працюють через локальний атомарний `.rds` кеш (`outputs/cache/intelligence/`, у `.gitignore`) та/або офлайн-профіль із нашого snapshot (для ігор із вибірки).

## 2. Чотири робочі простори (`dashboard/modules/`)

| Вкладка | Модуль | Джерело даних | Основні можливості |
|---|---|---|---|
| **Market Overview** | `market_overview.R` | `10 000` snapshot (read-only) | Макро-огляд вибірки: індикатор активних фільтрів, KPI-картки, фільтри за жанром/ціною/роком/Indie/бізнес-моделлю/платформою, розподіл базової ціни, кошики популярності за кількістю відгуків, ціна vs відгуки (лог-шкала), супутні/топ жанри, роки виходу, Indie × F2P, підтримка платформ (`Windows`/`macOS`/`Linux`) та описи графіків |
| **Game Explorer** | `game_explorer.R` | Пошук: Steam Index `/v1/search` + локальна вибірка `10k` + `catalog.csv` + прямий `AppID` / Steam URL | Пошук довільних ігор Steam за назвою, `AppID` або посиланням, пагінація, фільтри типу/охоплення/валюти, швидкий перехід у **Game Intelligence** або додавання до **Comparison Lab** |
| **Game Intelligence** | `game_intelligence.R` | Steam Index + Steam API fallback + snapshot (для benchmark) | Повна картка гри з 6 суб-вкладками: **Overview**, **Players** (одночасний онлайн), **Prices** (Step Chart + регіональні валюти), **Reviews** (накопичені відгуки і частка позитивних), **Events** (цінові події + PICS білди/метадані), **Market Benchmark** (перцентиль у вибірці 10 000 і порівняння snapshot vs сьогодні) |
| **Comparison Lab** | `comparison_lab.R` | Steam Index batch/history + Steam API fallback | Порівняння 2–5 ігор (додавання, видалення, зміна базової гри `↑`), фіксовані кольори, абсолютні значення / індекс `база = 100` / фасети, детерміноване аналітичне резюме |

> Формальні статистичні висновки (`H1–H3`, Table 4, OLS/робастність `R1–R10`, post-hoc діагностика) винесено окремо в науковий звіт `reports/Report.html`, презентацію `presentation/presentation.html` і ноутбуки `notebooks/00..05.ipynb`, щоб дашборд залишався сфокусованим аналітичним застосунком.

## 3. Структура модулів V2

- `R/storage/intelligence_cache.R` — атомарний `.rds` кеш з TTL (`INTEL_CACHE_TTLS`), дедуплікацією ключів SHA-256, stale fallback та автоочищенням за обсягом.
- `R/providers/http_transport.R` — безпечний `httr2` клієнт: білий список хостів (`public-api.steamidx.com`, `api.steampowered.com`, `store.steampowered.com`), timeout, retry із `Retry-After`, дедуплікація одночасних запитів, відстеження `RateLimit-*`, приховування секретів у повідомленнях.
- `R/providers/steamidx_adapter.R` — адаптер Steam Index API v1 (конвертація minor units -> основні одиниці валюти, класифікація `free_to_play` / `paid` / `temporarily_free` / `missing_price`, адаптація `90d` зі зрізу `1y`, групування PICS-змін).
- `R/providers/steam_live_adapter.R` — резервний клієнт офіційних Steam API та HTML-санітизатор `sanitize_text_plain()`.
- `R/live_analytics/game_search.R` — парсинг запиту (`AppID` / Steam URL / текст), ліниве читання `catalog.csv`, ранжування і пагінація.
- `R/live_analytics/game_intelligence.R` — агрегація даних гри, обчислення метрик гравців/цін/відгуків і побудова синхронізованої шкали подій.
- `R/live_analytics/comparison_engine.R` — вирівнювання часових рядів без заміни пропусків нулями, індекс `100` лише від першого спільного ненульового дня, детерміноване резюме.
- `R/live_analytics/market_benchmark.R` — перцентильні ранги (mid-rank при співпадіннях), фільтрація peer-групи, порівняння `snapshot (2026-11-28)` vs актуальних даних.

## 4. Запуск і конфігурація

1. За бажанням увімкнути розширену аналітику Steam Index: додайте у локальний `.Renviron` (не комітиться в Git):
   ```env
   STEAM_INDEX_API_KEY=<ваш_токен>
   ```
   Обов'язкова атрибуція в інтерфейсі при використанні Steam Index уже вбудована: `Data from Steam Index` (<https://steamidx.com>).
2. Запуск:
   ```powershell
   .\scripts\run.ps1 --stage=dashboard
   ```
   або напряму через `Rscript scripts/steam_analytics.R --stage=dashboard`.

## 5. Візуальні зауваження та межі

- Значення **одночасних гравців** (Steam Web API / Steam Index) є знімком/рядом онлайну і **не дорівнюють** унікальним гравцям за добу (DAU) чи продажам.
- Перцентилі **Market Benchmark** розраховуються відносно нашої зафіксованої наукової вибірки `10 000` випущених ігор Steam (а не як рейтинг усього каталогу Steam).
- Технічні зміни **PICS** розрізняють `build_or_depot` (потенційне оновлення/білд) і `metadata_or_store` (зміна тегів/опису вітрини — не є патчем гри).
