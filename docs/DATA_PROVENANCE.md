# Походження та правові умови даних (Data Provenance)

## 1. Джерела збору

Усі дані дослідження збираються **самостійно** через інтерфейси Steam без використання готових сторонніх датасетів (Kaggle, Hugging Face тощо):

1. **Каталог застосунків:** `IStoreService/GetAppList/v1/` (`include_games=true`, `include_dlc=false`, `include_software=false`, `include_videos=false`, `include_hardware=false`, `max_results=50000`). Потребує локальний `STEAM_API_KEY` (зберігається виключно у `.Renviron`, ігнорується Git).
2. **Деталі застосунків:** `https://store.steampowered.com/api/appdetails` (`cc=us`, `l=english`). Неофіційний Storefront endpoint без потреби у ключі. Зберігається **виключно білий список** структурованих фактів (ціна, жанри, категорії, дата випуску, платформи, розробники/видавці); описи, HTML-промо, скриншоти та відео відкидаються до запису.
3. **Агрегати відгуків:** `https://api.steampowered.com/IUserReviewsService/GetAppReviews/v1/` (`languages=["all"]`, `purchase_type=1`, `filter_offtopic_activity=true`, `review_type=0`, `filter=1`). Зберігається **виключно `query_summary`** (числові підсумки рівня гри); тексти відгуків та ідентифікатори авторів (`steamid`) відкидаються в пам'яті й ніколи не записуються на диск.
4. **Поточний онлайн:** `https://api.steampowered.com/ISteamUserStats/GetNumberOfCurrentPlayers/v1/`. Зберігається моментальне число `player_count` із точним `collected_at_utc`.

## 2. Правовий статус і поширення

- **Умови Steam Web API** (<https://steamcommunity.com/dev/apiterms>): обмеження 100 000 запитів Web API на добу (у нашому конвеєрі діє персистентний добовий обмежувач `90 000` запитів/добу та мінімальні інтервали `1,6–2,0 с`).
- **Неприпустимість вільної публікації сирого набору:** Умови Steam Web API дозволяють передавати дані кінцевим користувачам через застосунок, але **не надають відкритої ліцензії** (наприклад, CC BY або MIT) на масову публікацію сирих JSON/CSV-дампів Valve у публічному GitHub.
- **Практика репозиторію:**
  - Публічний Git-репозиторій містить **код збору, тести, документацію, протокол, агреговані таблиці (`outputs/tables/`), метадані (`manifest.json` контрольні суми) та фінальні звіти/ноутбуки**.
  - Папки `data/raw/`, `data/processed/`, `data/snapshots/` та `logs/` виключені через `.gitignore`.
  - Даним Steam **не** присвоюється стороння відкрита ліцензія.
  - Для академічної перевірки викладачем запечатаний дослідницький snapshot (`data/snapshots/<id>/` із `manifest.json` та `SEALED.txt`) можна перевірити в локальному середовищі автора через `scripts/verify_snapshot.R`. Передавання копії потребує підтвердженої підстави за умовами Steam Web API. Приватний LMS є каналом передавання після підтвердження.

## 3. Прозорість і відтворюваність

Кожен дослідницький snapshot містить:
- `manifest.json` із `snapshot_id`, `snapshot_kind`, `is_research_ready`, `seed`, `catalog_sha256`, `sample_order_sha256`, `semantic_config_sha256`, `collection_period`, `source_periods`, `code_commit`, версіями R і пакетів та SHA-256 контрольними сумами всіх файлів.
- `sample_funnel.csv`, `validation_checks.csv`, `missingness.csv` і стиснені вихідні журнали (`raw/*.jsonl.gz`).
- Повну перевірку цілісності перед аналізом через `read_snapshot_games(dir, verify = TRUE)`.

## 4. Матриця сумісності приймання legacy-колекції (`11c261b` -> `feature/pre-data-quality-gate`)

Під час активного збору `G4` колектор виконується на коміті `11c261b` (старий `project_appdetails()` використовував `isTRUE()`, сирі HTTP JSON-відповіді не зберігалися на диск — у `details.jsonl` збережено лише нормалізовану whitelist-проєкцію).

| Поле | Стара проєкція (`11c261b`) | Нова перевірка | Можливість повторної валідації | Обмеження | Рішення |
| :--- | :--- | :--- | :--- | :--- | :--- |
| `release_date.coming_soon` | `NULL` -> `NA`; інакше `isTRUE(coming_soon)` | `strict_logical_scalar()` + виключення `unknown_release_status` | **Часткова:** пропуски (`NA`) збережені і виявляються | Некоректні небулеві скаляри API могли звестися до `FALSE` до запису | Застосовуємо `coming_soon %in% FALSE`; позначаємо `boolean_types_valid = NA` для legacy-записів без помилкової заяви про перевірку типу |
| `is_free` | `NULL` -> `NA`; інакше `isTRUE(is_free)` | `strict_logical_scalar()` + перехресна перевірка з `price_overview` | **Часткова:** `NA` збережено; протиріччя з валютою/ціною ловить `validate_games()` | Рядок `"true"` / число `1` у відповіді API могло звестися до `FALSE` | `free_has_zero_price` і `paid_without_price` фіксують невідповідності; не перезбираємо все повторно |
| `platforms.windows/mac/linux` | `NULL` -> `NA`; інакше `isTRUE(...)` | Часткові `NA` дають `n_platforms = NA_integer_` + `n_platforms_confirmed` | **Висока для `NA`:** `NULL` у `platforms` збереглися в JSONL як `NA` | Небулеві значення платформ у відповіді API не відновлюються | Правило `n_platforms = NA` + `n_platforms_confirmed` діє ретроспективно 100% точно |
| `steam_appid` | `as.integer(data$steam_appid %||% NA)` | `appid_match_steam` (`steam_appid != appid`) | **Повна:** збережено напряму в payload без втрат | Немає | Повна валідація редіректів/пакетів можлива без повторного збору |
| `entry$success` (`parse_appdetails`) | `!isTRUE(entry$success)` -> `no_data` | `strict` boolean скаляр, інакше `schema_error` | **Поза `in_analysis_base`:** ігри з `success != TRUE` не потрапляють в аналіз | Небулевий `success` міг записатися як `no_data` | На валідність бази аналізу не впливає; документується у `summarize_ledger_outcomes()` |
| Повний сирий HTTP JSON (`body`) | Не зберігається (whitelist-проєкція) | — | **Відсутня** (навмисно за політикою мінімізації) | Вихідні JSON-типи полів без `boolean_types_valid` не підтверджуються повторно | Чесне `NA` у `boolean_types_valid` (`boolean_types_legacy_unverified` info-check), прозоро у `recheck_collection.R` |
