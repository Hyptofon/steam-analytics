# Словник даних (`games.csv`)

Одиниця спостереження: одна позиція каталогу Steam (`appid`), перевірена на етапі очищення (`R/cleaning.R`).
База аналізу: рядки з `in_analysis_base == TRUE` (`details_status == "ok"`, `type == "game"`, `coming_soon == FALSE`, `reviews_status == "ok"`).

| Змінна | Тип | Джерело | Опис і правила (`NA ≠ 0`, `NA ≠ FALSE`) |
|---|---|---|---|
| `appid` | integer | `catalog` / `appdetails` | Унікальний ідентифікатор застосунку Steam |
| `steam_appid` | integer | `appdetails.steam_appid` | AppID з відповіді `appdetails` (перевіряється збіг із запитаним `appid`) |
| `boolean_types_valid` | logical | `steam_details.R` | `TRUE`, якщо `is_free`, `coming_soon` та платформи мають валідний boolean тип |
| `name` | character | `appdetails.name` | Назва гри |
| `type` | character | `appdetails.type` | Тип (`"game"`, `"dlc"`, `"demo"`, тощо) |
| `details_status` | character | `details.jsonl` | Статус збору `appdetails` (`ok`, `no_data`, `not_found`, `forbidden`, `schema_error`, ...) |
| `reviews_status` | character | `reviews.jsonl` | Статус збору `GetAppReviews` |
| `players_status` | character | `players.jsonl` | Статус збору `GetNumberOfCurrentPlayers` (додаткове джерело) |
| `exclusion_reason` | character | `cleaning.R` | Причина виключення з бази аналізу (`NA` = включено; `no_details`, `not_game`, `coming_soon`, `unknown_release_status`, `no_review_data`) |
| `in_analysis_base` | logical | `cleaning.R` | `TRUE`, якщо `is.na(exclusion_reason)` |
| `is_free` | logical | `appdetails.is_free` | Ознака безкоштовної гри (`NA`, якщо відсутня) |
| `price_status` | character | `cleaning.R` | `free`, `paid`, `paid_no_price`, `paid_currency_mismatch`, `unknown` |
| `price_currency` | character | `price_overview.currency` | Код валюти (очікується `USD` для регіону `us`) |
| `price_usd` | numeric | `price_overview.initial / 100` | Базова ціна в USD (`0` лише при `is_free == TRUE`; `NA` для `paid_no_price` / невідповідної валюти). **Не ціна на момент релізу** |
| `price_final_usd` | numeric | `price_overview.final / 100` | Поточна ціна зі знижкою в USD (для перевірки стійкості R1) |
| `discount_percent` | numeric | `price_overview.discount_percent` | Поточна знижка у % (0–100) |
| `release_date_raw` | character | `release_date.date` | Сирий рядок дати випуску зі Steam |
| `release_date` | Date | `parse_release_date()` | Розібрана дата випуску в Steam без залежності від локалі (підтримує DMY, MDY, ISO, MY, Y) |
| `release_precision` | character | `parse_release_date()` | Точність початкової дати: `day`, `month` (приписано 1 число), `year` (приписано 1 липня), `none` |
| `age_years` | numeric | `cleaning.R` | `(reference_date − release_date) / 365.25` |
| `coming_soon` | logical | `release_date.coming_soon` | Чи гра ще не вийшла |
| `developer_main` | character | `appdetails.developers[1]` | Перший зазначений розробник (ключ кластеризації) |
| `publisher_main` | character | `appdetails.publishers[1]` | Перший зазначений видавець |
| `n_developers` | numeric | `length(developers)` | Кількість розробників (`NA`, якщо список відсутній) |
| `n_publishers` | numeric | `length(publishers)` | Кількість видавців (`NA`, якщо список відсутній) |
| `platform_windows`, `platform_mac`, `platform_linux` | logical | `appdetails.platforms` | Підтримка платформ (`NA`, якщо ключ відсутній) |
| `n_platforms` | integer | `cleaning.R` | Повна кількість підтримуваних ОС (0–3; `NA`, якщо хоча б одна з `windows`/`mac`/`linux` невідома) |
| `n_platforms_confirmed` | integer | `cleaning.R` | Мінімальна підтверджена кількість платформ (`TRUE` серед відомих) |
| `has_single`, `has_multi` | logical | `appdetails.categories` | Наявність категорій одиночної / мережевої гри (`NA`, якщо `categories` відсутні) |
| `mode_group` | character | `classify_modes()` | `single`, `multi`, `both` або `NA` |
| `genres` | character | `appdetails.genres` | Перелік жанрів через `;` (`NA`, якщо жанри не надано) |
| `n_genres` | numeric | `cleaning.R` | Кількість жанрів (`NA`, якщо `genres` відсутній) |
| `n_categories` | numeric | `cleaning.R` | Кількість категорій (`NA`, якщо `categories` відсутній) |
| `genre_indie` … `genre_free_to_play` | logical | `appdetails.genres` | Бінарні індикатори 12 жанрів; `NA`, якщо `genres` не надано (**не** `FALSE`) |
| `required_age` | numeric | `appdetails.required_age` | Віковий поріг |
| `dlc_count` | numeric | `length(appdetails.dlc)` | Кількість DLC, якщо поле `dlc` надане (`NA`, якщо відсутнє) |
| `supported_languages_n` | numeric | `appdetails.supported_languages` | Кількість підтримуваних мов (лише для чутливості R5e як потенційно «поганий» контроль) |
| `metacritic_score` | numeric | `appdetails.metacritic.score` | Оцінка Metacritic (не входить у контролі M1–M3) |
| `achievements_total` | numeric | `appdetails.achievements.total` | Кількість досягнень (не входить у контролі M1–M3) |
| `store_recommendations_total` | numeric | `appdetails.recommendations.total` | Кількість рекомендацій у магазині |
| `total_reviews` | numeric | `query_summary.total_reviews` | **Основна ціль:** `total_positive + total_negative`, усі мови, усі покупки, `filter_offtopic_activity=true` (**не** продажі) |
| `total_positive`, `total_negative` | numeric | `query_summary` | Кількість позитивних і негативних відгуків |
| `positive_share` | numeric | `total_positive / total_reviews` | Частка позитивних (`NA` при `total_reviews == 0` або `pos > tot`) |
| `reviews_consistent` | logical | `steam_reviews.R` | Чи `total_positive + total_negative == total_reviews` |
| `current_players` | numeric | `GetNumberOfCurrentPlayers` | Моментальна кількість гравців на момент `collected_players_utc` (**не** піковий/середній онлайн) |
| `collected_*_utc` | character | `ledger` | Часові мітки збору кожного з трьох джерел (ISO-8601 UTC) |
