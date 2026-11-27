# Доступність джерел даних Steam (M1)

Дата перевірки документації: **2026-11-26**.
Дата реального запиту до безключових API Steam (12 якірних AppID): **2026-11-27** (`outputs/probe/probe_summary.json`, `probe_fields.csv`, `probe_structure.json`).

## 0. Головне

| Питання | Відповідь |
|---|---|
| Чи виконувався **реальний запит** до Steam? | **Так (для безключових джерел).** 2026-11-27 виконано `scripts/probe_api.R` проти офіційних хостів Steam (`150` запитів на 12 якірних AppID). |
| Що підтверджено реальними запитами? | `appdetails`, `IUserReviewsService/GetAppReviews/v1/`, `ISteamUserStats/GetNumberOfCurrentPlayers/v1/`, `GetGlobalAchievementPercentagesForApp/v2/` — **WORKING** (`100%` HTTP 200 JSON). Застарілий `store.steampowered.com/appreviews/<appid>` — **UNAVAILABLE** (повертає HTML `text/html` замість JSON). |
| Що досі не перевірено? | `IStoreService/GetAppList/v1/` (`catalog`) має статус **`SKIPPED_NO_KEY`**: у середовищі не задано `STEAM_API_KEY` у `.Renviron`. Без ключа неможливо збудувати випадкову вибірку каталогу. |
| Які критичні факти відкрив реальний API? | (1) Steam US повертає `release_date$date` у форматі `Mon DD, YYYY` (`"Aug 21, 2012"`) — виправлено у `R/cleaning.R` (`P1-06`). (2) `num_per_page=0` у `GetAppReviews` повертає `20` об'єктів `reviews` — парсер безпечно відкидає їх у пам'яті. (3) `english_only` губить ~55,6 % відгуків, `steam_purchase_only` — ~23,9 % відгуків. |

## 1. Джерела

| Джерело | Endpoint | Ключ | Задокументовано? | Що беремо | Статус за документацією | Статус реальним запитом |
|---|---|---|---|---|---|---|
| Каталог AppID | `IStoreService/GetAppList/v1/` | **так** («Any web API key») | так, форма відповіді — ні | список AppID типу «game» | офіційний, не застарілий | `SKIPPED_NO_KEY` (потрібен `STEAM_API_KEY`) |
| Деталі гри | `store.steampowered.com/api/appdetails` | ні | **ні** (неофіційний) | ціна, жанри, категорії, дата, платформи (білий список) | без гарантій стабільності | **`WORKING`** (12/12 ok, медіана 0,24 с) |
| Відгуки (основний) | `IUserReviewsService/GetAppReviews/v1/` | ні | так | `query_summary`: позитивні, негативні, всього | офіційний | **`WORKING`** (12/12 ok; 73/73 спроб матриці параметрів ok, медіана 0,39 с) |
| Відгуки (контрольний) | `store.steampowered.com/appreviews/<appid>?json=1` | ні | позначено **deprecated** | порівняння з основним | застарілий | **`UNAVAILABLE`** (повертає `text/html`, 8/8 `invalid_json`, circuit breaker) |
| Гравці онлайн | `ISteamUserStats/GetNumberOfCurrentPlayers/v1/` | ні | параметри так, відповідь — ні | `player_count` на момент запиту | офіційний | **`WORKING`** (12/12 ok, медіана 0,09 с) |
| Досягнення | `ISteamUserStats/GetGlobalAchievementPercentagesForApp/v2/` | ні | параметри так, відповідь — ні | лише кількість; **необов'язкове** | офіційний | **`WORKING`** (10/10 ok, медіана 0,07 с) |

## 2. Що саме сказано в документації та підтверджено probe

**`IStoreService/GetAppList`** (partner.steamgames.com/doc/webapi/IStoreService).
Приклад URL: `GET https://partner.steam-api.com/IStoreService/GetAppList/v1/`; параметр `key` обов'язковий. Параметри: `include_games`, `include_dlc`, `include_software`, `include_videos`, `include_hardware`, `last_appid`, `max_results` (максимум 50k). Потребує реального запуску з `STEAM_API_KEY`.

**`IUserReviewsService/GetAppReviews`** (…/doc/webapi/IUserReviewsService). Ключ не потрібен. Фактичні результати матриці параметрів на 12 якірних іграх (`outputs/probe/probe_summary.json`):

| Параметр | Значення за замовчуванням / варіант | Наш вибір | Фактичний ефект у probe (медіана відношення до baseline) |
|---|---|---|---|
| `languages` | `english_only` (лише англійська) | `["all"]` | `0.444` (англійська містить лише ~44 % відгуків) |
| `purchase_type` | `0` (лише покупки у Steam) | `1` (усі покупки) | `0.761` (~24 % відгуків — ключі/поза Steam) |
| `filter_offtopic_activity` | `false` (включити off-topic) | `true` (основний) | `1.000` (на 12 якорях збігається) |
| `review_type` | `0` (All) | `0` | обов'язково для `query_summary` |
| `filter` | `0` (Helpful) / `2` (Updated) | `1` (Recent) | `1.000` (підсумки інваріантні до `filter`) |
| `num_per_page` | `0` | `0` | **фактично повертає `20` об'єктів `reviews`**, але парсер відкидає їх у пам'яті, зберігаючи лише `query_summary` |

**`ISteamUserStats`** (…/doc/webapi/ISteamUserStats). `GetNumberOfCurrentPlayers/v1` повертає `response$player_count` (integer) і `response$result` (integer). `GetGlobalAchievementPercentagesForApp/v2` повертає `percent` як рядок (`string`), що коректно приводиться до числа у `R/steam_achievements.R`.

**Умови використання Steam Web API** (steamcommunity.com/dev/apiterms). Ліміт — 100 000 викликів Steam Web API на добу. У нашому коді діє жорсткий добовий ліміт `max_requests_per_day = 90000` у `http_state.json`, що зберігається між запусками.

## 3. Що **не** задокументовано і як із цим поводимось

| Невідоме | Поведінка в проєкті |
|---|---|
| Точний ліміт частоти `appdetails` та анонімного `GetAppReviews` | Консервативний інтервал `1,6 с` між запитами до кожного джерела; адаптивне сповільнення після HTTP 429; повага до `Retry-After` із персистентним `http_state.json`; circuit breaker. На 150 запитах probe жодного 429 не зафіксовано; остаточну швидкість виміряє пілот на 1 000 іграх. |
| Стабільність `appdetails` | Білий список полів, `schema_error` не є назавжди термінальним (`P1-05`), `fields_present` у кожному записі. На 12 якорях у 1 із 8 платних ігор відсутній `price_overview` (`share_present = 0.875`) — коректно обробляється як `paid_no_price` (`NA`). |
| Формат `release_date$date` | У US-локалі (`cc=us&l=english`) реальні ігри повертають `Mon DD, YYYY` (`"Aug 21, 2012"`). Підтримку додано в `R/cleaning.R` (`P1-06`). |

## 4. Правила використання даних

- Збираємо **рівень гри**, не рівень користувача. Відповіді відгуків відкидаються в пам'яті до `query_summary`.
- Зберігаємо структуровані факти (ціна, жанр, лічильники), без описів, скриншотів чи відео.
- Сирі й оброблені дані (`data/`) у git не потрапляють (`.gitignore`).

## 5. Перевірка на Windows

- Виконано на Windows (R 4.6.1, UTF-8 локаль, `httr2 1.3.0`): `check_environment.R` (без `STEAM_API_KEY`), `run_tests.R` (усі mock і статистичні тести), `probe_api.R` проти реальних хостів Steam (`outputs/probe/`).
