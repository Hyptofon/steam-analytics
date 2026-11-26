# Доступність джерел даних Steam (M1)

Дата перевірки документації: **2026-11-26**. Сторінки відкривалися інструментом веб-читання, який повертає відповіді на цільові запитання до тексту (цитати нижче — короткі й дослівні там, де в лапках).

## 0. Головне

| Питання | Відповідь |
|---|---|
| Чи виконувався **реальний запит** до Steam? | **Ні.** З мережі виконавця Steam недоступний (проксі відповідає HTTP 403 на CONNECT). Це обмеження середовища, а не відповідь Steam. |
| Чи відомий статус WORKING / LIMITED / UNAVAILABLE кожного джерела? | **Ні — `NOT_VERIFIED`** до запуску `scripts/probe_api.R` на комп'ютері користувача (шлюз G1). |
| Що відомо точно? | Лише те, що написано в документації нижче (з датою), і те, що перевірено тестами на локальному mock-сервері (це перевірка **нашого коду**, не Steam). |
| Що **не** задокументовано | `appdetails` (неофіційний endpoint) і його ліміт; форма відповіді `GetAppList`; поведінка `num_per_page=0`. Вони позначені «перевірити probe». |

## 1. Джерела

| Джерело | Endpoint | Ключ | Задокументовано? | Що беремо | Статус за документацією | Статус реальним запитом |
|---|---|---|---|---|---|---|
| Каталог AppID | `IStoreService/GetAppList/v1/` | **так** («Any web API key») | так, форма відповіді — ні | список AppID типу «game» | офіційний, не застарілий | `NOT_VERIFIED` |
| Деталі гри | `store.steampowered.com/api/appdetails` | ні | **ні** (неофіційний) | ціна, жанри, категорії, дата, платформи (білий список) | без гарантій стабільності | `NOT_VERIFIED` |
| Відгуки (основний) | `IUserReviewsService/GetAppReviews/v1/` | ні | так | `query_summary`: позитивні, негативні, всього | офіційний | `NOT_VERIFIED` |
| Відгуки (контрольний) | `store.steampowered.com/appreviews/<appid>?json=1` | ні | позначено **deprecated** | порівняння з основним | застарілий | `NOT_VERIFIED` |
| Гравці онлайн | `ISteamUserStats/GetNumberOfCurrentPlayers/v1/` | ні | параметри так, відповідь — ні | `player_count` на момент запиту | офіційний | `NOT_VERIFIED` |
| Досягнення | `ISteamUserStats/GetGlobalAchievementPercentagesForApp/v2/` | ні | параметри так, відповідь — ні | лише кількість; **необов'язкове** | офіційний | `NOT_VERIFIED` |

## 2. Що саме сказано в документації

**`IStoreService/GetAppList`** (partner.steamgames.com/doc/webapi/IStoreService).
Приклад URL: `GET https://partner.steam-api.com/IStoreService/GetAppList/v1/`; параметр `key` обов'язковий. Параметри: `include_games` (за замовчуванням увімкнено), `include_dlc`, `include_software`, `include_videos`, `include_hardware`, `last_appid` («for pagination»), `max_results` (за замовчуванням 10k, **максимум 50k**), `if_modified_since`, `have_description_language`. Формальної схеми відповіді сторінка не дає; згадує `last_modified` і `price_change_number`. Поля `apps`, `have_more_results`, `last_appid` у відповіді — з практики, **не з документації**: розбір у `R/steam_catalog.R` суворий і зупиняється при зміні структури.
*Наслідок:* документація називає хост `partner.steam-api.com`, а ми за замовчуванням використовуємо `api.steampowered.com`. Probe пробує основний хост, а потім альтернативний і записує, який спрацював.

**`IUserReviewsService/GetAppReviews`** (…/doc/webapi/IUserReviewsService). Ключ не потрібен: «This method does not require a key, and anonymous responses may be cached for up to 10 minutes». Параметри та **значення за замовчуванням, які змінюють підрахунок**:

| Параметр | Значення за замовчуванням за документацією | Наш вибір (і чому) |
|---|---|---|
| `languages` | порожньо = лише англійська; `"all"` = усі | `["all"]` — інакше втрачається значна частка відгуків (Lin 2019: 36 % не англійською) |
| `purchase_type` | 0 = лише покупки у Steam; 1 = усі | 1 (усі) — нас цікавить загальна кількість оцінок, а не лише покупців у Steam; варіант 0 — перевірка чутливості |
| `filter_offtopic_activity` | «By default, off-topic reviews (aka "Review Bombs") are filtered out» | лишаємо `true` (основний); варіант `false` — перевірка чутливості |
| `review_type` | 0 = усі | 0: підсумкові поля повертаються «only when `review_type` is All» |
| `filter` | Helpful (0), «widens `day_range` until it finds results» | 1 (Recent): без `day_range`; чи не залежить підсумок від фільтра, перевіряє probe |
| `num_per_page` | 20, максимум 100 | 0 (потрібні лише агрегати); чи повертає 0 порожній масив відгуків — перевіряє probe |

`query_summary` містить `num_reviews`, `review_score`, `review_score_desc`, `total_positive`, `total_negative`, `total_reviews`, лише на першій сторінці. Старий `store.steampowered.com/appreviews/<appid>?json=1` у документації позначено як `deprecated`; лишаємо його лише як контрольний варіант.

**`ISteamUserStats`** (…/doc/webapi/ISteamUserStats). `GetNumberOfCurrentPlayers/v1`: параметр `appid` (обов'язковий), ключ у списку параметрів немає. `GetGlobalAchievementPercentagesForApp/v2`: параметр `gameid`. Описів полів відповіді сторінка не містить: `player_count`/`result` — форма з практики, перевіряється probe.

**Умови використання Steam Web API** (steamcommunity.com/dev/apiterms). «You are limited to one hundred thousand (100,000) calls to the Steam Web API per day.» Ліцензія дозволяє розповсюджувати Steam Data «to end users for their personal use via your Application»; «You will only retrieve Steam Data about a Steam end user as requested by the end user». Сторінка не згадує кешування й комерційне використання; Valve може «suspend or terminate» доступ (розд. 11).

## 3. Що **не** задокументовано і як із цим поводимось

| Невідоме | Поведінка в проєкті |
|---|---|
| Ліміт частоти `appdetails` та анонімного `GetAppReviews` | Консервативний інтервал 1,6 с між запитами до кожного джерела (config); адаптивне сповільнення після HTTP 429; повага до `Retry-After`; circuit breaker після серій відмов. У спільноті поширені оцінки (порядку 200 запитів за 5 хв для `appdetails`); **їх джерела не перевірено, тому як факт не використовуються**. Остаточна оцінка — з probe і пілоту. |
| Стабільність `appdetails` | Білий список полів, розбір із перевіркою структури (`schema_error`), `fields_present` у кожному записі, зупинка після серії `schema_error`. |
| Чи повертає `num_per_page=0` порожній масив відгуків | Відповідь розбирається в пам'яті; зберігається лише `query_summary`. Якщо відгуки повертаються, вони відкидаються, а probe фіксує цей факт. |
| Кеш анонімних відповідей до 10 хв | `total_reviews` може відставати до 10 хв — для кумулятивного показника це не суттєво; записуємо `collected_at_utc`. |

## 4. Правила використання даних

- Збираємо **рівень гри**, не рівень користувача. Відповіді відгуків можуть містити об'єкти авторів: вони не записуються на диск (проєкція до `query_summary`).
- Зберігаємо структуровані факти (ціна, жанр, лічильники), а не описи, скриншоти чи відео магазину.
- Умови Web API дозволяють розповсюдження даних «end users … via your Application» — публічне викладання сирого набору даних **не гарантовано дозволене**. Тому репозиторій містить код, документацію та агреговані таблиці; сирі й обробні дані (`data/`) у git не потрапляють. Остаточна політика публікації — `docs/DATA_PROVENANCE.md` після збору.
- Бюджет: основний збір ≈ 13 000 appdetails + ≈ 10 000 reviews + ≈ 10 000 players. До `api.steampowered.com` йде лише частина (reviews, players, каталог ≈ 20 000), що значно нижче 100 000 на добу.

## 5. Що перевіряє `scripts/probe_api.R`

1. Каталог: основний і альтернативний хост; `input_json` проти звичайних параметрів; пагінація; кількість записів.
2. ≈ 100 AppID (12 якірних + 88 випадкових із каталогу, seed у config): `appdetails`, відгуки (service), гравці.
3. Порівняння `service` і `legacy` для ≈ 30 ігор (збіг підсумків у межах 1 % або 5 відгуків).
4. Вплив параметрів на `total_reviews` для ≈ 12 ігор: лише англійська, лише покупки Steam, з off-topic, `filter` Helpful/Updated.
5. Наявність полів (`probe_fields.csv`), у т. ч. ціна лише для платних ігор, непорожні жанри/категорії, розбір року випуску, очікувана валюта.
6. Покриття вибірки: безкоштовні/платні, роки, діапазони відгуків, тег Indie — і перелік відсутніх категорій.
7. Швидкість: медіана та p95 затримки, кількість 429, значення `Retry-After`.
8. Структура відповідей — лише назви полів і типи значень (`probe_structure.json`).

**Правило вердиктів** (пороги в config): `WORKING` — ≥ 90 % запитів отримали коректну JSON-відповідь, ≥ 50 % (для appdetails; ≥ 80 % для відгуків, ≥ 60 % для гравців) — з даними, `schema_error` ≤ 5 %; `LIMITED` — ≥ 50 % коректних відповідей; інакше `UNAVAILABLE`. Для `appdetails` «без даних» (`success=false`) — нормальна відповідь, а не помилка.

Після probe рішення записуються в `config/collection.yml` (`reviews.endpoint_kind`, `catalog.param_style`, інтервали) окремим комітом, а таблиця у §1 оновлюється реальними статусами.

## 6. Що перевірено в середовищі виконавця

| Перевірка | Результат |
|---|---|
| Тести на локальному mock-сервері (синтетичні відповіді): 429 із `Retry-After`, 5xx, 403, 404, битий JSON, мережева помилка, бюджет, breaker, відсутність ключа в логах, probe | пройдено (результат — `docs/VALIDATION.md`) |
| Запуск probe проти справжніх хостів Steam із мережі виконавця | усі запити — мережева помилка (проксі); скрипт не падає, зупиняється breaker-ом, усі джерела `UNAVAILABLE`, ключ у виходах відсутній. **Це не статус Steam.** |
| Запуск на Windows | **не виконувався** |
