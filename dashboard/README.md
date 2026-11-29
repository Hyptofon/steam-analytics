# STEAM INTELLIGENCE PLATFORM (`dashboard/`)

Shiny + `bslib` + `Plotly` + `DT` аналітична платформа проєкту `STEAM ANALYTICS`.

## Швидкий запуск

З кореня проєкту `E:\steam-analytics`:

```powershell
.\scripts\run.ps1 --stage=dashboard
```

Або безпосередньо в R:

```powershell
Rscript scripts/steam_analytics.R --stage=dashboard
```

## Простори застосунку

- **Market Overview** — макро-аналітика та фільтри зафіксованої дослідницької вибірки (`10 000` ігор, read-only).
- **Game Explorer** — пошук довільних ігор Steam за назвою, `AppID` або Steam URL, пагінація та вибір ігор для аналізу/порівняння.
- **Game Intelligence** — детальний профіль гри (`Overview`, `Players`, `Prices`, `Reviews`, `Events`, `Market Benchmark`).
- **Comparison Lab** — мультиігрове порівняння (`2–5` ігор, абсолютні криві / індекс `100` / фасети, детерміноване резюме).
- **Research Lab** — опубліковане університетське дослідження (`snapshot_20261128_a7799fb0`, `20261128T195336Z_d3a272`, протокол `v1.0.2`).

## Зовнішні провайдери та ключі

- Без ключів працюють усі модулі на базі опублікованого research bundle та резервний Steam API (поточний профіль гри).
- Для повних історій цін, гравців, відгуків, PICS-подій і глобального пошуку використовується **Steam Index API v1** (`STEAM_INDEX_API_KEY` у `.Renviron`, ніколи не додається у Git).
- Інтерфейс дотримується атрибуції `"Data from Steam Index"` (<https://steamidx.com>) і кешує відповіді локально в `outputs/cache/intelligence/` (ігнорується `.gitignore`).

Детальна архітектура описана в [`docs/DASHBOARD_V2.md`](../docs/DASHBOARD_V2.md).
