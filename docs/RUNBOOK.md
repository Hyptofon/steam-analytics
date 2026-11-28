# Інструкція запуску (Windows, PowerShell)

Усі команди виконуються з **кореня проєкту** (`e:\steam-analytics`). Скрипт `scripts/run.ps1` автоматично знаходить `Rscript.exe` (навіть якщо R не додано до `PATH`) та передає керування в єдину точку входу `scripts/steam_analytics.R`.

## 1. Єдиний інтерфейс запуску

```powershell
# 1. Перевірка середовища (R, пакети, Quarto, STEAM_API_KEY, протокол, snapshot)
.\scripts\run.ps1 --stage=doctor

# 2. Реальна перевірка API (з ключем перевіряє також каталог + 88 випадкових ігор)
.\scripts\run.ps1 --stage=probe

# 3. Поетапний збір із resume: каталог -> пілот (1 000) -> огляд пілоту -> основний збір -> snapshot
.\scripts\run.ps1 --stage=collect --max-minutes=240

# 4. Повний статистичний аналіз і ізольовані Notebook 00-05 (створює candidate run NOTEBOOKS_COMPLETED; --only-stats не публікує)
.\scripts\run.ps1 --stage=analyze

# 5. Рендеринг звіту Quarto та публікація в outputs/published_research.json після перевірки повного циклу
.\scripts\run.ps1 --stage=render --analysis-dir=outputs/research/<snapshot_id>/<analysis_run_id>

# (Альтернативно: явна публікація candidate run після завершених Notebook і згенерованого HTML-звіту)
.\scripts\run.ps1 --stage=publish --analysis-dir=outputs/research/<snapshot_id>/<analysis_run_id>

# 6. Запуск інтерактивного Shiny Dashboard (Research Mode читає виключно published_research.json)
.\scripts\run.ps1 --stage=dashboard
```

## 2. Налаштування ключа `STEAM_API_KEY` (потрібно для каталогу)

1. Отримайте ключ на <https://steamcommunity.com/dev/apikey> (потрібен акаунт Steam; домен будь-який, наприклад `localhost`).
2. Скопіюйте шаблон і вставте ключ (32 шістнадцяткові символи без лапок і пробілів):

```powershell
Copy-Item .Renviron.example .Renviron
notepad .Renviron
```

`.Renviron` ігнорується Git (`.gitignore`). Ніколи не вставляйте ключ у чат, коміти або звіти.

## 3. Низькорівневі скрипти (збережено для ручного контролю)

- `Rscript scripts/check_environment.R` — діагностика R і пакетів
- `Rscript scripts/run_tests.R` — усі тести `testthat`
- `Rscript scripts/probe_api.R [--quick]` — зондування API
- `Rscript scripts/collect_catalog.R` — фіксація каталогу й перестановки
- `Rscript scripts/collect_games.R --stage=pilot|main [--retry-schema] [--retry-forbidden]` — збір із resume
- `Rscript scripts/review_pilot.R` — технічний звіт пілоту
- `Rscript scripts/create_snapshot.R` — запечатування snapshot
- `Rscript scripts/recheck_collection.R` — пост-збірна перевірка суворої валідності (`coming_soon = FALSE`) і план детермінованого дозбору
- `Rscript scripts/verify_snapshot.R data/snapshots/<id>` — перевірка SHA-256
- `Rscript scripts/run_analysis.R` — ізольований розрахунок таблиць (`STATS_COMPLETED`, без оновлення `published_research.json`)
- `Rscript scripts/execute_notebooks.R` — ізольоване виконання копій `notebooks/00..05.ipynb` (`NOTEBOOKS_COMPLETED`, без зміни вихідних `.ipynb`)
- `Rscript scripts/run_e2e_qa.R` — канонічний відтворюваний E2E прогін у тимчасову або передану через `--out-dir=` директорію
