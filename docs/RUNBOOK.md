# Інструкція запуску (Windows, PowerShell)

Усі команди виконуються з **кореня проєкту** (`E:\steam-analytics`). Скрипт `scripts/run.ps1` автоматично знаходить `Rscript.exe` (навіть якщо R не додано до `PATH`) та передає керування в єдину точку входу `scripts/steam_analytics.R`.

## 1. Автономне відтворення на вже зібраному snapshot (без запитів до Steam API)

```powershell
# 1. Діагностика R, пакетів, Quarto, Python nbclient+IRkernel, протоколу v1.0.2 і snapshot
.\scripts\run.ps1 --stage=doctor

# 2. Перевірка SHA-256 контрольних сум запечатаного snapshot
Rscript scripts/verify_snapshot.R --snapshot=data/snapshots/snapshot_20261128_a7799fb0

# 3. Запуск статистичного аналізу + виконання копій Notebook 00..05 у чистому ядрі R
.\scripts\run.ps1 --stage=analyze --snapshot=data/snapshots/snapshot_20261128_a7799fb0

# 4. Рендеринг звіту Quarto Report.html, презентації Reveal.js (якщо є) та публікація bundle
.\scripts\run.ps1 --stage=render --analysis-dir=outputs/research/snapshot_20261128_a7799fb0/<analysis_run_id>

# 5. Незалежна числова перевірка всіх первинних показників (створює outputs/metadata/independent_verification.csv)
Rscript scripts/verify_empirical_results.R

# 6. Запуск інтерактивного Dashboard V2 (STEAM INTELLIGENCE PLATFORM; research bundle — read-only, актуальні ігри — через Steam Index / Steam API)
.\scripts\run.ps1 --stage=dashboard
```

Для окремого ручного рендерингу презентації Reveal.js (після `--stage=render`):

```powershell
quarto render presentation/presentation.qmd
```

## 2. Повний цикл збору нових даних Steam (потребує `STEAM_API_KEY`)

```powershell
Copy-Item .Renviron.example .Renviron   # вставте 32-символьний ключ без лапок і пробілів
.\scripts\run.ps1 --stage=probe
.\scripts\run.ps1 --stage=collect --max-minutes=240
```

`.Renviron` ігнорується Git (`.gitignore`). Ніколи не вставляйте ключ у чат, коміти або звіти.

## 3. Низькорівневі скрипти та перевірки

- `Rscript scripts/check_environment.R` — діагностика R і пакетів
- `Rscript scripts/run_tests.R` — усі тести `testthat` (`91` тест, `496` перевірок)
- `Rscript scripts/verify_empirical_results.R` — незалежний перерахунок емпіричних результатів
- `Rscript scripts/recheck_collection.R --collection=main` — пост-збірна перевірка валідності сирого збору
- `Rscript scripts/verify_snapshot.R --snapshot=data/snapshots/<id>` — перевірка SHA-256 snapshot
- `Rscript scripts/run_analysis.R` — ізольований розрахунок таблиць (`STATS_COMPLETED`)
- `Rscript scripts/execute_notebooks.R` — ізольоване виконання копій `notebooks/00..05.ipynb` (`NOTEBOOKS_COMPLETED`)
- `Rscript scripts/run_e2e_qa.R` — канонічний відтворюваний E2E прогін у тестовому режимі
