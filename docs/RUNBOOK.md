# Інструкція запуску (Windows, PowerShell)

Усі команди виконуються з **кореня репозиторію** (відносні шляхи, без прив'язки до конкретного диска на кшталт `E:\`). Скрипт `scripts/run.ps1` автоматично знаходить `Rscript.exe` (навіть якщо R не додано до `PATH`) та передає керування в єдину точку входу `scripts/steam_analytics.R`.

> Примітка щодо `renv`: проєкт містить `renv.lock` (`142` пакети), але навмисно не містить `.Rprofile` автоактивації. За потреби повного відтворення бібліотек на новій машині вручну виконайте `Rscript -e "renv::restore()"` перед першим запуском.

## 1. Автономне відтворення на вже зібраному snapshot (без запитів до Steam API)

Для повторного рендерингу доставки **без перезапису** запечатаного опублікованого bundle (`20261128T195336Z_d3a272`):

```powershell
# 1. Діагностика R, пакетів, Quarto, Python nbclient+IRkernel, протоколу v1.0.2 і snapshot
.\scripts\run.ps1 --stage=doctor

# 2. Перевірка SHA-256 контрольних сум запечатаного snapshot
Rscript scripts/verify_snapshot.R --snapshot=data/snapshots/snapshot_20261128_a7799fb0

# 3. Незалежна числова перевірка всіх 256 первинних показників (outputs/metadata/independent_verification.csv)
Rscript scripts/verify_empirical_results.R

# 4. Повторне виконання копій 6 ноутбуків у нову порожню підпапку (read-only поверх запечатаного bundle; не перезаписує outputs/delivery/executed_notebooks/)
Rscript scripts/execute_notebooks.R --read-only-bundle --snapshot=data/snapshots/snapshot_20261128_a7799fb0 --analysis-dir=outputs/research/snapshot_20261128_a7799fb0/20261128T195336Z_d3a272 --out-dir=outputs/delivery/repro_run

# 5. Окремий read-only рендеринг Quarto-звіту Report.html і Reveal.js презентації
quarto render reports/report.qmd
quarto render presentation/presentation.qmd

# 6. Запуск інтерактивного Dashboard V2 (STEAM INTELLIGENCE PLATFORM; research bundle — read-only, актуальні ігри — через Steam Index / Steam API)
.\scripts\run.ps1 --stage=dashboard
```

*(Лише якщо потрібно створити **новий** дослідницький запуск із нуля поверх того самого snapshot: `.\scripts\run.ps1 --stage=analyze --snapshot=data/snapshots/snapshot_20261128_a7799fb0` та `.\scripts\run.ps1 --stage=render --analysis-dir=outputs/research/snapshot_20261128_a7799fb0/<analysis_run_id>`.)*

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
