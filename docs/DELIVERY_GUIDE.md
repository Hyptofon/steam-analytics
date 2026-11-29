# Інструкція для перевірки та здачі дослідження (Delivery Guide)

Цей документ описує структуру фінального комплекту матеріалів проєкту **STEAM ANALYTICS** (`Войтюк Назарій Ігорович · група КН-41`), що саме відкривати для перегляду результатів та як відтворити дослідження локально без звернень до Steam API.

## 1. Що відкривати для перегляду дослідження

| Артефакт | Локальний шлях у проєкті | Призначення |
|---|---|---|
| **Фінальний науковий звіт (HTML)** | `reports/Report.html` (копія із запечатаного `outputs/research/snapshot_20261128_a7799fb0/<run_id>/report/Report.html`) | Повний автономний Quarto-звіт з інтерактивними таблицями, графіками, літературою, обмеженнями та висновками |
| **Фінальна презентація (Reveal.js HTML)** | `presentation/presentation.html` (рендериться з `presentation/presentation.qmd` із `embed-resources: true`) | Автономна 12-слайдова презентація + 10 резервних слайдів зі speaker notes |
| **Сценарій доповіді для захисту** | `presentation/defense_notes.md` | Зв'язний текст ≈ 12-хвилинного усного виступу, узгоджений зі speaker notes слайдів |
| **Банк запитань і термінів для захисту** | `presentation/defense_qa.md` | Детальні відповіді на 30+ типових запитань викладача + словник статистичних термінів |
| **Канонічні ноутбуки (`00–05`)** | `notebooks/00_data_collection.ipynb` … `notebooks/05_robustness.ipynb` | Вихідний дослідницький код у 6 послідовних етапах (`IRkernel`) |
| **Виконані ноутбуки (`executed_notebooks`)** | `outputs/research/snapshot_20261128_a7799fb0/<run_id>/executed_notebooks/*.ipynb` | Ноутбуки з реальними збереженими виводами й графіками (`NOTEBOOKS_COMPLETED`) |
| **Інтерактивний Dashboard V2** | `dashboard/app.R` (`--stage=dashboard`) | **STEAM INTELLIGENCE PLATFORM**: `Market Overview`, `Game Explorer`, `Game Intelligence`, `Comparison Lab`, `Research Lab` (читає `outputs/published_research.json` read-only + Steam Index / Steam API on-demand) |
| **Незалежний перерахунок чисел** | `outputs/metadata/independent_verification.csv` | Машинозчитувана звірка (167 перевірок) за першоджерелом без функцій pipeline |
| **Реєстр чисел презентації** | `outputs/metadata/presentation_sources.csv` | Трасування кожного числа презентації до конкретного файлу, ключа і `analysis_run_id` |
| **Паспорт опублікованого запуску** | `outputs/published_research.json` і `<research_dir>/analysis_manifest.json` | SHA-256 хеші всіх таблиць, ноутбуків, звіту та зв'язок зі snapshot |

## 2. Що запускати для перевірки та відтворення (PowerShell, з `E:\steam-analytics`)

Повторні запити до Steam API **не потрібні** — весь аналіз виконується на запечатаному snapshot:

```powershell
# Перевірка середовища, замка протоколу v1.0.2 та Quarto/IRkernel
.\scripts\run.ps1 --stage=doctor

# Перевірка цілісності запечатаного snapshot (SHA-256)
Rscript scripts/verify_snapshot.R --snapshot=data/snapshots/snapshot_20261128_a7799fb0

# Запуск повного модуля автотестів (testthat)
Rscript scripts/run_tests.R

# Незалежна числова перевірка опублікованого запуску
Rscript scripts/verify_empirical_results.R

# Інтерактивний веб-дашборд
.\scripts\run.ps1 --stage=dashboard
```

Якщо потрібно повторно виконати весь конвеєр аналізу й генерації матеріалів з нуля на наявному snapshot:

```powershell
.\scripts\run.ps1 --stage=analyze --snapshot=data/snapshots/snapshot_20261128_a7799fb0
.\scripts\run.ps1 --stage=render --analysis-dir=outputs/research/snapshot_20261128_a7799fb0/<новий_run_id>
```

## 3. Що НЕ входить у публічний Git-репозиторій

- **`.Renviron` та API-ключі:** містять персональний `STEAM_API_KEY`; виключені через `.gitignore`.
- **`data/raw/` і `data/snapshots/`:** вихідні й запечатані файли даних Steam передаються для академічного оцінювання лише локально/приватно згідно з умовами використання Steam Web API ([`docs/DATA_PROVENANCE.md`](DATA_PROVENANCE.md)).
- **Великі згенеровані HTML (`reports/Report.html`, `presentation/presentation.html`) і локальні логи:** відтворюються локально однією командою `--stage=render` / `quarto render`.
