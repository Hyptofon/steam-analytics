# Інструкція для перевірки та здачі дослідження (Delivery Guide)

Цей документ описує структуру фінального комплекту матеріалів проєкту **STEAM ANALYTICS** (`Войтюк Назарій Васильович · група КН-41`), що саме відкривати для перегляду результатів та як відтворити дослідження локально без звернень до Steam API.

## 1. Що відкривати для перегляду дослідження

| Артефакт | Локальний шлях у проєкті | Призначення |
|---|---|---|
| **Фінальний науковий звіт (HTML)** | `reports/Report.html` (рендериться з `reports/report.qmd` у режимі read-only проти опублікованого `20261128T195336Z_d3a272`) | Повний автономний Quarto-звіт з інтерактивними таблицями, графіками, 9 перевіреними джерелами, обмеженнями та висновками |
| **Фінальна презентація (Reveal.js HTML)** | `presentation/presentation.html` (рендериться з `presentation/presentation.qmd` із `embed-resources: true` та локальним MathJax) | Автономна 14-слайдова основна презентація + 8 резервних слайдів (`R Plotly` + speaker notes) |
| **Сценарій доповіді для захисту** | `presentation/defense_notes.md` | Зв'язний текст ≈ 12.4-хвилинного усного виступу (`745` с планово), узгоджений зі speaker notes слайдів `S01–S14` та резерву `B01–B08` |
| **Банк запитань і термінів для захисту** | `presentation/defense_qa.md` | Детальні відповіді на 30 запитань викладача, прив'язані до слайдів `S01–S14` та `B01–B08` |
| **Канонічні ноутбуки (`00–05`)** | `notebooks/00_data_collection.ipynb` … `notebooks/05_robustness.ipynb` | Вихідний дослідницький код у 6 послідовних етапах (`IRkernel`, динамічні підсумки без хардкоду) |
| **Виконані ноутбуки (`executed_notebooks`)** | `outputs/delivery/executed_notebooks/*.ipynb` (плюс запечатана копія в `outputs/research/snapshot_20261128_a7799fb0/20261128T195336Z_d3a272/executed_notebooks/`) | Ноутбуки з реальними збереженими виводами й графіками (`NOTEBOOKS_COMPLETED`, виконані у read-only режимі) |
| **Інтерактивний Dashboard V2** | `dashboard/app.R` (`--stage=dashboard`) | **STEAM INTELLIGENCE PLATFORM**: `Market Overview`, `Game Explorer`, `Game Intelligence`, `Comparison Lab` (читає `outputs/published_research.json` read-only + Steam Index / Steam API on-demand) |
| **Незалежний перерахунок чисел** | `outputs/metadata/independent_verification.csv` | Машинозчитувана звірка (256 перевірок, `238` числових `max diff 2.22e-16`) за першоджерелом без функцій pipeline |
| **Реєстр чисел презентації** | `outputs/metadata/presentation_sources.csv` | 12-колонкове трасування кожного числа презентації (слайди `S01–S14` і `B01–B08`) до конкретного файлу, ключа і `analysis_run_id` |
| **Паспорт опублікованого запуску та доставки** | `outputs/published_research.json`, `outputs/metadata/presentation_manifest.json`, `outputs/metadata/delivery_manifest.json` | SHA-256 хеші всіх таблиць, ноутбуків, звіту, презентації та підтвердження незмінності запечатаного snapshot |

## 2. Що запускати для перевірки та відтворення (PowerShell, із кореня проєкту)

Повторні запити до Steam API **не потрібні** — весь аналіз виконується на запечатаному snapshot:

```powershell
# Перевірка середовища, замка протоколу v1.0.2 та Quarto/IRkernel
.\scripts\run.ps1 --stage=doctor

# Перевірка цілісності запечатаного snapshot (SHA-256)
Rscript scripts/verify_snapshot.R --snapshot=data/snapshots/snapshot_20261128_a7799fb0

# Запуск цільових тестів фінальної релізної презентації та provenance (або повного набору: Rscript scripts/run_tests.R)
Rscript -e "testthat::test_file('tests/testthat/test-v2-audit-and-presentation.R')"

# Незалежна числова перевірка опублікованого запуску (256 перевірок)
Rscript scripts/verify_empirical_results.R

# Повторне автономне виконання 6 ноутбуків без зміни запечатаного bundle
Rscript scripts/execute_notebooks.R --read-only-bundle --snapshot=data/snapshots/snapshot_20261128_a7799fb0 --analysis-dir=outputs/research/snapshot_20261128_a7799fb0/20261128T195336Z_d3a272 --out-dir=outputs/delivery/executed_notebooks

# Повторний read-only рендеринг фінальних HTML (Report + Presentation)
quarto render reports/report.qmd --output Report.html
quarto render presentation/presentation.qmd

# Інтерактивний веб-дашборд
.\scripts\run.ps1 --stage=dashboard
```

Якщо потрібно створити **новий** окремий дослідницький запуск на наявному snapshot (поза запечатаним релізним bundle):

```powershell
.\scripts\run.ps1 --stage=analyze --snapshot=data/snapshots/snapshot_20261128_a7799fb0
.\scripts\run.ps1 --stage=render --analysis-dir=outputs/research/snapshot_20261128_a7799fb0/<новий_run_id>
```

## 3. Що НЕ входить у публічний Git-репозиторій

- **`.Renviron` та API-ключі:** містять персональний `STEAM_API_KEY`; виключені через `.gitignore`.
- **`data/raw/` і `data/snapshots/`:** вихідні й запечатані файли даних Steam передаються для академічного оцінювання лише локально/приватно згідно з умовами використання Steam Web API ([`docs/DATA_PROVENANCE.md`](DATA_PROVENANCE.md)).
- **Великі згенеровані HTML (`reports/Report.html`, `presentation/presentation.html`) і локальні логи:** відтворюються локально однією командою `--stage=render` / `quarto render`.
