# Модуль фінальної презентації (`STEAM / BEYOND THE NUMBERS`)

- [`presentation_metrics.R`](presentation_metrics.R) — завантаження одного перевіреного research bundle (`verify_snapshot_chain = TRUE`, `require_posthoc = TRUE`), динамічний розрахунок метрик без хардкоду, формування `outputs/metadata/presentation_sources.csv` та `outputs/metadata/presentation_manifest.json`.
- [`presentation_charts.R`](presentation_charts.R) — генерація пояснювальних SVG/PNG візуалізацій (`STEAM / BEYOND THE NUMBERS`) із природними підписами осей без технічного жаргону.
- [`defense_script_source.R`](defense_script_source.R) — єдине джерело тексту доповіді для [`defense_notes.md`](defense_notes.md) та speaker notes (`::: {.notes}`).
- [`presentation.qmd`](presentation.qmd) — композиція 16 основних та 14 резервних слайдів (`Reveal.js 1280×720`, `embed-resources: true`, офлайн).
- [`theme.css`](theme.css), [`motion.css`](motion.css), [`presentation.js`](presentation.js) — дизайн-токени, контрольована анімація (`prefers-reduced-motion`) та інтерактивні перемикачі без зовнішніх бібліотек.
