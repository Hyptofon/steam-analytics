# Модуль фінальної презентації (`STEAM / BEYOND THE NUMBERS`)

- [`presentation_metrics.R`](presentation_metrics.R) — завантаження одного перевіреного research bundle (`verify_snapshot_chain = TRUE`, `require_posthoc = TRUE`), динамічний розрахунок метрик без хардкоду, формування `outputs/metadata/presentation_sources.csv` та `outputs/metadata/presentation_manifest.json`.
- [`presentation_charts.R`](presentation_charts.R) — генерація інтерактивних R Plotly візуалізацій для основної колоди та статичних резервних графіків (`b01–b06`) із природними підписами осей без технічного жаргону.
- [`defense_script_source.R`](defense_script_source.R) — єдине джерело тексту доповіді для [`defense_notes.md`](defense_notes.md) та speaker notes (`::: {.notes}` для `S01–S14` і `B01–B08`).
- [`presentation.qmd`](presentation.qmd) — композиція `14` основних (`S01–S14`) + `8` резервних (`B01–B08`) слайдів (`Reveal.js 1280×720`, `embed-resources: true`, локальний MathJax, офлайн).
- [`assets/mathjax/tex-svg-full.js`](assets/mathjax/tex-svg-full.js) та [`assets/mathjax/LICENSE`](assets/mathjax/LICENSE) — вендорений офлайн-пакет MathJax v3 (із `mhchemParser 4.1.1`) під ліцензією Apache-2.0.
- [`theme.css`](theme.css), [`motion.css`](motion.css), [`presentation.js`](presentation.js) — дизайн-токени 8 макетів, гнучкий вертикальний баланс, автоматична анімація без `.fragment` затримок (`prefers-reduced-motion`) та бар'єр лінійного переходу в резерв (`data-slide-role`).
