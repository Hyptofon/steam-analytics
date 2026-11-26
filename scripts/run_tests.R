# Запуск усіх тестів: Rscript scripts/run_tests.R
source(file.path("R", "load_all.R"))
res <- testthat::test_dir(file.path(project_root(), "tests", "testthat"), reporter = "summary", stop_on_failure = FALSE)
df <- as.data.frame(res)
cat(sprintf("\nТестів: %d, перевірок: %d, помилок: %d, пропущено: %d, попереджень: %d\n",
            nrow(df), sum(df$nb), sum(df$failed) + sum(df$error), sum(df$skipped), sum(df$warning)))
quit(status = if (sum(df$failed) + sum(df$error) > 0) 1L else 0L)
