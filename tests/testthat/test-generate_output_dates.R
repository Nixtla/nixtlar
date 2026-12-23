test_that(".generate_output_dates skips weekends for freq = 'B' in non-English locales", {
  old_locale <- Sys.getlocale("LC_TIME")
  on.exit(Sys.setlocale("LC_TIME", old_locale), add = TRUE)

  candidates <- c("de_DE.UTF-8", "de_DE.utf8", "German_Germany.utf8", "German")
  locale_set <- FALSE
  for (loc in candidates) {
    res <- suppressWarnings(Sys.setlocale("LC_TIME", loc))
    if (!is.na(res) && nzchar(res)) {
      locale_set <- TRUE
      break
    }
  }
  skip_if(!locale_set, "German locale not available")

  # Start on Friday 2024-01-05 so the horizon crosses two weekends.
  df_info <- data.frame(unique_id = "ts_0", dates = as.Date("2024-01-05"))
  out <- .generate_output_dates(df_info, freq = "B", h = 7)

  expected <- c(
    "2024-01-08", "2024-01-09", "2024-01-10", "2024-01-11", "2024-01-12",
    "2024-01-15", "2024-01-16"
  )
  expect_equal(format(out$ts_0, "%Y-%m-%d"), expected)
})

test_that(".generate_output_dates skips weekends for freq = 'B' regardless of lubridate.week.start", {
  old_opt <- options(lubridate.week.start = 1)
  on.exit(options(old_opt), add = TRUE)

  df_info <- data.frame(unique_id = "ts_0", dates = as.Date("2024-01-05"))
  out <- .generate_output_dates(df_info, freq = "B", h = 5)

  expected <- c(
    "2024-01-08", "2024-01-09", "2024-01-10", "2024-01-11", "2024-01-12"
  )
  expect_equal(format(out$ts_0, "%Y-%m-%d"), expected)
})
