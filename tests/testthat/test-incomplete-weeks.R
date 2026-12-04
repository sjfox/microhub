# Best guess at how many recent weeks are still being reported
# (estimate_incomplete_weeks() in R/forecast_checks.R).

series <- function(values, group = "A", start = as.Date("2024-01-06")) {
  tibble::tibble(date = start + 7 * (seq_along(values) - 1), target_group = group, value = values)
}
guess <- function(...) estimate_incomplete_weeks(...)$weeks

test_that("complete data give 0 weeks: steady, rising, falling, peaking", {
  expect_equal(guess(series(c(200, 205, 198, 202, 200, 199))), 0)
  expect_equal(guess(series(c(100, 120, 145, 170, 200, 235))), 0)      # rising
  expect_equal(guess(series(c(400, 360, 320, 285, 255, 230))), 0)      # steady decline
  expect_equal(guess(series(c(40, 100, 200, 400, 410, 400))), 0)       # plateau after a steep rise
  expect_equal(guess(series(c(100, 200, 400, 600, 650, 560))), 0)      # a peak turning down
})

test_that("a latest week far below the weeks before it gives 1 week", {
  r <- estimate_incomplete_weeks(series(c(380, 400, 390, 388, 395, 120)))
  expect_equal(r$weeks, 1)
  expect_match(r$text, "^Best guess: exclude 1 week\\. The latest week \\(ending 10 Feb 2024\\) is 69% below")
  expect_match(r$text, "check the plot")
  # in a rise, a week must actually drop to look incomplete
  expect_equal(guess(series(c(100, 130, 170, 220, 280, 150))), 1)
  # in a decline, a further sharp drop beyond the trend
  expect_equal(guess(series(c(800, 640, 512, 410, 330, 90))), 1)
})

test_that("two short weeks, more so each week, give 2 weeks; the reverse shape gives at most 1", {
  expect_equal(guess(series(c(380, 400, 390, 388, 395, 400, 220, 80))), 2)
  # latest week less short than the week before: not the late-reporting shape
  expect_equal(guess(series(c(380, 400, 390, 388, 395, 400, 80, 220))), 0)
})

test_that("it never suggests more than max_weeks", {
  vals <- c(rep(500, 8), 280, 200, 120, 60, 20)
  expect_lte(guess(series(vals)), 4)
  expect_lte(guess(series(vals), max_weeks = 2), 2)
})

test_that("small counts, short histories and proportions give no estimate", {
  small <- estimate_incomplete_weeks(series(c(3, 4, 2, 5, 4, 1)))
  expect_true(is.na(small$weeks))
  expect_match(small$text, "Not enough data")
  expect_true(is.na(guess(series(c(400, 410, 120)))))
  prop <- estimate_incomplete_weeks(series(c(0.2, 0.22, 0.25, 0.27, 0.3, 0.1)), data_type = "proportion")
  expect_true(is.na(prop$weeks))
  expect_match(prop$text, "counts only")
  expect_true(is.na(guess(series(numeric(0)))))
})

test_that("groups are combined into one guess, weighted by level, ties to fewer weeks", {
  short <- c(380, 400, 390, 388, 395, 120)
  fine <- c(380, 400, 390, 388, 395, 398)
  # two of three groups short
  three <- dplyr::bind_rows(series(short, "A"), series(short * 2, "B"), series(fine, "C"))
  r <- estimate_incomplete_weeks(three)
  expect_equal(r$weeks, 1)
  expect_equal(c(r$n_agree, r$n_groups), c(2L, 3L))
  expect_match(r$text, "^Best guess: exclude 1 week\\. In 2 of 3 groups, the latest week")
  # one large complete group outweighs one small short group...
  expect_equal(guess(dplyr::bind_rows(series(short / 10, "small"), series(fine * 10, "large"))), 0)
  # ...and an exact tie goes to fewer weeks
  expect_equal(guess(dplyr::bind_rows(series(short, "A"), series(fine, "B"))), 0)
  # groups too small to judge are left out of the count
  r2 <- estimate_incomplete_weeks(dplyr::bind_rows(series(short, "A"), series(c(3, 4, 2, 5, 4, 1), "tiny")))
  expect_equal(c(r2$weeks, r2$n_groups), c(1, 1))
})

test_that("missing values are ignored and groups need not end on the same week", {
  d <- series(c(380, NA, 390, 388, 395, 400, 120))
  expect_equal(guess(d), 1)
  ragged <- dplyr::bind_rows(series(c(380, 400, 390, 388, 395, 120), "A"),
                             series(c(380, 400, 390, 388, 395), "B", start = as.Date("2024-01-13")))
  expect_true(guess(ragged) %in% c(0, 1))
  # the message dates the groups it describes, not the latest week overall
  ragged2 <- dplyr::bind_rows(series(c(380, 400, 390, 388, 395, 120), "A", start = as.Date("2024-01-06")),
                              series(c(380, 400, 390, 388, 395, 396), "B", start = as.Date("2024-01-20")),
                              series(c(380, 400, 390, 388, 395, 110), "C", start = as.Date("2024-01-06")))
  r <- estimate_incomplete_weeks(ragged2)
  expect_equal(r$weeks, 1)
  expect_match(r$text, "ending 10 Feb 2024")
})

test_that("bundled data: the Exercise 1 example is complete; the old template's last week is not", {
  ex <- read.csv(test_path("../../data/microhub-example.csv"))
  expect_equal(guess(ex), 0)
  tmpl <- read.csv(test_path("../../data/microhub-template.csv"), fileEncoding = "UTF-8-BOM")
  tmpl$date <- as.Date(tmpl$date, "%m/%d/%y")
  r <- estimate_incomplete_weeks(tmpl)
  expect_equal(r$weeks, 1)
  expect_equal(r$n_agree, 3L)
})
