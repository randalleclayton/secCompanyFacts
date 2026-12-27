# A year of figures: quarters 1 to 3, the year to date, and the full year.
q <- function(start, end, value, filed, ...) fact(end, value, filed, start = start, ...)
year <- function(...) rbind(
  q("2024-01-01", "2024-03-31", 1, "2024-05-01", form = "10-Q", ...),
  q("2024-01-01", "2024-06-30", 3, "2024-08-01", form = "10-Q", ...),
  q("2024-01-01", "2024-09-30", 6, "2024-11-01", form = "10-Q", ...),
  q("2024-01-01", "2024-12-31", 10, "2025-02-01", ...)
)
quarter_ends <- as.Date(c("2024-03-31", "2024-06-30", "2024-09-30", "2024-12-31"))

test_that("quarters are worked out from totals for the year to date", {
  a <- secQuarterly(year(), "NetIncomeLoss")
  expect_equal(a$end, quarter_ends)
  expect_equal(a$start, as.Date(c("2024-01-01", "2024-04-01", "2024-07-01", "2024-10-01")))
  expect_equal(a$value, 1:4)
  expect_equal(a$derived, c(FALSE, TRUE, TRUE, TRUE))
  expect_equal(a$form, c("10-Q", "10-Q", "10-Q", "10-K"))
})

test_that("a reported quarter beats a derived one", {
  x <- rbind(year(), q("2024-10-01", "2024-12-31", 4.5, "2025-02-01"))
  a <- secQuarterly(x, "NetIncomeLoss")
  expect_equal(a$value[4], 4.5)
  expect_false(a$derived[4])
})

test_that("a derived quarter uses totals on the same basis", {
  # A later 10-K halves the year, but no nine-month total was revised to match.
  x <- rbind(year(), q("2024-01-01", "2024-12-31", 5, "2027-02-01"))
  expect_equal(secQuarterly(x, "NetIncomeLoss")$value[4], 4)
  # Once a revised nine months is there too, the revised pair is used.
  x <- rbind(x, q("2024-01-01", "2024-09-30", 3.5, "2026-11-01", form = "10-Q"))
  expect_equal(secQuarterly(x, "NetIncomeLoss")$value[4], 1.5)
  # A revised nine months alone waits for its year.
  x <- rbind(year(), q("2024-01-01", "2024-09-30", 3.5, "2025-11-01", form = "10-Q"))
  expect_equal(secQuarterly(x, "NetIncomeLoss")$value[4], 4)
})

test_that("per-share figures and averages are never subtracted", {
  eps <- year(tag = "EarningsPerShareDiluted", unit = "USD/shares")
  expect_message(a <- secQuarterly(eps, "EarningsPerShareDiluted"), "left out")
  expect_equal(a$value, 1)
  avg <- year(tag = "WeightedAverageNumberOfSharesOutstandingBasic", unit = "shares")
  expect_message(a <- secQuarterly(avg, avg$tag[1]), "left out")
  expect_equal(a$value, 1)
})

test_that("starts a few days apart still count as the same start", {
  x <- year()
  x$start[4] <- as.Date("2023-12-31")
  expect_equal(secQuarterly(x, "NetIncomeLoss")$value[4], 4)
})

test_that("tags are not mixed in a subtraction", {
  x <- year()
  x$tag[4] <- "ProfitLoss"
  a <- secQuarterly(x, c("NetIncomeLoss", "ProfitLoss"))
  expect_equal(a$end, quarter_ends[1:3])
})

test_that("balances count only on the last day of a quarter", {
  x <- rbind(year(),
             fact("2024-06-30", 50, "2024-08-01", "Assets", NA, form = "10-Q"),
             fact("2024-05-10", 40, "2024-08-01", "Assets", NA, form = "10-Q"),
             fact("2024-12-31", 60, "2025-02-01", "Assets", NA))
  a <- secQuarterly(x, "Assets")
  expect_equal(a$value, c(50, 60))
  expect_equal(a$derived, c(FALSE, FALSE))
})

test_that("a flow wrongly dated as a balance is ignored", {
  x <- rbind(year(), fact("2024-06-30", 99, "2024-08-01", start = NA, form = "10-Q"))
  expect_equal(secQuarterly(x, "NetIncomeLoss")$value, 1:4)
  expect_equal(secAnnual(x, "NetIncomeLoss")$value, 10)
})

test_that("quarters are kept apart by company, and may be empty", {
  a <- secQuarterly(rbind(year(), year(cik = "0000000002")), "NetIncomeLoss")
  expect_equal(a$value, c(1:4, 1:4))
  only_year <- fact("2024-12-31", 10, "2025-02-01")
  expect_equal(nrow(secQuarterly(only_year, "NetIncomeLoss")), 0)
  expect_error(secQuarterly(only_year, "zzz"), "No figures tagged")
})
