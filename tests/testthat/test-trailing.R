# 2024 in full, then nine months of 2025 beside the same months of 2024.
p <- function(start, end, value, filed, form = "10-Q", ...) {
  fact(end, value, filed, start = start, form = form, ...)
}
to_date <- function(...) rbind(
  p("2024-01-01", "2024-12-31", 10, "2025-02-01", "10-K", ...),
  p("2025-01-01", "2025-09-30", 9, "2025-11-01", ...),
  p("2025-07-01", "2025-09-30", 4, "2025-11-01", ...),
  p("2024-01-01", "2024-09-30", 6, "2025-11-01", ...)
)
balance <- function(end, value, filed, form = "10-Q", tag = "Assets") {
  fact(end, value, filed, tag, NA, form = form)
}

test_that("twelve months are last year, plus this year, less the same part of last year", {
  a <- secTrailing(to_date(), "NetIncomeLoss")
  expect_equal(a$value, 13)
  expect_equal(c(a$year, a$ytd, a$ytd_before), c(10, 9, 6))
  expect_equal(c(a$start, a$end), as.Date(c("2024-10-01", "2025-09-30")))
  expect_equal(a$form, "10-Q")
})

test_that("after an annual report, the figure is the year's", {
  x <- rbind(to_date(), p("2025-01-01", "2025-12-31", 14, "2026-02-01", "10-K"))
  a <- secTrailing(x, "NetIncomeLoss")
  expect_equal(c(a$value, a$year), c(14, 14))
  expect_true(is.na(a$ytd))
  expect_equal(a$form, "10-K")
})

test_that("the latest filing wins for the year and for this year to date", {
  x <- rbind(to_date(), p("2024-01-01", "2024-12-31", 11, "2025-06-01", "10-K/A"),
             p("2025-01-01", "2025-09-30", 8, "2025-12-01", "10-Q/A"))
  expect_equal(secTrailing(x, "NetIncomeLoss")$value, 13)
})

test_that("a change made in the annual report itself is recognised", {
  # The annual report leaves out a business being sold: 2024 is 10, not 20, and
  # 2023 is cut from 16 to 8. The first nine months of 2024 were 13, now 6.
  x <- rbind(to_date(), p("2024-01-01", "2024-09-30", 13, "2024-11-01"),
             p("2023-01-01", "2023-12-31", 16, "2024-02-01", "10-K"),
             p("2023-01-01", "2023-12-31", 8, "2025-02-01", "10-K"))
  expect_silent(a <- secTrailing(x, "NetIncomeLoss"))
  expect_equal(c(a$ytd_before, a$value), c(6, 13))
})

test_that("the same part of last year is on the annual report's basis", {
  # Since the annual report, a merger has changed last year's nine months to 60.
  x <- to_date()
  x$value[4] <- 60
  x <- rbind(x, p("2024-01-01", "2024-09-30", 5, "2024-10-20"),
             p("2024-01-01", "2024-09-30", 6, "2024-11-01"))
  expect_warning(a <- secTrailing(x, "NetIncomeLoss"), "mixes old and new ones: Company 1")
  expect_equal(a$ytd_before, 6)
  # Once a quarterly report restates the whole year too, both are the new ones.
  x <- rbind(x, p("2024-01-01", "2024-12-31", 90, "2025-11-01"))
  a <- secTrailing(x, "NetIncomeLoss")
  expect_equal(c(a$year, a$ytd_before, a$value), c(90, 60, 39))
})

test_that("years of 52 and 53 weeks work", {
  x <- rbind(p("2024-01-01", "2024-12-29", 10, "2025-02-01", "10-K"),
             p("2024-12-30", "2025-09-28", 9, "2025-11-01"),
             p("2024-01-01", "2024-09-29", 6, "2025-11-01"))
  expect_equal(secTrailing(x, "NetIncomeLoss")$value, 13)
})

test_that("a balance is the one at the end of the latest period", {
  x <- rbind(to_date(), balance("2024-12-31", 50, "2025-11-01"),
             balance("2025-09-30", 60, "2025-11-01"),
             balance("2025-10-20", 70, "2025-11-01"))
  a <- secTrailing(x, "Assets")
  expect_equal(a$value, 60)
  expect_true(is.na(a$start))
})

test_that("an old figure isn't taken for a new one", {
  x <- rbind(to_date(), p("2023-01-01", "2023-12-31", 5, "2024-02-01", "10-K", tag = "Old"))
  expect_message(a <- secTrailing(x, "Old"), "latest report: Company 1")
  expect_equal(nrow(a), 0)
  expect_named(a, names(secTrailing(x, "NetIncomeLoss")))
  # The next tag is used instead
  expect_equal(secTrailing(x, c("Old", "NetIncomeLoss"))$tag, "NetIncomeLoss")
  # A missing part: nothing for last year's nine months
  expect_message(a <- secTrailing(to_date()[-4, ], "NetIncomeLoss"), "No figure")
  expect_equal(nrow(a), 0)
})

test_that("per-share figures are added; averages are the latest quarter's", {
  eps <- to_date(tag = "EarningsPerShareDiluted", unit = "USD/shares")
  expect_equal(secTrailing(eps, "EarningsPerShareDiluted")$value, 13)
  avg <- to_date(tag = "WeightedAverageNumberOfSharesOutstandingBasic", unit = "shares")
  expect_message(a <- secTrailing(avg, avg$tag[1]), "can't be added")
  expect_equal(a$value, 4)
  expect_true(is.na(a$year))
})

test_that("companies are kept apart, and a stray date doesn't count", {
  other <- to_date(cik = "0000000002")
  other$value <- other$value * 2
  expect_equal(secTrailing(rbind(to_date(), other), "NetIncomeLoss")$value, c(13, 26))
  many <- do.call(rbind, lapply(1:12, function(i) to_date(tag = paste0("Tag", i))))
  # Old periods, repeated in many filings, don't make the latest look stray
  old <- do.call(rbind, lapply(1:200, function(i) {
    p("2019-01-01", "2019-03-31", 1, "2019-05-01", tag = paste0("Old", i))
  }))
  expect_equal(secTrailing(rbind(to_date(), old), "NetIncomeLoss")$value, 13)
  x <- rbind(to_date(), many, p("2025-08-01", "2025-10-31", 1, "2025-11-01", tag = "Odd"))
  expect_equal(secTrailing(x, "NetIncomeLoss")$value, 13)
})
