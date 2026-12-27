eps <- function(...) fact(..., tag = "EarningsPerShareDiluted", unit = "USD/shares")
shares <- function(..., tag = "WeightedAverageNumberOfDilutedSharesOutstanding") {
  fact(..., tag = tag, unit = "shares")
}

# A 4-for-1 split between the reports for 2021 and 2022
four_for_one <- rbind(
  eps("2020-12-31", 8, "2021-02-01"), shares("2020-12-31", 100, "2021-02-01"),
  eps("2020-12-31", 8, "2022-02-01"), shares("2020-12-31", 100, "2022-02-01"),
  eps("2021-12-31", 10, "2022-02-01"), shares("2021-12-31", 100, "2022-02-01"),
  eps("2021-12-31", 2.5, "2023-02-01"), shares("2021-12-31", 400, "2023-02-01"),
  eps("2022-12-31", 3, "2023-02-01"), shares("2022-12-31", 400, "2023-02-01")
)

test_that("a split puts filings before it on the latest basis", {
  f <- split_factors(four_for_one)
  expect_equal(f$filed, as.Date(c("2021-02-01", "2022-02-01", "2023-02-01")))
  expect_equal(f$factor, c(4, 4, 1))
  expect_false(any(f$unsure))
})

test_that("a change in shares alone, or in earnings alone, isn't a split", {
  same_eps <- four_for_one
  same_eps$value[same_eps$tag == "EarningsPerShareDiluted"] <- 8
  expect_equal(split_factors(same_eps)$factor, c(1, 1, 1))
  same_shares <- four_for_one
  same_shares$value[same_shares$unit == "shares"] <- 100
  expect_equal(split_factors(same_shares)$factor, c(1, 1, 1))
})

test_that("a filing with nothing in common goes by its number of shares", {
  # Quarters after the split link only to each other; the annual report before
  # it isn't repeated yet.
  q <- function(end, filed, eps_value, n) {
    start <- as.Date(end) - 90
    rbind(eps(end, eps_value, filed, start = start, form = "10-Q"),
          shares(end, n, filed, start = start, form = "10-Q"))
  }
  x <- rbind(
    q("2024-09-30", "2024-11-01", 2, 100),
    eps("2024-12-31", 8, "2025-02-01"), shares("2024-12-31", 101, "2025-02-01"),
    q("2024-09-30", "2025-11-01", 0.5, 400), q("2025-09-30", "2025-11-01", 0.6, 404)
  )
  expect_equal(split_factors(x)$factor, c(4, 4, 1))
})

test_that("a stated split is used only if it explains the number of shares", {
  x <- rbind(
    eps("2024-12-31", 10, "2025-02-01"), shares("2024-12-31", 100, "2025-02-01"),
    eps("2025-12-31", 2, "2026-02-01"), shares("2025-12-31", 510, "2026-02-01")
  )
  stated <- function(ratio) {
    fact("2025-06-01", ratio, "2026-02-01", start = NA, unit = "pure",
         tag = "StockholdersEquityNoteStockSplitConversionRatio1")
  }
  expect_equal(split_factors(rbind(x, stated(5)))$factor, c(5, 1))
  other <- split_factors(rbind(x, stated(20)))
  expect_equal(other$factor, c(1, 1))
  expect_equal(other$unsure, c(TRUE, FALSE))
})

test_that("a change from one tag for basic and diluted to two doesn't hide a split", {
  x <- rbind(
    fact("2021-12-31", -1, "2022-02-01", "EarningsPerShareBasicAndDiluted",
         unit = "USD/shares"),
    shares("2021-12-31", 1000, "2022-02-01",
           tag = "WeightedAverageNumberOfShareOutstandingBasicAndDiluted"),
    eps("2021-12-31", -10, "2023-02-01"), shares("2021-12-31", 100, "2023-02-01")
  )
  expect_equal(split_factors(x)$factor, c(0.1, 1))
})

test_that("split ratios are rounded to whole shares", {
  expect_equal(round_ratio(3.998), 4)
  expect_equal(round_ratio(1.5004), 1.5)
  expect_equal(round_ratio(0.10001), 0.1)
})

test_that("facts without shares or earnings per share give no factors", {
  f <- split_factors(fact("2024-12-31", 1, "2025-02-01"))
  expect_equal(nrow(f), 0)
  expect_equal(factor_for("a", as.Date("2025-02-01"), f), 1)
})
