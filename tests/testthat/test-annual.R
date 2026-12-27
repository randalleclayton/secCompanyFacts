test_that("one row per year, from the latest filing, without quarters", {
  x <- rbind(
    fact("2024-12-31", 12, "2025-02-01"),
    fact("2023-12-31", 10, "2024-02-01"),
    fact("2023-12-31", 11, "2025-02-01"),
    fact("2024-12-31", 3, "2025-02-01", start = "2024-10-01"),
    fact("2024-12-31", 99, "2025-03-01", form = "10-Q")
  )
  a <- secAnnual(x, "NetIncomeLoss")
  expect_equal(a$end, as.Date(c("2023-12-31", "2024-12-31")))
  expect_equal(a$value, c(11, 12))
})

test_that("balances count only on the last day of a fiscal year", {
  x <- rbind(
    fact("2024-12-31", 12, "2025-02-01"),
    fact("2024-12-31", 100, "2025-02-01", "Assets", NA),
    fact("2024-01-01", 90, "2025-02-01", "Assets", NA),
    fact("2024-09-30", 95, "2025-02-01", "Assets", NA)
  )
  expect_equal(secAnnual(x, "Assets")$value, c(90, 100))
})

test_that("the first tag with a figure is used for each year", {
  x <- rbind(
    fact("2022-12-31", 1, "2023-02-01", "Old"),
    fact("2023-12-31", 2, "2025-02-01", "Old"),
    fact("2023-12-31", 3, "2024-02-01", "New")
  )
  a <- secAnnual(x, c("New", "Old"))
  expect_equal(a$value, c(1, 3))
  expect_equal(a$tag, c("Old", "New"))
})

test_that("year ends a few days apart are one year", {
  x <- rbind(
    fact("2011-12-31", 5, "2012-02-01"),
    fact("2012-01-01", 6, "2013-02-01"),
    fact("2012-12-31", 7, "2013-02-01")
  )
  expect_silent(a <- secAnnual(x, "NetIncomeLoss"))
  expect_equal(a$value, c(6, 7))
})

test_that("overlapping years after a change of year end give a warning", {
  x <- rbind(fact("2021-09-30", 5, "2021-12-01"), fact("2021-12-31", 6, "2023-02-01"))
  expect_warning(a <- secAnnual(x, "NetIncomeLoss"), "Company 1 \\(2021-12-31\\)")
  expect_equal(nrow(a), 2)
})

test_that("companies are kept apart", {
  x <- rbind(fact("2024-12-31", 1, "2025-02-01"),
             fact("2024-12-31", 2, "2025-02-01", cik = "0000000002"),
             fact("2023-12-31", 3, "2024-02-01", cik = "0000000002"))
  expect_silent(a <- secAnnual(x, "NetIncomeLoss"))
  expect_equal(a$value, c(1, 3, 2))
})

test_that("several units need a choice", {
  x <- rbind(fact("2024-12-31", 1, "2025-02-01"),
             fact("2024-12-31", 7, "2025-02-01", unit = "CNY"))
  expect_error(secAnnual(x, "NetIncomeLoss"), "USD, CNY")
  expect_equal(secAnnual(x, "NetIncomeLoss", unit = "CNY")$value, 7)
})

test_that("unhelpful input is explained", {
  x <- fact("2024-12-31", 1, "2025-02-01")
  expect_error(secAnnual(x, "netincomeloss"), "Did you mean NetIncomeLoss")
  expect_error(secAnnual(x, "zzz"), "tagged zzz\\. Search with secFindTag")
  expect_error(secAnnual("AAPL", "NetIncomeLoss"), "output of secCompanyFacts")
  expect_error(secAnnual(x, 5), "as text")
  quarter <- fact("2024-03-31", 1, "2024-05-01", form = "10-Q")
  expect_equal(nrow(secAnnual(quarter, "NetIncomeLoss")), 0)
})

test_that("different figures for a year have the same date", {
  # Income is dated 1 January in its latest filing; most figures say 31 December.
  x <- rbind(
    fact("2015-12-31", 5, "2016-02-01"),
    fact("2016-01-01", 6, "2017-02-01"),
    fact("2015-12-31", 50, "2016-02-01", "Revenues"),
    fact("2015-12-31", 90, "2016-02-01", "Assets", NA)
  )
  income <- secAnnual(x, "NetIncomeLoss")
  expect_equal(income$value, 6)
  expect_equal(income$end, as.Date("2015-12-31"))
  expect_equal(secAnnual(x, "Assets")$end, income$end)
})
