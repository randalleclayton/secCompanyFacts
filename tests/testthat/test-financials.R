money <- function(end, filed, ..., cik = "0000000001") {
  v <- c(...)
  do.call(rbind, lapply(names(v), function(tag) {
    balance <- tag %in% c("Assets", "StockholdersEquity", "LongTermDebt",
                          "LongTermDebtNoncurrent", "LongTermDebtCurrent",
                          "CommercialPaper", "DebtCurrent")
    fact(end, v[[tag]], filed, tag, if (balance) NA else as.Date(end) - 364, cik = cik)
  }))
}
per_share <- function(end, value, filed, tag = "EarningsPerShareDiluted") {
  fact(end, value, filed, tag, unit = "USD/shares")
}
n_shares <- function(end, value, filed) {
  fact(end, value, filed, "WeightedAverageNumberOfDilutedSharesOutstanding",
       unit = "shares")
}
two_years <- rbind(
  money("2023-12-31", "2024-02-01", Revenues = 80, NetIncomeLoss = 8, Assets = 100,
        StockholdersEquity = 40),
  money("2024-12-31", "2025-02-01", Revenues = 100, NetIncomeLoss = 12, Assets = 120,
        StockholdersEquity = 60, CostOfRevenue = 70, OperatingIncomeLoss = 20,
        DepreciationDepletionAndAmortization = 5, LongTermDebtNoncurrent = 20,
        LongTermDebtCurrent = 4, CommercialPaper = 6)
)

test_that("only the figures asked for are returned, one row per year", {
  d <- financials(two_years, c("net_income", "revenue"), 10)
  expect_named(d, c("year", "net_income", "revenue"))
  expect_equal(d$year, 2023:2024)
  expect_equal(d$net_income, c(8, 12))
  expect_equal(financials(two_years, "revenue", 1)$year, 2024)
})

test_that("figures are worked out from others", {
  d <- financials(two_years, secMetrics()$metric, 10)
  expect_named(d, c("year", secMetrics()$metric))
  last <- d[2, ]
  expect_equal(last$gross_profit, 30)
  expect_equal(last$gross_margin, 0.3)
  expect_equal(last$ebitda, 25)
  expect_equal(last$net_margin, 0.12)
  expect_equal(last$roe, 12 / 50)
  expect_equal(last$debt, 30)
  expect_equal(last$debt_to_equity, 0.5)
})

test_that("what isn't reported is NA, not zero", {
  d <- financials(two_years, c("dividends_per_share", "debt", "roe"), 10)
  expect_equal(d$dividends_per_share, c(NA_real_, NA_real_))
  expect_equal(d$debt[1], NA_real_)
  expect_equal(d$roe[1], NA_real_)  # no equity for the year before
})

test_that("a ratio to negative equity is NA", {
  x <- money("2024-12-31", "2025-02-01", NetIncomeLoss = 5, StockholdersEquity = -10,
             LongTermDebt = 50, Assets = 100)
  expect_equal(financials(x, "debt_to_equity", 1)$debt_to_equity, NA_real_)
})

test_that("debt is put together from the parts reported", {
  debt <- function(...) {
    x <- money("2024-12-31", "2025-02-01", NetIncomeLoss = 1, ...)
    financials(x, "debt", 1)$debt
  }
  expect_equal(debt(LongTermDebt = 50), 50)
  expect_equal(debt(LongTermDebt = 50, LongTermDebtNoncurrent = 45), 50)
  expect_equal(debt(LongTermDebtNoncurrent = 45, DebtCurrent = 9), 54)
  expect_equal(debt(CommercialPaper = 9), NA_real_)
})

test_that("per-share figures are adjusted for splits, with a message", {
  x <- rbind(
    money("2022-12-31", "2023-02-01", NetIncomeLoss = 700),
    per_share("2022-12-31", 7, "2023-02-01"), n_shares("2022-12-31", 100, "2023-02-01"),
    per_share("2022-12-31", 2, "2023-02-01", "CommonStockDividendsPerShareDeclared"),
    money("2023-12-31", "2024-02-01", NetIncomeLoss = 800),
    per_share("2023-12-31", 8, "2024-02-01"), n_shares("2023-12-31", 100, "2024-02-01"),
    per_share("2023-12-31", 2, "2025-02-01"), n_shares("2023-12-31", 400, "2025-02-01"),
    money("2024-12-31", "2025-02-01", NetIncomeLoss = 1000),
    per_share("2024-12-31", 2.5, "2025-02-01"), n_shares("2024-12-31", 400, "2025-02-01")
  )
  expect_message(
    d <- financials(x, c("eps", "dividends_per_share", "shares_diluted"), 10),
    "Company 1: earlier years are adjusted for a 4-for-1 stock split"
  )
  expect_equal(d$eps, c(1.75, 2, 2.5))
  expect_equal(d$dividends_per_share, c(0.5, NA, NA))
  expect_equal(d$shares_diluted, c(400, 400, 400))
  # The years shown don't need adjusting, so there is nothing to say
  expect_silent(financials(x, "eps", 2))
  expect_silent(financials(x, "net_income", 10))
})

test_that("an unexplained jump in shares gives a warning", {
  x <- rbind(
    money("2023-12-31", "2024-02-01", NetIncomeLoss = 800),
    per_share("2023-12-31", 8, "2024-02-01"), n_shares("2023-12-31", 100, "2024-02-01"),
    money("2024-12-31", "2025-02-01", NetIncomeLoss = 1000),
    per_share("2024-12-31", 2, "2025-02-01"), n_shares("2024-12-31", 500, "2025-02-01")
  )
  expect_warning(financials(x, "eps", 10), "don't show whether it was a split")
  expect_silent(financials(x, "net_income", 10))
})

test_that("a quarter's dividend tagged as the year's is given with a warning", {
  dividend <- function(value, ...) {
    x <- rbind(
      money("2024-12-31", "2025-02-01", NetIncomeLoss = 900,
            PaymentsOfDividendsCommonStock = 40),
      n_shares("2024-12-31", 100, "2025-02-01"),
      per_share("2024-12-31", value, "2025-02-01", "CommonStockDividendsPerShareDeclared"),
      ...
    )
    financials(x, "dividends_per_share", 1)$dividends_per_share
  }
  expect_silent(d <- dividend(0.42))
  expect_equal(d, 0.42)
  expect_warning(d <- dividend(0.1), "dividends_per_share looks wrong .* for 2024")
  expect_equal(d, 0.1)
  # The other tag is used if that looks right
  expect_silent(d <- dividend(0.1, per_share("2024-12-31", 0.4, "2025-02-01",
                                                 "CommonStockDividendsPerShareCashPaid")))
  expect_equal(d, 0.4)
})

test_that("a share count filed in millions is given with a warning", {
  x <- rbind(
    money("2024-12-31", "2025-02-01", NetIncomeLoss = 8e9,
          PaymentsOfDividendsCommonStock = 5e9),
    per_share("2024-12-31", 11.4, "2025-02-01"), n_shares("2024-12-31", 716.4, "2025-02-01"),
    per_share("2024-12-31", 7, "2025-02-01", "CommonStockDividendsPerShareDeclared")
  )
  expect_warning(d <- financials(x, "shares_diluted", 1), "shares_diluted looks wrong")
  expect_equal(d$shares_diluted, 716.4)
  # It says nothing about the dividend
  expect_silent(d <- financials(x, "dividends_per_share", 1))
  expect_equal(d$dividends_per_share, 7)
})

test_that("years are named after the calendar year they end in", {
  x <- rbind(money("2022-01-01", "2022-03-01", NetIncomeLoss = 1),
             money("2022-12-31", "2023-03-01", NetIncomeLoss = 2))
  expect_equal(financials(x, "net_income", 10)$year, 2021:2022)
})

test_that("a year without the figure asked for still has a row", {
  x <- rbind(two_years, money("2025-12-31", "2026-02-01", NetIncomeLoss = 1))
  expect_equal(financials(x, "revenue", 10)$revenue, c(80, 100, NA))
})

test_that("other currencies are used, with a message", {
  x <- two_years
  x$unit <- "CAD"
  expect_message(d <- financials(x, "revenue", 10), "amounts are in CAD")
  expect_equal(d$revenue, c(80, 100))
})

test_that("a company without US GAAP figures gives an empty table and a warning", {
  x <- fact("2024-12-31", 1, "2025-02-01", "Revenue", form = "20-F")
  expect_warning(d <- financials(x, c("revenue", "eps"), 10), "US GAAP")
  expect_equal(nrow(d), 0)
  expect_named(d, c("year", "revenue", "eps"))
})

test_that("several companies are stacked with their symbols", {
  local_mocked_bindings(
    secCIK = function(symbol) c(AA = "0000000001", BB = "0000000002")[[symbol]],
    secCompanyFacts = function(CIK, ...) {
      x <- two_years
      x$cik <- CIK
      x
    }
  )
  d <- secFinancials(c("aa", "BB"), "revenue")
  expect_named(d, c("symbol", "year", "revenue"))
  expect_equal(d$symbol, c("AA", "AA", "BB", "BB"))
  expect_named(secFinancials("AA", "revenue"), c("year", "revenue"))
})

test_that("bad arguments are caught before anything is downloaded", {
  expect_error(secFinancials("AAPL", "earnings"), "Choose from revenue")
  expect_error(secFinancials(320193), "ticker symbols")
  expect_error(secFinancials("AAPL", years = 0), "1 or more")
})

test_that("every figure's parts exist", {
  needs <- unlist(lapply(metric_list, `[[`, "needs"))
  expect_true(all(needs %in% c(names(metric_list), names(metric_parts))))
  expect_false(anyNA(secMetrics()))
})

# A year to December 2024, and nine months of 2025 and of the year before.
nine_months <- function(tag, year, ytd, before, unit = "USD", filed = "2025-11-01") {
  rbind(fact("2024-12-31", year, "2025-02-01", tag, "2024-01-01", unit = unit),
        fact("2025-09-30", ytd, filed, tag, "2025-01-01", "10-Q", unit),
        fact("2024-09-30", before, filed, tag, "2024-01-01", "10-Q", unit))
}
balance <- function(tag, end, value, filed, form) {
  fact(end, value, filed, tag, NA, form)
}

test_that("a row for the last 12 months can be added", {
  x <- rbind(nine_months("NetIncomeLoss", 100, 90, 70),
             nine_months("Revenues", 1000, 800, 700),
             balance("StockholdersEquity", "2024-09-30", 400, "2024-11-01", "10-Q"),
             balance("StockholdersEquity", "2024-12-31", 450, "2025-02-01", "10-K"),
             balance("StockholdersEquity", "2025-09-30", 600, "2025-11-01", "10-Q"))
  d <- financials(x, c("net_income", "net_margin", "equity", "roe"), 10, TRUE)
  expect_named(d, c("year", "end", "net_income", "net_margin", "equity", "roe"))
  expect_equal(d$year, c(2024, NA))
  expect_equal(d$end, as.Date(c("2024-12-31", "2025-09-30")))
  expect_equal(d$net_income, c(100, 120))
  expect_equal(d$net_margin[2], 120 / 1100)
  expect_equal(d$equity[2], 600)
  expect_equal(d$roe[2], 120 / 500)  # equity at the start and end of the 12 months
  expect_named(financials(x, "roe", 10), c("year", "roe"))
})

test_that("after an annual report there is no extra row, and a message", {
  expect_message(d <- financials(two_years, "revenue", 10, TRUE), "latest fiscal year")
  expect_equal(d$year, 2023:2024)
  expect_equal(d$end, as.Date(c("2023-12-31", "2024-12-31")))
})

test_that("the last 12 months are right after a split since the annual report", {
  shares <- "WeightedAverageNumberOfDilutedSharesOutstanding"
  x <- rbind(nine_months("NetIncomeLoss", 800, 900, 600),
             nine_months("EarningsPerShareDiluted", 8, 2.25, 1.5, "USD/shares"),
             nine_months(shares, 100, 400, 400, "shares"),
             fact("2024-09-30", 6, "2024-11-01", "EarningsPerShareDiluted", "2024-01-01",
                  "10-Q", "USD/shares"),
             fact("2024-09-30", 100, "2024-11-01", shares, "2024-01-01", "10-Q", "shares"),
             fact("2025-09-30", 404, "2025-11-01", shares, "2025-07-01", "10-Q", "shares"))
  expect_message(d <- financials(x, c("eps", "shares_diluted"), 10, TRUE), "4-for-1")
  expect_equal(d$eps, c(2, 2.75))
  expect_equal(d$shares_diluted, c(400, 404))
})

test_that("dividends given only by quarter are added up", {
  tag <- "CommonStockDividendsPerShareDeclared"
  quarter <- function(start, end, value) {
    fact(end, value, "2025-11-01", tag, start, "10-Q", "USD/shares")
  }
  x <- rbind(nine_months("NetIncomeLoss", 100, 90, 70),
             fact("2024-12-31", 4, "2025-02-01", tag, "2024-01-01", unit = "USD/shares"),
             quarter("2024-01-01", "2024-03-31", 1), quarter("2024-04-01", "2024-06-30", 1),
             quarter("2024-07-01", "2024-09-30", 1), quarter("2025-01-01", "2025-03-31", 1.1),
             quarter("2025-04-01", "2025-06-30", 1.1), quarter("2025-07-01", "2025-09-30", 1.1))
  last <- function(x) {
    financials(x, c("net_income", "dividends_per_share"), 10, TRUE)$dividends_per_share[2]
  }
  expect_equal(last(x), 4.3)
  expect_equal(last(x[x$end != as.Date("2025-06-30"), ]), NA_real_)
})

test_that("a tag that differs from the fiscal year's isn't used", {
  x <- rbind(nine_months("NetIncomeLoss", 100, 90, 70),
             fact("2024-12-31", 1000, "2025-02-01", "Revenues", "2024-01-01"),
             nine_months("RevenueFromContractWithCustomerExcludingAssessedTax", 600, 500, 450))
  expect_equal(financials(x, c("net_income", "revenue"), 10, TRUE)$revenue, c(1000, NA))
})

test_that("a balance a thousand times too small is given with a warning", {
  x <- rbind(nine_months("NetIncomeLoss", 100, 90, 70),
             balance("LongTermDebt", "2024-12-31", 8e9, "2025-02-01", "10-K"),
             balance("LongTermDebt", "2025-09-30", 8000, "2025-11-01", "10-Q"))
  expect_warning(d <- financials(x, "debt", 10, TRUE), "LongTermDebt looks wrong .*8,000")
  expect_equal(d$debt, c(8e9, 8000))
})

test_that("suspicious figures in the last 12 months are named", {
  x <- rbind(nine_months("NetIncomeLoss", 8e9, 7e9, 6e9),
             nine_months("EarningsPerShareDiluted", 8, 7, 6, "USD/shares"),
             fact("2024-12-31", 1e9, "2025-02-01",
                  "WeightedAverageNumberOfDilutedSharesOutstanding", unit = "shares"),
             fact("2025-09-30", 1000, "2025-11-01",
                  "WeightedAverageNumberOfDilutedSharesOutstanding", "2025-07-01", "10-Q",
                  "shares"))
  w <- capture_warnings(d <- financials(x, "shares_diluted", 10, TRUE))
  expect_match(w, "shares_diluted looks wrong .* for the last 12 months", all = FALSE)
  expect_equal(d$shares_diluted, c(1e9, 1000))
})

test_that("an empty table has the end column too, and the option is checked", {
  x <- fact("2024-12-31", 1, "2025-02-01", "Revenue", form = "20-F")
  expect_warning(d <- financials(x, "eps", 10, TRUE), "US GAAP")
  expect_named(d, c("year", "end", "eps"))
  expect_error(secFinancials("AAPL", last_12_months = NA), "TRUE or FALSE")
})
