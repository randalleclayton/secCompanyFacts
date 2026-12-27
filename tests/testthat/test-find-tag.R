tagged <- function(tag, label, description, end = "2024-12-31", accn = "a-1", unit = "USD") {
  tibble::tibble(taxonomy = "us-gaap", tag = tag, label = label, unit = unit,
                 end = as.Date(end), accn = accn, description = description)
}
facts <- rbind(
  tagged("NetIncomeLoss", "Net Income (Loss)", "Profit after tax.",
         c("2022-12-31", "2023-12-31", "2023-12-31"), c("a-1", "a-1", "a-2")),
  tagged("StockRepurchased", "Stock Repurchased, Value", "Shares bought back."),
  tagged("PaymentsForRepurchase", "Payments for Repurchase", "Cash paid.",
         c("2023-12-31", "2024-12-31"), c("a-1", "a-2")),
  tagged("TreasuryStock", NA, "Value of stock after repurchase."),
  tagged("Odd", NA, NA)
)

test_that("names come before definitions, then the most used", {
  x <- secFindTag(facts, "repurchase")
  expect_equal(x$tag, c("PaymentsForRepurchase", "StockRepurchased", "TreasuryStock"))
  expect_equal(x$filings, c(2L, 1L, 1L))
})

test_that("names starting with the words come first, then tags in use", {
  x <- rbind(
    tagged("DeferredRevenue", "Deferred Revenue", NA, accn = c("a-1", "a-2", "a-3")),
    tagged("SalesRevenueNet", "Revenue, Net", NA, "2018-06-30", c("a-1", "a-2")),
    tagged("RevenueFromContract", "Revenue from Contract", NA)
  )
  expect_equal(secFindTag(x, "revenue")$tag,
               c("RevenueFromContract", "SalesRevenueNet", "DeferredRevenue"))
})

test_that("counts and dates cover all of a tag's figures", {
  x <- secFindTag(facts, "NETINCOME")
  expect_equal(x$filings, 2L)
  expect_equal(x$first, as.Date("2022-12-31"))
  expect_equal(x$last, as.Date("2023-12-31"))
})

test_that("every word must be there, in any order", {
  expect_equal(secFindTag(facts, " stock  value ")$tag, c("StockRepurchased", "TreasuryStock"))
  expect_equal(secFindTag(facts, c("tax", "profit"))$tag, "NetIncomeLoss")
})

test_that("punctuation is taken literally", {
  expect_equal(secFindTag(facts, "(loss)")$tag, "NetIncomeLoss")
  expect_equal(nrow(secFindTag(facts, ".*")), 0)
})

test_that("no words lists every tag, and no match gives an empty table", {
  expect_equal(nrow(secFindTag(facts)), 5)
  none <- secFindTag(facts, "zebra")
  expect_equal(nrow(none), 0)
  expect_named(none, names(secFindTag(facts)))
  expect_equal(nrow(secFindTag(facts[0, ], "x")), 0)
})

test_that("each unit has its own row", {
  x <- rbind(facts, tagged("Odd", NA, NA, unit = "EUR"))
  expect_equal(secFindTag(x, "odd")$unit, c("EUR", "USD"))
})

test_that("unhelpful input is explained", {
  expect_error(secFindTag("AAPL", "x"), "output of secCompanyFacts")
  expect_error(secFindTag(facts, 5), "must be text")
})
