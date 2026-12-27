frame_json <- function(rows) sprintf(
  '{"taxonomy":"us-gaap","tag":"T","ccp":"CY2025","uom":"USD","data":[%s]}', rows)
income <- frame_json('
  {"accn":"a-1","cik":5,"entityName":"Small","loc":"US-CA","start":"2025-01-01","end":"2025-12-31","val":10},
  {"accn":"a-2","cik":320193,"entityName":"Big","loc":null,"start":"2024-09-29","end":"2025-09-27","val":3000000000}')
assets <- frame_json('{"accn":"a-3","cik":5,"entityName":"Small","loc":"-","end":"2025-12-31","val":99}')

# Stand in for the SEC: `pages` maps the end of an address to its reply.
serve <- function(pages, env = parent.frame()) {
  withr::local_options(secCompanyFacts.cache_dir = withr::local_tempdir(.local_envir = env),
                       .local_envir = env)
  asked <- new.env()
  asked$urls <- character()
  local_mocked_bindings(sec_download = function(url, not_found = NULL) {
    name <- sub("https://data.sec.gov/api/xbrl/frames/", "", url, fixed = TRUE)
    asked$urls <- c(asked$urls, name)
    if (is.null(pages[[name]])) {
      stop(structure(class = c("sec_not_found", "error", "condition"),
                     list(message = not_found, call = NULL)))
    }
    charToRaw(pages[[name]])
  }, .env = env)
  asked
}

test_that("one row per company, largest first", {
  asked <- serve(list("us-gaap/T/USD/CY2025.json" = income))
  x <- secFrame("T", 2025)
  expect_equal(x$cik, c("0000320193", "0000000005"))
  expect_equal(x$value, c(3e9, 10))
  expect_equal(x$end, as.Date(c("2025-09-27", "2025-12-31")))
  expect_equal(x$location, c(NA, "US-CA"))
  secFrame("T", 2025)
  expect_length(asked$urls, 1)
})

test_that("a balance is found at the end of the period, then remembered", {
  asked <- serve(list("us-gaap/T/USD/CY2025Q4I.json" = assets))
  x <- secFrame("T", 2025)
  expect_equal(x$value, 99)
  expect_equal(x$start, as.Date(NA))
  expect_equal(x$location, NA_character_)
  secFrame("T", 2025)
  expect_equal(asked$urls, paste0("us-gaap/T/USD/", c("CY2025", "CY2025Q4I"), ".json"))
})

test_that("quarters and per-share units use the SEC's spelling", {
  asked <- serve(list("ifrs-full/T/USD-per-shares/CY2025Q2.json" = income))
  x <- secFrame("T", 2025, quarter = 2, unit = "USD/shares", taxonomy = "ifrs-full")
  expect_equal(x$unit[1], "USD/shares")
  expect_length(asked$urls, 1)
})

test_that("nothing found, and bad input, are explained", {
  serve(list("us-gaap/None/USD/CY2025.json" = frame_json("")))
  expect_error(secFrame("T", 2025, 3), "no figures tagged T in USD for 2025 quarter 3")
  expect_equal(nrow(secFrame("None", 2025)), 0)
  expect_error(secFrame(c("A", "B"), 2025), "one tag")
  expect_error(secFrame("../x", 2025), "one tag")
  expect_error(secFrame("T", "2025"), "one year")
  expect_error(secFrame("T", 2024:2025), "one year")
  expect_error(secFrame("T", 2025, 5), "1, 2, 3 or 4")
})

test_that("other failures are not mistaken for a missing tag", {
  serve(list())
  local_mocked_bindings(sec_download = function(...) stop("offline"))
  expect_error(secFrame("T", 2025), "offline")
})
