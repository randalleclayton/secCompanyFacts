# All offline: a small made-up company saved where a download would be.
local_company <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_options(secCompanyFacts.cache_dir = dir, .local_envir = env)
  dir.create(file.path(dir, "edgar"))
  writeLines('{"0":{"cik_str":1234,"ticker":"TST","title":"Test Co"},
    "1":{"cik_str":1067983,"ticker":"BRK-B","title":"Berkshire"}}',
    file.path(dir, "company_tickers.json"))
  writeLines('{"cik":1234,"entityName":"Test Co","facts":{
    "dei":{"Shares":{"label":null,"description":null,"units":{"shares":[
      {"end":"2025-01-31","val":3000000000,"accn":"a-1","fy":2024,"fp":"FY","form":"10-K","filed":"2025-02-01"}]}}},
    "us-gaap":{"NetIncomeLoss":{"label":"Net Income","description":"Profit.","units":{
      "USD":[
        {"start":"2023-01-01","end":"2023-12-31","val":5,"accn":"a-0","fy":2023,"fp":"FY","form":"10-K","filed":"2024-02-01","frame":"CY2023"},
        {"start":"2024-01-01","end":"2024-12-31","val":-7.5,"accn":"a-1","fy":null,"fp":null,"form":"10-K","filed":"2025-02-01"}],
      "EUR":[]}}}}}',
    file.path(dir, "edgar", "CIK0000001234.json"))
  dir
}

test_that("symbol and CIK give the same data frame", {
  local_company()
  x <- secCompanyFacts("tst")
  expect_identical(x, secCompanyFacts(CIK = 1234))
  expect_identical(x, secCompanyFacts(CIK = "CIK0000001234"))
  expect_equal(nrow(x), 3)
  expect_equal(x$value, c(3e9, 5, -7.5))
  expect_equal(x$unit, c("shares", "USD", "USD"))
  expect_equal(x$start, as.Date(c(NA, "2023-01-01", "2024-01-01")))
  expect_equal(x$fy, c(2024L, 2023L, NA))
  expect_equal(x$label, c(NA, "Net Income", "Net Income"))
  expect_equal(x$frame, c(NA, "CY2023", NA))
})

test_that("exactly one of symbol and CIK is needed", {
  local_company()
  expect_error(secCompanyFacts(), "either")
  expect_error(secCompanyFacts("TST", 1234), "either")
  expect_error(secCompanyFacts(1234), "CIK = 1234")
  expect_error(secCompanyFacts(CIK = "TST"), "Not a CIK")
  expect_error(secCompanyFacts("NOPE"), "not in the SEC's list", ignore.case = TRUE)
})

test_that("CIKs and share classes are understood in their usual forms", {
  local_company()
  expect_equal(format_cik(100000), "0000100000")
  expect_equal(format_cik("320193"), "0000320193")
  expect_error(format_cik(1.5), "Not a CIK")
  expect_equal(secCIK("BRK.B"), "0001067983")
  expect_equal(secCIK("brk-b"), "0001067983")
})

test_that("a company with no facts gives an empty data frame", {
  x <- flatten_facts(list(entityName = "Empty", facts = list()), "0000000001")
  expect_equal(nrow(x), 0)
  expect_s3_class(x$end, "Date")
  expect_type(x$value, "double")
})

test_that("an old copy is used, with a warning, when a download fails", {
  local_company()
  local_mocked_bindings(sec_download = function(...) stop("offline"))
  expect_warning(x <- secCompanyFacts(CIK = 1234, max_age_days = 0), "offline")
  expect_equal(nrow(x), 3)
  expect_error(secCompanyFacts(CIK = 99), "offline")
})

test_that("a download is saved and then reused; a broken one isn't", {
  dir <- local_company()
  body <- '{"cik":99,"entityName":"New","facts":{}}'
  local_mocked_bindings(sec_download = function(...) charToRaw(body))
  expect_equal(nrow(secCompanyFacts(CIK = 99)), 0)
  local_mocked_bindings(sec_download = function(...) stop("should not download"))
  expect_equal(nrow(secCompanyFacts(CIK = 99)), 0)
  local_mocked_bindings(sec_download = function(...) charToRaw('{"cik":'))
  expect_error(secCompanyFacts(CIK = 98), "valid JSON")
  expect_equal(list.files(file.path(dir, "edgar"), "98|part"), character())
})

test_that("nothing is sent without a user agent or soon after a refusal", {
  withr::local_envvar(SEC_USER_AGENT = "")
  expect_error(sec_download("https://example.invalid"), "SEC_USER_AGENT")
  withr::local_envvar(SEC_USER_AGENT = "Test")
  old <- state$refused_at
  withr::defer(state$refused_at <- old)
  state$refused_at <- now()
  expect_error(sec_download("https://example.invalid"), class = "sec_refused")
})
