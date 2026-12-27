test_that("a file is saved, then reused while fresh", {
  file <- file.path(withr::local_tempdir(), "new", "x.txt")
  n <- 0
  local_mocked_bindings(sec_download = function(...) {
    n <<- n + 1
    charToRaw("hello")
  })
  expect_equal(secDownload("https://www.sec.gov/x.txt", file), file)
  secDownload("https://www.sec.gov/x.txt", file)
  expect_equal(readLines(file, warn = FALSE), "hello")
  expect_equal(n, 1)
  secDownload("https://www.sec.gov/x.txt", file, max_age_days = 0)
  expect_equal(n, 2)
})

test_that("only sec.gov addresses are accepted", {
  for (url in c("https://example.com/x", "http://www.sec.gov/x", "https://sec.gov.example.com/x")) {
    expect_error(secDownload(url, tempfile()), "sec.gov")
  }
})

test_that("a refusal can be told apart, with a saved copy and without", {
  file <- withr::local_tempfile(lines = "old")
  local_mocked_bindings(sec_download = function(...) refused("no"))
  expect_warning(secDownload("https://www.sec.gov/x", file, 0), class = "sec_refused")
  expect_equal(readLines(file), "old")
  expect_error(secDownload("https://www.sec.gov/x", tempfile()), class = "sec_refused")
  local_mocked_bindings(sec_download = function(...) stop("offline"))
  w <- expect_warning(secDownload("https://www.sec.gov/x", file, 0), class = "sec_saved_copy")
  expect_false(inherits(w, "sec_refused"))
})

test_that("a refusal by the SEC stops further requests", {
  withr::local_envvar(SEC_USER_AGENT = "Test")
  withr::local_options(secCompanyFacts.wait = 0.1)
  old <- state$refused_at
  withr::defer(state$refused_at <- old)
  state$refused_at <- -Inf
  n <- 0
  httr2::local_mocked_responses(function(req) {
    n <<- n + 1
    httr2::response(status_code = 403)
  })
  expect_error(sec_download("https://www.sec.gov/a"), class = "sec_refused")
  expect_error(sec_download("https://www.sec.gov/b"), class = "sec_refused")
  expect_equal(n, 1)
})
