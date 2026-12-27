#' The SEC's list of ticker symbols
#'
#' @param max_age_days Use the saved copy if it is no older than this.
#' @return A tibble with `symbol`, `cik` (10 digits, as text) and `name`. A
#'   company with several share classes has a row for each.
#' @export
secTickers <- function(max_age_days = 30) {
  raw <- sec_json("https://www.sec.gov/files/company_tickers.json",
                  file.path(cache_dir(), "company_tickers.json"), max_age_days)
  raw <- unname(raw)
  tibble::tibble(
    symbol = toupper(vapply(raw, function(x) x$ticker, character(1))),
    cik = vapply(raw, function(x) format_cik(x$cik_str), character(1)),
    name = vapply(raw, function(x) x$title, character(1))
  )
}

#' Look up a company's SEC number (CIK) from its ticker symbol
#'
#' @param symbol Ticker symbol, such as `"AAPL"`.
#' @return The CIK, as 10 digits of text.
#' @export
secCIK <- function(symbol) {
  if (!is.character(symbol) || length(symbol) != 1 || is.na(symbol)) {
    stop("Give one ticker symbol, as text.", call. = FALSE)
  }
  tickers <- secTickers()
  # The SEC writes share classes with a hyphen: BRK-B.
  wanted <- gsub("[./]", "-", toupper(trimws(symbol)))
  hit <- match(wanted, tickers$symbol)
  if (is.na(hit)) {
    stop("Ticker not in the SEC's list: ", symbol, ". If the company is no ",
         "longer listed, look up its number at ",
         "https://www.sec.gov/edgar/searchedgar/companysearch and use CIK.",
         call. = FALSE)
  }
  tickers$cik[hit]
}
