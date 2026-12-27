#' All of a company's facts, as a data frame
#'
#' Every figure the company has tagged in its SEC filings, back to about 2009:
#' one row per figure per filing. Give either `symbol` or `CIK`, not both.
#'
#' The same figure usually appears several times, because each filing repeats
#' earlier periods for comparison. To keep one row per period, take the latest
#' `filed`; see the README for an example.
#'
#' Figures broken down by segment, product or share class aren't in the SEC's
#' service, so they aren't here either.
#'
#' @param symbol Ticker symbol, such as `"AAPL"`. Upper or lower case;
#'   `"BRK.B"` and `"BRK-B"` both work.
#' @param CIK The SEC's number for the company: `320193`, `"0000320193"` or
#'   `"CIK0000320193"`. Use it for companies without a current ticker.
#' @param max_age_days Use the saved copy if it is no older than this many
#'   days. `0` always downloads; `Inf` never replaces a saved copy.
#' @return A tibble with the columns
#'   \describe{
#'     \item{cik, entity}{The company's SEC number (10 digits, as text) and name.}
#'     \item{taxonomy}{`"us-gaap"`, `"ifrs-full"`, `"dei"` and so on.}
#'     \item{tag, label}{The figure's tag, such as `"NetIncomeLoss"`, and its
#'       name in plain words.}
#'     \item{unit}{`"USD"`, `"shares"`, `"USD/shares"` and so on.}
#'     \item{start, end}{The period covered. `start` is `NA` for a balance on
#'       one day.}
#'     \item{value}{The figure.}
#'     \item{fy, fp, form, filed, accn}{The *filing's* fiscal year and period,
#'       form type, date and SEC accession number. `fy` and `fp` describe the
#'       filing, not the figure: a 2025 10-K gives 2024's figures `fy` 2025.
#'       Use `start` and `end` to tell which period a figure covers.}
#'     \item{frame}{The SEC's calendar period for the figure, such as
#'       `"CY2025Q4I"`, given on one row for each period it covers.}
#'     \item{description}{The tag's full definition.}
#'   }
#' @examplesIf interactive() && nzchar(Sys.getenv("SEC_USER_AGENT"))
#' apple <- secCompanyFacts("AAPL")
#' apple <- secCompanyFacts(CIK = 320193)
#' @export
secCompanyFacts <- function(symbol = NULL, CIK = NULL, max_age_days = 1) {
  if (is.null(symbol) == is.null(CIK)) {
    stop("Give either `symbol` or `CIK`, and not both.", call. = FALSE)
  }
  if (is.numeric(symbol)) {
    stop("`symbol` must be text. For an SEC number, use CIK = ", symbol[1], ".",
         call. = FALSE)
  }
  cik <- if (is.null(CIK)) secCIK(symbol) else format_cik(CIK)
  facts <- sec_json(
    sprintf("https://data.sec.gov/api/xbrl/companyfacts/CIK%s.json", cik),
    file.path(cache_dir(), "edgar", paste0("CIK", cik, ".json")),
    max_age_days,
    not_found = paste0("The SEC has no companyfacts data for CIK ", cik, ".")
  )
  flatten_facts(facts, cik)
}

# A CIK in any usual form, as the 10 digits the SEC uses in its addresses.
format_cik <- function(CIK) {
  if (length(CIK) != 1 || is.na(CIK)) stop("Give one CIK.", call. = FALSE)
  x <- if (is.numeric(CIK)) format(CIK, scientific = FALSE, digits = 15) else CIK
  digits <- sub("^CIK", "", toupper(trimws(x)))
  if (!grepl("^[0-9]{1,10}$", digits)) {
    stop("Not a CIK: ", CIK, ". It should be up to 10 digits.", call. = FALSE)
  }
  paste0(strrep("0", 10 - nchar(digits)), digits)
}

# The SEC's nested lists (taxonomy > tag > unit > figures) as one tibble.
flatten_facts <- function(facts, cik) {
  tables <- list()
  info <- list()
  for (taxonomy in names(facts$facts)) {
    for (tag in names(facts$facts[[taxonomy]])) {
      item <- facts$facts[[taxonomy]][[tag]]
      for (unit in names(item$units)) {
        d <- item$units[[unit]]
        if (!is.data.frame(d) || !nrow(d)) next
        tables[[length(tables) + 1]] <- d
        info[[length(info) + 1]] <- c(taxonomy, tag, unit,
                                      item$label %||% NA_character_,
                                      item$description %||% NA_character_)
      }
    }
  }
  n <- vapply(tables, nrow, integer(1))
  about <- function(i) rep(vapply(info, `[`, character(1), i), n)
  # A column can be missing from a table (balances have no `start`).
  column <- function(name, as) {
    as(unlist(lapply(tables, function(d) {
      if (is.null(d[[name]])) rep(NA, nrow(d)) else d[[name]]
    })))
  }
  # Each date appears many times, so convert it once.
  day <- function(x) {
    x <- as.character(x)
    days <- unique(x)
    as.Date(days, format = "%Y-%m-%d")[match(x, days)]
  }

  tibble::tibble(
    cik = rep(cik, sum(n)),
    entity = rep(facts$entityName %||% NA_character_, sum(n)),
    taxonomy = about(1),
    tag = about(2),
    label = about(4),
    unit = about(3),
    start = column("start", day),
    end = column("end", day),
    # Doubles: large integers would overflow when added.
    value = column("val", as.numeric),
    fy = column("fy", as.integer),
    fp = column("fp", as.character),
    form = column("form", as.character),
    filed = column("filed", day),
    accn = column("accn", as.character),
    frame = column("frame", as.character),
    description = about(5)
  )
}

check_facts <- function(facts, needed) {
  if (!is.data.frame(facts) || !all(needed %in% names(facts))) {
    stop("`facts` must be the output of secCompanyFacts().", call. = FALSE)
  }
}

`%||%` <- function(x, y) if (is.null(x)) y else x
