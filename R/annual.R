#' One figure per fiscal year
#'
#' Boils the output of [secCompanyFacts()] down to one row per fiscal year for
#' one kind of figure. Quarterly figures are dropped. Where several annual
#' reports give the same year, the latest filing is used, so revised figures
#' replace the originals.
#'
#' Annual reports are forms 10-K, 20-F and 40-F, and their amendments. A figure
#' for a period, such as net income, must cover about a year (350 to 380 days),
#' so a short year after a change of year end is left out. A balance, such as
#' total assets, must fall on the last day of a fiscal year. If a company changed
#' its year end, years can overlap; you get a warning with the dates.
#'
#' @section Stock splits:
#' Per-share figures and share counts are as last reported. An annual report
#' restates only the last two or three years after a split, so earlier years are
#' on the old basis and the series can jump.
#'
#' @param facts Output of [secCompanyFacts()]. Several companies' facts can be
#'   stacked; each is handled separately.
#' @param tag The tag, such as `"NetIncomeLoss"`. Companies change tags over
#'   time, so you can give several, in order of preference: for each year, the
#'   first one with a figure is used.
#' @param unit The unit, such as `"USD"`. Needed only when the annual figures
#'   are in more than one.
#' @return A tibble with one row per company and fiscal year, oldest first:
#'   `cik`, `entity`, `end` (the last day of the fiscal year), `value`, `unit`,
#'   `tag`, `form`, `filed` and `accn` (the filing the figure came from).
#' @examples
#' \dontrun{
#' apple <- secCompanyFacts("AAPL")
#' secAnnual(apple, "NetIncomeLoss")
#' secAnnual(apple, c("RevenueFromContractWithCustomerExcludingAssessedTax",
#'                    "Revenues", "SalesRevenueNet"))
#' }
#' @export
secAnnual <- function(facts, tag, unit = NULL) {
  needed <- c("cik", "entity", "tag", "unit", "start", "end", "value", "form",
              "filed", "accn")
  if (!is.data.frame(facts) || !all(needed %in% names(facts))) {
    stop("`facts` must be the output of secCompanyFacts().", call. = FALSE)
  }
  if (!is.character(tag) || !length(tag) || anyNA(tag)) {
    stop("`tag` must be one or more tag names, as text.", call. = FALSE)
  }
  if (!any(facts$tag %in% tag)) stop(unknown_tag(tag, facts$tag), call. = FALSE)

  annual <- facts[facts$form %in% annual_forms, needed]
  days <- as.numeric(annual$end - annual$start)
  full_year <- !is.na(days) & days >= 350 & days <= 380
  x <- annual[annual$tag %in% tag &
                (full_year | (is.na(annual$start) & on_year_end(annual, full_year))), ]

  if (is.null(unit)) {
    units <- unique(x$unit)
    if (length(units) > 1) {
      stop("These figures come in several units: ", paste(units, collapse = ", "),
           ". Choose one with `unit`.", call. = FALSE)
    }
  } else {
    x <- x[x$unit %in% unit, ]
  }

  # Filings can date the same year end a few days apart (31 December in one,
  # 1 January in the next), so days close together count as one year.
  x <- x[order(x$cik, x$end, method = "radix"), ]
  gap <- c(Inf, as.numeric(diff(x$end)))[seq_len(nrow(x))]
  year <- cumsum(!duplicated(x$cik) | gap > 15)

  # Best row first within each year: preferred tag, then latest filing.
  best <- order(year, match(x$tag, tag), -as.numeric(x$filed), x$accn,
                method = "radix")
  x <- x[best[!duplicated(year[best])], ]
  warn_overlap(x)
  x[c("cik", "entity", "end", "value", "unit", "tag", "form", "filed", "accn")]
}

# After a change of year end, a company may report full years to both dates.
warn_overlap <- function(x) {
  gap <- c(Inf, as.numeric(diff(x$end)))[seq_len(nrow(x))]
  short <- duplicated(x$cik) & gap < 340
  if (any(short)) {
    warning("Less than a year apart, probably after a change of year end: ",
            paste(unique(x$entity[short]), collapse = ", "), " (",
            paste(x$end[short], collapse = ", "), "). Check before adding years ",
            "together or working out growth.", call. = FALSE)
  }
}

annual_forms <- c("10-K", "10-K/A", "20-F", "20-F/A", "40-F", "40-F/A")

# Which rows are dated on the last day of a fiscal year? Annual reports also
# hold balances on other days (quarter ends, the date of an acquisition). A
# year end is a day on which full-year figures end, or the day before they
# start, which covers the oldest balance sheet.
on_year_end <- function(annual, full_year) {
  key <- function(cik, day) paste(cik, as.numeric(day))
  y <- unique(annual[full_year, c("cik", "tag", "start", "end")])
  ends <- c(key(y$cik, y$end), key(y$cik, y$start - 1))
  key(annual$cik, annual$end) %in% ends
}

unknown_tag <- function(tag, known) {
  known <- unique(known)
  same <- known[tolower(known) %in% tolower(tag)]
  near <- known[grepl(tolower(tag[1]), tolower(known), fixed = TRUE)]
  hint <- utils::head(c(same, setdiff(near, same)), 5)
  paste0("No figures tagged ", paste(tag, collapse = " or "), ".",
         if (length(hint)) paste0(" Did you mean ", paste(hint, collapse = ", "), "?"))
}
