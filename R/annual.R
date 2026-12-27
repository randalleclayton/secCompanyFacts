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
#' Filings can date the same year end a few days apart. `end` is the date the
#' company uses most, whatever the tag, so that different figures can be joined
#' by `cik` and `end`.
#'
#' @section Stock splits:
#' Per-share figures and share counts are as last reported. An annual report
#' restates only the last two or three years after a split, so earlier years are
#' on the old basis and the series can jump. [secFinancials()] adjusts for splits.
#'
#' @param facts Output of [secCompanyFacts()]. Several companies' facts can be
#'   stacked; each is handled separately.
#' @param tag The tag, such as `"NetIncomeLoss"`; [secFindTag()] helps you find
#'   it. Companies change tags over time, so you can give several, in order of preference: for each year, the
#'   first one with a figure is used.
#' @param unit The unit, such as `"USD"`. Needed only when the annual figures
#'   are in more than one.
#' @return A tibble with one row per company and fiscal year, oldest first:
#'   `cik`, `entity`, `end` (the last day of the fiscal year), `value`, `unit`,
#'   `tag`, `form`, `filed` and `accn` (the filing the figure came from).
#' @examplesIf interactive() && nzchar(Sys.getenv("SEC_USER_AGENT"))
#' apple <- secCompanyFacts("AAPL")
#' secAnnual(apple, "NetIncomeLoss")
#' secAnnual(apple, c("RevenueFromContractWithCustomerExcludingAssessedTax",
#'                    "Revenues", "SalesRevenueNet"))
#' @export
secAnnual <- function(facts, tag, unit = NULL) {
  needed <- c("cik", "entity", "tag", "unit", "start", "end", "value", "form",
              "filed", "accn")
  check_facts(facts, needed)
  check_tag(tag, facts$tag)

  annual <- facts[facts$form %in% annual_forms, needed]
  days <- as.numeric(annual$end - annual$start)
  full_year <- !is.na(days) & days >= 350 & days <= 380
  x <- annual[annual$tag %in% tag &
                (full_year | (is.na(annual$start) & on_period_end(annual, full_year))), ]

  x <- choose_unit(one_kind(x), unit)

  year <- same_day_groups(x$cik, x$end)

  # Best row first within each year: preferred tag, then latest filing.
  best <- order(year, match(x$tag, tag), -as.numeric(x$filed), x$accn,
                method = "radix")
  x <- x[best[!duplicated(year[best])], ]
  x$end <- usual_end(x, annual[full_year, ])
  warn_overlap(x, 340, "a year")
  x[c("cik", "entity", "end", "value", "unit", "tag", "form", "filed", "accn")]
}

# A tag is for periods or for balances, never both, but filings contain the odd
# cash flow dated as a balance. Keep the kind that most of a tag's figures are.
one_kind <- function(x) {
  balance <- is.na(x$start)
  share <- tapply(balance, x$tag, mean)
  x[balance == (share[x$tag] > 0.5), ]
}

# Keep one unit; with several to choose from, the user has to say which.
choose_unit <- function(x, unit) {
  if (!is.null(unit)) return(x[x$unit %in% unit, ])
  units <- unique(x$unit)
  if (length(units) > 1) {
    stop("These figures come in several units: ", paste(units, collapse = ", "),
         ". Choose one with `unit`.", call. = FALSE)
  }
  x
}

# Number the days so that each company's days close together share a number.
# Filings can date the same period end a few days apart: 31 December in one,
# 1 January in the next. Numbers rise with company, then date.
same_day_groups <- function(cik, day) {
  o <- order(cik, day, method = "radix")
  gap <- c(Inf, diff(as.numeric(day[o])))[seq_along(o)]
  group <- integer(length(o))
  group[o] <- cumsum(!duplicated(cik[o]) | gap > 15)
  group
}

# The day a company uses most for each period end, out of those close to it. The
# same day then stands for a period whatever the tag. `periods` holds all of the
# company's figures that cover a period.
usual_end <- function(x, periods) {
  days <- split(as.numeric(periods$end), periods$cik)
  days <- lapply(days, function(d) {
    n <- table(d)
    list(day = as.numeric(names(n)), n = as.integer(n))
  })
  as.Date(vapply(seq_len(nrow(x)), function(i) {
    end <- as.numeric(x$end[i])
    d <- days[[x$cik[i]]]
    near <- which(abs(d$day - end) <= 15)
    if (length(near)) d$day[near[which.max(d$n[near])]] else end
  }, numeric(1)))
}

# After a change of year end, a company may report periods to both dates.
warn_overlap <- function(x, min_days, period) {
  gap <- c(Inf, as.numeric(diff(x$end)))[seq_len(nrow(x))]
  short <- duplicated(x$cik) & gap < min_days
  if (any(short)) {
    warning("Less than ", period, " apart, probably after a change of year end: ",
            paste(unique(x$entity[short]), collapse = ", "), " (",
            paste(x$end[short], collapse = ", "), "). Check before adding ",
            "figures together or working out growth.", call. = FALSE)
  }
}

annual_forms <- c("10-K", "10-K/A", "20-F", "20-F/A", "40-F", "40-F/A")

# Which rows are dated on the last day of a period (a fiscal year, say)? Filings
# also hold balances on other days, such as the date of an acquisition. A period
# end is a day on which figures for a period end, or the day before they start,
# which covers the oldest balance sheet. `is_period` marks those figures.
on_period_end <- function(x, is_period) {
  # One number per company and day; much faster than comparing rows as text.
  day_key <- match(x$cik, unique(x$cik)) * 1e6
  end <- day_key + as.numeric(x$end)
  before_start <- day_key + as.numeric(x$start) - 1
  end %in% c(end[is_period], before_start[is_period])
}

check_tag <- function(tag, known) {
  if (!is.character(tag) || !length(tag) || anyNA(tag)) {
    stop("`tag` must be one or more tag names, as text.", call. = FALSE)
  }
  if (!any(known %in% tag)) stop(unknown_tag(tag, known), call. = FALSE)
}

unknown_tag <- function(tag, known) {
  known <- unique(known)
  same <- known[tolower(known) %in% tolower(tag)]
  near <- known[grepl(tolower(tag[1]), tolower(known), fixed = TRUE)]
  hint <- utils::head(c(same, setdiff(near, same)), 5)
  paste0("No figures tagged ", paste(tag, collapse = " or "), ".",
         if (length(hint)) paste0(" Did you mean ", paste(hint, collapse = ", "), "?"),
         " Search with secFindTag().")
}
