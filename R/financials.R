#' A company's main figures, year by year
#'
#' A simple table with one row per fiscal year and one column per figure, such as
#' revenue, earnings per share or return on equity. You don't need to know
#' the SEC's tags. [secMetrics()] lists the figures you can ask for.
#'
#' A figure is `NA` when the company didn't report it under any of the tags tried.
#' It doesn't mean zero: a company that pays no dividend usually reports nothing.
#'
#' Companies differ in how they report debt, and some don't report gross profit or
#' operating income at all (banks and insurers, for example). To see exactly
#' what a company reported, use [secCompanyFacts()] and [secAnnual()].
#'
#' Filings contain mistakes. Figures are given as the SEC has them, but you get a
#' warning if a dividend is far below what the company paid out, or if a number of
#' shares doesn't fit the earnings per share. Other mistakes can go unnoticed.
#'
#' `year` is the calendar year in which the fiscal year ends; one ending in the
#' first week of January counts as the year before. Some companies, mostly
#' retailers, name their years differently.
#'
#' @section Stock splits:
#' Per-share figures and numbers of shares are all put on the basis of the
#' company's latest filing, and a message says so. Splits are worked out from the
#' filings: after a split, they give earlier periods again with more shares and
#' less earnings per share. A split since the latest filing can't be seen yet.
#'
#' @param symbol One or more ticker symbols, such as `"AAPL"`.
#' @param metrics The figures you want, by their names in [secMetrics()].
#' @param years How many of the latest fiscal years to give. The SEC's data goes
#'   back to about 2009.
#' @inheritParams secCompanyFacts
#' @return A tibble with one row per fiscal year, oldest first: `year`, then a
#'   column for each of `metrics`. With several symbols, `symbol` comes first.
#'   Amounts are in US dollars unless a message says otherwise. Ratios are
#'   fractions: 0.25 is 25%.
#' @examplesIf interactive() && nzchar(Sys.getenv("SEC_USER_AGENT"))
#' # Ten years of Apple's earnings and dividends per share
#' secFinancials("AAPL", c("eps", "dividends_per_share"))
#'
#' # Two companies compared
#' secFinancials(c("KO", "PEP"), c("revenue", "net_margin", "roe"), years = 5)
#' @export
secFinancials <- function(symbol,
                          metrics = c("revenue", "net_income", "eps",
                                      "dividends_per_share"),
                          years = 10, max_age_days = 1) {
  if (!is.character(symbol) || !length(symbol) || anyNA(symbol)) {
    stop("Give one or more ticker symbols, as text.", call. = FALSE)
  }
  metrics <- unique(metrics)
  unknown <- setdiff(metrics, names(metric_list))
  if (!length(metrics) || length(unknown)) {
    stop("Not a figure secFinancials() knows: ", paste(unknown, collapse = ", "),
         ". Choose from ", paste(names(metric_list), collapse = ", "), ".",
         call. = FALSE)
  }
  if (!is.numeric(years) || length(years) != 1 || is.na(years) || years < 1) {
    stop("`years` must be a number, 1 or more.", call. = FALSE)
  }
  symbol <- unique(toupper(trimws(symbol)))
  cik <- vapply(symbol, secCIK, character(1))  # stops here if one is unknown

  tables <- lapply(seq_along(symbol), function(i) {
    facts <- secCompanyFacts(CIK = cik[[i]], max_age_days = max_age_days)
    d <- financials(facts, metrics, years)
    if (length(symbol) > 1) {
      d <- tibble::add_column(d, symbol = rep(symbol[i], nrow(d)), .before = 1)
    }
    d
  })
  do.call(rbind, tables)
}

# The table for one company, from its facts.
financials <- function(facts, metrics, years) {
  annual <- facts[facts$form %in% annual_forms, ]
  empty <- function(problem) {
    warning(facts$entity[1], ": ", problem, call. = FALSE)
    none <- rep(list(numeric()), length(metrics))
    tibble::as_tibble(c(list(year = integer()), stats::setNames(none, metrics)))
  }
  always <- c("NetIncomeLoss", "ProfitLoss", "Assets")
  if (!any(annual$tag %in% always)) {
    return(empty(paste("no annual figures under US accounting rules (US GAAP).",
                       "Try secFindTag() and secAnnual().")))
  }
  currency <- main_currency(annual[annual$tag %in% always, ])
  if (currency != "USD") {
    message(facts$entity[1], ": amounts are in ", currency, ".")
  }

  # What to look up: the figures asked for, and what they are worked out from
  need <- metrics
  repeat {
    more <- unlist(lapply(metric_list[intersect(need, names(metric_list))],
                          `[[`, "needs"))
    if (!length(setdiff(more, need))) break
    need <- union(need, more)
  }
  factors <- NULL
  look_up <- function(name) {
    m <- c(metric_list, metric_parts)[[name]]
    kind <- m$unit
    unit <- switch(kind, currency = currency, shares = "shares",
                   "per share" = paste0(currency, "/shares"))
    x <- yearly(annual, m$tags, unit)
    if (kind != "currency" && nrow(x)) {
      if (is.null(factors)) factors <<- split_factors(facts)
      x$factor <- factor_for(x$accn, x$filed, factors)
      x$value <- if (kind == "shares") x$value * x$factor else x$value / x$factor
    }
    x
  }
  is_looked_up <- vapply(need, function(n) is.null(metric_list[[n]]$needs), NA)
  found <- lapply(stats::setNames(nm = need[is_looked_up]), look_up)

  # One row per fiscal year, also for years with none of the figures
  end <- sort(unique(do.call(c, unname(lapply(
    c(found, list(yearly(annual, always, currency))), `[[`, "end")))))
  d <- c(list(end = end), lapply(found, function(x) x$value[match(end, x$end)]))
  work_out <- function(name) {
    if (is.null(d[[name]])) {
      m <- metric_list[[name]]
      for (n in m$needs) work_out(n)
      d[[name]] <<- m$from(d)
    }
  }
  for (name in metrics) work_out(name)

  # After a change of year end, two can fall in one calendar year
  year <- as.integer(format(end - 7, "%Y"))
  gaps <- rowSums(is.na(as.data.frame(d[metrics])))
  best <- order(year, gaps, -as.numeric(end))
  keep <- utils::tail(best[!duplicated(year[best])], years)

  # Give the figures as filed, but say which look wrong
  for (name in metrics) {
    m <- metric_list[[name]]
    if (is.null(m$suspect)) next
    odd <- m$suspect(d)[keep] & !is.na(d[[name]][keep])
    if (any(odd)) {
      warning(facts$entity[1], ": ", name, " looks wrong in the SEC's data for ",
              paste(year[keep][odd], collapse = ", "), " (", m$why, ").", call. = FALSE)
    }
  }

  used <- unlist(lapply(found, function(x) {
    if ("factor" %in% names(x)) x$filed[x$factor != 1 & x$end %in% end[keep]]
  }))
  if (length(used)) {
    message(facts$entity[1], ": earlier years are adjusted for ",
            describe_splits(factors$factor[factors$filed >= min(used)]), ".")
  }
  unsure <- factors$filed[factors$unsure]
  if (length(unsure) && any(vapply(found, function(x) {
    "factor" %in% names(x) && any(x$filed[x$end %in% end[keep]] <= max(unsure))
  }, NA))) {
    warning(facts$entity[1], ": the number of shares changed a lot after the filing of ",
            max(unsure), ", and the filings don't show whether it was a split. ",
            "Earlier per-share figures may be on another basis.", call. = FALSE)
  }
  tibble::as_tibble(c(list(year = year[keep]), lapply(d[metrics], `[`, keep)))
}

# secAnnual(), but with no rows instead of an error when the tags aren't there.
# `annual` holds only annual reports.
yearly <- function(annual, tags, unit) {
  if (!any(annual$tag %in% tags & annual$unit == unit)) {
    return(data.frame(end = as.Date(character()), value = numeric(),
                      filed = as.Date(character()), accn = character()))
  }
  # The caller keeps one row per calendar year, so overlaps don't matter
  suppressWarnings(secAnnual(annual, tags, unit))[c("end", "value", "filed", "accn")]
}

# Some foreign companies add a translation of the latest year into dollars.
main_currency <- function(x) names(which.max(table(x$unit)))

# `factors` run from the oldest filing used to the latest.
describe_splits <- function(factors) {
  ratio <- factors / c(factors[-1], 1)
  text <- vapply(ratio[abs(ratio - 1) > 1e-6], function(r) {
    if (r > 1) paste0(format(r, digits = 4), "-for-1") else
      paste0("1-for-", format(1 / r, digits = 4))
  }, character(1))
  paste0(if (length(text) > 1) "stock splits: " else "a ", paste(text, collapse = ", "),
         if (length(text) == 1) " stock split")
}
