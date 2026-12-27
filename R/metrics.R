#' The figures secFinancials() can give
#'
#' Lists the names to use in [secFinancials()], what each one means, and where
#' it comes from.
#'
#' @return A tibble with one row per figure: `metric` (the name to use), `unit`
#'   (`"currency"`, `"per share"`, `"shares"` or `"ratio"`), `meaning`, and
#'   `source` (the tags tried, in order, or how it is worked out).
#' @examples
#' secMetrics()
#' @export
secMetrics <- function() {
  source <- vapply(metric_list, function(m) {
    if (is.null(m$how)) paste(m$tags, collapse = ", ") else m$how
  }, character(1))
  tibble::tibble(
    metric = names(metric_list),
    unit = unname(vapply(metric_list, `[[`, character(1), "unit")),
    meaning = unname(vapply(metric_list, `[[`, character(1), "meaning")),
    source = unname(source)
  )
}

reported <- function(unit, meaning, ...) {
  list(unit = unit, meaning = meaning, tags = c(...))
}
# `needs` names the figures and parts that `from` works with.
# `suspect` says for which years the result looks wrong, and `why` gives the reason.
worked_out <- function(unit, meaning, how, needs, from, suspect = NULL, why = NULL) {
  list(unit = unit, meaning = meaning, how = how, needs = needs, from = from,
       suspect = suspect, why = why)
}

# In the order secMetrics() lists them.
metric_list <- list(
  revenue = reported(
    "currency", "Sales for the year",
    "Revenues", "RevenueFromContractWithCustomerExcludingAssessedTax",
    "SalesRevenueNet", "RevenueFromContractWithCustomerIncludingAssessedTax",
    "SalesRevenueGoodsNet"),
  gross_profit = worked_out(
    "currency", "Revenue less the cost of what was sold",
    "GrossProfit, or revenue less CostOfRevenue or CostOfGoodsAndServicesSold",
    c("gross_reported", "revenue", "cost"),
    function(d) first_known(d$gross_reported, d$revenue - d$cost)),
  operating_income = reported(
    "currency", "Profit from the business before interest and tax",
    "OperatingIncomeLoss"),
  ebitda = worked_out(
    "currency", "Operating income before depreciation and amortization",
    "operating_income + depreciation and amortization",
    c("operating_income", "dna"), function(d) d$operating_income + d$dna),
  net_income = reported(
    "currency", "Profit for the year, after everything",
    "NetIncomeLoss", "ProfitLoss"),
  eps = reported(
    "per share", "Earnings per share, diluted, adjusted for splits",
    "EarningsPerShareDiluted", "EarningsPerShareBasicAndDiluted"),
  dividends_per_share = worked_out(
    "per share", "Dividends per share for the year, adjusted for splits",
    "CommonStockDividendsPerShareDeclared, CommonStockDividendsPerShareCashPaid",
    c("dps_declared", "dps_paid", "paid_common", "paid_all", "shares_diluted"),
    function(d) {
      # The first that looks right; if neither does, the first there is
      best <- ifelse(is_part_year(d$dps_declared, d), NA_real_, d$dps_declared)
      best <- first_known(best, ifelse(is_part_year(d$dps_paid, d), NA_real_, d$dps_paid))
      first_known(best, first_known(d$dps_declared, d$dps_paid))
    },
    suspect = function(d) is_part_year(d$dividends_per_share, d),
    why = "much less than the dividends paid; may be one quarter's, not the year's"),
  shares_diluted = worked_out(
    "shares", "Average number of shares in the year, diluted, adjusted for splits",
    paste("WeightedAverageNumberOfDilutedSharesOutstanding,",
          "WeightedAverageNumberOfShareOutstandingBasicAndDiluted"),
    c("shares_reported", "eps", "net_income"), function(d) d$shares_reported,
    suspect = function(d) is_too_few(d),
    why = "too few for the earnings per share; may be in thousands or millions"),
  shares_outstanding = reported(
    "shares", "Number of shares at the end of the year, adjusted for splits",
    "CommonStockSharesOutstanding"),
  operating_cash_flow = reported(
    "currency", "Cash from running the business",
    "NetCashProvidedByUsedInOperatingActivities"),
  assets = reported("currency", "Everything the company owns", "Assets"),
  equity = reported(
    "currency", "Shareholders' equity (book value)",
    "StockholdersEquity",
    "StockholdersEquityIncludingPortionAttributableToNoncontrollingInterest"),
  debt = worked_out(
    "currency", "Long-term and short-term borrowing",
    paste("LongTermDebtNoncurrent + LongTermDebtCurrent, or LongTermDebt; plus",
          "ShortTermBorrowings or CommercialPaper"),
    c("debt_all", "debt_long", "debt_long_due", "debt_due", "debt_short"),
    function(d) total_debt(d)),
  gross_margin = worked_out(
    "ratio", "Gross profit as a share of revenue", "gross_profit / revenue",
    c("gross_profit", "revenue"), function(d) divide(d$gross_profit, d$revenue)),
  net_margin = worked_out(
    "ratio", "Net income as a share of revenue", "net_income / revenue",
    c("net_income", "revenue"), function(d) divide(d$net_income, d$revenue)),
  roe = worked_out(
    "ratio", "Return on equity",
    "net_income / average of equity at the start and end of the year",
    c("net_income", "equity"), function(d) {
      divide(d$net_income, (d$equity + year_before(d$equity, d$end)) / 2)
    }),
  debt_to_equity = worked_out(
    "ratio", "Debt compared with shareholders' equity", "debt / equity",
    c("debt", "equity"), function(d) divide(d$debt, d$equity))
)

# Figures used only to work out others.
part <- function(unit, ...) reported(unit, NULL, ...)
metric_parts <- list(
  shares_reported = part("shares", "WeightedAverageNumberOfDilutedSharesOutstanding",
                         "WeightedAverageNumberOfShareOutstandingBasicAndDiluted"),
  gross_reported = part("currency", "GrossProfit"),
  cost = part("currency", "CostOfRevenue", "CostOfGoodsAndServicesSold"),
  dna = part("currency", "DepreciationDepletionAndAmortization",
             "DepreciationAndAmortization", "DepreciationAmortizationAndAccretionNet"),
  dps_declared = part("per share", "CommonStockDividendsPerShareDeclared"),
  dps_paid = part("per share", "CommonStockDividendsPerShareCashPaid"),
  paid_common = part("currency", "PaymentsOfDividendsCommonStock"),
  paid_all = part("currency", "PaymentsOfDividends"),
  debt_all = part("currency", "LongTermDebt"),
  debt_long = part("currency", "LongTermDebtNoncurrent",
                   "LongTermDebtAndCapitalLeaseObligations"),
  debt_long_due = part("currency", "LongTermDebtCurrent",
                       "LongTermDebtAndCapitalLeaseObligationsCurrent"),
  debt_due = part("currency", "DebtCurrent"),
  debt_short = part("currency", "ShortTermBorrowings", "CommercialPaper")
)

# Some companies tag one quarter's dividend as the year's: is a figure much less
# than what was paid? PaymentsOfDividends can include preferred dividends, so there
# only about a quarter of it counts.
is_part_year <- function(dps, d) {
  shares <- ifelse(is_too_few(d), NA_real_, d$shares_diluted)
  of_common <- dps * shares / d$paid_common
  of_all <- dps * shares / d$paid_all
  ifelse(is.finite(of_common), of_common < 0.4,
         is.finite(of_all) & of_all > 0.2 & of_all < 0.3)
}

# Some companies file thousands or millions of shares as single ones.
is_too_few <- function(d) {
  fit <- abs(d$shares_reported * d$eps / d$net_income)
  is.finite(fit) & d$eps != 0 & fit < 0.01
}

first_known <- function(x, y) ifelse(is.na(x), y, x)

# A ratio to nothing, or to less than nothing, has no meaning.
divide <- function(x, y) ifelse(y > 0, x / y, NA_real_)

# The figure a year earlier, or NA if that year is missing.
year_before <- function(x, end) {
  i <- vapply(end, function(e) {
    match(TRUE, abs(as.numeric(end) - (as.numeric(e) - 365)) <= 20)
  }, integer(1))
  x[i]
}

# Parts that aren't reported count as nothing, as long as there is a figure for
# long-term debt.
total_debt <- function(d) {
  none <- function(x) first_known(x, 0)
  # LongTermDebt usually includes what is due within a year
  long <- ifelse(is.na(d$debt_long) | is.na(d$debt_long_due),
                 pmax(d$debt_long, d$debt_all, na.rm = TRUE),
                 d$debt_long + d$debt_long_due)
  # DebtCurrent is everything due within a year
  ifelse(!is.na(d$debt_long) & !is.na(d$debt_due),
         pmax(d$debt_long + d$debt_due, long),
         long + none(d$debt_short))
}
