# secCompanyFacts

Company figures from the SEC's free `companyfacts` service, which goes back to about 2009: a
simple table of the main ones, or every tagged figure a company has reported.

```r
library(secCompanyFacts)

secFinancials("AAPL", c("eps", "dividends_per_share"))
#>     year   eps dividends_per_share
#>  1  2017  2.30               0.6
#>  2  2018  2.98               0.68
#>  ...
#> 10  2026  8.98               1.06
```

That is the last ten fiscal years, adjusted for stock splits. `secMetrics()` lists the figures you
can ask for, such as `revenue`, `gross_margin`, `ebitda`, `roe` and `debt_to_equity`. Several
companies work too: `secFinancials(c("KO", "PEP"), "roe")`. With `last_12_months = TRUE`, a last row
covers the twelve months to the latest quarterly report.

For everything a company has reported:

```r
apple <- secCompanyFacts("AAPL")
apple <- secCompanyFacts(CIK = 320193)   # the same
```

There is one row per figure per filing. The main columns are `taxonomy`, `tag`, `label`,
`unit`, `start`, `end`, `value`, `form` and `filed`; see `?secCompanyFacts` for all of them.

Also: `secTickers()` lists the SEC's symbols, and `secCIK("AAPL")` looks one up.

## Set up

1. Install it, with its guide (building the guide needs the knitr and rmarkdown packages):

   ```r
   install.packages(c("remotes", "knitr", "rmarkdown"))
   remotes::install_github("randalleclayton/secCompanyFacts", build_vignettes = TRUE)
   ```

2. The SEC asks who is downloading. Add this line to `~/.Renviron`, then restart R:

   ```
   SEC_USER_AGENT="Your Name you@example.com"
   ```

New to SEC data? Start with the guide, [Getting started with SEC company
data](https://github.com/randalleclayton/secCompanyFacts/blob/main/vignettes/getting-started.Rmd). It includes a table of common figures and their tags.

## Examples

Find a tag by searching for words in its name and definition:

```r
secFindTag(apple, "repurchase")
secFindTag(apple, "earnings share diluted")
```

`last` shows whether the company still uses it.

One figure per fiscal year. Each filing repeats earlier years; `secAnnual()` drops the
quarters and keeps the latest filing for each year:

```r
secAnnual(apple, "NetIncomeLoss")
```

If the company has changed tags, give several, in order of preference:

```r
secAnnual(apple, c("RevenueFromContractWithCustomerExcludingAssessedTax",
                   "Revenues", "SalesRevenueNet"))
```

One figure per quarter. The fourth quarter is rarely reported by itself, and cash flows only as
totals for the year to date, so `secQuarterly()` works those out by subtraction and marks them
`derived`:

```r
secQuarterly(apple, "NetIncomeLoss")
secQuarterly(apple, "NetCashProvidedByUsedInOperatingActivities")
```

The twelve months to the latest report, without waiting for the next annual one:

```r
secTrailing(apple, "NetIncomeLoss")
```

This is the last fiscal year, plus this year to date, less the same part of last year. The three
parts are in `year`, `ytd` and `ytd_before`.

Several companies:

```r
both <- bind_rows(lapply(c("AAPL", "MSFT"), secCompanyFacts))
secAnnual(both, "NetIncomeLoss")
```

One figure for all companies, in a single request:

```r
secFrame("NetIncomeLoss", 2025)
```

Funds, subsidiaries and unlisted companies are included. To keep those with a ticker symbol:

```r
secFrame("NetIncomeLoss", 2025) |>
  inner_join(distinct(secTickers(), cik, .keep_all = TRUE), by = "cik")
```

Anything else from the SEC, with the same care about requests:

```r
secDownload("https://data.sec.gov/submissions/CIK0000320193.json", "apple_filings.json")
```

## Things to know

- **`fy` and `fp` describe the filing, not the figure.** A 2025 10-K gives 2024's figures
  `fy` 2025. Use `start` and `end`.
- **Companies change tags over time.** Revenue, for one, is often under two or three; `first` and
  `last` in `secFindTag()` show when each was used.
- **Filings contain mistakes.** Some companies file millions as billions, say. You get the
  SEC's figures as filed; `secFinancials()` warns about some that look wrong. Others stand out in
  `secFrame()`, where the largest figures come first, so check any that surprise you.
- **Only `secFinancials()` adjusts for stock splits.** With `secAnnual()`, the last two or
  three years before a split are usually restated and earlier ones aren't, so the series can jump.
- **Not included:** figures by segment, product or share class, a company's own custom tags,
  and companies that don't tag their filings.

## Downloads

Requests are at least 5 seconds apart. Responses are saved and reused for a day (30 days for
the ticker list); use `max_age_days = 0` for a fresh copy. After a refusal by the SEC, nothing
is sent for 10 minutes. `secClearCache()` deletes saved files; a large company's is several
megabytes.

| Option | Default |
|---|---|
| `secCompanyFacts.wait` | `5` (seconds between requests; at least 0.1) |
| `secCompanyFacts.cache_dir` | `tools::R_user_dir("secCompanyFacts", "cache")` |

## How this package was made

Randy Clayton designed and directed this package, and the code, tests and documentation were
written mostly by Claude, Anthropic's AI model. It was tested on the SEC filings of about 3,700
companies. Mistakes are still possible, so check important figures against the company's filings,
and please [report any problems](https://github.com/randalleclayton/secCompanyFacts/issues).

## License

MIT: free to use, change and share, with credit.
