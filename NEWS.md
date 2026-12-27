# secCompanyFacts 0.1.0

First release.

* `secFinancials()` gives a simple table of a company's main figures by year, such as earnings and
  dividends per share, adjusted for stock splits. It can add a row for the last
  twelve months. `secMetrics()` lists the figures.
* `secCompanyFacts()` gets every figure a company has tagged in its SEC filings.
* `secAnnual()`, `secQuarterly()` and `secTrailing()` pick out one figure for each year, each
  quarter, or the last twelve months.
* `secFindTag()` searches a company's tags by name and definition.
* `secFrame()` gets one figure for all companies.
* `secTickers()` and `secCIK()` look up ticker symbols.
* `secDownload()` gets any other file from the SEC.
* `secClearCache()` deletes saved files.
* The guide, `vignette("getting-started", "secCompanyFacts")`, has a table of common figures and
  their tags.
