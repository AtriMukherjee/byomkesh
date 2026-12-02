# byomkesh (development version)

* New `summarise_results()`: one row per news outlet with the number of links, how many worked, the
  median word count and the share of articles with keyword hits. It shows which outlets need a closer look.
* New `sample_results()`: draws a few collected articles per outlet at random so you can read them
  and check that the extraction is right.
* New `extractor` argument in `byomkesh()`: give your own function to extract the text for an outlet
  that the default extractor reads badly.
* The `delay` is now counted from the end of the previous visit to a site, not from its start. Before,
  a slow page could make the next visit follow immediately.
* Keyword patterns now run with `(*UCP)`, so `\b` and `\w` recognise letters outside A-Z (for example
  accented letters; some Devanagari vowel signs may still not count as word characters).
* When nothing new needs fetching, the run says "Nothing new to fetch" instead of printing an empty
  "Done:" line.
* New worked example script, `inst/examples/housing_example.R`: whose housing crisis is the news
  talking about, renters or homeowners? Open it with
  `system.file("examples", "housing_example.R", package = "byomkesh")`.
* A small ASCII detective greets you after `library(byomkesh)` in interactive sessions. Silence it
  with `suppressPackageStartupMessages(library(byomkesh))`.

# byomkesh 0.2.0

First public release as an R package.

## Robustness

* One bad URL no longer stops a run: unexpected failures become an `error` row with the message,
  and the run continues.
* PDFs, images and other non-HTML files are recorded as `not_html` instead of crashing the run.
* Character sets are detected from the `Content-Type` header, then `<meta charset>`, then UTF-8 or
  windows-1252, so non-UTF-8 pages are no longer lost.
* Pages wrapped in a page-wide `<form>` (common on ASP.NET sites) are now extracted.
* JSON-LD values that are arrays or objects (headline, language, date, author) are reduced to single
  strings, which fixes failed pages and duplicate CSV rows.
* A half-written last line from an interrupted run is ignored and that URL is fetched again.
* Runs from a shell without a UTF-8 locale (cron, some editors) now match non-ASCII patterns such as
  Devanagari; the locale is restored afterwards.

## Politeness and retries

* `robots.txt` `Crawl-delay` is honoured (capped at 30 seconds).
* A `robots.txt` that cannot be fetched (5xx or network error) gives the new status
  `robots_unavailable`, which `retry_failed` retries.
* Addresses that don't exist are not retried; there is no wasted sleep after the last attempt, and the
  real error message is kept.
* The Internet Archive lookup is rate-limited and fetches the original page without the archive toolbar.

## Features

* `read_results()` reads JSONL or CSV output back into a data.frame, keeping the latest attempt per URL.
* `retry_failed` retries only `error`, `http_error` and `robots_unavailable` rows.
* `domains` matches subdomains and ignores `www.`.
* URLs that differ only by tracking parameters (`utm_*`, `fbclid`, ...) are treated as one.
* JSONL output stores `contexts` as an array.
* `run_cli()` provides the command-line interface: `Rscript -e 'byomkesh::run_cli()' --help`.
* `citation("byomkesh")` gives a reference to cite.

# byomkesh 0.1.0

* Initial standalone script.
