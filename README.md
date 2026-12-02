# byomkesh; *Satyanweshi* (the truth-seeker) for news texts.

[![R-universe version](https://atrimukherjee.r-universe.dev/badges/byomkesh)](https://atrimukherjee.r-universe.dev/byomkesh)

I grew up with detective novels and film noir, and this simple project is an ode to childhood memories, my love for sleuths, and the grimy atmosphere of dirty vigilante work. I present 'byomkesh', named after Sharadindu Bandyopadhyay's immortal detective, Byomkesh Bakshi. 

_byomkesh_ is a simple, easy-to-use, beginner-friendly text scraper that can extract (news) texts from news websites for qualitative, quantitative, and computational analyses. It is an R package that takes a list of news URLs (for example a [Media Cloud](https://www.mediacloud.org/) export) and brings back the full
text of each article, for research on news content. It is primarily designed for media studies and communication scientists, but its applicability extends to anyone who would like to use it. This is my first open-source scraper, so expect occasional bugs and downtime, but the sleuth will be back in no time! 

I hope you enjoy byomkesh as much as I had fun with making him! 

Its methods:

- **Knocks before entering.** It reads each site's `robots.txt` rules and waits between visits, so it never overloads a site.
- **Calls back when someone's busy.** If a site is slow or busy, it tries again later.
- **Keeps careful case notes.** Stop it at any time; run the same command again and it carries on where it left off.
- **Notes every mention.** It finds your keywords (in any script, Devanagari included) and saves the surrounding text.
- **Checks the archives.** If a story has been taken down, it can look for a copy in the Internet Archive.

---

## Contents

1. [Install](#1-install)
2. [Quick start](#2-quick-start)
3. [Example: how often did the news mention Charli XCX last year?](#3-example-how-often-did-the-news-mention-charli-xcx-last-year)
4. [What you get back](#4-what-you-get-back)
5. [Options](#5-options)
6. [Using it from the command line](#6-using-it-from-the-command-line)
7. [Good practice](#7-good-practice)
8. [Troubleshooting](#8-troubleshooting)
9. [Citing byomkesh](#9-citing-byomkesh)

---

## 1. Install

You need R (version 4.1 or newer). In R or RStudio, run:

```r
install.packages("byomkesh", repos = c("https://atrimukherjee.r-universe.dev",
                                       "https://cloud.r-project.org"))
```

This installs a ready-built version for Windows, macOS or Linux. To get the very latest
development version instead:

```r
install.packages("remotes")
remotes::install_github("AtriMukherjee/byomkesh")
```

## 2. Quick start

**Step 1. Make a list of links.** Any spreadsheet saved as CSV works, as long as it has a column
called `url`. An `id` column is optional; if it is missing, byomkesh makes one for each link.

| id | url |
|---|---|
| 1 | https://www.example-news.com/music/story-one |
| 2 | https://www.example-news.com/culture/story-two |

A [Media Cloud](https://www.mediacloud.org/) export already has these columns and works as it is.

**Step 2. Collect the articles.**

```r
library(byomkesh)

byomkesh("my_links.csv", "my_articles.jsonl",
         email    = "you@university.edu",      # lets website owners contact you if needed
         patterns = "charli\\s*xcx")           # words to look for (optional)
```

You will see progress messages as it works. With the default pause of 2 seconds between visits
to the same site, expect roughly 1,500 articles an hour from a single outlet, and more when your
list mixes many outlets.

**Step 3. Open the results.**

```r
articles <- read_results("my_articles.jsonl")
View(articles)
```

Each row is one article, with its text, metadata and keyword counts (see
[What you get back](#4-what-you-get-back)).

To try it right now with two example links that come with the package:

```r
byomkesh(system.file("extdata", "example_urls.csv", package = "byomkesh"),
         "example.jsonl", patterns = "charli\\s*xcx")
read_results("example.jsonl")[, c("url", "status", "n_words", "n_hits")]
```

## 3. Example: how often did the news mention Charli XCX last year?

Suppose you are studying pop stars in the press. Media Cloud can tell you **how many stories**
mention Charli XCX, but not **how much** each one talks about her: is she the subject of the
story, or one name in a list of festival headliners? For that you need the full text, and that is
what byomkesh collects.

**1. Find the articles.** Search [Media Cloud](https://www.mediacloud.org/) for
`"charli xcx"` in a collection such as US or UK national news, set the dates to the last 12
months, and download the results as CSV, e.g. `charli_mediacloud.csv`. The file has the links,
outlet names and dates, but not the text.

**2. Test on a small sample first.** Collect 50 articles and check that the text looks right:

```r
library(byomkesh)

byomkesh("charli_mediacloud.csv", "charli_articles.jsonl",
         email    = "you@university.edu",
         patterns = "charli\\s*xcx",
         limit    = 50)

test <- read_results("charli_articles.jsonl")
table(test$status)
cat(substr(test$text[1], 1, 1000))       # read the start of the first article
```

**3. Collect everything.** Run the same command without `limit`. It skips the 50 it already has.
If your laptop sleeps or the connection drops, just run it again.

```r
byomkesh("charli_mediacloud.csv", "charli_articles.jsonl",
         email    = "you@university.edu",
         patterns = "charli\\s*xcx")
```

**4. Try again for links that failed** (sites that were down or busy), using the Internet Archive
for stories that have disappeared:

```r
byomkesh("charli_mediacloud.csv", "charli_articles.jsonl",
         email = "you@university.edu", patterns = "charli\\s*xcx",
         retry_failed = TRUE, wayback = TRUE)
```

**5. Count the mentions.** Join the articles back to Media Cloud's outlet names and dates, keep
real articles, and add it all up:

```r
articles <- read_results("charli_articles.jsonl")
meta     <- read.csv("charli_mediacloud.csv", colClasses = "character")
articles <- merge(articles, meta[, c("id", "media_name", "publish_date")], by = "id")

# keep pages where a proper article was found (filters out paywall and cookie notices)
good <- subset(articles, status == "ok" & n_words >= 150)

# total mentions across all outlets
sum(good$n_hits)

# mentions per outlet: the top 10
by_outlet <- aggregate(cbind(articles = 1, mentions = n_hits) ~ media_name, data = good, FUN = sum)
head(by_outlet[order(-by_outlet$mentions), ], 10)

# mentions per month: when was she in the news most?
good$month <- substr(good$publish_date, 1, 7)
aggregate(n_hits ~ month, data = good, FUN = sum)
```

**6. Look closer.** Separate stories *about* her from passing mentions, and count a second term
in the texts you already have, without collecting anything again:

```r
# 5 or more mentions: probably a story about her; 1 mention: probably in passing
good$kind <- ifelse(good$n_hits >= 5, "about her", ifelse(good$n_hits == 1, "passing", "some"))
table(good$kind)

# how many of these stories also talk about "brat"? (\\b stops it matching "bratwurst")
good$brat <- vapply(good$text, function(t) find_hits(t, "\\bbrat\\b")$n, integer(1))
mean(good$brat > 0)

# read her name in context
cat(head(good$contexts[good$n_hits > 0], 5), sep = "\n\n")
```

From here you can code the contexts by hand, or pass the `text` column to any text-analysis
package (`quanteda`, `tidytext`, etc.).

**7. Check each outlet.** News sites are built differently, so look at how the collection went for
each one before you trust the numbers:

```r
summarise_results(articles)                 # one row per outlet: links, how many worked, median words
sample_results(articles, per_host = 3)      # three random articles per outlet to read by eye
```

An outlet with a very low `median_words` is usually one where the text was not extracted properly.
If you need to handle such an outlet yourself, `byomkesh()` has an `extractor` argument: a function
that takes the page's HTML and returns a list with at least `text`.

### Another worked example: whose housing crisis is it?

The package also comes with a fully commented script that asks whether housing-crisis coverage
talks more about renters or homeowners. It collects the articles, compares the two groups overall
and per outlet, pulls out the saved passages, and writes a tidy CSV. To open your own copy:

```r
file.copy(system.file("examples", "housing_example.R", package = "byomkesh"), ".")
file.edit("housing_example.R")
```

It runs straight away on the small example list that ships with the package. Put your own links in
`housing_links.csv` (with a `url` column) to run it for real.

## 4. What you get back

One row per link, with these columns:

| column | what it holds |
|---|---|
| `id`, `url` | from your input file |
| `final_url` | the address after any redirects |
| `status` | what happened (see below) |
| `http_status` | the website's response code (200 = fine, 404 = not found, ...) |
| `fetched_at` | when it was collected (UTC) |
| `source` | `live`, or `wayback` if it came from the Internet Archive |
| `title`, `author`, `date`, `language` | as published on the page, where available |
| `n_words` | length of the extracted text |
| `n_hits` | how many times your `patterns` appear |
| `contexts` | up to 5 passages around the hits (250 characters either side) |
| `error` | what went wrong, if anything |
| `text` | the full article text |

| status | meaning | what to do |
|---|---|---|
| `ok` | text extracted | check `n_words` (see below) |
| `empty_extraction` | page loaded but no article text found | often a video or photo page; open the link to check |
| `not_html` | a PDF, image or other file | collect separately if you need it |
| `http_error` | the site said no (e.g. 404 not found, 403 forbidden) | try `retry_failed = TRUE, wayback = TRUE` |
| `error` | network problem or timeout | try `retry_failed = TRUE` later |
| `robots_blocked` | the site's rules ask robots not to visit this page | respect it, or ask the site for permission |
| `robots_unavailable` | the site's rules could not be read | try `retry_failed = TRUE` later |

**`ok` means some text was found, not that it is the article.** Paywall messages and cookie
banners also count. Keeping rows with `n_words >= 150` removes most of these. Always read a few
articles from every outlet before trusting the results.

The output file is JSONL (one article per line), or CSV if you give it a name ending in `.csv`.
Either way, `read_results()` opens it as a table.

## 5. Options

| option | default | what it does |
|---|---|---|
| `email` | none | your contact address, sent to websites with each request (recommended) |
| `patterns` | none | words or [regular expressions](https://www.regular-expressions.info/quickstart.html) to count; upper/lower case is ignored |
| `window` | `250` | characters of context saved around each hit |
| `limit` | all | only collect this many new links (useful for testing) |
| `domains` | all | only these sites, e.g. `c("theguardian.com", "rollingstone.com")`; includes subdomains |
| `delay` | `2` | seconds to wait after a visit to a site before the next one, counted from the end of the previous visit (a site's own `Crawl-delay` wins if longer) |
| `retry_failed` | `FALSE` | try again for links that failed earlier |
| `wayback` | `FALSE` | look in the Internet Archive for pages that fail |
| `save_html` | none | a folder to also save each raw web page in |
| `url_col`, `id_col` | `"url"`, `"id"` | column names in your input file, if they are different |
| `timeout`, `retries` | `30`, `3` | how long to wait for a site, and how many times to retry |

See `?byomkesh` in R for the full reference.

**Writing patterns.** `"charli xcx"` finds that exact phrase, in any mix of upper and lower case.
`"charli\\s*xcx"` also finds "CharliXCX" and "Charli  XCX" (`\\s*` means "any spaces").
`"\\bbrat\\b"` finds "brat" but not "bratwurst" (`\\b` means "word boundary"). To count several
things at once, give several patterns: `patterns = c("charli\\s*xcx", "\\bbrat\\b")`; `n_hits` is then
their combined count. Patterns in Hindi or other scripts work the same way.

## 6. Using it from the command line

Useful for long runs on a server. Each R option has a command-line form:

```sh
Rscript -e 'byomkesh::run_cli()' charli_mediacloud.csv charli_articles.jsonl \
    --email you@university.edu --pattern "charli\\s*xcx" --limit 50

Rscript -e 'byomkesh::run_cli()' --help      # list every option
```

## 7. Good practice

- **Give your email.** Website owners can then contact you instead of blocking you.
- **Start small.** Use `limit = 50` and read the results before collecting thousands of articles.
- **Be patient.** The pauses between visits are deliberate. Don't lower `delay` below 1 second.
- **Respect `robots_blocked`.** Skipping robots rules (`respect_robots = FALSE`) is only for sites
  that have given you permission.
- **Mind copyright.** Article texts belong to their publishers. Use them for analysis, and when you
  share your data, share the links and your codes or counts rather than the full texts.

## 8. Troubleshooting

**Lots of `http_error` with code 403 from one site.** The site blocks automated visitors. Try a
longer `delay`, or `wayback = TRUE` to use archived copies.

**Text looks wrong or includes menus and adverts.** byomkesh guesses where the article is on each
page, and some site designs fool it. Open a few of those links, and if one outlet is consistently
wrong, please [open an issue](https://github.com/AtriMukherjee/byomkesh/issues) with an example link.

**A pattern finds nothing.** Read one article that should match (`cat(articles$text[1])`) and
check the spelling there. For Hindi or other non-English patterns, also make sure your R script
is saved as UTF-8 (RStudio: *File → Save with Encoding → UTF-8*).

**It stopped halfway.** Run the same command again. Finished links are skipped.

**The output has several rows for the same link.** That happens after `retry_failed = TRUE`: the
file keeps every attempt. `read_results()` shows only the latest one.

## 9. Citing byomkesh

If you use byomkesh in your research, please cite it. Run `citation("byomkesh")` in R for the
reference, or:

> Mukherjee, A. (2026). *byomkesh: A Courteous Truth-Seeker for News Article Text* (R package
> version 0.2.0). https://github.com/AtriMukherjee/byomkesh

Found a bug or have an idea? [Open an issue](https://github.com/AtriMukherjee/byomkesh/issues).

Licensed under MIT.
