# byomkesh; *Satyanweshi* (the truth-seeker) for news texts.

[![R-universe version](https://atrimukherjee.r-universe.dev/badges/byomkesh)](https://atrimukherjee.r-universe.dev/byomkesh)

I grew up with detective novels and film noir, and this simple project is an ode to childhood memories, my love for sleuths, and the grimy atmosphere of dirty vigilante work. I present 'byomkesh', named after Sharadindu Bandyopadhyay's immortal detective, Byomkesh Bakshi. 

_byomkesh_ is a simple, easy-to-use, beginner-friendly text scraper that can extract (news) texts from news websites for qualitative, quantitative, and computational analyses. It is an R package that takes a list of newsURLs (for example a [Media Cloud](https://www.mediacloud.org/) export) and brings back the full
text of each article, for research on news content. It is primarily designed for media studies and communication scientists, but its applicability extends to anyone who would like to use it. This is my first open-source scraper, so expect occasional bugs and downtime, but the sleuth will be back in no time! 

I hope you enjoy byomkesh as much as I had fun with making him! 

Its methods:

- **Knocks before entering.** Reads `robots.txt`, honours `Crawl-delay`, and waits between visits to the same site.
- **Calls back when someone's busy.** Retries timeouts, 429s and 5xx responses, and gives up quickly on addresses that don't exist.
- **Keeps meticulous case notes.** Interrupt it whenever you like; re-run the same command and it picks up where it left off.
- **Reads the whole file.** Extracts text, title, author, date and language (JSON-LD, `<article>`/`<main>`, meta tags).
- **Notes every mention.** Counts keyword hits (regular expressions, in any script, Devanagari included) with surrounding context.
- **Checks the archives.** Optionally asks the Internet Archive for stories that have vanished.

No case is closed without evidence, so spot-check a sample from every outlet (see [Output](#output)).

## Install

Ready-built for Windows, macOS and Linux from [R-universe](https://atrimukherjee.r-universe.dev/byomkesh)
(no build tools needed):

```r
install.packages("byomkesh", repos = c("https://atrimukherjee.r-universe.dev",
                                       "https://cloud.r-project.org"))
```

Or the latest development version from GitHub:

```r
install.packages("remotes")
remotes::install_github("AtriMukherjee/byomkesh")
```

## Use from R

```r
library(byomkesh)

byomkesh("urls.csv", "results.jsonl",
         email    = "you@university.edu",          # added to the User-Agent so sites can contact you
         patterns = c("godi\\s*media", "lapdog media", "गोदी\\s*मीडिया"))

d <- read_results("results.jsonl")                  # one row per URL, as a data.frame
table(d$status)
```

The input needs a `url` column; an `id` column is used if present. Try the bundled example:

```r
byomkesh(system.file("extdata", "example_urls.csv", package = "byomkesh"),
         "example.jsonl", patterns = "godi\\s*media")
```

## Use from the command line

```sh
Rscript -e 'byomkesh::run_cli()' urls.csv results.jsonl --email you@university.edu \
    --pattern "godi\\s*media" --pattern "lapdog media"
Rscript -e 'byomkesh::run_cli()' --help
```

Useful options: `--domain thehindu.com` (only that site and its subdomains), `--limit 200` (try a
sample first), `--retry-failed`, `--wayback`, `--save-html DIR`, `--delay 5`.

## Output

JSONL (default) or CSV, one row per attempt with `id, url, final_url, status, http_status,
fetched_at, source, title, author, date, language, n_words, n_hits, contexts, error, text`.

| status | meaning |
|---|---|
| `ok` | text extracted |
| `empty_extraction` | page fetched, no article text found |
| `not_html` | PDF, image or other non-HTML file |
| `http_error` | the site answered 4xx/5xx |
| `error` | network or other failure (see `error`) |
| `robots_blocked` | robots.txt disallows the page |
| `robots_unavailable` | robots.txt could not be fetched (retried by `--retry-failed`) |

`ok` only means some text was found: paywall and cookie notices count too. Filter on `n_words`
and spot-check a sample from every outlet. After `--retry-failed` the file holds earlier attempts
as well; `read_results()` keeps the latest one per URL.

## Tests

```r
devtools::test()      # all HTTP is faked; no network needed
```

## License

MIT
