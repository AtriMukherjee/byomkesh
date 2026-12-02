# Run with devtools::test() or R CMD check. All HTTP is faked; nothing touches the network.
use_utf8_locale()

# ---- fake web ---------------------------------------------------------------------------

fake_resp <- function(url, status = 200, body = "", ct = "text/html; charset=utf-8", headers = list()) {
  raw <- if (is.raw(body)) body else charToRaw(enc2utf8(body))
  h <- c(list(`content-type` = ct), headers)
  structure(list(url = url, status_code = status, headers = structure(h, class = c("insensitive", "list")),
                 content = raw), class = "response")
}

# routes: named list url -> response, or function(url) -> response / error. Unknown URLs: 404.
fake_web <- function(routes) {
  log <- new.env(); log$calls <- character(0)
  get <- function(url, ...) {
    args <- list(...)
    if (!is.null(args$query)) url <- paste0(url, "?url=", args$query$url)
    log$calls <- c(log$calls, url)
    r <- routes[[url]]
    if (is.function(r)) r <- r(url)
    if (is.null(r)) r <- fake_resp(url, 404, "not found")
    r
  }
  list(get = get, log = log)
}

article <- function(body_paras, extra_head = "", wrap = function(x) x) {
  paste0("<html lang='en'><head><meta charset='utf-8'>", extra_head, "</head><body>",
         wrap(paste0("<article>", paste0("<p>", body_paras, "</p>", collapse = ""), "</article>")),
         "</body></html>")
}
long_para <- function(word = "Words", n = 3) vapply(seq_len(n), function(i) paste(i, paste(rep(word, 30), collapse = " ")), "")

write_input <- function(urls, ids = NULL) {
  f <- tempfile(fileext = ".csv")
  d <- data.frame(url = urls, stringsAsFactors = FALSE)
  if (!is.null(ids)) d <- cbind(id = ids, d)
  utils::write.csv(d, f, row.names = FALSE)
  f
}

run <- function(urls, routes, output = tempfile(fileext = ".jsonl"), ...) {
  web <- fake_web(routes)
  suppressMessages(byomkesh(write_input(urls), output, delay = 0, http_get = web$get,
                            sleep = function(s) NULL, ...))
  list(out = output, res = read_results(output), web = web)
}

# ---- 1. one bad URL no longer stops the run ------------------------------------------------

test_that("binary / PDF responses are recorded as not_html and the run continues", {
  pdf <- as.raw(c(0x25, 0x50, 0x44, 0x46, 0x00, 0xff, 0x00, 0x13))
  r <- run(c("https://a.in/x.pdf", "https://a.in/story"),
           list("https://a.in/x.pdf" = fake_resp("https://a.in/x.pdf", body = pdf, ct = "application/pdf"),
                "https://a.in/story" = fake_resp("https://a.in/story", body = article(long_para()))))
  expect_equal(r$res$status, c("not_html", "ok"))
  expect_equal(r$res$error[1], "application/pdf")
})

test_that("binary body served as text/html does not crash", {
  junk <- as.raw(c(0x3c, 0x70, 0x3e, 0x00, 0xff, 0xfe, 0x00, 0x41))
  r <- run("https://a.in/j", list("https://a.in/j" = fake_resp("https://a.in/j", body = junk)))
  expect_true(r$res$status %in% c("ok", "empty_extraction"))
})

test_that("an unexpected error inside one URL becomes an error row", {
  out <- tempfile(fileext = ".jsonl")
  # make process_url itself fail for one URL by breaking the response object
  routes <- list("https://a.in/bad" = structure(list(), class = "not_a_response"),
                 "https://a.in/good" = fake_resp("https://a.in/good", body = article(long_para())))
  w <- fake_web(routes)
  suppressMessages(byomkesh(write_input(c("https://a.in/bad", "https://a.in/good")), out, delay = 0,
                            http_get = w$get, sleep = function(s) NULL))
  res <- read_results(out)
  expect_equal(res$status, c("error", "ok"))
  expect_true(nzchar(res$error[1]))
})

test_that("an invalid pattern fails once, up front", {
  expect_error(suppressMessages(byomkesh(write_input("https://a.in/s"), tempfile(), patterns = "(",
                                         http_get = function(...) stop("no"), sleep = function(s) NULL)),
               "Invalid --pattern")
})

# ---- 2. ASP.NET pages wrapped in <form> ----------------------------------------------------

test_that("text inside a page-wide <form> is extracted", {
  html <- article(long_para("Aspnet"), wrap = function(x) paste0("<form id='form1' method='post'>", x, "</form>"))
  d <- extract_article(html)
  expect_match(d$text, "Aspnet")
  expect_gt(count_words(d$text), 80)
})

# ---- 3. charsets ----------------------------------------------------------------------------

test_that("windows-1252 page declared in <meta> is decoded", {
  body <- iconv(paste0("<html><head><meta charset='windows-1252'></head><body><article><p>",
                       paste(rep("Café résumé naïve", 20), collapse = " "),
                       "</p></article></body></html>"), "UTF-8", "windows-1252", toRaw = TRUE)[[1]]
  r <- run("https://a.in/c", list("https://a.in/c" = fake_resp("https://a.in/c", body = body, ct = "text/html")))
  expect_match(r$res$text, "Café résumé", fixed = TRUE)
})

test_that("header charset wins, and undeclared UTF-8 (Devanagari) is detected", {
  hi <- paste(rep("गोदी मीडिया", 40), collapse = " ")
  b1 <- charToRaw(enc2utf8(paste0("<html><body><article><p>", hi, "</p></article></body></html>")))
  r <- run(c("https://a.in/h1", "https://a.in/h2"),
           list("https://a.in/h1" = fake_resp("https://a.in/h1", body = b1, ct = "text/html"),
                "https://a.in/h2" = fake_resp("https://a.in/h2", body = b1, ct = "text/html; charset=UTF-8")),
           patterns = "गोदी\\s*मीडिया")
  expect_equal(r$res$status, c("ok", "ok"))
  expect_equal(r$res$n_hits, c(40L, 40L))
})

test_that("a body that looks like a path is not opened as a file", {
  f <- tempfile(fileext = ".html")
  writeLines("<html><body><article><p>SECRET FILE CONTENTS</p></article></body></html>", f)
  # the path itself may be treated as page text, but the file must never be read
  expect_false(grepl("SECRET", extract_article(f)$text))
})

# ---- 4. JSON-LD values that are lists -------------------------------------------------------

test_that("JSON-LD arrays and objects become single strings, one CSV row per URL", {
  ld <- '<script type="application/ld+json">{"@type":"NewsArticle","headline":["First","Second"],
         "inLanguage":{"@type":"Language","name":"Hindi"},"datePublished":["2024-01-01","2024-01-02"],
         "author":[{"@type":"Person","name":"A"},{"@type":"Person","name":"B"}]}</script>'
  html <- sub("<html lang='en'>", "<html>", article(long_para(), extra_head = ld))
  d <- extract_article(html)
  expect_equal(d$title, "First"); expect_equal(d$language, "Hindi")
  expect_equal(d$date, "2024-01-01"); expect_equal(d$author, "A; B")
  out <- tempfile(fileext = ".csv")
  r <- run(c("https://a.in/ld", "https://a.in/ld2"),
           list("https://a.in/ld" = fake_resp("https://a.in/ld", body = html),
                "https://a.in/ld2" = fake_resp("https://a.in/ld2", body = html)), output = out)
  expect_equal(nrow(read_results(out, latest = FALSE)), 2)
})

test_that("JSON-LD articleBody fallback decodes entities", {
  ld <- paste0('<script type="application/ld+json">{"@type":"NewsArticle","articleBody":"',
               paste(rep("Tom &amp; Jerry&#8217;s story.", 40), collapse = " "), '"}</script>')
  d <- extract_article(paste0("<html><head>", ld, "</head><body><p>short</p></body></html>"))
  expect_match(d$text, "Tom & Jerry’s", fixed = TRUE)
})

# ---- 5. Wayback ------------------------------------------------------------------------------

test_that("Wayback fallback fetches the original page (id_) and marks the source", {
  snap <- '{"archived_snapshots":{"closest":{"available":true,"status":"200","url":"http://web.archive.org/web/20200101000000/https://a.in/gone"}}}'
  r <- run("https://a.in/gone", list(
    "https://archive.org/wayback/available?url=https://a.in/gone" =
      fake_resp("x", body = snap, ct = "application/json"),
    "https://web.archive.org/web/20200101000000id_/https://a.in/gone" =
      fake_resp("https://web.archive.org/web/20200101000000id_/https://a.in/gone", body = article(long_para()))),
    wayback = TRUE)
  expect_equal(r$res$status, "ok"); expect_equal(r$res$source, "wayback")
})

# ---- 6. retries and --retry-failed -----------------------------------------------------------

test_that("DNS failures are not retried; 503 is retried without a sleep after the last attempt", {
  sleeps <- numeric(0); calls <- 0
  f <- new_fetcher("ua", delay = 0, retries = 3, sleep = function(s) sleeps <<- c(sleeps, s),
                   http_get = function(url, ...) { calls <<- calls + 1
                     stop(structure(class = c("curl_error_couldnt_resolve_host", "error", "condition"),
                                    list(message = "Could not resolve host: nowhere.in", call = NULL))) })
  res <- f$get("https://nowhere.in/a")
  expect_null(res$resp); expect_equal(calls, 1); expect_length(sleeps, 0)
  expect_match(res$error, "resolve host")

  sleeps <- numeric(0); calls <- 0
  f <- new_fetcher("ua", delay = 0, retries = 3, sleep = function(s) sleeps <<- c(sleeps, s),
                   http_get = function(url, ...) { calls <<- calls + 1; fake_resp(url, 503) })
  res <- f$get("https://a.in/a")
  expect_equal(calls, 4); expect_equal(sleeps, c(2, 4, 8))
  expect_equal(httr::status_code(res$resp), 503)          # last response kept for the row
})

test_that("--retry-failed retries only retryable rows and read_results keeps the latest", {
  out <- tempfile(fileext = ".jsonl")
  urls <- c("https://a.in/flaky", "https://a.in/empty")
  first <- list("https://a.in/flaky" = fake_resp("https://a.in/flaky", 503),
                "https://a.in/empty" = fake_resp("https://a.in/empty", body = "<html><body></body></html>"))
  r1 <- run(urls, first, output = out)
  expect_equal(r1$res$status, c("http_error", "empty_extraction"))
  expect_equal(r1$res$http_status[1], 503L)

  fixed <- first; fixed[["https://a.in/flaky"]] <- fake_resp("https://a.in/flaky", body = article(long_para()))
  r2 <- run(urls, fixed, output = out)                      # plain resume: nothing to do
  expect_length(r2$web$log$calls, 0)
  r3 <- run(urls, fixed, output = out, retry_failed = TRUE)
  expect_false(any(grepl("empty", r3$web$log$calls)))       # empty_extraction not retried
  expect_equal(r3$res$status, c("ok", "empty_extraction"))  # latest attempt wins
  expect_equal(nrow(read_results(out, latest = FALSE)), 3)
  expect_length(done_ids(out, "jsonl", retry_failed = TRUE), 2)
})

test_that("a half-written last line is ignored and the URL is fetched again", {
  out <- tempfile(fileext = ".jsonl")
  routes <- list("https://a.in/s" = fake_resp("https://a.in/s", body = article(long_para())))
  id <- make_id("https://a.in/s")
  cat(sprintf('{"id":"%s","url":"https://a.in/s","final_url":"","status":"ok","te', id), file = out)
  r <- run("https://a.in/s", routes, output = out)
  expect_equal(r$res$status, "ok")
  lines <- readLines(out)
  expect_equal(length(lines), 2)
  expect_silent(jsonlite::fromJSON(lines[2]))
})

# ---- 7. robots.txt ---------------------------------------------------------------------------

test_that("robots.txt: rules, Crawl-delay and 5xx", {
  rb <- parse_robots("User-agent: *\nDisallow: /private\nAllow: /private/ok\nCrawl-delay: 7\n")
  expect_false(rb("/private/x")); expect_true(rb("/private/ok/1")); expect_true(rb("/news"))
  expect_equal(attr(rb, "crawl_delay"), 7)

  sleeps <- numeric(0); clock <- 0
  f <- new_fetcher("ua", delay = 1, retries = 0, sleep = function(s) { sleeps <<- c(sleeps, s); clock <<- clock + s },
                   now = function() clock,
                   http_get = function(url, ...) if (grepl("robots", url))
                     fake_resp(url, body = "User-agent: *\nCrawl-delay: 5\nDisallow: /no", ct = "text/plain")
                     else fake_resp(url, body = "x"))
  expect_equal(f$allowed("https://a.in/no/1"), "disallow")
  expect_equal(f$allowed("https://a.in/yes?q=1"), "allow")
  f$get("https://a.in/yes"); f$get("https://a.in/yes2")
  expect_equal(tail(sleeps, 1), 5)                          # Crawl-delay beats --delay 1

  r <- run("https://down.in/s", list("https://down.in/robots.txt" = fake_resp("x", 503)))
  expect_equal(r$res$status, "robots_unavailable")
})

# ---- 8. input handling -----------------------------------------------------------------------

test_that("tracking parameters don't create duplicates; --domain matches www and subdomains", {
  f <- write_input(c("https://www.news18.com/a?utm_source=x", "https://www.news18.com/a",
                     "https://hindi.news18.com/b", "https://other.in/c", "notaurl"))
  d <- read_input(f)
  expect_equal(d$url, c("https://www.news18.com/a?utm_source=x", "https://hindi.news18.com/b", "https://other.in/c"))
  r <- run(d$url, list(), domains = "www.news18.com")
  expect_equal(sort(r$res$url), sort(d$url[1:2]))
})

test_that("JSONL stores contexts as an array", {
  r <- run("https://a.in/k", list("https://a.in/k" = fake_resp("https://a.in/k",
           body = article(c(long_para(), "They called it godi media again.", long_para())))),
           patterns = "godi\\s*media")
  j <- jsonlite::fromJSON(readLines(r$out)[1], simplifyVector = FALSE)
  expect_type(j$contexts, "list"); expect_equal(j$n_hits, "1")
  expect_match(j$contexts[[1]], "godi media")
})

# ---- 7. development changes ---------------------------------------------------------------

test_that("the delay is counted from the end of the previous visit", {
  clock <- 1000; sleeps <- numeric(0)
  f <- new_fetcher("ua", delay = 2, retries = 0, respect_robots = FALSE,
                   now = function() clock, sleep = function(s) { sleeps <<- c(sleeps, s); clock <<- clock + s },
                   http_get = function(url, ...) { clock <<- clock + 8; fake_resp(url, 200, "x") })  # a slow page
  f$get("https://a.in/1"); f$get("https://a.in/2")
  expect_equal(sleeps, 2)                  # the second visit still waits the full 2 seconds
})

test_that("\\b and \\w see non-ASCII letters (UCP)", {
  expect_equal(find_hits("un caf\u00e9 noir", "\\bcaf\\b")$n, 0L)          # caf is not a whole word here
  expect_equal(find_hits("un caf noir", "\\bcaf\\b")$n, 1L)
  expect_equal(find_hits("\u00e9t\u00e9", "\\w+")$n, 1L)                  # one word, not two
})

test_that("a run with nothing new says so instead of an empty Done line", {
  out <- tempfile(fileext = ".jsonl")
  routes <- list("https://a.in/s" = fake_resp("https://a.in/s", body = article(long_para())))
  run("https://a.in/s", routes, output = out)
  web <- fake_web(routes)
  expect_message(byomkesh(write_input("https://a.in/s"), out, email = "t@t.org", delay = 0,
                          http_get = web$get, sleep = function(s) NULL), "Nothing new to fetch")
})

test_that("summarise_results gives one row per outlet, www ignored", {
  d <- data.frame(id = as.character(1:4),
                  url = c("https://www.a.in/1", "https://a.in/2", "https://b.in/3", "https://a.in/4"),
                  status = c("ok", "ok", "http_error", "ok"),
                  n_words = c(300L, 500L, NA, 100L), n_hits = c(2L, 0L, NA, 1L), stringsAsFactors = FALSE)
  s <- summarise_results(d)
  expect_equal(s$host, c("a.in", "b.in"))
  expect_equal(s$n, c(3L, 1L)); expect_equal(s$ok, c(3L, 0L)); expect_equal(s$not_ok, c(0L, 1L))
  expect_equal(s$median_words[1], 300); expect_true(is.na(s$median_words[2]))
  expect_equal(s$pct_hits[1], 66.7)
  expect_equal(nrow(summarise_results(d[0, ])), 0)
})

test_that("sample_results draws at most per_host ok articles per outlet", {
  d <- data.frame(id = as.character(1:6),
                  url = c(paste0("https://a.in/", 1:4), "https://b.in/1", "https://b.in/2"),
                  status = c("ok", "ok", "ok", "ok", "ok", "http_error"), title = "t",
                  n_words = 100L, text = "x", stringsAsFactors = FALSE)
  s <- sample_results(d, per_host = 2, seed = 1)
  expect_equal(as.vector(table(s$host)), c(2L, 1L))     # a.in: 2 of 4, b.in: its one ok article
  expect_false("6" %in% s$id)                        # the failed row is never drawn
  expect_equal(sample_results(d, 2, seed = 1)$id, s$id)
})

test_that("a custom extractor is used", {
  r <- run("https://a.in/s", list("https://a.in/s" = fake_resp("https://a.in/s", body = article(long_para()))),
           extractor = function(html, url) list(text = "just two", title = "Mine"))
  expect_equal(r$res$status, "ok"); expect_equal(r$res$title, "Mine"); expect_equal(r$res$n_words, 2L)
})
