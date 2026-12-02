# byomkesh: a polite, resumable tracker that collects the full text of news articles
# from a list of URLs, for research on news content.
#
# From R:
#   library(byomkesh)
#   byomkesh("urls.csv", "results.csv", email = "you@university.edu", patterns = "charli\\s*xcx")
#   d <- read_results("results.csv")          # one row per id, latest attempt wins
#
# Command line (after installing the package):
#   Rscript -e 'byomkesh::run_cli()' urls.csv results.jsonl --email you@university.edu \
#       --pattern "charli\\s*xcx" --pattern "\\bbrat\\b"
#
# Input : CSV/TSV with a `url` column (a Media Cloud export works as is). An `id` column is used
#         if present, otherwise an id is derived from the URL.
# Output: JSONL (default) or CSV, one row per attempt: status, metadata, text, keyword hits.
#         In JSONL `contexts` is an array; in CSV the snippets are joined with " ||| ".
# Resume: re-run the same command; URLs already in the output file are skipped.
#         --retry-failed re-tries rows whose latest status is error / http_error /
#         robots_unavailable and appends the new attempt; read_results() keeps the latest.
#
# Statuses: ok, empty_extraction, not_html, http_error, error, robots_blocked, robots_unavailable
#
# Packages: httr, xml2, jsonlite, digest   (tests also need testthat)
#
# 0.2.0: per-URL error handling (one bad URL no longer stops the run); content-type check;
#   charset detection (header, then <meta>, then UTF-8 / windows-1252); <form> no longer stripped;
#   JSON-LD values reduced to single strings; Wayback fetches the original page (id_) and is
#   rate-limited; faster, non-wasteful retries; robots.txt 5xx => robots_unavailable; Crawl-delay;
#   --domain matches subdomains and www.; tracking parameters ignored when de-duplicating URLs;
#   entities decoded in JSON-LD articleBody; read_results(); recovers from a half-written last line.

BYOMKESH_VERSION <- "0.2.0.9000"

FIELDS <- c("id", "url", "final_url", "status", "http_status", "fetched_at", "source", "title",
            "author", "date", "language", "n_words", "n_hits", "contexts", "error", "text")

RETRY_STATUSES <- c("error", "http_error", "robots_unavailable")

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || is.na(a[1])) b else a

# ---------------------------------------------------------------- helpers

make_id <- function(url) substr(digest::digest(url, algo = "sha1", serialize = FALSE), 1, 12)

safe_name <- function(x) gsub("[^A-Za-z0-9_.-]", "_", x)

count_words <- function(x) {
  x <- trimws(x)
  if (!nzchar(x)) 0L else length(strsplit(x, "\\s+")[[1]])
}

# Reduce a value that may be NULL, a vector, a list or a JSON-LD object ({"name": ...}) to one string.
as_scalar <- function(x, collapse = NULL) {
  if (is.list(x) && !is.null(names(x)) && !is.null(x[["name"]])) x <- x[["name"]]
  x <- as.character(unlist(x, use.names = FALSE))
  x <- x[!is.na(x)]
  if (!length(x)) return("")
  if (is.null(collapse)) x[1] else paste(x, collapse = collapse)
}

host_of <- function(url) tryCatch(tolower(httr::parse_url(url)$hostname %||% ""), error = function(e) "")
norm_host <- function(h) sub("^www\\.", "", tolower(h))
key <- function(x) paste0("k:", x)             # safe list key, also for ""

# Rscript starts in the C locale when LANG is unset (cron, some editors); non-ASCII patterns such
# as Devanagari then fail to match. Switch the character type to UTF-8 if we can.
use_utf8_locale <- function() {
  if (isTRUE(l10n_info()[["UTF-8"]])) return(invisible(TRUE))
  for (l in c("en_US.UTF-8", "C.UTF-8", "en_GB.UTF-8", "UTF-8")) {
    if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", l)))) return(invisible(TRUE))
  }
  warning("Could not switch to a UTF-8 locale; non-ASCII patterns may not match. Set LANG=en_US.UTF-8.",
          call. = FALSE)
  invisible(FALSE)
}

# URL used only for de-duplication: drops the fragment, tracking parameters and a trailing slash.
url_key <- function(url) {
  u <- sub("#.*$", "", url)
  u <- gsub("([?&])(utm_[A-Za-z_]*|fbclid|gclid|igshid|mc_cid|mc_eid)=[^&]*", "\\1", u, perl = TRUE)
  u <- gsub("&{2,}", "&", u); u <- sub("\\?&", "?", u); u <- sub("[?&]$", "", u)
  sub("/$", "", u)
}

# Decode a response body to a UTF-8 string. Charset: Content-Type header, then <meta>, then
# UTF-8 if the bytes are valid UTF-8, else windows-1252. Never errors on binary input.
decode_body <- function(raw, content_type = "") {
  if (!length(raw)) return("")
  raw <- raw[raw != as.raw(0)]
  cs <- regmatches(content_type, regexec("charset=[\"']?([A-Za-z0-9_:.-]+)", content_type,
                                         ignore.case = TRUE))[[1]]
  cs <- if (length(cs) == 2) cs[2] else NA_character_
  if (is.na(cs)) {
    head <- rawToChar(raw[seq_len(min(length(raw), 4096))])
    m <- regmatches(head, regexec("<meta[^>]+charset=[\"']?([A-Za-z0-9_:.-]+)", head,
                                  ignore.case = TRUE, useBytes = TRUE))[[1]]
    if (length(m) == 2) cs <- m[2]
  }
  if (is.na(cs) || !nzchar(cs)) cs <- if (validUTF8(rawToChar(raw))) "UTF-8" else "windows-1252"
  cs <- toupper(cs)
  if (cs == "UTF8") cs <- "UTF-8"
  if (cs %in% c("ISO-8859-1", "LATIN1", "US-ASCII", "ASCII")) cs <- "WINDOWS-1252"   # as browsers do
  out <- tryCatch(iconv(list(raw), from = cs, to = "UTF-8", sub = "?"), error = function(e) NA_character_)
  if (is.na(out)) out <- iconv(list(raw), from = "UTF-8", to = "UTF-8", sub = "?")
  Encoding(out) <- "UTF-8"
  sub("^\ufeff", "", out)
}

#' Read a table of URLs
#'
#' Reads a CSV/TSV (separator detected from the header), keeps http(s) URLs and removes
#' duplicates (ignoring fragments and tracking parameters such as `utm_*`).
#' @param path Input file.
#' @param url_col Name of the URL column.
#' @param id_col Name of the id column; ids are derived from the URL when it is missing or empty.
#' @return A data.frame with columns `id` and `url`.
#' @examples
#' read_input(system.file("extdata", "example_urls.csv", package = "byomkesh"))
#' @export
read_input <- function(path, url_col = "url", id_col = "id") {
  first <- readLines(path, n = 1, warn = FALSE, encoding = "UTF-8")
  seps <- c("," = lengths(regmatches(first, gregexpr(",", first, fixed = TRUE))),
            ";" = lengths(regmatches(first, gregexpr(";", first, fixed = TRUE))),
            "\t" = lengths(regmatches(first, gregexpr("\t", first, fixed = TRUE))))
  sep <- names(seps)[which.max(seps)]
  d <- utils::read.table(path, sep = sep, header = TRUE, quote = "\"", comment.char = "",
                         colClasses = "character", check.names = FALSE, fill = TRUE,
                         stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM", na.strings = character(0))
  if (!url_col %in% names(d)) {
    stop(sprintf("Column '%s' not found. Columns: %s. Use url_col / --url-col.", url_col,
                 paste(names(d), collapse = ", ")), call. = FALSE)
  }
  url <- trimws(d[[url_col]])
  id <- if (id_col %in% names(d)) trimws(d[[id_col]]) else rep("", length(url))
  keep <- grepl("^https?://[^/?#]+", url, ignore.case = TRUE)
  url <- url[keep]; id <- id[keep]
  keep <- !duplicated(url_key(url))
  url <- url[keep]; id <- id[keep]
  id[!nzchar(id)] <- vapply(url[!nzchar(id)], make_id, character(1), USE.NAMES = FALSE)
  if (anyDuplicated(id)) {
    warning(sum(duplicated(id)), " duplicate ids for different URLs; suffixes _1, _2... added.", call. = FALSE)
    id <- make.unique(id, sep = "_")
  }
  data.frame(id = id, url = url, stringsAsFactors = FALSE)
}

# Ids already in the output file. With retry_failed, ids whose latest status is retryable
# (error, http_error, robots_unavailable) are not counted as done.
done_ids <- function(path, fmt, retry_failed = FALSE) {
  if (!file.exists(path) || file.size(path) == 0) return(character(0))
  if (fmt == "jsonl") {
    lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
    lines <- lines[grepl("\\}\\s*$", lines)]                    # skip a half-written line
    # rows are written with id first and status before the free-text fields, so a regex suffices
    ids <- sub('^\\{"id":"([^"\\\\]*)".*$', "\\1", lines, perl = TRUE)
    st <- sub('^.*?"status":"([a-z_]*)".*$', "\\1", lines, perl = TRUE)
    bad <- ids == lines | st == lines
    for (j in which(bad)) {                                     # unusual lines: parse properly
      r <- tryCatch(jsonlite::fromJSON(lines[j], simplifyVector = FALSE), error = function(e) NULL)
      ids[j] <- as_scalar(r$id); st[j] <- as_scalar(r$status)
    }
    keep <- nzchar(ids); ids <- ids[keep]; st <- st[keep]
  } else {
    d <- utils::read.csv(path, colClasses = "character", stringsAsFactors = FALSE,
                         na.strings = character(0), fileEncoding = "UTF-8")
    ids <- d$id; st <- d$status
  }
  if (retry_failed) {
    last <- !duplicated(ids, fromLast = TRUE)
    ids <- ids[last & !(st %in% RETRY_STATUSES)]
  }
  unique(ids)
}

#' Read byomkesh output
#'
#' @param path A `.jsonl` or `.csv` file written by [byomkesh()].
#' @param format `"jsonl"` or `"csv"`; by default taken from the file extension.
#' @param latest If `TRUE`, keep only the last attempt for each id (relevant after `retry_failed`).
#' @return A data.frame with one column per output field; `contexts` snippets joined with `" ||| "`.
#' @examples
#' f <- tempfile(fileext = ".jsonl")
#' writeLines(c('{"id":"1","url":"https://a.in/s","status":"http_error","n_words":""}',
#'              '{"id":"1","url":"https://a.in/s","status":"ok","n_words":"120"}'), f)
#' read_results(f)[, c("id", "status", "n_words")]   # latest attempt only
#' @export
read_results <- function(path, format = NULL, latest = TRUE) {
  fmt <- format %||% (if (grepl("\\.csv$", path, ignore.case = TRUE)) "csv" else "jsonl")
  empty <- as.data.frame(stats::setNames(replicate(length(FIELDS), character(0), simplify = FALSE), FIELDS),
                         stringsAsFactors = FALSE)
  if (!file.exists(path) || file.size(path) == 0) return(empty)
  if (fmt == "jsonl") {
    rows <- lapply(readLines(path, warn = FALSE, encoding = "UTF-8"), function(l)
      tryCatch(jsonlite::fromJSON(l, simplifyVector = FALSE), error = function(e) NULL))
    rows <- Filter(function(r) is.list(r) && !is.null(r$id), rows)
    if (!length(rows)) return(empty)
    m <- vapply(rows, function(r) vapply(FIELDS, function(f) as_scalar(r[[f]], " ||| "), ""),
                character(length(FIELDS)))
    d <- as.data.frame(matrix(m, ncol = length(FIELDS), byrow = TRUE, dimnames = list(NULL, FIELDS)),
                       stringsAsFactors = FALSE)
  } else {
    d <- utils::read.csv(path, colClasses = "character", stringsAsFactors = FALSE,
                         na.strings = character(0), fileEncoding = "UTF-8")
  }
  if (latest) {                                  # last attempt per id, in order of first appearance
    first <- unique(d$id)
    d <- d[!duplicated(d$id, fromLast = TRUE), , drop = FALSE]
    d <- d[order(match(d$id, first)), , drop = FALSE]
  }
  for (f in c("http_status", "n_words", "n_hits")) d[[f]] <- suppressWarnings(as.integer(d[[f]]))
  rownames(d) <- NULL
  d
}

#' Summarise results by news outlet
#'
#' One row per website (taken from the link you asked for, without `www.`), so you can see at a glance
#' which outlets work well and which need a closer look. A very low `median_words` usually means the
#' article text is not being extracted properly for that outlet: read a few with [sample_results()].
#' @param x A data.frame from [read_results()], or the path of a `.jsonl` / `.csv` file written by
#'   [byomkesh()].
#' @return A data.frame with columns `host`, `n` (links), `ok` (articles collected), `not_ok` (links
#'   with any other status), `median_words` (of the collected articles) and `pct_hits` (percentage of
#'   collected articles with at least one keyword hit). The busiest outlets come first.
#' @examples
#' f <- tempfile(fileext = ".jsonl")
#' writeLines(c(
#'   '{"id":"1","url":"https://www.a.in/s1","status":"ok","n_words":"300","n_hits":"2"}',
#'   '{"id":"2","url":"https://a.in/s2","status":"ok","n_words":"500","n_hits":"0"}',
#'   '{"id":"3","url":"https://b.in/s3","status":"http_error","n_words":"","n_hits":""}'), f)
#' summarise_results(f)
#' @export
summarise_results <- function(x) {
  if (is.character(x)) x <- read_results(x)
  out <- data.frame(host = character(0), n = integer(0), ok = integer(0), not_ok = integer(0),
                    median_words = numeric(0), pct_hits = numeric(0), stringsAsFactors = FALSE)
  if (!nrow(x)) return(out)
  host <- norm_host(vapply(x$url, host_of, character(1), USE.NAMES = FALSE))
  rows <- lapply(split(seq_len(nrow(x)), host), function(i) {
    d <- x[i, , drop = FALSE]
    ok <- d$status == "ok"
    data.frame(host = host[i[1]], n = nrow(d), ok = sum(ok), not_ok = sum(!ok),
               median_words = if (any(ok)) stats::median(d$n_words[ok], na.rm = TRUE) else NA_real_,
               pct_hits = if (any(ok)) round(100 * sum(d$n_hits[ok] > 0, na.rm = TRUE) / sum(ok), 1) else NA_real_,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, unname(rows))
  out <- out[order(-out$n, out$host), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Draw a few articles per outlet to read by eye
#'
#' Collected articles are drawn at random, a few for each website, so you can check that the text
#' really is the article (and not a menu, a cookie notice or a paywall message).
#' @param x A data.frame from [read_results()], or the path of a results file.
#' @param per_host How many articles to draw for each outlet.
#' @param seed Optional number, so that you get the same draw again.
#' @return A data.frame with columns `host`, `id`, `url`, `title`, `n_words` and `text`.
#' @examples
#' f <- tempfile(fileext = ".jsonl")
#' writeLines(c(
#'   '{"id":"1","url":"https://a.in/s1","status":"ok","title":"One","n_words":"300","text":"x"}',
#'   '{"id":"2","url":"https://a.in/s2","status":"ok","title":"Two","n_words":"500","text":"y"}'), f)
#' sample_results(f, per_host = 1, seed = 1)
#' @export
sample_results <- function(x, per_host = 5, seed = NULL) {
  if (is.character(x)) x <- read_results(x)
  x <- x[x$status == "ok", , drop = FALSE]
  x$host <- norm_host(vapply(x$url, host_of, character(1), USE.NAMES = FALSE))
  if (!is.null(seed)) set.seed(seed)
  pick <- unlist(lapply(split(seq_len(nrow(x)), x$host), function(i) {
    i[sample.int(length(i), min(per_host, length(i)))]
  }), use.names = FALSE)
  out <- x[pick, c("host", "id", "url", "title", "n_words", "text"), drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Find keyword hits in a text
#'
#' @param text A single string.
#' @param patterns PCRE regular expressions, matched case-insensitively. `\\b` and `\\w` also see
#'   letters outside A-Z (the pattern is run with `(*UCP)`).
#' @param window Characters of context on each side of a hit.
#' @param max_contexts Maximum number of snippets returned.
#' @return A list with `n` (number of matches) and `contexts` (snippets).
#' @examples
#' find_hits("Charli XCX headlined; fans of charlixcx sang along.", "charli\\s*xcx", window = 10)
#' @export
find_hits <- function(text, patterns, window = 250, max_contexts = 5) {
  if (length(patterns) == 0 || !nzchar(text)) return(list(n = 0L, contexts = character(0)))
  rx <- paste0("(*UCP)", paste0("(?:", patterns, ")", collapse = "|"))   # (*UCP): \\b, \\w see all scripts
  m <- gregexpr(rx, text, ignore.case = TRUE, perl = TRUE)[[1]]
  if (m[1] == -1) return(list(n = 0L, contexts = character(0)))
  starts <- as.integer(m); lens <- attr(m, "match.length")
  k <- seq_len(min(length(starts), max_contexts))
  ctx <- vapply(k, function(i) {
    s <- max(1L, starts[i] - window); e <- min(nchar(text), starts[i] + lens[i] - 1L + window)
    gsub("\n", " ", substr(text, s, e), fixed = TRUE)
  }, character(1))
  list(n = length(starts), contexts = ctx)
}

# ---------------------------------------------------------------- robots.txt

#' Parse robots.txt
#'
#' @param txt The text of a robots.txt file.
#' @param agent User-agent token to look for.
#' @return A function of a path (e.g. `"/news/a?x=1"`) returning `TRUE` if fetching is allowed.
#'   It carries the attribute `crawl_delay` (seconds, or `NA`).
#' @examples
#' rules <- parse_robots("User-agent: *\nDisallow: /search\nCrawl-delay: 5")
#' rules("/news/story-1")
#' rules("/search?q=x")
#' attr(rules, "crawl_delay")
#' @export
parse_robots <- function(txt, agent = "byomkesh") {
  agent <- tolower(agent)
  lines <- trimws(sub("#.*$", "", unlist(strsplit(txt, "\r?\n|\r"))))
  lines <- lines[nzchar(lines)]
  groups <- list(); cur_agents <- character(0); cur_rules <- list(); cur_cd <- NA_real_; in_rules <- FALSE
  flush <- function() {
    if (length(cur_agents)) groups[[length(groups) + 1]] <<- list(agents = cur_agents, rules = cur_rules, cd = cur_cd)
  }
  for (ln in lines) {
    kv <- regmatches(ln, regexec("^([A-Za-z-]+)\\s*:\\s*(.*)$", ln))[[1]]
    if (length(kv) != 3) next
    k <- tolower(kv[2]); val <- trimws(kv[3])
    if (k == "user-agent") {
      if (in_rules) { flush(); cur_agents <- character(0); cur_rules <- list(); cur_cd <- NA_real_; in_rules <- FALSE }
      cur_agents <- c(cur_agents, tolower(val))
    } else if (k %in% c("allow", "disallow")) {
      in_rules <- TRUE
      cur_rules[[length(cur_rules) + 1]] <- list(type = k, path = val)
    } else if (k == "crawl-delay") {
      in_rules <- TRUE
      cur_cd <- suppressWarnings(as.numeric(val))
    }
  }
  flush()
  pick <- Filter(function(g) any(vapply(g$agents, function(a) a != "*" && grepl(a, agent, fixed = TRUE), logical(1))), groups)
  if (length(pick) == 0) pick <- Filter(function(g) "*" %in% g$agents, groups)
  rules <- unlist(lapply(pick, `[[`, "rules"), recursive = FALSE)
  cds <- vapply(pick, function(g) g$cd, numeric(1))
  f <- function(path) {
    best_len <- -1L; allowed <- TRUE
    for (r in rules) {
      if (!nzchar(r$path)) next                      # empty Disallow = allow everything
      rx <- gsub("([.+?^{}()|\\[\\]\\\\])", "\\\\\\1", r$path, perl = TRUE)
      rx <- gsub("\\*", ".*", rx)
      if (grepl(paste0("^", rx), path, perl = TRUE)) {
        len <- nchar(r$path)
        if (len > best_len || (len == best_len && r$type == "allow")) {
          best_len <- len; allowed <- (r$type == "allow")
        }
      }
    }
    allowed
  }
  attr(f, "crawl_delay") <- if (any(!is.na(cds))) max(cds, na.rm = TRUE) else NA_real_
  f
}

# ---------------------------------------------------------------- HTTP layer

# curl errors that will not go away by retrying a few seconds later
is_fatal_error <- function(e) {
  grepl("resolve|couldnt_connect|failed to connect|ssl|certificate|unsupported protocol|malformed",
        paste(class(e), collapse = " ", conditionMessage(e)), ignore.case = TRUE)
}

new_fetcher <- function(user_agent, delay = 2, timeout = 30, retries = 3, respect_robots = TRUE,
                        sleep = Sys.sleep, now = function() as.numeric(Sys.time()), http_get = NULL,
                        max_crawl_delay = 30) {
  if (is.null(http_get)) {
    http_get <- function(url, ...) {
      httr::GET(url, httr::user_agent(user_agent), httr::timeout(timeout),
                httr::add_headers(`Accept-Language` = "en,hi;q=0.8"), ...)
    }
  }
  st <- new.env(); st$last <- list(); st$robots <- list(); st$delay <- list()
  wait <- function(host) {
    d <- max(delay, st$delay[[key(host)]] %||% 0)
    gap <- d - (now() - (st$last[[key(host)]] %||% -1e9))
    if (gap > 0) sleep(gap)
  }
  # GET with per-host delay and retries on 429/5xx/transient network errors.
  # Returns list(resp, error); resp is the last response (possibly 5xx) or NULL on network failure.
  get <- function(url, ...) {
    host <- host_of(url); err <- ""; resp <- NULL
    for (attempt in 0:retries) {
      wait(host)
      r <- tryCatch(http_get(url, ...), error = function(e) e)
      st$last[[key(host)]] <- now()               # the pause is counted from the END of the visit
      if (inherits(r, "error")) {
        err <- conditionMessage(r); resp <- NULL
        if (is_fatal_error(r)) break
        backoff <- 2^attempt * 2
      } else {
        code <- httr::status_code(r)
        if (!(code %in% c(429, 500, 502, 503, 504))) return(list(resp = r, error = ""))
        err <- paste("HTTP", code); resp <- r
        ra <- suppressWarnings(as.numeric(httr::headers(r)[["retry-after"]] %||% NA))
        backoff <- min(max(ra %||% 0, 2^attempt * 2), 120)
      }
      if (attempt < retries) sleep(backoff)
    }
    list(resp = resp, error = err)
  }
  # "allow", "disallow" or "unavailable" (robots.txt could not be fetched: 5xx / network error)
  allowed <- function(url) {
    if (!respect_robots) return("allow")
    origin <- tolower(regmatches(url, regexec("^(https?://[^/?#]+)", url, ignore.case = TRUE))[[1]][2])
    if (is.null(st$robots[[key(origin)]])) {
      res <- get(paste0(origin, "/robots.txt")); r <- res$resp
      rule <- if (is.null(r)) {
        structure("unavailable", error = paste("robots.txt:", res$error))
      } else {
        code <- httr::status_code(r)
        if (code %in% c(401, 403)) "disallow"
        else if (code >= 500) structure("unavailable", error = paste("robots.txt: HTTP", code))
        else if (code >= 400) "allow"
        else {
          ct <- httr::headers(r)[["content-type"]] %||% ""
          f <- parse_robots(decode_body(httr::content(r, as = "raw"), ct), agent = "byomkesh")
          cd <- attr(f, "crawl_delay")
          if (!is.na(cd)) st$delay[[key(host_of(url))]] <- min(cd, max_crawl_delay)
          f
        }
      }
      st$robots[[key(origin)]] <- rule
    }
    rule <- st$robots[[key(origin)]]
    if (!is.function(rule)) return(rule)
    path <- sub("#.*$", "", sub("^https?://[^/?#]+", "", url, ignore.case = TRUE))
    if (!nzchar(path) || startsWith(path, "?")) path <- paste0("/", path)
    if (rule(path)) "allow" else "disallow"
  }
  # URL of the closest Wayback snapshot, as the original page without the archive's toolbar (id_)
  wayback <- function(url) {
    tryCatch({
      res <- get("https://archive.org/wayback/available", query = list(url = url))
      if (is.null(res$resp) || httr::status_code(res$resp) >= 400) return(NULL)
      snap <- jsonlite::fromJSON(decode_body(httr::content(res$resp, as = "raw")),
                                 simplifyVector = FALSE)$archived_snapshots$closest
      if (is.null(snap) || !isTRUE(snap$available) || is.null(snap$url)) return(NULL)
      sub("^http://", "https://", sub("(/web/[0-9]+)/", "\\1id_/", snap$url))
    }, error = function(e) NULL)
  }
  list(allowed = allowed, get = get, wayback = wayback)
}

# ---------------------------------------------------------------- extraction

# Walk parsed JSON-LD and return the first Article-like object.
find_article_ld <- function(x) {
  if (is.list(x)) {
    ty <- x[["@type"]]
    if (!is.null(ty) && any(grepl("Article|Reportage|BlogPosting", unlist(ty)))) return(x)
    for (el in x) { r <- find_article_ld(el); if (!is.null(r)) return(r) }
  }
  NULL
}

ld_author <- function(a) {
  if (is.null(a)) return("")
  if (is.character(a)) return(paste(a, collapse = "; "))
  if (!is.null(names(a)) && !is.null(a[["name"]])) return(as_scalar(a[["name"]], "; "))
  paste(Filter(nzchar, unlist(lapply(a, ld_author))), collapse = "; ")
}

meta_content <- function(doc, xpath) {
  n <- xml2::xml_find_first(doc, xpath)
  if (inherits(n, "xml_missing")) "" else trimws(xml2::xml_attr(n, "content") %||% "")
}

# text of an HTML fragment, with <p>/<br> turned into line breaks and entities decoded
html_to_text <- function(x) {
  x <- gsub("(?i)<br\\s*/?>|</p>", "\n", x, perl = TRUE)
  d <- tryCatch(xml2::read_html(charToRaw(enc2utf8(paste0("<div>", x, "</div>"))), encoding = "UTF-8"),
                error = function(e) NULL)
  if (is.null(d)) return(trimws(gsub("<[^>]+>", " ", x)))
  t <- xml2::xml_text(xml2::xml_find_first(d, "//body"))
  trimws(gsub("[ \t]+", " ", gsub("\n\\s*\n+", "\n\n", t)))
}

#' Extract article text and metadata from HTML
#'
#' A heuristic extractor (JSON-LD, `<article>`/`<main>` paragraphs, meta tags). It is simpler than
#' trafilatura (Python): spot-check a sample from every outlet you collect.
#' @param html A UTF-8 HTML string.
#' @param url The page URL (unused; kept for custom extractors with the same signature).
#' @return A list with `text`, `title`, `author`, `date`, `language`.
#' @examples
#' html <- paste0("<html lang='en'><head><meta property='og:title' content='A story'></head>",
#'                "<body><nav>Menu</nav><article><p>The first paragraph of the story.</p>",
#'                "<p>The second paragraph.</p></article></body></html>")
#' str(extract_article(html))
#' @export
extract_article <- function(html, url = "") {
  blank <- list(text = "", title = "", author = "", date = "", language = "")
  if (!nzchar(html)) return(blank)
  # parse from bytes so a body that looks like a path or URL is never opened as one
  doc <- tryCatch(xml2::read_html(charToRaw(enc2utf8(html)), encoding = "UTF-8"), error = function(e) NULL)
  if (is.null(doc)) return(blank)
  # JSON-LD
  ld <- NULL
  for (s in xml2::xml_find_all(doc, "//script[@type='application/ld+json']")) {
    j <- tryCatch(jsonlite::fromJSON(xml2::xml_text(s), simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(j)) { ld <- find_article_ld(j); if (!is.null(ld)) break }
  }
  # metadata (every JSON-LD value goes through as_scalar: it can be a list, array or object)
  title <- meta_content(doc, "//meta[@property='og:title']")
  if (!nzchar(title)) title <- as_scalar(ld[["headline"]])
  if (!nzchar(title)) title <- trimws(xml2::xml_text(xml2::xml_find_first(doc, "//title")) %||% "")
  author <- meta_content(doc, "//meta[@name='author']")
  if (!nzchar(author)) author <- meta_content(doc, "//meta[@property='article:author']")
  if (!nzchar(author)) author <- ld_author(ld[["author"]])
  date <- meta_content(doc, "//meta[@property='article:published_time']")
  if (!nzchar(date)) date <- as_scalar(ld[["datePublished"]])
  if (!nzchar(date)) {
    tn <- xml2::xml_find_first(doc, "//time[@datetime]")
    if (!inherits(tn, "xml_missing")) date <- xml2::xml_attr(tn, "datetime") %||% ""
  }
  lang <- xml2::xml_attr(xml2::xml_find_first(doc, "//html"), "lang") %||% ""
  if (!nzchar(lang)) lang <- as_scalar(ld[["inLanguage"]])
  # strip boilerplate containers (not <form>: ASP.NET sites wrap the whole page in one)
  for (n in xml2::xml_find_all(doc, "//script|//style|//noscript|//nav|//header|//footer|//aside|//iframe|//figure|//button")) {
    xml2::xml_remove(n)
  }
  # choose the container: semantic tags first, then generic divs
  para_text <- function(node) {
    p <- xml2::xml_find_all(node, ".//p|.//h2|.//h3|.//blockquote")
    t <- trimws(gsub("\\s+", " ", xml2::xml_text(p)))
    t[nzchar(t) & !duplicated(t)]
  }
  score <- function(pt) sum(nchar(pt[nchar(pt) > 40]))
  tiers <- c("//*[@itemprop='articleBody']", "//article", "//main")
  best <- character(0); best_score <- 0
  for (xp in tiers) {
    for (cn in xml2::xml_find_all(doc, xp)) {
      pt <- para_text(cn); sc <- score(pt)
      if (sc > best_score) { best <- pt; best_score <- sc }
    }
    if (best_score >= 500) break                  # about 80 words: good enough, stop at this tier
  }
  if (best_score < 500) {
    divs <- xml2::xml_find_all(doc, paste0(
      "//div[contains(@class,'article') or contains(@class,'story') or contains(@class,'post') or ",
      "contains(@class,'entry') or contains(@class,'content') or contains(@id,'article') or contains(@id,'content')]"))
    pts <- lapply(divs, para_text); scs <- vapply(pts, score, numeric(1))
    if (length(scs) && max(scs) > best_score) {
      # the smallest container that still holds at least 80% of the best score
      ok <- which(scs >= 0.8 * max(scs)); k <- ok[which.min(scs[ok])]
      best <- pts[[k]]; best_score <- scs[k]
    }
  }
  if (best_score == 0) best <- para_text(doc)
  text <- paste(best, collapse = "\n\n")
  # JSON-LD body as fallback when the page text is thin
  body <- as_scalar(ld[["articleBody"]])
  if (count_words(text) < 80 && count_words(body) > count_words(text)) text <- html_to_text(body)
  list(text = text, title = title, author = author, date = date, language = lang)
}

# ---------------------------------------------------------------- one URL

blank_row <- function(id, url) {
  row <- as.list(stats::setNames(rep("", length(FIELDS)), FIELDS))
  row$id <- id; row$url <- url; row$contexts <- character(0)
  row$fetched_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  row
}

process_url <- function(fetcher, id, url, patterns = character(0), window = 250, use_wayback = FALSE,
                        extractor = extract_article, save_html = NULL) {
  row <- blank_row(id, url)
  rb <- fetcher$allowed(url)
  if (rb != "allow") {
    row$status <- if (rb == "disallow") "robots_blocked" else "robots_unavailable"
    row$error <- attr(rb, "error") %||% ""
    return(row)
  }
  res <- fetcher$get(url); resp <- res$resp; err <- res$error; source <- "live"
  failed <- is.null(resp) || httr::status_code(resp) >= 400
  if (failed && use_wayback) {
    arch <- fetcher$wayback(url)
    if (!is.null(arch)) {
      res2 <- fetcher$get(arch)
      if (!is.null(res2$resp) && httr::status_code(res2$resp) < 400) { resp <- res2$resp; err <- ""; source <- "wayback" }
    }
  }
  if (is.null(resp)) { row$status <- "error"; row$error <- err; return(row) }
  row$http_status <- as.character(httr::status_code(resp)); row$final_url <- resp$url %||% url; row$source <- source
  if (httr::status_code(resp) >= 400) { row$status <- "http_error"; row$error <- err; return(row) }
  ct <- httr::headers(resp)[["content-type"]] %||% ""
  if (nzchar(ct) && !grepl("html|xml|^text/", ct, ignore.case = TRUE)) {
    row$status <- "not_html"; row$error <- ct; return(row)
  }
  raw <- httr::content(resp, as = "raw")
  if (!is.null(save_html)) {
    dir.create(save_html, showWarnings = FALSE, recursive = TRUE)
    writeBin(raw, file.path(save_html, paste0(safe_name(id), ".html")))
  }
  html <- decode_body(raw, ct)
  d <- tryCatch(extractor(html, url), error = function(e) e)
  if (inherits(d, "error")) { row$status <- "error"; row$error <- paste("extract:", conditionMessage(d)); return(row) }
  text <- as_scalar(d$text)
  h <- find_hits(text, patterns, window)
  row$title <- as_scalar(d$title); row$author <- as_scalar(d$author, "; "); row$date <- as_scalar(d$date)
  row$language <- as_scalar(d$language); row$text <- text; row$n_words <- as.character(count_words(text))
  row$n_hits <- as.character(h$n); row$contexts <- h$contexts
  row$status <- if (nzchar(text)) "ok" else "empty_extraction"
  row
}

# If an earlier run was killed mid-write, the file ends without a newline: add one so the next
# row starts on its own line (the half-written row is then ignored and that URL is fetched again).
ensure_newline <- function(path) {
  if (!file.exists(path) || file.size(path) == 0) return(invisible())
  con <- file(path, "rb"); on.exit(close(con))
  seek(con, file.size(path) - 1)
  if (!identical(readBin(con, "raw", 1), charToRaw("\n"))) cat("\n", file = path, append = TRUE)
  invisible()
}

write_row <- function(row, path, fmt) {
  ctx <- as.character(unlist(row$contexts))
  flat <- stats::setNames(lapply(FIELDS, function(f) as_scalar(row[[f]], collapse = "; ")), FIELDS)
  con <- file(path, open = "a", encoding = "UTF-8"); on.exit(close(con))
  if (fmt == "jsonl") {
    flat$contexts <- I(ctx)
    writeLines(as.character(jsonlite::toJSON(flat, auto_unbox = TRUE)), con, useBytes = FALSE)
  } else {
    flat$contexts <- paste(ctx, collapse = " ||| ")
    new <- file.size(path) == 0
    df <- as.data.frame(flat, stringsAsFactors = FALSE, optional = TRUE)
    utils::write.table(df, con, sep = ",", row.names = FALSE, col.names = new, qmethod = "double")
  }
}

# ---------------------------------------------------------------- main entry

#' Collect the full text of news articles from a list of URLs
#'
#' Fetches each URL politely (robots.txt, per-host delay, retries), extracts the article text and
#' metadata, counts keyword hits and appends one row per URL to `output`. Re-running the same call
#' resumes where it stopped.
#'
#' Statuses: `ok`, `empty_extraction`, `not_html`, `http_error`, `error`, `robots_blocked`,
#' `robots_unavailable`.
#' @param input CSV/TSV with a URL column (a Media Cloud export works as is).
#' @param output `.jsonl` (default) or `.csv` file; appended to.
#' @param email Contact address added to the User-Agent (recommended).
#' @param user_agent Full custom User-Agent (overrides `email`).
#' @param url_col,id_col Column names in `input`.
#' @param format `"jsonl"` or `"csv"`; by default taken from the `output` extension.
#' @param patterns PCRE regexes to search for in each text (`\\b` and `\\w` work for non-English scripts too).
#' @param window Characters of context around each hit.
#' @param delay Seconds to wait after a visit to a host before the next one (counted from the end of
#'   the previous request; robots.txt Crawl-delay wins if larger).
#' @param timeout Request timeout in seconds.
#' @param retries Retries on 429/5xx and transient network errors.
#' @param limit Stop after this many new URLs.
#' @param domains Only these domains and their subdomains.
#' @param retry_failed Retry URLs whose latest status is `error`, `http_error` or `robots_unavailable`.
#' @param wayback Try the Internet Archive for pages that fail.
#' @param save_html Directory to also save the raw HTML in.
#' @param extractor A function `function(html, url)` that returns a list with `text` and, if you
#'   like, `title`, `author`, `date` and `language`. The default is [extract_article()]; give your own
#'   to handle an outlet the default reads badly.
#' @param respect_robots Obey robots.txt. Turn off only where you have permission.
#' @param http_get,sleep For tests: replacements for the HTTP GET and sleep functions.
#' @return Invisibly, counts per status.
#' @examplesIf interactive()
#' # fetches two Wikipedia pages (needs an internet connection)
#' out <- tempfile(fileext = ".jsonl")
#' byomkesh(system.file("extdata", "example_urls.csv", package = "byomkesh"), out,
#'          patterns = "charli\\s*xcx")
#' read_results(out)[, c("url", "status", "n_words", "n_hits")]
#' @export
byomkesh <- function(input, output, email = NULL, user_agent = NULL, url_col = "url", id_col = "id",
                     format = NULL, patterns = character(0), window = 250, delay = 2, timeout = 30,
                     retries = 3, limit = NULL, domains = character(0), retry_failed = FALSE,
                     wayback = FALSE, save_html = NULL, respect_robots = TRUE, extractor = extract_article,
                     http_get = NULL, sleep = Sys.sleep) {   # last two: for tests
  fmt <- format %||% (if (grepl("\\.csv$", output, ignore.case = TRUE)) "csv" else "jsonl")
  ua <- user_agent %||% paste0("byomkesh/", BYOMKESH_VERSION, " (academic research",
                               if (!is.null(email)) paste0("; ", email), ")")
  if (is.null(email) && is.null(user_agent)) message("Tip: pass email so site owners can contact you.")
  old_ctype <- Sys.getlocale("LC_CTYPE")        # switched to UTF-8 for the run, restored after
  on.exit(suppressWarnings(Sys.setlocale("LC_CTYPE", old_ctype)), add = TRUE)
  use_utf8_locale()
  if (length(patterns)) {                       # fail now, not on every URL
    patterns <- enc2utf8(patterns)
    bad <- tryCatch({ suppressWarnings(grepl(paste0("(*UCP)", paste0("(?:", patterns, ")", collapse = "|")), "", perl = TRUE)); NULL },
                    error = function(e) e)
    if (!is.null(bad)) stop("Invalid --pattern regex: ", conditionMessage(bad), call. = FALSE)
  }
  fetcher <- new_fetcher(ua, delay, timeout, retries, respect_robots, sleep = sleep, http_get = http_get)
  items <- read_input(input, url_col, id_col)
  done <- done_ids(output, fmt, retry_failed)
  n_done <- sum(items$id %in% done)
  items <- items[!(items$id %in% done), , drop = FALSE]
  if (length(domains)) {
    host <- norm_host(vapply(items$url, host_of, character(1), USE.NAMES = FALSE))
    doms <- norm_host(domains)
    keep <- vapply(host, function(h) any(h == doms | endsWith(h, paste0(".", doms))), logical(1))
    items <- items[keep, , drop = FALSE]
  }
  if (!is.null(limit)) items <- utils::head(items, limit)
  message(nrow(items), " URLs to fetch (", n_done, " already done)")
  if (nrow(items)) ensure_newline(output)
  counts <- list(); n <- 0L
  tryCatch({
    for (i in seq_len(nrow(items))) {
      row <- tryCatch(
        process_url(fetcher, items$id[i], items$url[i], patterns, window, wayback,
                    extractor = extractor, save_html = save_html),
        error = function(e) {
          r <- blank_row(items$id[i], items$url[i]); r$status <- "error"; r$error <- conditionMessage(e); r
        })
      write_row(row, output, fmt)
      counts[[row$status]] <- (counts[[row$status]] %||% 0L) + 1L; n <- n + 1L
      if (n %% 25 == 0 || n == nrow(items)) {
        message(sprintf("[%d/%d] %s", n, nrow(items), paste(names(counts), unlist(counts), sep = "=", collapse = " ")))
      }
    }
  }, interrupt = function(e) message("\nInterrupted. Re-run the same command to resume."))
  if (length(counts)) message("Done: ", paste(names(counts), unlist(counts), sep = "=", collapse = " "))
  else message("Nothing new to fetch (", n_done, " already done).")
  if (retry_failed) message("Output may hold earlier failed attempts too: read it with read_results() to keep the latest.")
  invisible(counts)
}

# ---------------------------------------------------------------- command line

parse_cli <- function(args) {
  usage <- paste(
    "Usage: Rscript -e 'byomkesh::run_cli()' INPUT.csv OUTPUT.(jsonl|csv) [options]",
    "  --email ADDR        contact address added to the User-Agent (recommended)",
    "  --user-agent STR    full custom User-Agent",
    "  --url-col NAME      URL column (default url)      --id-col NAME  id column (default id)",
    "  --format jsonl|csv  default: from the output extension",
    "  --pattern REGEX     PCRE regex to search in each text (repeatable)",
    "  --window N          characters of context around each hit (default 250)",
    "  --delay S           seconds between requests to one domain (default 2; robots Crawl-delay wins if larger)",
    "  --timeout S         request timeout (default 30)   --retries N  (default 3)",
    "  --domain HOST       only this domain and its subdomains (repeatable)  --limit N  stop after N new URLs",
    "  --retry-failed      retry URLs whose latest status is error, http_error or robots_unavailable",
    "  --wayback           try the Internet Archive for failed pages",
    "  --save-html DIR     also save raw HTML",
    "  --no-robots         skip robots.txt (only where you have permission)",
    "  --help", sep = "\n")
  o <- list(patterns = character(0), domains = character(0), retry_failed = FALSE, wayback = FALSE,
            respect_robots = TRUE); pos <- character(0); i <- 1
  val <- function() { if (i + 1 > length(args)) stop("Missing value for ", args[i], call. = FALSE); i <<- i + 1; args[i] }
  num <- function() {
    opt <- args[i]; v <- suppressWarnings(as.numeric(val()))
    if (is.na(v) || v < 0) stop(opt, " needs a non-negative number", call. = FALSE)
    v
  }
  while (i <= length(args)) {
    a <- args[i]
    switch(a,
      "--help" = return(list(help = usage)),
      "--email" = o$email <- val(), "--user-agent" = o$user_agent <- val(),
      "--url-col" = o$url_col <- val(), "--id-col" = o$id_col <- val(), "--format" = o$format <- val(),
      "--pattern" = o$patterns <- c(o$patterns, val()), "--domain" = o$domains <- c(o$domains, val()),
      "--window" = o$window <- num(), "--delay" = o$delay <- num(),
      "--timeout" = o$timeout <- num(), "--retries" = o$retries <- as.integer(num()),
      "--limit" = o$limit <- as.integer(num()), "--save-html" = o$save_html <- val(),
      "--retry-failed" = o$retry_failed <- TRUE, "--wayback" = o$wayback <- TRUE,
      "--no-robots" = o$respect_robots <- FALSE,
      { if (startsWith(a, "--")) stop("Unknown option ", a, "\n", usage, call. = FALSE) else pos <- c(pos, a) })
    i <- i + 1
  }
  if (length(pos) != 2) stop(usage, call. = FALSE)
  c(list(input = pos[1], output = pos[2]), o)
}

#' Command-line entry point
#'
#' `Rscript -e 'byomkesh::run_cli()' urls.csv results.jsonl --email you@uni.edu --pattern "charli\\s*xcx"`.
#' Run with `--help` for all options.
#' @param args Command-line arguments.
#' @return Invisibly, counts per status (or `NULL` for `--help`).
#' @examples
#' run_cli("--help")
#' @export
run_cli <- function(args = commandArgs(trailingOnly = TRUE)) {
  old_ctype <- Sys.getlocale("LC_CTYPE")
  on.exit(suppressWarnings(Sys.setlocale("LC_CTYPE", old_ctype)), add = TRUE)
  use_utf8_locale()                             # so non-ASCII arguments are read as UTF-8
  o <- parse_cli(args)
  if (!is.null(o$help)) { cat(o$help, "\n"); return(invisible(NULL)) }
  invisible(do.call(byomkesh, o))
}
