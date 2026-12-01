# byomkesh: a worked example
# Whose housing crisis is the news talking about, renters or homeowners?
#
# What you need: a CSV of news links with a column called "url",
# for example an export from a Media Cloud search for "housing crisis".

# ---- 1. Install and load ------------------------------------------------------
# install.packages("remotes")                      # only once
# remotes::install_github("AtriMukherjee/byomkesh") # only once
library(byomkesh)

# ---- 2. Point it at your links --------------------------------------------------
links_file <- "housing_links.csv"

# No file of your own yet? This falls back to the small example list that ships
# with the package, so the script still runs from start to finish.
if (!file.exists(links_file)) {
  links_file <- system.file("extdata", "example_urls.csv", package = "byomkesh")
}

links <- read_input(links_file)
nrow(links)        # how many links we are about to collect
head(links$url)

# ---- 3. Collect the articles ------------------------------------------------------
# byomkesh visits each link slowly, follows each site's robots.txt, and writes one
# row per article to housing.jsonl as it goes. If the run stops, run the same line
# again and it carries on where it left off.
byomkesh(links_file, "housing.jsonl",
         email    = "you@university.edu",       # so site owners can reach you
         patterns = c("housing crisis",
                      "tenant|renter|evict",
                      "homeowner|mortgage"),
         window   = 200,                        # characters of context to keep around each hit
         delay    = 2)                          # seconds between visits to the same site

# ---- 4. Read the results back ------------------------------------------------------
d <- read_results("housing.jsonl")
table(d$status)    # ok, http_error, robots_blocked, ...

d <- d[d$status == "ok", ]                     # keep the articles that came back
summary(d$n_words)                             # how long the articles are

# ---- 5. Whose crisis is it? --------------------------------------------------------
d$renters <- grepl("tenant|renter|evict", d$text, ignore.case = TRUE)
d$owners  <- grepl("homeowner|mortgage",  d$text, ignore.case = TRUE)

share <- c(renters = mean(d$renters), owners = mean(d$owners))
round(share, 2)

barplot(share, main = "Whose housing crisis?",
        ylab = "Share of articles", ylim = c(0, 1),
        col = c("tomato", "steelblue"))

# The same split for each news outlet (taken from the website in each link)
d$outlet <- sub("^www\\.", "", gsub("^https?://([^/]+).*$", "\\1", d$url))
by_outlet <- aggregate(cbind(renters, owners) ~ outlet, data = d, FUN = mean)
by_outlet[order(-by_outlet$renters), ]

# ---- 6. Read the passages behind the numbers ----------------------------------------
# byomkesh saved the text around each keyword hit, so you can check how the words are used.
passages <- unlist(strsplit(d$contexts[d$n_hits > 0], " ||| ", fixed = TRUE))
length(passages)
head(passages, 5)

# ---- 7. Save a tidy copy for further analysis ---------------------------------------
write.csv(d[, c("id", "url", "outlet", "title", "date", "n_words",
                "n_hits", "renters", "owners")],
          "housing_articles.csv", row.names = FALSE)

# ---- Hindi and other Devanagari texts work the same way ------------------------------
# byomkesh("hindi_links.csv", "kiraya.jsonl",
#          email    = "you@university.edu",
#          patterns = c("किराया", "किरायेदार", "आवास संकट"))   # rent, tenant, housing crisis
