# Run from the repository root with Rscript --vanilla tests/test-targeting.R.
# No live HTTP, rendering, repository writes, or credentials.
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(stringr)
  library(purrr)
  library(readr)
})
source("R/meta-insights.R")
source("R/page-insights.R")
source("R/dashboard-targeting.R")
source("R/snapshot.R")
if (file.exists("R/targeting-release.R")) source("R/targeting-release.R")
label <- grep('^thecntry <- "[A-Z]{2}"', readLines("retrieve_targeting_data.R", warn = FALSE),
              value = TRUE)
country <- sub('^thecntry <- "([A-Z]+)".*', "\\1", label)
stopifnot(length(country) == 1L)

passed <- 0L
test <- function(name, code) {
  tryCatch(force(code), error = function(e) stop(name, ": ", conditionMessage(e), call. = FALSE))
  passed <<- passed + 1L
  cat("ok -", name, "\n")
}
reject <- function(expr, pattern) {
  msg <- tryCatch({force(expr); NA_character_}, error = conditionMessage)
  stopifnot(!is.na(msg), grepl(pattern, msg), !grepl("PRIVATE_SAMPLE", msg))
}
obj <- list(data = list(
  page = list(id = "42", ad_library_page_targeting_insight = list(
    ad_library_page_has_siep_ads = TRUE,
    ad_library_page_targeting_summary = list(ds = "2024-01-15", total_num_ads = 2L,
      total_spend_formatted = "$100", main_currency = "USD", detailed_spend = list()),
    ad_library_page_targeting_gender = list(list(value = "A }{ \"quoted\" city",
      num_ads = 2L, total_spend_pct = 1)))),
  ad_library_page_info = list(page_info = list(page_id = "42", page_name = "Example"))))
encode <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"))
body <- encode(obj)
response <- function(text, mime = "application/json", status = 200L) {
  bytes <- if (is.raw(text)) text else charToRaw(text)
  headers <- if (is.null(mime)) list() else list("Content-Type" = mime)
  httr2::response(status_code = status, headers = headers, body = bytes)
}
parse <- function(r) parse_meta_response(r, "42", "LAST_7_DAYS", "targeting_info")
call_page <- function(r, ...) httr2::with_mocked_responses(function(req) r,
  get_page_insights("42", timeframe = "LAST_7_DAYS", ...))
next_doc <- '{"data":{"page":{"id":"42"}},"extensions":{"is_final":true}}'

test("script entry points and installed dependencies", {
  for (p in c("start.R", "party_utils.R", "retrieve_targeting_data.R"))
    base::parse(file = p)
  stopifnot(length(grep('source\\("retrieve_targeting_data.R"\\)', readLines("start.R"))) > 0)
})
test("Quarto and R Markdown setup resolve the repository from the site directory", {
  project <- normalizePath(".")
  test_roots <- function() {
    old <- setwd("_site")
    on.exit(setwd(old))
    pages <- c("demographics.qmd", "detailed.qmd", "index.qmd", "location.qmd", "targeting.qmd")
    if (file.exists("overview.Rmd")) pages <- c(pages, "overview.Rmd")
    for (p in pages) {
      anchor <- grep("^here::i_am", readLines(p, warn = FALSE), value = TRUE)
      stopifnot(length(anchor) == 1L)
      eval(base::parse(text = anchor))
      stopifnot(identical(normalizePath(here::here("party_utils.R")),
                          file.path(project, "party_utils.R")))
    }
  }
  test_roots()
})
for (mime in list("application/json", "text/html; charset=utf-8", "text/plain", NULL)) {
  test(paste("raw JSON with", if (is.null(mime)) "no Content-Type" else mime), {
    rows <- call_page(response(body, mime), include_info = "targeting_info")
    stopifnot(nrow(rows) == 1L, rows$page_id == "42", rows$type == "gender",
              rows$value == 'A }{ "quoted" city', rows$ds == "2024-01-15")
  })
}
for (wrapper in c("p", "pre")) test(paste("legacy HTML", wrapper), {
  r <- response(sprintf("<html><body><%s>%s</%s></body></html>", wrapper, body, wrapper),
                "text/html")
  stopifnot(length(parse(r)) == 1L)
})
for (sep in c("", "\n", "\r\n")) test(paste("two objects, separator bytes", nchar(sep)), {
  stopifnot(length(parse(response(paste0(body, sep, next_doc)))) == 2L)
})
test("pretty JSON, BOM, anti-JSON prefix, literal braces in a string", {
  stopifnot(length(parse(response(paste0("\uFEFFfor (;;);", jsonlite::prettify(body))))) == 1L)
})
test("page-only, joined and separate return shapes with no deferred page fields", {
  r <- response(body)
  p <- call_page(r, include_info = "page_info")
  both <- call_page(r)
  separate <- call_page(r, join_info = FALSE)
  stopifnot(is.data.frame(p), p$page_id == "42", both$type == "gender",
            length(separate) == 2L, separate[[2]]$page_id == "42")
})
test("missing paragraphs or login content", {
  reject(parse(response("<html><body><form/></body></html>", "text/html")), "missing HTML")
  reject(parse(response("<p>PRIVATE_SAMPLE sign in</p>", "text/html")), "expected a GraphQL")
})
test("empty, whitespace-only and invalid UTF-8 bodies", {
  reject(parse(response(raw())), "empty body")
  reject(parse(response(" \r\n")), "expected a GraphQL")
  reject(parse(response(as.raw(255))), "UTF-8")
})
test("HTTP status and unsupported content type", {
  for (status in c(204L, 302L, 403L, 429L, 503L)) {
    reject(parse(response(raw(), status = status)), if (status == 204L) "empty" else "HTTP")
  }
  reject(parse(response(body, "image/png")), "content type")
})
test("transport exceptions report safe context", {
  reject(httr2::with_mocked_responses(function(req) stop("PRIVATE_SAMPLE"),
    get_page_insights("42", include_info = "targeting_info")), "page 42.*request failed")
})
test("malformed, incomplete or trailing records fail as a group", {
  for (bad in c("{", paste0(body, "{"), '{"a":wrong}', paste0(body, " junk"), "[]"))
    reject(parse(response(bad)), "JSON|GraphQL")
  unfinished <- obj
  unfinished$extensions <- list(is_final = FALSE)
  reject(parse(response(encode(unfinished))), "truncated")
  stopifnot(length(parse(response(paste(encode(unfinished), next_doc)))) == 2)
})
test("GraphQL errors in the first or a later frame override partial data", {
  err <- '{"data":{"page":null},"errors":[{"message":"PRIVATE_SAMPLE"}]}'
  reject(parse(response(err)), "GraphQL error")
  reject(parse(response(paste(body, err))), "GraphQL error")
})
test("missing, null or wrong-page data stays unavailable", {
  for (bad in c('{}','{"data":null}','{"data":{"page":null}}','{"data":{"page":{}}}'))
    reject(parse(response(bad)), "missing")
  bad <- obj
  bad$data$page$id <- "other"
  reject(parse(response(encode(bad))), "wrong page")
})
test("invalid dates, summary-only payloads and bad detail schema", {
  bad <- obj
  bad$data$page$ad_library_page_targeting_insight$ad_library_page_targeting_summary$ds <- "2024-02-31"
  reject(parse(response(encode(bad))), "date")
  bad <- obj
  bad$data$page$ad_library_page_targeting_insight$ad_library_page_targeting_gender <- list()
  reject(parse(response(encode(bad))), "summary")
  bad$data$page$ad_library_page_targeting_insight$ad_library_page_targeting_gender <- list(list(value = "x"))
  reject(parse(response(encode(bad))), "detail")
})
test("explicit no-ads response is distinct from missing targeting", {
  zero <- obj
  zero$data$page$ad_library_page_targeting_insight <- list(ad_library_page_has_siep_ads = FALSE)
  z <- call_page(response(encode(zero)), include_info = "targeting_info")
  stopifnot(identical(z$no_data, TRUE), identical(z$page_id, "42"))
})
test("observed zero spend remains a valid measurement", {
  z <- obj
  z$data$page$ad_library_page_targeting_insight$ad_library_page_targeting_summary$total_spend_formatted <- "$0"
  rows <- call_page(response(encode(z)), include_info = "targeting_info")
  stopifnot(rows$total_spend_formatted == "$0", is.null(rows[["no_data"]]))
})

advertisers <- tibble(page_id = "42", party = "P", entities.name = "Party One",
                      entities_groups.group_name = "National Political Parties")
fixture <- tibble(page_id = "42", ds = "2024-01-15", cntry = country, no_data = NA,
                  party = "P", type = "gender", value = "All", is_exclusion = FALSE,
                  num_ads = 2L, total_num_ads = 2L, total_spend_formatted = "$100",
                  total_spend_pct = 1)
if (country == "DE") fixture$entities.name <- "Party One"
day <- as.Date("2024-01-15")
sandbox <- tempfile()
dir.create(sandbox)
root <- getwd()
setwd(sandbox)
dir.create("data")
dir.create("docs")
dir.create("targeting")
writeLines("published dashboard", "docs/index.html")
writeLines("previous per-page cache", "targeting/keep")
csv <- tempfile()
writeLines("page_id,party\n42,P", csv)
publish <- function(seven = fixture, thirty = fixture, roster = advertisers, date = day,
                    archive = TRUE) {
  publish_targeting(seven, thirty, roster, country, date, archive, csv)
}
fingerprints <- function() {
  paths <- list.files(".", recursive = TRUE, all.files = TRUE, no.. = TRUE)
  tools::md5sum(paths)
}
test("validated batch publishes source date, both windows, roster and archive", {
  publish()
  stopifnot(identical(readRDS("data/election_dat7.rds"), fixture),
            identical(readRDS("historic/2024-01-15/30.rds"), fixture),
            readLines("tstamp.txt") == "2024-01-15", file.exists("wtmdata.csv"))
})
before <- fingerprints()
test("identical retry preserves bytes", {publish(); stopifnot(identical(before, fingerprints()))})
for (kind in c("empty", "no_data", "wrong country", "unmatched advertiser",
               "excluded party", "missing metric", "missing column", "date mix",
               "older snapshot", "same-date page loss", "same-date criterion loss")) {
  test(paste("no writes for", kind), {
    x <- fixture
    roster <- advertisers
    d <- day
    if (kind == "empty") x <- x[0, ]
    if (kind == "no_data") x$no_data <- TRUE
    if (kind == "wrong country") x$cntry <- "XX"
    if (kind == "unmatched advertiser") roster$page_id <- "43"
    if (kind == "excluded party") roster$party <- "Gov"
    if (kind == "same-date criterion loss") x$value <- "Different criterion"
    if (kind == "missing metric") x$total_spend_pct <- NA_real_
    if (kind == "missing column") x$num_ads <- NULL
    if (kind == "date mix") x$ds <- "2024-01-16"
    if (kind == "older snapshot") {d <- day - 1; x$ds <- as.character(d)}
    if (kind == "same-date page loss") {x$page_id <- "99"; roster$page_id <- "99"}
    reject(publish(if (kind %in% c("older snapshot", "same-date page loss", "same-date criterion loss")) x else fixture,
                   x, roster, d), ".")
    stopifnot(identical(before, fingerprints()))
  })
}
test("published chart preparation itself rejects an empty advertiser join", {
  reject(dashboard_targeting(fixture, advertisers[0, ]), "Dashboard")
})
test("parallel writer lock is respected", {
  dir.create(".targeting-update.lock")
  reject(publish(), "lock")
  stopifnot(dir.exists(".targeting-update.lock"))
  unlink(".targeting-update.lock", recursive = TRUE)
  stopifnot(identical(before, fingerprints()))
})
test("pre-existing historical files are write-once even when metadata differs", {
  archive_path <- "historic/2024-01-15/30.rds"
  archived <- fixture
  archived$prior_annotation <- "preserve this original"
  saveRDS(archived, archive_path)
  stored <- unname(tools::md5sum(archive_path))
  observed <- FALSE
  withCallingHandlers(publish(), warning = function(w) {
    if (grepl("Keeping existing archive", conditionMessage(w))) observed <<- TRUE
    invokeRestart("muffleWarning")
  })
  stopifnot(observed, identical(stored, unname(tools::md5sum(archive_path))),
            identical(readRDS(archive_path), archived))
  saveRDS(fixture, archive_path)
  stopifnot(identical(before, fingerprints()))
})
test("a later file promotion failure rolls back already promoted files", {
  # Only this call gets an injected rename failure for the second output.
  f <- publish_targeting
  env <- new.env(parent = environment(f))
  env$file.rename <- function(from, to) {
    if (endsWith(from, ".new") && to == "data/election_dat30.rds") return(FALSE)
    base::file.rename(from, to)
  }
  environment(f) <- env
  next_rows <- fixture
  next_rows$ds <- as.character(day + 1)
  reject(f(next_rows, next_rows, advertisers, country, day + 1, TRUE, csv), "install")
  stopifnot(identical(before, fingerprints()))
})
if (country == "NL") {
  test("paired lookback reads both windows for the same date", {
    lookup <- function(country, days, date) {
      if (days == 30L && date == day) return(NULL)
      x <- fixture
      x$ds <- as.character(date)
      x
    }
    pair <- read_targeting_pair(country, day, 2, read_asset = lookup)
    stopifnot(pair$day == day - 1, identical(names(pair$windows), c("7", "30")))
    reject(read_targeting_pair(country, day, 0, read_asset = lookup), "lookback")
    reject(read_targeting_pair(country, day, 0, function(...) stop("corrupt parquet")), "corrupt")
  })
  test("failed, empty or wrong-date refills never pass as complete", {
    fetch <- function(...) stop("upstream unavailable")
    reject(complete_window(fixture, "43", 7, country, day, day, fetch, 0), "unavailable")
    reject(complete_window(fixture, "43", 7, country, day, day, function(...) tibble(), 0),
           "Incomplete")
    reject(complete_window(fixture, "43", 7, country, day-1, day, fetch, 0), "mix dates")
    explicit <- function(...) tibble(page_id = "43", no_data = TRUE)
    stopifnot(identical(complete_window(fixture, "43", 7, country, day, day, explicit, 0),
                        fixture))
    refill <- function(...) {x <- fixture; x$page_id <- "43"; x}
    result <- complete_window(fixture, "43", 7, country, day, day, refill, 0)
    stopifnot(setequal(result$page_id, c("42","43")))
  })
}
setwd(root)
unlink(sandbox, recursive = TRUE)
cat(sprintf("%s: %d tests passed\n", country, passed))
