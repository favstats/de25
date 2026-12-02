# Parse whole JSON objects. Braces inside JSON strings are ordinary characters.
meta_documents <- function(text, fail) {
  text <- trimws(sub("^\uFEFF", "", text))
  text <- trimws(sub("^for \\(;;\\);", "", text))
  if (!startsWith(text, "{")) fail("expected a GraphQL object")
  tokens <- gregexpr(r"("(?:[^"\\]++|\\.)*+"|[{}])", text, perl = TRUE)
  marks <- regmatches(text, tokens)[[1]]
  depth <- cumsum((marks == "{") - (marks == "}"))
  if (!length(depth) || any(depth < 0L) || tail(depth, 1) != 0L)
    fail("incomplete JSON stream")
  ends <- tokens[[1]][marks == "}" & depth == 0L]
  if (!length(ends) || nzchar(trimws(substring(text, tail(ends, 1) + 1L))))
    fail("unexpected text after JSON")
  starts <- c(1L, head(ends, -1L) + 1L)
  lapply(seq_along(ends), function(i) {
    chunk <- trimws(substr(text, starts[i], ends[i]))
    if (!startsWith(chunk, "{") || !jsonlite::validate(chunk)) fail("malformed JSON")
    jsonlite::fromJSON(chunk, bigint_as_char = TRUE)
  })
}

parse_meta_response <- function(response, pageid, timeframe, include_info) {
  status <- httr2::resp_status(response)
  mime <- httr2::resp_header(response, "content-type")
  mime <- if (is.null(mime)) "unspecified" else tolower(trimws(sub(";.*", "", mime)))
  body <- if (httr2::resp_has_body(response)) httr2::resp_body_raw(response) else raw()
  # Diagnostics contain no request headers, remote error messages or body excerpts.
  fail <- function(reason) {
    stop(sprintf("Meta page %s, %s: %s (HTTP %d, %.80s, %d bytes)",
                 pageid, timeframe, reason, status, mime, length(body)), call. = FALSE)
  }
  if (status < 200L || status >= 300L) fail("unsuccessful HTTP response")
  if (!length(body)) fail("empty body")
  if (!(mime %in% c("unspecified", "text/html", "application/xhtml+xml", "text/plain",
                    "text/javascript", "application/javascript", "application/x-javascript",
                    "application/json", "application/x-ndjson", "application/jsonl") ||
        endsWith(mime, "+json"))) fail("unexpected content type")
  text <- tryCatch(rawToChar(body), error = function(e) fail("invalid response bytes"))
  if (!validUTF8(text)) fail("invalid UTF-8")
  text <- trimws(sub("^\uFEFF", "", text))
  if (startsWith(text, "<")) {
    if (!mime %in% c("text/html", "application/xhtml+xml", "unspecified"))
      fail("unexpected HTML")
    doc <- tryCatch(xml2::read_html(charToRaw(text), encoding = "UTF-8",
                                    options = c("NONET", "NOERROR", "NOWARNING", "RECOVER")),
                    error = function(e) fail("invalid HTML"))
    nodes <- xml2::xml_find_all(doc, "//body//p | //body//pre[not(ancestor::p)]")
    if (!length(nodes)) fail("missing HTML payload")
    text <- paste(xml2::xml_text(nodes), collapse = "\n")
  }
  docs <- meta_documents(text, fail)
  for (doc in docs) {
    if (!is.null(doc[["extensions"]]) && !is.list(doc[["extensions"]]))
      fail("invalid GraphQL extensions")
    if (length(doc[["errors"]]) || length(doc[["error"]])) fail("GraphQL error")
    if (!is.list(doc[["data"]]) || !length(names(doc[["data"]])))
      fail("missing GraphQL data")
  }
  final <- lapply(docs, function(x) x[["extensions"]][["is_final"]])
  if (any(vapply(final, identical, logical(1), FALSE)) &&
      !identical(tail(final, 1)[[1]], TRUE)) fail("truncated deferred response")
  data <- docs[[1]][["data"]]
  page <- data[["page"]]
  if (!is.list(page)) fail("missing page")
  if (!is.null(page[["id"]]) && !identical(as.character(page[["id"]]), as.character(pageid)))
    fail("wrong page ID")
  page_info <- data[["ad_library_page_info"]]
  if ("page_info" %in% include_info &&
      (!is.list(page_info) || !is.list(page_info[["page_info"]]) ||
       !length(page_info[["page_info"]][["page_id"]]) ||
       !identical(as.character(page_info[["page_info"]][["page_id"]]), as.character(pageid))))
    fail("missing requested page information")
  if ("targeting_info" %in% include_info) {
    info <- page[["ad_library_page_targeting_insight"]]
    if (!is.list(info) || !length(names(info))) fail("missing targeting insight")
    summary <- info[["ad_library_page_targeting_summary"]]
    details <- info[setdiff(names(info), c("ad_library_page_targeting_summary",
                                           "ad_library_page_has_siep_ads"))]
    details <- Filter(length, details)
    no_ads <- identical(info[["ad_library_page_has_siep_ads"]], FALSE)
    if (!is.null(summary) && !is.list(summary)) fail("invalid targeting summary")
    if (!length(details) && no_ads &&
        (is.null(summary) || identical(as.numeric(summary[["total_num_ads"]]), 0))) return(docs)
    fields <- c("ds", "main_currency", "total_num_ads", "total_spend_formatted")
    if (no_ads || !length(details) || !is.list(summary) ||
        !all(fields %in% names(summary))) fail("invalid targeting summary")
    for (field in fields) {
      value <- summary[[field]]
      if (!length(value) || anyNA(value) || any(!nzchar(as.character(value))))
        fail("incomplete targeting summary")
    }
    dates <- as.character(summary[["ds"]])
    parsed <- as.Date(dates, format = "%Y-%m-%d")
    if (anyNA(parsed) || any(format(parsed) != dates)) fail("invalid targeting date")
    required <- c("value", "num_ads", "total_spend_pct")
    valid_detail <- function(x) {
      if (!is.data.frame(x) || !nrow(x) || !all(required %in% names(x))) return(FALSE)
      counts <- suppressWarnings(as.numeric(as.character(x$num_ads)))
      shares <- suppressWarnings(as.numeric(as.character(x$total_spend_pct)))
      all(is.finite(counts) & counts >= 0) && all(is.finite(shares) & shares >= 0 & shares <= 1)
    }
    if (any(!startsWith(names(details), "ad_library_page_targeting_")) ||
        !all(vapply(details, valid_detail, logical(1)))) fail("invalid targeting detail")
  }
  docs
}

perform_meta_query <- function(req, pageid, timeframe, include_info) {
  req <- httr2::req_timeout(req, 30)
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  resp <- tryCatch(httr2::req_perform(req), error = function(e) {
    stop(sprintf("Meta page %s, %s: request failed (%s)",
                 pageid, timeframe, class(e)[1]), call. = FALSE)
  })
  parse_meta_response(resp, pageid, timeframe, include_info)
}
