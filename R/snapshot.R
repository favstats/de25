# The dashboard removes no_data rows and applies country-specific party filters.
# Run that same transformation on both candidates before changing any public files.
snapshot_day <- function(x) {
  if (!is.data.frame(x) || !nrow(x) || !all(c("no_data", "ds") %in% names(x)))
    stop("Missing targeting rows or date columns", call. = FALSE)
  days <- unique(as.character(x$ds[is.na(x$no_data)]))
  parsed <- as.Date(days, format = "%Y-%m-%d")
  if (!length(days) || anyNA(parsed) || any(format(parsed) != days) ||
      any(parsed > Sys.Date())) stop("Missing or invalid targeting dates", call. = FALSE)
  min(parsed)
}

check_window <- function(rows, advertisers, country, days) {
  day <- snapshot_day(rows)
  present <- is.na(rows$no_data)
  if (!("cntry" %in% names(rows)) || anyNA(rows$cntry[present]) ||
      any(rows$cntry[present] != country)) stop("Wrong or missing country", call. = FALSE)
  view <- dashboard_targeting(rows, advertisers)
  message(sprintf("%s %d-day: %d usable rows for %d pages, source date %s", country, days,
                  nrow(view), length(unique(view$page_id)), day))
  day
}

# On Actions, the public release boundary is the subsequent successful Git commit.
# In a checkout, use a lock, stage every file, and undo a failed promotion.
publish_targeting <- function(da7, da30, all_dat, country, release_day,
                              archive = FALSE, advertiser_csv = NULL) {
  lock <- ".targeting-update.lock"
  if (!dir.create(lock, showWarnings = FALSE)) stop("Targeting update lock exists")
  cleanup <- TRUE
  on.exit(if (cleanup) unlink(lock, recursive = TRUE), add = TRUE)
  day7 <- check_window(da7, all_dat, country, 7L)
  day30 <- check_window(da30, all_dat, country, 30L)
  # An export may contain individual pages observed on a neighbouring day.
  # Use the requested release date and verify it occurs in both files.
  release_day <- as.Date(release_day)
  has_release <- function(x) as.character(release_day) %in% as.character(x$ds[is.na(x$no_data)])
  if (length(release_day) != 1L || is.na(release_day) || !has_release(da7) || !has_release(da30))
    stop("Window dates disagree with the source release", call. = FALSE)
  items <- list("data/election_dat7.rds" = da7, "data/election_dat30.rds" = da30,
                "data/all_data.rds" = all_dat)
  for (path in names(items)[1:2]) {
    if (!file.exists(path)) next
    old <- readRDS(path)
    old_day <- snapshot_day(old)
    new_day <- if (path == names(items)[1]) day7 else day30
    if (old_day > new_day) stop("Refusing to replace a newer snapshot: ", path)
    if (old_day == new_day) {
      candidate <- items[[path]]
      fields <- c("page_id", "type", "value", "location_type", "detailed_type",
                  "is_exclusion", "custom_audience_type")
      fields <- intersect(fields, names(old))
      if (!all(fields %in% names(candidate))) stop("Same-date replacement loses columns: ", path)
      keys <- function(x) {
        k <- as.data.frame(x[is.na(x$no_data), fields, drop = FALSE])
        k[] <- lapply(k, as.character)
        unique(k)
      }
      if (nrow(dplyr::anti_join(keys(old), keys(candidate), by = fields)))
        stop("Same-date replacement loses targeting observations: ", path)
    }
  }
  if (archive) {
    prefix <- file.path("historic", as.character(release_day))
    for (n in c("7", "30")) {
      path <- file.path(prefix, paste0(n, ".rds"))
      candidate <- items[[paste0("data/election_dat", n, ".rds")]]
      if (!file.exists(path)) items[[path]] <- candidate
      else if (!identical(readRDS(path), candidate)) {
        warning("Keeping existing archive with different contents: ", path, call. = FALSE)
      }
    }
  }
  items[["n_advertisers.txt"]] <- as.character(length(unique(all_dat$page_id)))
  items[["tstamp.txt"]] <- as.character(release_day)
  if (!is.null(advertiser_csv)) items[["wtmdata.csv"]] <- advertiser_csv
  paths <- names(items)
  staged <- file.path(lock, paste0(seq_along(paths), ".new"))
  backups <- file.path(lock, paste0(seq_along(paths), ".old"))
  existed <- file.exists(paths)
  for (i in seq_along(paths)) {
    if (endsWith(paths[i], ".rds")) saveRDS(items[[i]], staged[i])
    else if (paths[i] == "wtmdata.csv") {
      if (!file.copy(advertiser_csv, staged[i])) stop("Could not stage advertiser CSV")
    } else writeLines(items[[i]], staged[i])
    if (existed[i] && !file.copy(paths[i], backups[i])) stop("Could not back up ", paths[i])
  }
  done <- integer()
  committed <- FALSE
  on.exit({
    if (!committed) for (i in rev(done)) {
      ok <- if (existed[i]) file.rename(backups[i], paths[i]) else file.remove(paths[i])
      if (!ok) {
        cleanup <- FALSE
        warning("Recovery copy retained in ", lock, " for ", paths[i])
      }
    }
    if (cleanup) unlink(lock, recursive = TRUE)
  }, add = FALSE)
  for (i in seq_along(paths)) {
    parent <- dirname(paths[i])
    if (!dir.exists(parent)) dir.create(parent, recursive = TRUE, showWarnings = FALSE)
    if (!file.rename(staged[i], paths[i])) stop("Could not install ", paths[i])
    done <- c(done, i)
  }
  committed <- TRUE
  invisible(release_day)
}
