incomplete_release <- function(message) {
  stop(errorCondition(message, class = "targeting_release_incomplete"))
}

read_country_asset <- function(country, days, day) {
  url <- sprintf(paste0("https://github.com/favstats/meta_ad_targeting/releases/",
                        "download/%s-last_%d_days/%s.parquet"), country, days, day)
  tmp <- tempfile(fileext = ".parquet")
  on.exit(unlink(tmp), add = TRUE)
  req <- httr2::req_error(httr2::request(url), is_error = function(resp) FALSE)
  resp <- httr2::req_perform(httr2::req_timeout(req, 120), path = tmp)
  if (httr2::resp_status(resp) == 404L) return(NULL)
  httr2::resp_check_status(resp)
  arrow::read_parquet(tmp)
}

# The release filename and tag identify the source day and window. Read a pair
# from one day; only a missing release asset permits stepping back.
read_targeting_pair <- function(country, first_day, max_back = 14L,
                                read_asset = read_country_asset) {
  for (offset in 0:max_back) {
    day <- as.Date(first_day) - offset
    result <- list()
    for (days in c(7L, 30L)) {
      rows <- read_asset(country, days, day)
      if (is.null(rows)) break
      snapshot_day(rows)
      result[[as.character(days)]] <- rows[is.na(rows$no_data), , drop = FALSE]
    }
    if (length(result) == 2L) return(list(day = day, windows = result))
  }
  incomplete_release("No complete pair of country releases in the lookback")
}

# Reconcile the original report ID inventory with the downloaded window.
# Confirm missing pages individually. A transport/schema failure aborts the batch.
complete_window <- function(rows, ids, days, country, release_day, probe_day,
                            fetch = get_page_insights, pause = 0.3) {
  present <- as.character(rows$page_id[is.na(rows$no_data)])
  missing <- setdiff(ids, present)
  if (!length(missing)) return(rows)
  # A live page query cannot reconstruct an older observation window.
  if (release_day != probe_day) incomplete_release("Incomplete historical release; live refill would mix dates")
  additions <- list()
  confirmed_empty <- 0L
  for (id in missing) {
    Sys.sleep(pause)
    page <- fetch(id, timeframe = sprintf("LAST_%d_DAYS", days),
                  iso2c = country, include_info = "targeting_info")
    if (identical(page[["no_data"]], TRUE) && identical(as.character(page$page_id), id)) {
      confirmed_empty <- confirmed_empty + 1L
      next
    }
    if (!nrow(page) || !all(c("page_id", "ds", "type") %in% names(page)) || !all(as.character(page$page_id) == id) ||
        anyNA(page$ds) || !all(as.character(page$ds) == as.character(release_day)))
      stop("Incomplete or mismatched single-page refill for ", id)
    page$cntry <- country
    additions[[length(additions) + 1L]] <- page
  }
  message(sprintf("%d-day refill: %d pages added, %d confirmed without ads",
                  days, length(additions), confirmed_empty))
  if (!length(additions)) return(rows)
  # Bulk exports and page queries sometimes use different column storage types.
  dplyr::bind_rows(lapply(c(list(rows), additions), function(x) {
    dplyr::mutate(x, dplyr::across(dplyr::everything(), as.character))
  }))
}
