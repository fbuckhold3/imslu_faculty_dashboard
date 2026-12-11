# report_log.R
#
# Local persistent state for the "accumulate since last report" model used by
# reports/send_faculty_reports.R.
#
# Each individual faculty report covers the evaluations received SINCE that
# faculty member's last report. A report is generated only once enough new
# evaluations (MIN_EVALUATIONS) have accumulated — however many reporting
# periods that takes — so slow-accumulating faculty eventually receive a
# substantive report rather than a perpetually sparse one.
#
# This log is one row per faculty member we have ever sent an individual report
# to. It is NOT resident PHI (faculty names + dates + counts only), so it is safe
# to commit; its git history doubles as an audit trail of when each faculty
# member was last reported.
#
# Columns:
#   record_id          IMSLUFaculty record_id (stored as character for stable joins)
#   fac_name           Faculty name at the time of the last report (readability)
#   last_report_date   Run date of the last report sent to this faculty member
#   reported_through   Date boundary the last report covered; the next window is
#                      (reported_through, today]
#   n_in_last_report   Count of evaluations included in that last report

library(readr)
library(dplyr)

REPORT_LOG_PATH_DEFAULT <- function() here::here("state", "report_log.csv")

#' Read the report log, returning an empty typed tibble if it does not exist yet.
read_report_log <- function(path = REPORT_LOG_PATH_DEFAULT()) {
  if (!file.exists(path)) {
    return(tibble::tibble(
      record_id        = character(),
      fac_name         = character(),
      last_report_date = as.Date(character()),
      reported_through = as.Date(character()),
      n_in_last_report = integer()
    ))
  }
  readr::read_csv(
    path,
    col_types = readr::cols(
      record_id        = readr::col_character(),
      fac_name         = readr::col_character(),
      last_report_date = readr::col_date(),
      reported_through = readr::col_date(),
      n_in_last_report = readr::col_integer()
    )
  )
}

#' Window start for one faculty record_id.
#'
#' Returns the reported_through Date, or NA if this faculty has never been
#' reported. NA is passed straight to filter_since_date() as the all-time
#' bootstrap signal.
report_window_start <- function(log, rid) {
  rid <- as.character(rid)
  hit <- log[log$record_id == rid, , drop = FALSE]
  if (nrow(hit) == 0 || all(is.na(hit$reported_through))) return(as.Date(NA))
  max(hit$reported_through, na.rm = TRUE)
}

#' Upsert one faculty's row after a report is generated; returns the new log.
stamp_report_log <- function(log, rid, fac_name, reported_through,
                             n_in_last_report, run_date = Sys.Date()) {
  rid <- as.character(rid)
  log <- log[log$record_id != rid, , drop = FALSE]   # drop any prior row
  dplyr::bind_rows(log, tibble::tibble(
    record_id        = rid,
    fac_name         = fac_name,
    last_report_date = as.Date(run_date),
    reported_through = as.Date(reported_through),
    n_in_last_report = as.integer(n_in_last_report)
  ))
}

#' Persist the log (creates the state/ directory if needed).
write_report_log <- function(log, path = REPORT_LOG_PATH_DEFAULT()) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(dplyr::arrange(log, record_id), path)
  invisible(path)
}
