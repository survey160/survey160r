#' Drop-off reason columns
#'
#' The definition behind the drop-off reason counts in the consolidated
#' campaign-metrics output of \code{\link{latency_run}}: why a sent recipient
#' left the funnel. Each count is taken per send hour, among recipients the
#' intro was sent to.
#'
#' \itemize{
#'   \item \code{n_error}: sends that carry a carrier delivery-error code (the
#'     export's \code{error_code}; blank, whitespace, \code{"None"} and
#'     \code{"NA"} are no code).
#'   \item \code{n_error_<code>}: sends with that code, for each code in
#'     \code{error_codes}.
#'   \item \code{n_error_other}: sends with any other code. The code columns
#'     and \code{n_error_other} add up to \code{n_error}.
#'   \item \code{n_terminated}: recipients whose \code{status} is
#'     \code{terminated_status}. This is the recipient status, not the
#'     disposition \code{terminated} flag (refused or ineligible).
#'   \item \code{n_opted_out}: recipients whose \code{status} is
#'     \code{opted_out_status}.
#' }
#'
#' \code{status} values match exactly after trimming whitespace (no case
#' folding), as the database writes them.
#'
#' A count is \code{NA} when the export lacks its source column
#' (\code{error_code} for the \code{n_error} columns, \code{status} for the
#' other two), and also when the run has no recipient the intro was sent to,
#' since then there is nothing to count. The code list is fixed, so a column keeps its meaning across
#' releases; a code not in it is counted in \code{n_error_other}.
#'
#' @return A list: \code{columns} (the 12 count column names, in output
#'   order), \code{error_codes} (the codes with a column of their own),
#'   \code{terminated_status} and \code{opted_out_status} (the \code{status}
#'   values counted).
#' @export
#' @examples
#' reason_columns()$columns
reason_columns <- function() {
  codes <- c("4720", "4753", "4750", "9902", "4702", "4700", "4701", "4780")
  list(
    columns = c("n_error", paste0("n_error_", codes), "n_error_other",
                "n_terminated", "n_opted_out"),
    error_codes = codes,
    terminated_status = "terminated",
    opted_out_status = "opted-out"
  )
}

# Per-row 0/1 reason flags (integer), gated on `sent`, one column per
# reason_columns()$columns. A column whose export source is absent is all NA
# (unknown), never 0. The error value is .disposition_error()'s, so the summary
# counts and the disposition `error` column agree.
.reason_flags <- function(data, sent) {
  rc <- reason_columns()
  n <- nrow(data)
  flag <- function(x) as.integer(x & sent)
  unknown <- rep(NA_integer_, n)

  ec <- data[["error_code"]]
  if (is.null(ec)) {
    err <- rep(list(unknown), length(rc$error_codes) + 2L)
  } else {
    # Classify each distinct value once (an export holds a handful), then map
    # back by index: trimming every row costs ~1 s per million rows.
    ec <- as.character(ec)
    values <- unique(ec)
    code <- .disposition_error(data.frame(error_code = values))[match(ec, values)]
    has <- !is.na(code)
    listed <- has & code %in% rc$error_codes
    err <- c(list(flag(has)),
             lapply(rc$error_codes, function(cd) flag(has & code == cd)),
             list(flag(has & !listed)))
  }

  status <- data[["status"]]
  if (is.null(status)) {
    term <- unknown
    opted_out <- unknown
  } else {
    status <- as.character(status)
    values <- unique(status)
    status <- trimws(values)[match(status, values)]
    term <- flag(!is.na(status) & status == rc$terminated_status)
    opted_out <- flag(!is.na(status) & status == rc$opted_out_status)
  }

  out <- c(err, list(term, opted_out))
  names(out) <- rc$columns
  as.data.frame(out)
}
