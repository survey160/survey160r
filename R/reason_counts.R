#' Drop-off reason columns
#'
#' The drop-off reason counts in the \code{consolidated} table of
#' \code{\link{latency_run}}: why a sent recipient left the funnel. Each count
#' covers the recipients in \code{n_sent} for one send hour (or day) and, like
#' \code{n_sent}, repeats on every segment and threshold row of that bucket.
#' Keep one segment and threshold before you sum; see
#' \code{\link{latency_funnel}}.
#'
#' \itemize{
#'   \item \code{n_error}: sends that carry a carrier delivery-error code (the
#'     export's \code{error_code}). A missing value and the
#'     \code{no_code_values} (empty, \code{"None"}, \code{"NA"}) count as no
#'     code. Codes are trimmed and matched
#'     case-sensitively, so \code{"none"} counts in \code{n_error_other}.
#'   \item \code{n_error_<code>}: sends with that code, for each code in
#'     \code{error_codes}.
#'   \item \code{n_error_other}: sends with any other code. The code columns
#'     and \code{n_error_other} add up to \code{n_error}.
#'   \item \code{n_terminated}: recipients whose \code{status} is
#'     \code{terminated_status}. This is the recipient's \code{status}, not
#'     the disposition \code{terminated} flag (refused or ineligible).
#'   \item \code{n_opted_out}: recipients whose \code{status} is
#'     \code{opted_out_status}.
#'   \item \code{n_error_engaged}, \code{n_terminated_engaged},
#'     \code{n_opted_out_engaged}: the recipients in \code{n_error},
#'     \code{n_terminated} and \code{n_opted_out} who also replied (counted in
#'     \code{n_engaged}).
#'   \item \code{n_error_opted_in}, \code{n_terminated_opted_in},
#'     \code{n_opted_out_opted_in}: the same reasons among recipients who
#'     opted in (counted in \code{n_opted_in}).
#' }
#'
#' The stage columns place each drop-off at the funnel step where it happened.
#' For example, \code{n_terminated - n_terminated_engaged} recipients ended
#' without replying, \code{n_terminated_engaged - n_terminated_opted_in} after
#' a reply but before opting in, and \code{n_terminated_opted_in} after opting
#' in. Each stage column counts the reason and that step on its own, as
#' \code{n_engaged} and \code{n_opted_in} do: a recipient can be opted in
#' without a reply (a web completion, or a \code{population} opt-in), so an
#' \code{_opted_in} count can exceed its \code{_engaged} count. A stage
#' column is \code{NA} whenever its reason column is.
#'
#' \code{status} values match exactly after trimming whitespace:
#' \code{"Terminated"} does not count.
#'
#' A count is \code{NA} when the export lacks its source column
#' (\code{error_code} for the \code{n_error} columns, \code{status} for the
#' other two), and also when the run has no sends. The code list is fixed, so
#' a column keeps its meaning across releases; a code not in it is counted in
#' \code{n_error_other}.
#'
#' @return A list: \code{columns} (the 18 count column names, in output
#'   order), \code{stages} (the funnel steps the stage columns are counted
#'   at), \code{error_codes} (the codes with a column of their own),
#'   \code{terminated_status} and \code{opted_out_status} (the \code{status}
#'   values counted), and \code{no_code_values} (the trimmed
#'   \code{error_code} values that are no code).
#' @export
#' @examples
#' reason_columns()$columns
reason_columns <- function() {
  codes <- c("4720", "4753", "4750", "9902", "4702", "4700", "4701", "4780")
  stages <- c("engaged", "opted_in")
  list(
    columns = c("n_error", paste0("n_error_", codes), "n_error_other",
                "n_terminated", "n_opted_out",
                paste0(rep(c("n_error_", "n_terminated_", "n_opted_out_"), 2),
                       rep(stages, each = 3))),
    stages = stages,
    error_codes = codes,
    terminated_status = "terminated",
    opted_out_status = "opted-out",
    no_code_values = .no_error_code_values
  )
}

# Per-row 0/1 reason flags (integer), gated on `sent`, one column per
# reason_columns()$columns. A column whose export source is absent is all NA
# (unknown), never 0. The error value is .disposition_error()'s, so the summary
# counts and the disposition `error` column agree. `engaged` and `opted_in` are
# build_summary_frame()'s funnel masks; the stage columns AND them with the
# reason, so they are NA exactly when the reason is.
.reason_flags <- function(data, sent, engaged, opted_in) {
  rc <- reason_columns()
  flag <- function(x) as.integer(x & sent)
  out <- list()
  if (!is.null(data[["error_code"]])) {
    code <- .by_value(data[["error_code"]],
                      function(v) .disposition_error(data.frame(error_code = v)))
    has <- !is.na(code)
    out$n_error <- flag(has)
    for (cd in rc$error_codes) out[[paste0("n_error_", cd)]] <- flag(code %in% cd)
    out$n_error_other <- flag(has & !code %in% rc$error_codes)
  }
  if (!is.null(data[["status"]])) {
    status <- .by_value(data[["status"]], trimws)
    out$n_terminated <- flag(status %in% rc$terminated_status)
    out$n_opted_out <- flag(status %in% rc$opted_out_status)
  }
  at <- list(engaged = engaged, opted_in = opted_in)
  for (reason in c("n_error", "n_terminated", "n_opted_out")) {
    if (is.null(out[[reason]])) next
    for (st in rc$stages) {
      out[[paste0(reason, "_", st)]] <- out[[reason]] * as.integer(at[[st]])
    }
  }
  .reason_frame(out, n = nrow(data))
}

# f(x) computed once per distinct value of x (as character) and mapped back:
# an export column holds a handful of values, and trimming every row costs
# ~1 s per million rows.
.by_value <- function(x, f) {
  x <- as.character(x)
  values <- unique(x)
  f(values)[match(x, values)]
}
