# One row per number and period sent. A period is a group of campaigns (`by`,
# `labels`, as in disposition_recontact()); the disposition data is one row per
# (phone, campaign_id), so a number's rows in a period are reduced to one: the
# highest-precedence label and the flag maxima. disposition_periods() runs
# inside DuckDB with the shared lazy plumbing (R/disposition_lazy.R):
#
#   dict   one per period: its `by` values (`s160_k<j>`), `period_start` (the
#          earliest disposition_date of its rows) and an integer index
#          (`s160_p`) in period_start order. Built from the scoped rows WITHOUT
#          `phones` / `sample_frac`, so a sample has the indexes of the full table.
#   rows   one per stored (phone, campaign) in scope, labeled (`s160_code`, as
#          disposition_steps() labels it), with its period's index and start
#          joined on the `by` values (a missing value is a period too).
#   cells  one per (phone, period): dates, sends, the label's rank
#          (`s160_rank`, its position in .DISPOSITION_PATH_CODES) and the flags.
#   named  the `by` values put back in place of the index, the rank as a name.
#
# The heavy steps carry the integer index; the `by` text is joined at the end.

# The stored flags a period reduces with max(), in output order.
.DISPOSITION_PERIOD_FLAGS <- c("engaged", "opted_in", "completed", "web_complete", "refused",
                               "ineligible", "terminated")

# Columns disposition_periods() generates (the history and opt-out ones too).
.DISPOSITION_PERIODS_GENERATED <- c(
  "phone", "period_index", "period_start", "first_date", "last_date", "n_sent", "label",
  "prior_periods", "prior_completes", "prior_replies", "prior_refusals", "prev_label",
  "periods_since_last", "days_since_last", "opted_out", "opt_out_date")

# Whether a `by` / `labels` name is one the result generates (or a flag it
# reduces), which would make it ambiguous. DuckDB identifiers are case-insensitive.
.disposition_periods_reserved <- function(x) {
  tolower(x) %in% c(.DISPOSITION_PERIODS_GENERATED, .DISPOSITION_PERIOD_FLAGS)
}

# The dictionary (see the file header): one row per distinct combination of the
# `by` values in `labeled_all`, ordered by start, ties by the `by` values.
.disposition_periods_dict <- function(con, labeled_all, by) {
  q <- .disposition_quote(con, by)
  paste0(
    "SELECT ", paste(sprintf("%s AS s160_k%d", q, seq_along(by)), collapse = ", "),
    ", period_start, CAST(row_number() OVER (ORDER BY period_start ASC NULLS FIRST, ",
    paste(q, collapse = ", "), ") AS INTEGER) AS s160_p FROM (SELECT ",
    paste(q, collapse = ", "), ", min(disposition_date) AS period_start FROM (", labeled_all,
    ") GROUP BY ", paste(q, collapse = ", "), ")")
}

# The labeled rows with their period's index and start.
.disposition_periods_rows <- function(con, source, labeled, dict, by) {
  q <- function(x) .disposition_quote(con, x)
  flags <- intersect(.DISPOSITION_PERIOD_FLAGS, source$cols)
  paste0(
    "SELECT ", paste(c("s160_l.phone", "s160_l.disposition_date", "s160_l.s160_code",
                       paste0("s160_l.", q(flags)), "s160_d.s160_p", "s160_d.period_start"),
                     collapse = ", "),
    " FROM (", labeled, ") AS s160_l JOIN (", dict, ") AS s160_d ON ",
    paste(sprintf("s160_l.%s IS NOT DISTINCT FROM s160_d.s160_k%d", q(by), seq_along(by)),
          collapse = " AND "))
}

# One row per (phone, period) of `rows` (see the file header).
.disposition_periods_cells <- function(con, source, rows) {
  flags <- .disposition_quote(con, intersect(.DISPOSITION_PERIOD_FLAGS, source$cols))
  rank <- paste("CASE s160_code",
                paste(sprintf("WHEN '%s' THEN %d", .DISPOSITION_PATH_CODES,
                              seq_along(.DISPOSITION_PATH_CODES)), collapse = " "),
                "END")
  paste0(
    "SELECT ", paste(c("phone", "s160_p", "period_start", "min(disposition_date) AS first_date",
                       "max(disposition_date) AS last_date", "CAST(count(*) AS INTEGER) AS n_sent",
                       sprintf("max(%s) AS s160_rank", rank),
                       sprintf("max(%1$s) AS %1$s", flags)), collapse = ", "),
    " FROM (", rows, ") GROUP BY phone, s160_p, period_start")
}

# The output columns: phone, the `by` values, the period, dates, sends, label, flags.
.disposition_periods_named <- function(con, source, cells, dict, by) {
  q <- function(x) .disposition_quote(con, x)
  flags <- q(intersect(.DISPOSITION_PERIOD_FLAGS, source$cols))
  label <- paste("CASE s160_rank",
                 paste(sprintf("WHEN %d THEN '%s'", seq_along(.DISPOSITION_PATH_CODES),
                               names(.DISPOSITION_PATH_CODES)), collapse = " "),
                 "END AS label")
  paste0(
    "SELECT ", paste(c("s160_c.phone", sprintf("s160_d.s160_k%d AS %s", seq_along(by), q(by)),
                       "s160_c.s160_p AS period_index", "s160_c.period_start", "first_date",
                       "last_date", "n_sent", label, flags), collapse = ", "),
    " FROM (", cells, ") AS s160_c JOIN (", dict, ") AS s160_d USING (s160_p)")
}

#' One row per number and period sent
#'
#' Groups a number's campaigns into periods and returns one row per number and
#' period in which it was sent, with one outcome for the period.
#'
#' @inheritParams disposition_steps
#' @param by Character vector of the column(s) that define a period: stored
#'   columns or \code{labels} columns. Default \code{"campaign_id"}, each
#'   campaign its own period.
#' @param labels Optional data frame with a \code{campaign_id} column, one row
#'   per campaign, and one or more label columns to use in \code{by}.
#' @param period \code{"group"} (default): a period is a distinct combination
#'   of the \code{by} values.
#' @param opt_outs Not yet supported; must be \code{NULL}.
#' @param opt_out_window Days before the first send and after the last send in
#'   which an opt-out belongs to a period.
#' @param sample_frac Optional number in (0, 1]: keep a deterministic sample of
#'   that fraction of phones, with all of their periods.
#' @return A lazy \pkg{dbplyr} table: \code{phone}, the \code{by} column(s),
#'   \code{period_index}, \code{period_start}, \code{first_date},
#'   \code{last_date}, \code{n_sent}, \code{label} and the stored flags.
#' @export
disposition_periods <- function(dataset, by = "campaign_id", labels = NULL,
                                period = c("group", "week", "month"), opt_outs = NULL,
                                opt_out_window = c(0, 14), phones = NULL, sample_frac = NULL,
                                campaign_ids = NULL, date_from = NULL, date_to = NULL,
                                terminal = c("raw", "engaged"),
                                undeliverable_codes = .DISPOSITION_UNDELIVERABLE_CODES) {
  fn <- "disposition_periods"
  period <- match.arg(period)
  terminal <- match.arg(terminal)
  .disposition_lazy_check(fn)
  if (period != "group") stop_s160("`period` other than \"group\" is not implemented yet.", fn = fn) # nocov
  if (!is.null(opt_outs)) stop_s160("`opt_outs` is not implemented yet.", fn = fn) # nocov
  by <- .disposition_check_names(by, "by", fn)
  codes <- .disposition_check_terminal_codes(undeliverable_codes, fn)
  sample_frac <- .disposition_check_sample_frac(sample_frac, fn)
  phones <- .disposition_request_phones(phones)

  con <- .disposition_lazy_con()
  source <- .disposition_lazy_source(con, dataset, fn)
  labels <- .disposition_check_labels(labels, source, fn, reserved = .disposition_periods_reserved)
  by <- .disposition_check_group_cols(by, NULL, source, labels, fn,
                                      reserved = .disposition_periods_reserved)
  scope <- .disposition_scope_filters(con, source, campaign_ids, date_from, date_to, fn)
  base <- .disposition_base_sql(con, source, phones, sample_frac,
                                .disposition_label_sql(con, source, terminal, codes), pre = scope)
  # The dictionary reads every scoped number, so the label letter is not needed.
  base_all <- .disposition_base_sql(con, source, NULL, NULL, "'N'", pre = scope)
  dict <- .disposition_periods_dict(con, .disposition_recontact_labeled(con, labels, base_all, by),
                                    by)
  rows <- .disposition_periods_rows(con, source, .disposition_recontact_labeled(con, labels, base, by),
                                    dict, by)
  cells <- .disposition_periods_cells(con, source, rows)
  dplyr::tbl(con, dbplyr::sql(.disposition_periods_named(con, source, cells, dict, by)))
}
