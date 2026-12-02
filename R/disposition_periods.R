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
#   history  the earlier periods' counts and gaps, by period index.
#   named  the `by` values put back in place of the index, the ranks as names.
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
.disposition_periods_rows <- function(con, labeled, dict, by, flags) {
  q <- function(x) .disposition_quote(con, x)
  paste0(
    "SELECT ", paste(c("s160_l.phone", "s160_l.disposition_date", "s160_l.s160_code",
                       paste0("s160_l.", q(flags)), "s160_d.s160_p", "s160_d.period_start"),
                     collapse = ", "),
    " FROM (", labeled, ") AS s160_l JOIN (", dict, ") AS s160_d ON ",
    paste(sprintf("s160_l.%s IS NOT DISTINCT FROM s160_d.s160_k%d", q(by), seq_along(by)),
          collapse = " AND "))
}

# The calendar path of `rows`: the stored rows of `base` with the index (`s160_p`) and
# start of the week or month of their date. The index counts the units from the
# earliest one in `base_all` (the scope without the phone filters), empty units
# included; a row with no date is index 0 with no start.
.disposition_periods_calendar <- function(base, base_all, unit) {
  start <- sprintf("CAST(date_trunc('%s', disposition_date) AS DATE)", unit)
  paste0(
    "SELECT *, CAST(CASE WHEN period_start IS NULL THEN 0 ELSE date_diff('", unit,
    "', (SELECT min(", start, ") FROM (", base_all, ")), period_start) + 1 END AS INTEGER) ",
    "AS s160_p FROM (SELECT *, ", start, " AS period_start FROM (", base, "))")
}

# One row per (phone, period) of `rows` (see the file header).
.disposition_periods_cells <- function(con, rows, flags) {
  flags <- .disposition_quote(con, flags)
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

# The history of each number, read in period-index order (not in the order of the
# number's own dates): `cells` plus the earlier periods' counts, the previous
# period's rank (`s160_prev`), and the gaps to it. Ranks: completes from
# "completed" up, replies from "engaged" up, refusals "refused".
.disposition_periods_history <- function(cells) {
  rank_of <- function(name) match(name, names(.DISPOSITION_PATH_CODES))
  w <- "OVER (PARTITION BY phone ORDER BY s160_p"
  before <- paste0(w, " ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING)")
  prior <- function(cond, name) {
    sprintf("CAST(coalesce(sum(CASE WHEN %s THEN 1 ELSE 0 END) %s, 0) AS INTEGER) AS %s",
            cond, before, name)
  }
  paste0(
    "SELECT *, ",
    paste(c(sprintf("CAST(coalesce(count(*) %s, 0) AS INTEGER) AS prior_periods", before),
            prior(sprintf("s160_rank >= %d", rank_of("completed")), "prior_completes"),
            prior(sprintf("s160_rank >= %d", rank_of("engaged")), "prior_replies"),
            prior(sprintf("s160_rank = %d", rank_of("refused")), "prior_refusals"),
            sprintf("lag(s160_rank) %s) AS s160_prev", w),
            sprintf("CAST(s160_p - lag(s160_p) %s) AS INTEGER) AS periods_since_last", w),
            sprintf("CAST(first_date - lag(last_date) %s) AS INTEGER) AS days_since_last", w)),
          collapse = ", "),
    " FROM (", cells, ")")
}

# The label name of a rank column (see .DISPOSITION_PATH_CODES).
.disposition_rank_name_sql <- function(col) {
  paste("CASE", col,
        paste(sprintf("WHEN %d THEN '%s'", seq_along(.DISPOSITION_PATH_CODES),
                      names(.DISPOSITION_PATH_CODES)), collapse = " "),
        "END")
}

# The output columns: phone, the `by` values (none when `dict` is NULL, the
# calendar path), the period, dates, sends, label, flags, history.
.disposition_periods_named <- function(con, history, dict, by, flags) {
  q <- function(x) .disposition_quote(con, x)
  flags <- q(flags)
  label <- paste(.disposition_rank_name_sql("s160_rank"), "AS label")
  prev <- paste(.disposition_rank_name_sql("s160_prev"), "AS prev_label")
  keys <- if (is.null(dict)) character(0) else sprintf("s160_d.s160_k%d AS %s", seq_along(by), q(by))
  join <- if (is.null(dict)) "" else paste0(" JOIN (", dict, ") AS s160_d USING (s160_p)")
  paste0(
    "SELECT ", paste(c("s160_c.phone", keys,
                       "s160_c.s160_p AS period_index", "s160_c.period_start", "first_date",
                       "last_date", "n_sent", label, flags, "prior_periods", "prior_completes",
                       "prior_replies", "prior_refusals", prev, "periods_since_last",
                       "days_since_last"), collapse = ", "),
    " FROM (", history, ") AS s160_c", join)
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
#'   of the \code{by} values. \code{"week"} (starting Monday) or \code{"month"}:
#'   a period is a calendar unit of the date; \code{by} and \code{labels} must
#'   then be left at their defaults and the result has no \code{by} column.
#' @param opt_outs Not yet supported; must be \code{NULL}.
#' @param opt_out_window Days before the first send and after the last send in
#'   which an opt-out belongs to a period.
#' @param sample_frac Optional number in (0, 1]: keep a deterministic sample of
#'   that fraction of phones, with all of their periods.
#' @return A lazy \pkg{dbplyr} table: \code{phone}, the \code{by} column(s),
#'   \code{period_index}, \code{period_start}, \code{first_date},
#'   \code{last_date}, \code{n_sent}, \code{label}, the stored flags, and the
#'   history: \code{prior_periods}, \code{prior_completes}, \code{prior_replies},
#'   \code{prior_refusals}, \code{prev_label}, \code{periods_since_last},
#'   \code{days_since_last}.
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
  if (period != "group" && (!is.null(labels) || !identical(by, "campaign_id"))) {
    stop_s160(sprintf(paste("`period` = \"%s\" cannot be combined with `labels` or a `by`",
                            "other than \"campaign_id\" (received by = %s, labels %s)."),
                      period, paste0("\"", by, "\"", collapse = ", "),
                      if (is.null(labels)) "NULL" else "given"), fn = fn)
  }
  if (!is.null(opt_outs)) stop_s160("`opt_outs` is not implemented yet.", fn = fn) # nocov
  if (period == "group") by <- .disposition_check_names(by, "by", fn)
  codes <- .disposition_check_terminal_codes(undeliverable_codes, fn)
  sample_frac <- .disposition_check_sample_frac(sample_frac, fn)
  phones <- .disposition_request_phones(phones)

  con <- .disposition_lazy_con()
  source <- .disposition_lazy_source(con, dataset, fn)
  scope <- .disposition_scope_filters(con, source, campaign_ids, date_from, date_to, fn)
  base <- .disposition_base_sql(con, source, phones, sample_frac,
                                .disposition_label_sql(con, source, terminal, codes), pre = scope)
  # The dictionary reads every scoped number, so the label letter is not needed.
  base_all <- .disposition_base_sql(con, source, NULL, NULL, "'N'", pre = scope)
  flags <- intersect(.DISPOSITION_PERIOD_FLAGS, source$cols)
  dict <- NULL
  if (period == "group") {
    labels <- .disposition_check_labels(labels, source, fn,
                                        reserved = .disposition_periods_reserved)
    by <- .disposition_check_group_cols(by, NULL, source, labels, fn,
                                        reserved = .disposition_periods_reserved)
    dict <- .disposition_periods_dict(con, .disposition_recontact_labeled(con, labels, base_all, by),
                                      by)
    rows <- .disposition_periods_rows(con, .disposition_recontact_labeled(con, labels, base, by),
                                      dict, by, flags)
  } else {
    rows <- .disposition_periods_calendar(base, base_all, period)
  }
  history <- .disposition_periods_history(.disposition_periods_cells(con, rows, flags))
  dplyr::tbl(con, dbplyr::sql(.disposition_periods_named(con, history, dict, by, flags)))
}
