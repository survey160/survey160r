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
# calendar path), the period, dates, sends, label, flags, history, and the
# opt-out columns when `opted`.
.disposition_periods_named <- function(con, history, dict, by, flags, opted = FALSE) {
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
                       "days_since_last", if (opted) c("opted_out", "opt_out_date")),
                     collapse = ", "),
    " FROM (", history, ") AS s160_c", join)
}

# `opt_out_window`: two whole non-negative numbers of days. A value other than
# the default c(0, 14) without `opt_outs` would be silently ignored, so it fails.
.disposition_check_opt_window <- function(opt_out_window, opt_outs, fn) {
  x <- opt_out_window
  # is.finite() is FALSE for NA too
  if (!is.numeric(x) || length(x) != 2L || !all(is.finite(x) & x >= 0 & x == round(x))) {
    stop_s160(sprintf(paste0(
      "`opt_out_window` must be two whole non-negative numbers of days, before the first ",
      "send and after the last (default c(0, 14))%s."),
      if (is.numeric(x)) paste0(", not ", paste(deparse(x), collapse = "")) else .not_got(x)),
      fn = fn)
  }
  x <- as.numeric(x)
  if (is.null(opt_outs) && !identical(x, c(0, 14))) {
    stop_s160(sprintf(paste0("`opt_out_window` applies only with `opt_outs`, which is NULL ",
                             "(received opt_out_window = %s)."), paste(deparse(x), collapse = "")),
              fn = fn)
  }
  x
}

# A stored date or time column as its calendar date in UTC, without the `icu`
# extension (fetched at run time, so it can be missing offline): a timestamp
# goes through its epoch count, floored to whole days (epoch() and a cast of a
# TIMESTAMP WITH TIME ZONE need icu; epoch_us() / epoch_ns() do not). Text and
# other types are read as "YYYY-MM-DD"; what does not parse is NULL.
.disposition_utc_date_sql <- function(col, type) {
  if (identical(type, "DATE")) return(col)
  if (!startsWith(type, "TIMESTAMP")) return(sprintf("TRY_CAST(CAST(%s AS VARCHAR) AS DATE)", col))
  ns <- identical(type, "TIMESTAMP_NS")
  v <- sprintf("%s(%s)", if (ns) "epoch_ns" else "epoch_us", col)
  day <- if (ns) "86400000000000" else "86400000000"
  # `//` and `%` truncate toward zero: one day less for an instant before 1970
  # that is not at midnight.
  sprintf(paste0("DATE '1970-01-01' + CAST(%1$s // %2$s - CASE WHEN %1$s %% %2$s < 0 ",
                 "THEN 1 ELSE 0 END AS INTEGER)"), v, day)
}

# The opt-out list (a Parquet path or a data frame with `phone` and
# `date_added`) as SQL: one row per normalized phone with its earliest date as
# `opt_out_date`. Rows without a phone or a readable date are dropped. Read in
# DuckDB, not with the in-R opt-out readers, which keep a phone's first row.
.disposition_periods_opt_list <- function(con, opt_outs, fn) {
  need <- c("phone", "date_added")
  check_cols <- function(found) {
    missing_cols <- setdiff(need, found)
    if (length(missing_cols) > 0L) {
      stop_s160(sprintf("`opt_outs` is missing column(s): %s (it has %d: %s).",
                        paste(missing_cols, collapse = ", "), length(found),
                        .preview_values(found)), fn = fn)
    }
  }
  if (is.data.frame(opt_outs)) {
    # checked before registering: DuckDB cannot register a frame with no column
    check_cols(names(opt_outs))
    src <- .disposition_lazy_register(con, "opt_outs", as.data.frame(opt_outs)[need])
  } else if (is.character(opt_outs) && length(opt_outs) == 1L && !is.na(opt_outs) &&
               nzchar(opt_outs)) {
    if (!file.exists(opt_outs)) {
      stop_s160(paste(c(sprintf(paste0("`opt_outs` file not found: %s. opt_out_pull() downloads ",
                                       "the list and returns its path."), opt_outs),
                        .path_hint(opt_outs)), collapse = " "), fn = fn)
    }
    resolved <- normalizePath(opt_outs, mustWork = TRUE)
    if (grepl("[*?[]", resolved)) {
      stop_s160(sprintf(paste0(
        "`opt_outs` must resolve to a literal file path; DuckDB would expand the glob ",
        "character(s) in %s and read other files too. Rename or copy the file."),
        resolved), fn = fn)
    }
    src <- paste0("read_parquet(", DBI::dbQuoteString(con, resolved), ")")
  } else {
    stop_s160(sprintf(paste0(
      "`opt_outs` must be an opt-out Parquet path (from opt_out_pull()) or a data frame ",
      "with `phone` and `date_added`%s."), .not_got(opt_outs)), fn = fn)
  }
  schema <- DBI::dbGetQuery(con, paste("DESCRIBE SELECT * FROM", src))
  check_cols(schema$column_name)
  type <- stats::setNames(schema$column_type, schema$column_name)
  paste0(
    "SELECT phone, min(opt_out_date) AS opt_out_date FROM (SELECT ",
    .disposition_phone_sql(.disposition_text_sql("phone", type[["phone"]])), " AS phone, ",
    .disposition_utc_date_sql("date_added", type[["date_added"]]), " AS opt_out_date FROM ",
    src, ") WHERE phone IS NOT NULL AND opt_out_date IS NOT NULL GROUP BY phone")
}

# `history` plus the number's `opt_out_date` and `opted_out`: TRUE on the
# number's highest-index period whose dates, widened by `window` (days before
# the first send, after the last), hold the opt-out date. A missing date never
# matches, so `opted_out` is never missing.
.disposition_periods_opted <- function(history, opt_list, window) {
  match <- sprintf(paste0("coalesce(date_diff('day', s160_h.first_date, s160_o.opt_out_date) >= -%.0f ",
                          "AND date_diff('day', s160_h.last_date, s160_o.opt_out_date) <= %.0f, ",
                          "false)"), window[1], window[2])
  paste0(
    "SELECT * EXCLUDE (s160_m), s160_m AND s160_p = max(CASE WHEN s160_m THEN s160_p END) ",
    "OVER (PARTITION BY phone) AS opted_out FROM (SELECT s160_h.*, s160_o.opt_out_date, ",
    match, " AS s160_m FROM (", history, ") AS s160_h LEFT JOIN (", opt_list,
    ") AS s160_o ON s160_h.phone = s160_o.phone)")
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
#' @param opt_outs Optional opt-out list: a Parquet path (from
#'   \code{opt_out_pull()}) or a data frame with \code{phone} and
#'   \code{date_added}. Adds \code{opted_out} and \code{opt_out_date}.
#' @param opt_out_window Two whole non-negative numbers: the days before the
#'   first send and after the last send in which an opt-out belongs to a
#'   period. Default \code{c(0, 14)}; another value needs \code{opt_outs}.
#' @param sample_frac Optional number in (0, 1]: keep a deterministic sample of
#'   that fraction of phones, with all of their periods.
#' @return A lazy \pkg{dbplyr} table: \code{phone}, the \code{by} column(s),
#'   \code{period_index}, \code{period_start}, \code{first_date},
#'   \code{last_date}, \code{n_sent}, \code{label}, the stored flags, and the
#'   history: \code{prior_periods}, \code{prior_completes}, \code{prior_replies},
#'   \code{prior_refusals}, \code{prev_label}, \code{periods_since_last},
#'   \code{days_since_last}. With \code{opt_outs}, last: \code{opted_out}
#'   (\code{TRUE} on the number's latest period whose window holds its
#'   opt-out date, \code{FALSE} elsewhere) and \code{opt_out_date} (the
#'   number's earliest list date in UTC, on every row of the number).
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
  opt_out_window <- .disposition_check_opt_window(opt_out_window, opt_outs, fn)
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
  opted <- !is.null(opt_outs)
  if (opted) {
    history <- .disposition_periods_opted(history, .disposition_periods_opt_list(con, opt_outs, fn),
                                          opt_out_window)
  }
  dplyr::tbl(con, dbplyr::sql(.disposition_periods_named(con, history, dict, by, flags, opted)))
}
