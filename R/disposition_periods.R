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
  "prior_periods", "prior_completes", "prior_replies", "prior_refusals", "prior_refused",
  "prior_terminated", "prior_ineligible", "prev_label", "periods_since_last", "days_since_last",
  "opted_out", "opt_out_date")

# The stored flags whose earlier periods are counted, whatever the label, as in
# disposition_steps(): prior_refused, prior_terminated, prior_ineligible.
.DISPOSITION_PERIOD_PRIOR_FLAGS <- c("refused", "terminated", "ineligible")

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
# included; a row with no date is index 0 with no start. The columns are named, as in
# .disposition_periods_rows(): a stored `period_start` would shadow the unit's.
.disposition_periods_calendar <- function(con, base, base_all, unit, flags) {
  start <- sprintf("CAST(date_trunc('%s', disposition_date) AS DATE)", unit)
  cols <- paste(c("phone", "disposition_date", "s160_code", .disposition_quote(con, flags)),
                collapse = ", ")
  paste0(
    "SELECT ", cols, ", period_start, CAST(CASE WHEN period_start IS NULL THEN 0 ELSE date_diff('",
    unit, "', (SELECT min(", start, ") FROM (", base_all, ")), period_start) + 1 END AS INTEGER) ",
    "AS s160_p FROM (SELECT ", cols, ", ", start, " AS period_start FROM (", base, "))")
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
# "completed" up, replies from "engaged" up, refusals "refused". `flags` are the
# stored flags `cells` carries; the flag counts (prior_refused, ...) read the
# period's flag maximum, and a flag the dataset does not store counts 0.
.disposition_periods_history <- function(con, cells, flags) {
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
            vapply(.DISPOSITION_PERIOD_PRIOR_FLAGS, function(f) {
              if (!f %in% flags) return(sprintf("CAST(0 AS INTEGER) AS prior_%s", f))
              prior(sprintf("%s >= 1", .disposition_quote(con, f)), paste0("prior_", f))
            }, character(1)),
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
                       "prior_replies", "prior_refusals",
                       paste0("prior_", .DISPOSITION_PERIOD_PRIOR_FLAGS), prev, "periods_since_last",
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
# TIMESTAMP WITH TIME ZONE need icu; epoch_us() / epoch_ns() do not). Text (or
# an enum) is read as "YYYY-MM-DD"; what does not parse is NULL.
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

# The SQL of the opt-out list's `date_added` (stored as `type` in `src`) as a
# date. A type other than a date, a timestamp or text fails, and so does a list
# whose dates are all unreadable: one entry that cannot be read is dropped, but
# a list none of whose dates can be read would silently give no opt-outs.
.disposition_opt_date_sql <- function(con, src, type, fn) {
  if (!(type %in% c("DATE", "VARCHAR") || startsWith(type, "TIMESTAMP") ||
          startsWith(type, "ENUM("))) {
    stop_s160(sprintf(paste0("`opt_outs` column `date_added` must be a date, a timestamp or text ",
                             "(YYYY-MM-DD), not %s."), type), fn = fn)
  }
  date_sql <- .disposition_utc_date_sql("date_added", type)
  n <- DBI::dbGetQuery(con, paste0(
    "SELECT count(date_added) AS dated, count(", date_sql, ") AS readable FROM ", src))
  if (n$dated > 0 && n$readable == 0) {
    stop_s160(sprintf(paste0("`opt_outs` has %.0f %s with a `date_added` and none can be read ",
                             "as a date; text must be YYYY-MM-DD."),
                      n$dated, if (n$dated == 1) "entry" else "entries"), fn = fn)
  }
  date_sql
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
    if (dir.exists(opt_outs)) {
      # DuckDB would read every Parquet file in it
      stop_s160(sprintf(paste0("`opt_outs` is a directory: %s. Pass the path of one opt-out ",
                               "Parquet file, as opt_out_pull() returns it."), opt_outs), fn = fn)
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
  date_sql <- .disposition_opt_date_sql(con, src, type[["date_added"]], fn)
  paste0(
    "SELECT phone, min(opt_out_date) AS opt_out_date FROM (SELECT ",
    .disposition_phone_sql(.disposition_text_sql("phone", type[["phone"]])), " AS phone, ",
    date_sql, " AS opt_out_date FROM ",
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

#' One row per number and period, with the outcome and the history before it
#'
#' Returns the table a study of "does what a number did before predict what it
#' does next" starts from: one row per number and period \emph{in which it was
#' sent}, with the period's outcome and the number's history in earlier
#' periods. Statistics calls this layout panel or person-period data. It is not
#' a full grid: a number has no row for a period it was not sent in, and
#' \code{period_index} says which period each row is, so the periods a set of
#' numbers missed can be counted from it (see the examples).
#'
#' \strong{What a period is.} By default a group of campaigns, defined as in
#' \code{\link{disposition_recontact}}: \code{by} names one or more stored
#' columns (\code{campaign_id}, \code{tracker_project}, ...) or columns of
#' \code{labels}, and each distinct combination of their values is one period.
#' The default \code{by = "campaign_id"} makes each campaign its own period.
#' Two campaigns of one period, sent to the same number, become one row:
#' \code{n_sent} counts them, \code{label} is the highest-precedence label of
#' the two and each flag is its maximum. With \code{period = "week"}
#' (starting Monday) or \code{"month"} a period is instead the calendar unit of
#' the row's \code{disposition_date}; \code{by} and \code{labels} must then be
#' left at their defaults, and the result has no \code{by} column. Rows with a
#' missing \code{by} value form one period of their own; scope with
#' \code{campaign_ids} when that is not wanted. A campaign's stored date is its
#' last send, so a calendar period is approximate for a campaign that sends over
#' many days.
#'
#' \strong{Period order.} Each period has \code{period_start}, the earliest
#' \code{disposition_date} of its rows in scope (for a calendar period, the
#' unit's first day), and \code{period_index}: 1, 2, 3, ... in order of
#' \code{period_start}. Periods that start on the same date are ordered by
#' their \code{by} values, so text ids order as text (\code{"10"} before
#' \code{"9"}). The index is computed over the scoped rows before \code{phones}
#' and \code{sample_frac} apply, so a sample has the same indexes as the full
#' table. With a calendar period the index counts every week or month from the
#' earliest one in scope, empty ones included, so \code{periods_since_last}
#' is a number of weeks or months. Rows with no \code{disposition_date} do not
#' count toward \code{period_start}: a group period whose rows all lack a date
#' has a missing \code{period_start} and sorts first; with a calendar period
#' such rows form one period with a missing \code{period_start} and
#' \code{period_index} 0.
#'
#' A number's history follows \code{period_index}, not the number's own dates.
#' \code{\link{disposition_steps}} instead orders each number's campaigns by
#' that number's own \code{disposition_date}. The two agree when each period
#' is one campaign, the periods do not overlap in time and the rows are dated:
#' when two campaigns send over the same days, for example, a number sent the
#' later-starting one first has a different history in the two readers.
#'
#' \strong{Rows and columns.} One row per number and period with at least one
#' stored row (a stored row is a send). \code{label} uses the names and the
#' precedence of \code{disposition_steps()} (\code{web_complete},
#' \code{completed}, \code{refused}, \code{ineligible}, \code{terminated},
#' \code{opted_in}, \code{engaged}, \code{undeliverable}, \code{non_response},
#' highest first), labeled per stored row with the same \code{terminal} and
#' \code{undeliverable_codes} and then reduced over the period; with one
#' campaign per period it is that campaign's label. The other stored columns
#' (carrier, tracker fields not in \code{by}) are not carried, since a period
#' can hold several campaigns. The history columns count earlier periods of the
#' same number, in \code{period_index} order; the Value section lists each.
#'
#' \strong{Label or flag.} A period has one label but can carry several flags:
#' a number that refuses and is terminated is labeled \code{refused}, and one
#' terminated after replying is labeled \code{terminated}. \code{prior_completes},
#' \code{prior_replies} and \code{prior_refusals} follow the label;
#' \code{prior_refused}, \code{prior_terminated} and \code{prior_ineligible}
#' follow the stored flag, whatever the label, as the columns of the same name
#' in \code{disposition_steps()} do. Use the flag counts to ask "has this number
#' ever refused or stopped a survey", and the label counts to ask "how did its
#' earlier periods end". When the two readers order a number's campaigns the
#' same way (see Period order), \code{prior_completes}, \code{prior_replies} and
#' the flag counts equal those of \code{disposition_steps(columns = "history")}
#' on the same scope.
#'
#' \strong{Opt-outs.} With \code{opt_outs}, the number's opt-out date is
#' attributed to at most one of its periods. The date is \code{date_added}
#' reduced to its calendar date in UTC; a date stored as text is read as
#' \code{YYYY-MM-DD}, and another type is an error. An entry whose date cannot
#' be read is dropped, and a list in which no date can be read is an error.
#' A number listed twice keeps its earliest date, and phones
#' are normalized as in the dataset. A period matches when the date lies
#' between \code{first_date - opt_out_window[1]} and
#' \code{last_date + opt_out_window[2]} days; when several periods of a number
#' match, the one with the highest \code{period_index} gets \code{opted_out}.
#' \code{label} does not change with the list: the outcome and the opt-out stay
#' separate columns, and \code{opt_out_date} is on every row of a listed number
#' so another rule is a \code{mutate()} away. A missing date never matches.
#'
#' The list from \code{\link{opt_out_pull}} holds one entry per number, dated
#' when the number was first listed; it does not say which campaign the number
#' was answering, which is why the match goes by date. A number is listed when
#' the reply or carrier error that opts it out arrives, so the default window,
#' the period's own sends and the 14 days after its last, is meant to hold an
#' opt-out that answers one of them. Some entries are dated when the
#' number was added to the list rather than when it opted out (numbers added in
#' bulk, or copied from another list); those match no period, or not the one
#' that prompted them. Count the listed numbers with a send in scope but no
#' \code{opted_out} period to see how many a window leaves out (a listed number
#' with no send in scope has no row at all), and widen it with
#' \code{opt_out_window} to test how much the result depends on it.
#'
#' \strong{Scope.} Every filter applies \emph{before} the history is computed,
#' as in every other disposition reader: \code{campaign_ids}, \code{date_from}
#' and \code{date_to} decide which campaigns exist at all, so the history and
#' the period indexes cover only them, while \code{phones} and
#' \code{sample_frac} keep or drop all of a number's periods without changing
#' them. To keep some rows but give them their full history, filter the result
#' instead, for example \code{filter(period_start >= as.Date("2026-01-01"))}.
#'
#' \strong{Resources.} It runs inside DuckDB on the connection, memory limit
#' and spill directory of \code{\link{disposition_steps}} and needs
#' \code{duckdb}, \code{DBI} and \code{dbplyr}, with no in-R fallback.
#'
#' @inheritParams disposition_steps
#' @param by Character vector of the column(s) that define a period: stored
#'   columns or \code{labels} columns. Default \code{"campaign_id"}, each
#'   campaign its own period. Names the result generates (\code{label},
#'   \code{period_index}, the flags, ...) are rejected.
#' @param labels Optional data frame with a \code{campaign_id} column, one row
#'   per campaign, and one or more label columns to use in \code{by}; the other
#'   columns are not read. A label column may not share a name with a stored
#'   column. A campaign with no row gets a missing label.
#' @param period \code{"group"} (default): a period is a distinct combination
#'   of the \code{by} values. \code{"week"} (starting Monday) or \code{"month"}:
#'   a period is a calendar unit of \code{disposition_date}; \code{by} and
#'   \code{labels} must then be left at their defaults.
#' @param opt_outs Optional opt-out list: a Parquet path (from
#'   \code{opt_out_pull()}) or a data frame with \code{phone} and
#'   \code{date_added}. Adds \code{opted_out} and \code{opt_out_date}.
#' @param opt_out_window Two whole non-negative numbers: the days before the
#'   first send and after the last send of a period in which an opt-out belongs
#'   to it. Default \code{c(0, 14)}; another value needs \code{opt_outs}.
#' @param sample_frac Optional number in (0, 1]: keep a deterministic sample of
#'   that fraction of phones (by an md5 of the phone, so the same phones on every
#'   machine and DuckDB version), with all of their periods.
#' @return A lazy \pkg{dbplyr} table, one row per number and period sent, with
#'   these columns in this order:
#'   \describe{
#'     \item{\code{phone}, the \code{by} column(s)}{The keys. With
#'       \code{period = "week"} or \code{"month"} there is no \code{by} column:
#'       \code{period_start} identifies the period.}
#'     \item{\code{period_index}, \code{period_start}}{See Period order.}
#'     \item{\code{first_date}, \code{last_date}}{The number's earliest and
#'       latest \code{disposition_date} in the period.}
#'     \item{\code{n_sent}}{The period's campaigns sent to the number.}
#'     \item{\code{label}}{The highest-precedence label of the number's rows in
#'       the period.}
#'     \item{\code{engaged}, \code{opted_in}, \code{completed},
#'       \code{web_complete}, \code{refused}, \code{ineligible},
#'       \code{terminated}}{The stored flags the dataset has, each at its
#'       maximum over the number's rows in the period (missing where every row
#'       is missing).}
#'     \item{\code{prior_periods}}{Earlier periods in which the number was
#'       sent.}
#'     \item{\code{prior_completes}, \code{prior_replies},
#'       \code{prior_refusals}}{Of those, the ones labeled \code{completed} or
#'       \code{web_complete}; labeled anything but \code{non_response} and
#'       \code{undeliverable}; labeled \code{refused}.}
#'     \item{\code{prior_refused}, \code{prior_terminated},
#'       \code{prior_ineligible}}{Of those, the ones with that stored flag set,
#'       whatever the label; \code{0} when the dataset does not store the
#'       flag.}
#'     \item{\code{prev_label}}{The label of the previous sent period; missing
#'       on the number's first.}
#'     \item{\code{periods_since_last}}{\code{period_index} minus the previous
#'       sent period's: 1 means the period just before. Missing on the first.}
#'     \item{\code{days_since_last}}{\code{first_date} minus the previous sent
#'       period's \code{last_date}; negative when periods overlap. Missing on the
#'       first.}
#'     \item{\code{opted_out}, \code{opt_out_date}}{Only with \code{opt_outs}.
#'       \code{opted_out} is \code{TRUE} on the number's latest period whose
#'       window holds its opt-out date and \code{FALSE} elsewhere;
#'       \code{opt_out_date} is the number's earliest list date, missing for a
#'       number not on the list.}
#'   }
#' @seealso \code{\link{disposition_steps}} (each number's campaigns in the
#'   order of its own dates), \code{\link{disposition_recontact}} (the numbers
#'   a group had contacted before, by group), \code{\link{opt_out_pull}} (the
#'   opt-out list)
#' @examplesIf requireNamespace("duckdb", quietly = TRUE) && requireNamespace("dbplyr", quietly = TRUE)
#' # Against a tiny local projection (no sign-in), so this runs. In practice the
#' # dataset is the path disposition_pull() returns.
#' dataset <- tempfile(fileext = ".parquet")
#' nanoparquet::write_parquet(data.frame(
#'   phone = c("5551234567", "5551234567", "5551234567", "5559876543", "5559876543"),
#'   campaign_id = c(101L, 102L, 103L, 101L, 103L),
#'   engaged = c(0L, 1L, 1L, 1L, 0L), opted_in = c(0L, 1L, 1L, 0L, 0L),
#'   completed = c(0L, 0L, 1L, 0L, 0L), web_complete = 0L, refused = c(0L, 0L, 0L, 1L, 0L),
#'   ineligible = 0L, terminated = c(0L, 0L, 0L, 1L, 0L),
#'   disposition_date = as.Date(c("2026-01-10", "2026-02-10", "2026-03-10",
#'                                "2026-01-10", "2026-03-10"))
#' ), dataset)
#' periods <- disposition_periods(dataset)
#' periods |>
#'   dplyr::select(phone, campaign_id, period_index, label, prior_periods, prior_replies,
#'                 prior_refused) |>
#'   dplyr::arrange(phone, period_index) |>
#'   dplyr::collect()
#' # opt-outs: the second number's is attributed to the campaign it followed
#' opt_outs <- data.frame(phone = "5559876543", date_added = as.Date("2026-03-12"))
#' disposition_periods(dataset, opt_outs = opt_outs) |>
#'   dplyr::select(phone, campaign_id, opted_out, opt_out_date) |>
#'   dplyr::arrange(phone, campaign_id) |>
#'   dplyr::collect()
#' # calendar months instead of campaigns
#' disposition_periods(dataset, period = "month") |>
#'   dplyr::select(phone, period_start, label, periods_since_last) |>
#'   dplyr::arrange(phone, period_start) |>
#'   dplyr::collect()
#' \dontrun{
#' library(dplyr)
#' dataset <- disposition_pull()
#'
#' # Each campaign a period. Replies by the number of earlier periods sent,
#' # among numbers that had not completed before
#' periods <- disposition_periods(dataset, by = "campaign_id", period = "group")
#' periods |>
#'   filter(prior_completes == 0) |>
#'   group_by(prior_periods) |>
#'   summarise(n = n(),
#'             replied = sum(as.integer(!label %in% c("non_response", "undeliverable")),
#'                           na.rm = TRUE)) |>
#'   mutate(reply_rate = replied / n) |>
#'   arrange(prior_periods) |>
#'   collect()
#'
#' # The label of the previous sent period against this one
#' periods |>
#'   count(prev_label, label) |>
#'   collect()
#'
#' # Periods not attempted by the numbers first sent in period 1: the last
#' # period's index minus the periods the number has a row for
#' last_period <- periods |> summarise(n = max(period_index, na.rm = TRUE)) |> pull(n)
#' periods |>
#'   group_by(phone) |>
#'   summarise(first_period = min(period_index, na.rm = TRUE), n_rows = n()) |>
#'   filter(first_period == 1L) |>
#'   mutate(not_attempted = last_period - n_rows) |>
#'   count(not_attempted) |>
#'   collect()
#'
#' # Opt-out by the number of earlier periods sent, and how many listed
#' # numbers with a send in scope the window leaves out
#' opted <- disposition_periods(dataset, opt_outs = opt_out_pull(),
#'                              date_from = "2026-01-01")
#' opted |>
#'   group_by(prior_periods = pmin(prior_periods, 5L)) |>
#'   summarise(n = n(), opted_out = sum(as.integer(opted_out), na.rm = TRUE)) |>
#'   mutate(opt_out_rate = opted_out / n) |>
#'   arrange(prior_periods) |>
#'   collect()
#' opted |>
#'   filter(!is.na(opt_out_date)) |>
#'   group_by(phone) |>
#'   summarise(matched = any(opted_out, na.rm = TRUE)) |>
#'   count(matched) |>
#'   collect()
#'
#' # Your own periods: waves of a project, with opt-outs attributed to a wave
#' labels <- data.frame(campaign_id = c(101, 102, 103),
#'                      wave = c("wave 1", "wave 2", "wave 2"))
#' disposition_periods(dataset, by = "wave", labels = labels, period = "group",
#'                     opt_outs = opt_out_pull(), opt_out_window = c(0, 14),
#'                     campaign_ids = labels$campaign_id) |>
#'   count(wave, opted_out) |>
#'   collect()
#'
#' # A campaign-level value as a column: each campaign's share of first
#' # follow-ups sent within 3 minutes, carried next to every number's period
#' latency <- campaign_metrics_latency(campaign_metrics_pull(), segment_index = 1L,
#'                                     threshold_min = 3L)
#' latency$latency_band <- cut(latency$pct_le, c(-Inf, 50, 80, 95, Inf))
#' disposition_periods(dataset, by = c("campaign_id", "latency_band"),
#'                     labels = latency[c("campaign_id", "latency_band")]) |>
#'   count(latency_band, label) |>
#'   collect()
#'
#' # Calendar weeks, since the first send in scope
#' disposition_periods(dataset, period = "week", date_from = "2026-01-01") |>
#'   count(period_index, period_start) |>
#'   collect()
#' }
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
                      period, paste(deparse(by), collapse = ""),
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
    dict <- .disposition_periods_dict(con, .disposition_labeled_sql(con, labels, base_all, by),
                                      by)
    rows <- .disposition_periods_rows(con, .disposition_labeled_sql(con, labels, base, by),
                                      dict, by, flags)
  } else {
    rows <- .disposition_periods_calendar(con, base, base_all, period, flags)
  }
  history <- .disposition_periods_history(con, .disposition_periods_cells(con, rows, flags), flags)
  opted <- !is.null(opt_outs)
  if (opted) {
    history <- .disposition_periods_opted(history, .disposition_periods_opt_list(con, opt_outs, fn),
                                          opt_out_window)
  }
  dplyr::tbl(con, dbplyr::sql(.disposition_periods_named(con, history, dict, by, flags, opted)))
}
