# Earlier contact by group of campaigns. The disposition data is one row per
# (phone, campaign_id), so "had this group's numbers been contacted before" is a
# question about the order of a phone's campaigns: the phone's first send in the
# group either is its first send of all, or follows a send of another group.
# disposition_recontact() answers it inside DuckDB with the shared lazy plumbing
# (R/disposition_lazy.R) and the sequence order of disposition_steps():
#
#   dict   one per distinct combination of the group values, with integer ids,
#          so the steps below carry integers whatever the label text
#   rows   one per stored (phone, campaign), numbered in sequence order
#          (`s160_step`, the same number disposition_steps() calls `step`)
#   pairs  one per (phone, group): the step of the phone's first send in the
#          group. A first step above 1 means an earlier send exists, and every
#          earlier send belongs to another group (it precedes the group's first).
#   flags  per `within` column, whether an earlier group of the phone carries the
#          same value: the pair is not the first of its (phone, value) partition.
#
# One sort of the projection (the step number) and one hash aggregate; the
# `within` windows run over the pairs. The dictionary is two more scans of the
# group columns, and the group grain's campaign count a third.

# Columns disposition_recontact() generates, besides one `before_same_<column>`
# or `n_before_same_<column>` per `within` column.
.DISPOSITION_RECONTACT_GENERATED <- c(
  "phone", "first_date", "last_date", "campaigns", "n_sent", "n_phones", "contacted_before",
  "n_contacted_before", "contacted_before_rate")

# Whether a `by` / `within` / `labels` name is one the result generates, which
# would make it ambiguous. DuckDB identifiers are case-insensitive.
.disposition_recontact_reserved <- function(x) {
  lower <- tolower(x)
  lower %in% .DISPOSITION_RECONTACT_GENERATED | grepl("^(n_)?before_same_", lower)
}

# Quoted identifiers; none for none (dbQuoteIdentifier() rejects an empty vector).
.disposition_quote <- function(con, x) {
  if (length(x) == 0L) return(character(0))
  as.character(DBI::dbQuoteIdentifier(con, x))
}

# Campaign ids as the text a dataset stores. as.character() writes a whole
# double of 100,000 or more as "1e+05"; those are written in full. A double
# kept as is with I() counts; other classed doubles (dates, 64-bit integers)
# keep their own text.
.disposition_id_text <- function(id) {
  out <- as.character(id)
  if (inherits(id, "AsIs")) class(id) <- setdiff(class(id), "AsIs")
  if (!is.double(id) || is.object(id)) return(out)
  whole <- is.finite(id) & id == trunc(id)
  out[whole] <- sprintf("%.0f", id[whole] + 0)   # + 0: a negative zero reads "0"
  out
}

# `labels`: NULL, or a data frame with one row per campaign -- a `campaign_id`
# column and one or more label columns the dataset does not store. Returns the
# frame ready to register: the id as `s160_id`, typed to compare with the
# dataset's id (a number when that is numeric, text otherwise).
# `reserved`: a function of names returning TRUE for each one the result generates.
.disposition_check_labels <- function(labels, source, fn,
                                      reserved = .disposition_recontact_reserved) {
  if (is.null(labels)) return(NULL)
  if (!is.data.frame(labels) || !"campaign_id" %in% names(labels) || ncol(labels) < 2L) {
    stop_s160(sprintf(paste0(
      "`labels` must be a data frame with a `campaign_id` column and at least one ",
      "label column%s."),
      if (is.data.frame(labels)) paste0(" (", .columns_hint(labels, "labels"), ")") else .not_got(labels)),
      fn = fn)
  }
  labels <- as.data.frame(labels, stringsAsFactors = FALSE)
  # DuckDB identifiers are case-insensitive: `project` and `Project` are one
  # name. Checked on every name, before setdiff() drops an exact repeat.
  all_lower <- tolower(names(labels))
  if (anyDuplicated(all_lower) > 0L) {
    stop_s160(sprintf("`labels` column names must be distinct, whatever the case: %s.",
                      paste(names(labels)[all_lower %in% all_lower[duplicated(all_lower)]],
                            collapse = ", ")), fn = fn)
  }
  cols <- setdiff(names(labels), "campaign_id")
  lower <- tolower(cols)
  # `completion_known` is a column of the shared base query (.disposition_base_sql)
  clash <- cols[lower %in% tolower(c(source$cols, "completion_known")) |
                  startsWith(lower, "s160_") | reserved(cols)]
  if (length(clash) > 0L) {
    stop_s160(sprintf(paste0(
      "`labels` column(s) named like a stored or generated column: %s. Rename them ",
      "(e.g. `client` rather than `tracker_client`)."), paste(clash, collapse = ", ")), fn = fn)
  }
  id <- labels[["campaign_id"]]
  numeric_id <- .disposition_numeric_type(source$types[["campaign_id"]])
  key <- if (numeric_id) suppressWarnings(as.numeric(as.character(id))) else .disposition_id_text(id)
  if (anyNA(key) || anyDuplicated(key) > 0L) {
    stop_s160(sprintf(paste0(
      "`labels$campaign_id` must hold one row per campaign, with no missing%s id: ",
      "%d missing or not matching the dataset's id type, %d duplicated."),
      if (numeric_id) " or non-numeric" else "", sum(is.na(key)),
      sum(duplicated(key[!is.na(key)]))), fn = fn)
  }
  out <- labels[cols]
  out[["s160_id"]] <- key
  # A text dataset written from such numbers may store the id as R spells it
  # ("1e+05"): that spelling joins the same label when it reads back as the
  # same number ("1e+16" for 1e16 + 2 does not).
  spelled <- if (numeric_id) key else as.character(id)
  other <- spelled != key &
    suppressWarnings(as.numeric(spelled) == as.numeric(key)) %in% TRUE
  if (any(other)) {
    out <- rbind(out, replace(out[other, , drop = FALSE], "s160_id", list(spelled[other])))
  }
  list(data = out, cols = cols, numeric_id = numeric_id)
}

# Every `by` / `within` name must be a stored or `labels` column, and none may
# be `phone` or shadow a generated column. Returns the distinct names, `by`
# first: the order of the dictionary's value columns.
# `reserved`: a function of names returning TRUE for each one the result generates.
.disposition_check_group_cols <- function(by, within, source, labels, fn,
                                         reserved = .disposition_recontact_reserved) {
  keys <- unique(c(by, within))
  unknown <- setdiff(keys, c(source$cols, labels$cols))
  if (length(unknown) > 0L) {
    stop_s160(sprintf(paste0(
      "`by` / `within` name column(s) neither the dataset nor `labels` has: %s (the ",
      "dataset has %d: %s)."), paste(unknown, collapse = ", "), length(source$cols),
      .preview_values(source$cols)), fn = fn)
  }
  bad <- keys[reserved(keys)]
  if (length(bad) > 0L) {
    stop_s160(sprintf(paste0(
      "`by` / `within` cannot use %s: the result has a column of that name (and a ",
      "group is a set of campaigns, so `phone` cannot define one)."),
      paste(bad, collapse = ", ")), fn = fn)
  }
  keys
}

# The scoped base rows with the `labels` columns that `by` / `within` name
# joined by campaign id.
.disposition_recontact_labeled <- function(con, labels, base, keys) {
  used <- intersect(labels$cols, keys)
  if (length(used) == 0L) return(base)
  name <- .disposition_lazy_register(con, "labels", labels$data[c(used, "s160_id")])
  cast <- if (labels$numeric_id) "DOUBLE" else "VARCHAR"
  sprintf("SELECT * FROM (%s) LEFT JOIN %s ON CAST(campaign_id AS %s) = s160_id",
          base, name, cast)
}

# The dictionary: one row per distinct combination of the `by` / `within`
# values, with an integer id for the group (`s160_g`) and one per `within`
# column (`s160_w<k>`, NULL for a missing value, which never matches). The
# heavy steps carry these integers instead of the label text. The values
# themselves are `s160_k<j>` (in `keys` order), so joining the dictionary never
# puts a second `campaign_id` next to the one the sequence order reads.
.disposition_recontact_dict <- function(con, labeled, by, within, keys) {
  q <- function(x) .disposition_quote(con, x)
  ids <- c(sprintf("dense_rank() OVER (ORDER BY %s) AS s160_g", paste(q(by), collapse = ", ")),
           sprintf("CASE WHEN %1$s IS NOT NULL THEN dense_rank() OVER (ORDER BY %1$s) END AS s160_w%2$d",
                   q(within), seq_along(within)))
  values <- sprintf("%s AS s160_k%d", q(keys), seq_along(keys))
  paste0("SELECT ", paste(c(values, ids), collapse = ", "), " FROM (SELECT DISTINCT ",
         paste(q(keys), collapse = ", "), " FROM (", labeled, "))")
}

# One row per (phone, group) with the earlier-contact flags (see the file
# header): the rows numbered in sequence order, reduced to the phone's first
# step in each group. A `within` id is the one on that first send.
.disposition_recontact_pairs <- function(con, source, labeled, dict, within, keys) {
  q <- function(x) .disposition_quote(con, x)
  w_ids <- sprintf("s160_w%d", seq_along(within))
  rows <- paste0(
    "SELECT phone, disposition_date, ", paste(c("s160_g", w_ids), collapse = ", "),
    ", row_number() OVER w AS s160_step FROM (", labeled, ") JOIN (", dict, ") ON ",
    paste(sprintf("%s IS NOT DISTINCT FROM s160_k%d", q(keys), seq_along(keys)),
          collapse = " AND "),
    " ", .disposition_sequence_window(source))
  pairs <- paste0(
    "SELECT phone, s160_g, ",
    # arg_min() skips a NULL argument, which would hand a later send's value to
    # a group whose first send has none: carry 0 for it (the ids start at 1)
    paste(c(sprintf("nullif(arg_min(coalesce(%1$s, 0), s160_step), 0) AS %1$s", w_ids),
            "min(s160_step) AS s160_first", "min(disposition_date) AS first_date",
            "max(disposition_date) AS last_date", "CAST(count(*) AS INTEGER) AS n_sent"),
          collapse = ", "),
    " FROM (", rows, ") GROUP BY phone, s160_g")
  flags <- sprintf(paste0(
    "(%1$s IS NOT NULL AND row_number() OVER (PARTITION BY phone, %1$s ",
    "ORDER BY s160_first) > 1) AS %2$s"), w_ids, q(sprintf("before_same_%s", within)))
  paste0("SELECT ", paste(c("phone", "s160_g", "first_date", "last_date", "n_sent",
                            "s160_first > 1 AS contacted_before", flags), collapse = ", "),
         " FROM (", pairs, ")")
}

# The pairs counted per group.
.disposition_recontact_groups <- function(con, pairs, within) {
  q <- function(x) .disposition_quote(con, x)
  counts <- sprintf("CAST(count(*) FILTER (WHERE %s) AS INTEGER) AS %s",
                    q(c("contacted_before", sprintf("before_same_%s", within))),
                    q(c("n_contacted_before", sprintf("n_before_same_%s", within))))
  counted <- paste0(
    "SELECT s160_g, min(first_date) AS first_date, max(last_date) AS last_date, ",
    "CAST(sum(n_sent) AS INTEGER) AS n_sent, CAST(count(*) AS INTEGER) AS n_phones, ",
    paste(counts, collapse = ", "), " FROM (", pairs, ") GROUP BY s160_g")
  paste0("SELECT *, CAST(n_contacted_before AS DOUBLE) / n_phones AS contacted_before_rate ",
         "FROM (", counted, ")")
}

# The distinct campaigns of each group, keyed by its `by` values (`s160_c<j>`).
# As in disposition_funnel(), a missing campaign id is one more distinct value.
.disposition_recontact_campaigns <- function(con, labeled, by) {
  q <- function(x) .disposition_quote(con, x)
  paste0("SELECT ", paste(sprintf("%s AS s160_c%d", q(by), seq_along(by)), collapse = ", "),
         ", CAST(count(DISTINCT campaign_id) + CAST(count(*) > count(campaign_id) AS INTEGER) ",
         "AS INTEGER) AS campaigns FROM (", labeled, ") GROUP BY ",
         paste(q(by), collapse = ", "))
}

# Put the `by` values back in place of the group id, in the output column
# order: `lead`, the `by` columns, then the rest. With `campaigns` (the group
# grain), the dates and the campaign count follow the `by` columns.
.disposition_recontact_named <- function(con, sql, dict, by, lead = NULL, campaigns = NULL) {
  q <- function(x) .disposition_quote(con, x)
  # `by` leads the dictionary's keys, so its values are the first ones
  keys <- sprintf("s160_k%d", seq_along(by))
  groups <- paste0("(SELECT DISTINCT s160_g, ", paste(keys, collapse = ", "), " FROM (", dict,
                   ")) AS s160_b USING (s160_g)")
  placed <- lead
  if (!is.null(campaigns)) {
    placed <- c("first_date", "last_date")
    groups <- paste0(
      groups, " JOIN (", campaigns, ") AS s160_n ON ",
      paste(sprintf("%s IS NOT DISTINCT FROM s160_c%d", keys, seq_along(by)), collapse = " AND "))
  }
  paste0("SELECT ", paste(c(lead, sprintf("%s AS %s", keys, q(by)), if (!is.null(campaigns)) c(placed, "campaigns")),
                          collapse = ", "),
         ", s160_t.* EXCLUDE (", paste(c(placed, "s160_g"), collapse = ", "), ") FROM (", sql,
         ") AS s160_t JOIN ", groups)
}

#' Count the numbers a group of campaigns contacted that had been contacted before
#'
#' The disposition dataset is one row per \code{(phone, campaign_id)}.
#' \code{disposition_recontact()} puts the campaigns in groups (\code{by}: each
#' campaign on its own, a project, a client) and, for every group, counts its
#' numbers and how many of them had already been sent a campaign of
#' \emph{another} group before their first send in this one. It answers "what
#' share of this project's sample had we texted before", group by group, where
#' an overall share hides the spread between groups.
#'
#' \strong{Definition.} A number's campaigns are read in the order of
#' \code{\link{disposition_steps}} (by \code{disposition_date}, then campaign
#' id). A number counts as contacted before in a group when its first send in
#' the group is not its first send of all. Later sends of the same group to the
#' same number do not count: they are \code{n_sent - n_phones}, the group's
#' repeat sends. Summed over groups, \code{n_phones - n_contacted_before} is
#' the number of first sends, so the counts split every send three ways: first
#' send to the number, repeat send within the group, first send of the group to
#' a number another group contacted earlier.
#'
#' \strong{Where the earlier contact came from.} \code{within} names one or more
#' coarser columns (a client, a series of waves). For each, the result counts
#' the numbers an earlier group \emph{with the same value} had contacted
#' (\code{n_before_same_<column>}); a missing value never matches. The counts
#' are not exclusive: with a series nested in a client, a number an earlier
#' wave contacted is in both, and \code{n_before_same_client -
#' n_before_same_series} is the client's other projects alone. A \code{within}
#' column should have one value per group; where it has several, a number takes
#' the value on its first send in the group.
#'
#' \strong{Labels.} Groups come from stored columns (\code{campaign_id},
#' \code{tracker_client}, \code{tracker_project}, ...) or from \code{labels}, a
#' data frame with one row per campaign that carries your own columns -- a
#' client name with its spellings merged, a wave series matched by name. Rows
#' with a missing \code{by} value (a campaign without the label) form one group
#' of their own, as in \code{\link{disposition_funnel}}; they still count as
#' earlier contact for the other groups.
#'
#' \strong{Scope.} As in every disposition reader, \code{campaign_ids},
#' \code{date_from} and \code{date_to} decide which campaigns exist at all:
#' with \code{date_from = "2026-01-01"} a number first contacted in 2025 reads
#' as new. To report this year's groups against the full history, leave the
#' dates open and filter the result:
#' \code{filter(first_date >= as.Date("2026-01-01"))}.
#'
#' \strong{Resources.} It runs inside DuckDB on the connection, memory limit
#' and spill directory of \code{\link{disposition_steps}}: one sort of the
#' projection, one to two minutes on the production projection at the default
#' 4 GB limit. Labels of any length cost the same: the query carries integer
#' ids.
#'
#' @inheritParams disposition_steps
#' @param sample_frac Optional number in (0, 1]: keep a deterministic sample of
#'   that fraction of phones (by an md5 of the phone, so the same phones on every
#'   machine and DuckDB version), with all of their campaigns. Counts scale with
#'   the fraction; rates do not.
#' @param by Character vector of the column(s) that define a group of
#'   campaigns: stored columns or \code{labels} columns. Default
#'   \code{"campaign_id"}, each campaign its own group.
#' @param within Optional character vector of coarser column(s) (stored or from
#'   \code{labels}); adds one count per column of the numbers an earlier group
#'   with the same value had contacted (see above).
#' @param labels Optional data frame with a \code{campaign_id} column, one row
#'   per campaign, and one or more label columns to use in \code{by} /
#'   \code{within}; the other columns are not read. A label column may not
#'   share a name with a stored column. A campaign with no row gets a missing
#'   label.
#' @param grain \code{"group"} (default): one row per group. \code{"phone"}:
#'   one row per number and group, to count something else (the days since the
#'   earlier contact, the overlap of two groups).
#' @return A lazy \pkg{dbplyr} table. With \code{grain = "group"}, one row per
#'   group: the \code{by} column(s), \code{first_date}, \code{last_date} (the
#'   group's earliest and latest \code{disposition_date}), \code{campaigns}
#'   (distinct campaigns, as in \code{\link{disposition_funnel}}), \code{n_sent} (rows,
#'   one per number and campaign), \code{n_phones} (distinct numbers),
#'   \code{n_contacted_before}, one \code{n_before_same_<column>} per
#'   \code{within} column, and \code{contacted_before_rate}
#'   (\code{n_contacted_before / n_phones}). With \code{grain = "phone"}, one
#'   row per number and group: \code{phone}, the \code{by} column(s),
#'   \code{first_date}, \code{last_date}, \code{n_sent} (the group's campaigns
#'   sent to the number), \code{contacted_before} and one
#'   \code{before_same_<column>} per \code{within} column.
#' @seealso \code{\link{disposition_steps}} (every campaign of a number, in
#'   order), \code{\link{disposition_funnel}} (funnel counts by the same
#'   dimensions), \code{\link{disposition_screen}} (flag a sample's numbers),
#'   \code{\link{disposition_periods}} (one row per number and period, with
#'   its outcome and history)
#' @examples
#' \dontrun{
#' library(dplyr)
#' dataset <- disposition_pull()
#'
#' # This year's projects: numbers, and the share contacted before the project
#' disposition_recontact(dataset, by = c("tracker_client", "tracker_project")) |>
#'   filter(first_date >= as.Date("2026-01-01"), n_phones >= 1000) |>
#'   arrange(desc(contacted_before_rate)) |>
#'   collect()
#'
#' # The same, split by whether the same client had contacted the number
#' disposition_recontact(dataset, by = c("tracker_client", "tracker_project"),
#'                       within = "tracker_client") |>
#'   filter(first_date >= as.Date("2026-01-01")) |>
#'   collect()
#'
#' # Your own labels: one row per campaign
#' labels <- data.frame(campaign_id = c(101, 102, 103),
#'                      project = c("Tracker wave 1", "Tracker wave 2", "One-off"),
#'                      series = c("Tracker", "Tracker", NA))
#' disposition_recontact(dataset, by = "project", within = "series",
#'                       labels = labels) |>
#'   collect()
#' }
#' @export
disposition_recontact <- function(dataset, by = "campaign_id", within = NULL, labels = NULL,
                                  grain = c("group", "phone"), phones = NULL,
                                  sample_frac = NULL, campaign_ids = NULL,
                                  date_from = NULL, date_to = NULL) {
  fn <- "disposition_recontact"
  grain <- match.arg(grain)
  .disposition_lazy_check(fn)
  by <- .disposition_check_names(by, "by", fn)
  within <- .disposition_check_names(within, "within", fn, null_ok = TRUE)
  sample_frac <- .disposition_check_sample_frac(sample_frac, fn)
  phones <- .disposition_request_phones(phones)

  con <- .disposition_lazy_con()
  source <- .disposition_lazy_source(con, dataset, fn)
  labels <- .disposition_check_labels(labels, source, fn)
  keys <- .disposition_check_group_cols(by, within, source, labels, fn)
  scope <- .disposition_scope_filters(con, source, campaign_ids, date_from, date_to, fn)
  # The label letter is not used here: a constant keeps the shared base query.
  base <- .disposition_base_sql(con, source, phones, sample_frac, "'N'", pre = scope)
  labeled <- .disposition_recontact_labeled(con, labels, base, keys)
  dict <- .disposition_recontact_dict(con, labeled, by, within, keys)
  sql <- .disposition_recontact_pairs(con, source, labeled, dict, within, keys)
  sql <- if (grain == "group") {
    .disposition_recontact_named(con, .disposition_recontact_groups(con, sql, within), dict, by,
                                 campaigns = .disposition_recontact_campaigns(con, labeled, by))
  } else {
    .disposition_recontact_named(con, sql, dict, by, lead = "phone")
  }
  dplyr::tbl(con, dbplyr::sql(sql))
}
