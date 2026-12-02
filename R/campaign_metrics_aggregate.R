# Campaign-metrics aggregation -- post-pull transforms for the consolidated
# per-campaign metrics projection (`campaign_all.parquet`). Parallels
# disposition_aggregate.R / disposition_read.R: campaign_metrics_pull() fetches
# the projection, campaign_metrics_records() reads it into analysis-ready cells,
# and campaign_metrics_summary() rolls those up to funnel counts + rates by any
# project dimension. funnel_rates() is the single definition of the funnel rates.

# tracker_* project dimensions, renamed to short names on the records frame.
.CAMPAIGN_METRICS_RENAME <- c(
  registration_id   = "tracker_registration_id",
  brand             = "tracker_brand",
  client            = "tracker_client",
  fielding_location = "tracker_fielding_location",
  mode              = "tracker_mode")

.CAMPAIGN_METRICS_DIMS   <- c("campaign_id", "date", "hour_local",
                              names(.CAMPAIGN_METRICS_RENAME))
.CAMPAIGN_METRICS_COUNTS <- c("n_sent", "n_engaged", "n_opted_in", "n_completed")

# Read the projection Parquet, projecting to the cell columns with nanoparquet
# column pushdown (col_select), so the wide recipient-latency columns are never
# read (`latency = TRUE`: the latency columns instead of the funnel counts).
# Only the columns that exist are requested, so a slimmer projection still
# reads. `extra`: more columns to read when present (the `by` columns).
.campaign_metrics_read_parquet <- function(dataset, fn = NULL, latency = FALSE, extra = NULL) {
  if (!is.character(dataset) || length(dataset) != 1L || !nzchar(dataset)) {
    stop_s160(sprintf("`x` must be a single Parquet path or a data frame%s.",
                      .not_got(dataset)), fn = fn)
  }
  if (!file.exists(dataset)) {
    stop_not_found("campaign metrics projection", dataset, fn = fn, hint = paste0(
      "campaign_metrics_pull() downloads the projection and returns its path. ",
      .path_hint(dataset) %||% ""))
  }
  want <- c("campaign_id", "date", "hour_local",
            unname(.CAMPAIGN_METRICS_RENAME),
            if (latency) .CAMPAIGN_METRICS_LATENCY else .CAMPAIGN_METRICS_COUNTS, extra)
  cols <- intersect(want, nanoparquet::read_parquet_schema(dataset)$name)
  as.data.frame(nanoparquet::read_parquet(dataset, col_select = cols))
}

# tracker_<x> -> <x>, only when the short name is not already present.
.campaign_metrics_rename <- function(d) {
  for (new in names(.CAMPAIGN_METRICS_RENAME)) {
    old <- .CAMPAIGN_METRICS_RENAME[[new]]
    if (old %in% names(d) && !(new %in% names(d))) names(d)[names(d) == old] <- new
  }
  d
}

#' Add the standard funnel rates to a counts frame
#'
#' The single definition of the Survey160 funnel rates, so every consumer
#' computes them the same way. Given a frame carrying the summed funnel counts,
#' appends four columns: \code{engagement_rate} (\code{engaged / sent}, a first
#' reply), \code{opted_in_rate} (\code{opted_in / sent}, opt-ins as a share of
#' everyone sent -- the funnel-anchored rate), \code{opted_in_engaged_rate}
#' (\code{opted_in / engaged}, opt-in conversion among the engaged), and
#' \code{completion_rate} (\code{completed / sent}). The two opt-in rates answer
#' different questions -- end-to-end yield per send vs conversion once a recipient
#' replies -- so both are emitted. A rate with a zero denominator is \code{NA}
#' (not \code{NaN}/\code{Inf}). Used by \code{\link{campaign_metrics_summary}} and
#' \code{\link{disposition_funnel}}, and usable on any counts frame.
#'
#' @param x A data frame with the four count columns named by the arguments
#'   below (defaults match \code{\link{campaign_metrics_records}}).
#' @param sent,engaged,opted_in,completed Column names of the funnel counts.
#' @param percent When \code{FALSE} (default) rates are proportions in
#'   \code{[0, 1]}; \code{TRUE} scales them to \code{0-100}.
#' @return \code{x} with \code{engagement_rate}, \code{opted_in_rate},
#'   \code{opted_in_engaged_rate}, and \code{completion_rate} appended (same type
#'   as \code{x}).
#' @seealso \code{\link{campaign_metrics_summary}}
#' @examples
#' df <- data.frame(n_sent = c(1000, 500), n_engaged = c(80, 0),
#'                  n_opted_in = c(20, 0), n_completed = c(5, 0))
#' funnel_rates(df, percent = TRUE)
#' @export
funnel_rates <- function(x, sent = "n_sent", engaged = "n_engaged",
                         opted_in = "n_opted_in", completed = "n_completed",
                         percent = FALSE) {
  cols <- c(sent, engaged, opted_in, completed)
  miss <- setdiff(cols, names(x))
  if (length(miss)) {
    stop_s160(sprintf("missing count column(s): %s", paste(miss, collapse = ", ")),
              fn = "funnel_rates")
  }
  mult  <- if (isTRUE(percent)) 100 else 1
  ratio <- function(num, den) ifelse(den > 0, num / den, NA_real_)
  x$engagement_rate       <- mult * ratio(x[[engaged]],   x[[sent]])
  x$opted_in_rate         <- mult * ratio(x[[opted_in]],  x[[sent]])
  x$opted_in_engaged_rate <- mult * ratio(x[[opted_in]],  x[[engaged]])
  x$completion_rate       <- mult * ratio(x[[completed]], x[[sent]])
  x
}

#' Read the campaign-metrics projection into analysis-ready cells
#'
#' Reads \code{campaign_all.parquet} (from \code{\link{campaign_metrics_pull}})
#' into a tidy frame: the \code{tracker_*} project dimensions renamed to short
#' names (\code{registration_id}, \code{brand}, \code{client},
#' \code{fielding_location}, \code{mode}), the funnel counts (\code{n_sent},
#' \code{n_engaged}, \code{n_opted_in}, \code{n_completed}), and the cell keys
#' (\code{campaign_id}, \code{date}, \code{hour_local}).
#'
#' The projection is stored at \code{(campaign_id, date, hour_local, segment,
#' threshold)} grain, and the funnel counts are \strong{replicated} across the
#' latency \code{threshold} (and segment) rows -- so summing the raw file
#' double-counts. With \code{dedup = TRUE} (default) the frame is collapsed to
#' \strong{one row per cell} (distinct rows over the returned columns, dropping
#' the replicating grain), which is the correct base for
#' \code{\link{campaign_metrics_summary}}. This is the step every consumer must
#' get right; do not sum the raw pull.
#'
#' The cells still carry \strong{two grains} per \code{(campaign_id, date)}:
#' hour cells (\code{hour_local} 0-23) and a day-total cell (\code{hour_local =
#' NA}) with the same sends. Sum one grain -- the day totals, or the hour cells
#' -- never both; \code{\link{campaign_metrics_summary}} does this for you.
#'
#' @param x A path to a campaign-metrics Parquet (from
#'   \code{\link{campaign_metrics_pull}}), or an in-memory data frame already
#'   read (carrying either the \code{tracker_*} names or the short names). The
#'   four \code{n_*} count columns are required.
#' @param dedup Collapse the latency/threshold replication to one row per cell
#'   (default \code{TRUE}). \code{FALSE} returns the projected columns without
#'   collapsing (replicated rows remain).
#' @return A data frame of cells: \code{campaign_id}, \code{date},
#'   \code{hour_local}, the present project dimensions, and the four \code{n_*}
#'   counts.
#' @seealso \code{\link{campaign_metrics_pull}},
#'   \code{\link{campaign_metrics_summary}}, \code{\link{funnel_rates}}
#' @examples
#' \dontrun{
#' s160_gcs_init()
#' cells <- campaign_metrics_records(campaign_metrics_pull())
#' }
#' @export
campaign_metrics_records <- function(x, dedup = TRUE) {
  .campaign_metrics_cells(x, dedup, fn = "campaign_metrics_records")
}

# The records frame, keeping the `extra` columns too when `x` has them (the
# summary's `by` columns, stored names included). They are campaign-level, so
# the dedup is unchanged.
.campaign_metrics_cells <- function(x, dedup, fn, extra = NULL) {
  d <- if (is.data.frame(x)) {
    as.data.frame(x)
  } else {
    .campaign_metrics_read_parquet(x, fn = fn, extra = extra)
  }
  d <- .campaign_metrics_rename(d)
  miss <- setdiff(.CAMPAIGN_METRICS_COUNTS, names(d))
  if (length(miss)) {
    stop_s160(sprintf("`x` is missing funnel column(s): %s (%s).",
                      paste(miss, collapse = ", "), .columns_hint(d, "x")),
              fn = fn)
  }
  keep <- intersect(c(.CAMPAIGN_METRICS_DIMS, .CAMPAIGN_METRICS_COUNTS, extra), names(d))
  d <- d[, keep, drop = FALSE]
  if (isTRUE(dedup)) d <- as.data.frame(dplyr::distinct(d))
  d
}

# The columns to read for `by`: each name as given and its other spelling
# (tracker_<x> <-> <x>), so a file holding either one has it read.
.campaign_metrics_by_columns <- function(by) {
  short <- names(.CAMPAIGN_METRICS_RENAME)[match(by, .CAMPAIGN_METRICS_RENAME)]
  stored <- unname(.CAMPAIGN_METRICS_RENAME[by])
  unique(c(by, short[!is.na(short)], stored[!is.na(stored)]))
}

# `by` as the records frame names it: a stored tracker_<x> name the frame does
# not have maps to its short name (a frame that has both keeps the one asked
# for). Every name must then be a column of `d`.
.campaign_metrics_by <- function(by, d, fn) {
  stored <- match(by, .CAMPAIGN_METRICS_RENAME)
  stored[by %in% names(d)] <- NA
  by[!is.na(stored)] <- names(.CAMPAIGN_METRICS_RENAME)[stored[!is.na(stored)]]
  if (anyDuplicated(by)) {
    stop_s160(sprintf("`by` names one column twice: %s.",
                      paste(unique(by[duplicated(by)]), collapse = ", ")), fn = fn)
  }
  bad <- setdiff(by, names(d))
  if (length(bad)) {
    stop_s160(sprintf("`by` column(s) not in `x`: %s (available: %s)",
                      paste(bad, collapse = ", "),
                      paste(names(d), collapse = ", ")),
              fn = fn)
  }
  by
}

# The projection carries two grains per (campaign_id, date): hour cells and a
# day-total cell (hour_local = NA) holding the same sends, so summing every cell
# counts each send twice. Keep the day total where a (campaign_id, date) has
# one, else its hour cells -- one grain per day, each send counted once. The
# latency cells pass `keys` with their segment and threshold, each of which has
# its own day total.
.campaign_metrics_one_grain <- function(d, keys = c("campaign_id", "date")) {
  if (!"hour_local" %in% names(d) || !anyNA(d$hour_local)) return(d)
  # a key column the frame lacks (a frame without `date`) is left out, as one value
  key <- do.call(paste, c(unname(as.list(d[intersect(keys, names(d))])), sep = "\r"))
  is_day <- is.na(d$hour_local)
  d[is_day | !(key %in% key[is_day]), , drop = FALSE]
}

#' Summarize campaign metrics to funnel counts and rates by dimension
#'
#' Rolls the campaign-metrics cells up to summed funnel counts and the standard
#' funnel rates, grouped by any project dimension(s). Reads and de-duplicates
#' through \code{\link{campaign_metrics_records}} first, so it is safe to pass
#' either a projection \strong{path} or a frame -- the latency/threshold
#' replication is always collapsed before summing. Each \code{(campaign_id,
#' date)} is counted at one grain: its day-total cell (\code{hour_local =
#' NA}) when present, else its hour cells, so no send is counted twice.
#'
#' @param x A path to a campaign-metrics Parquet, or a data frame (raw or a
#'   \code{\link{campaign_metrics_records}} frame).
#' @param by Character vector of grouping columns, from the cell dimensions
#'   (\code{campaign_id} (default), \code{registration_id}, \code{brand},
#'   \code{client}, \code{fielding_location}, \code{mode}), or any other
#'   stored column (\code{tracker_topic}, ...) except the latency ones
#'   (\code{segment}, \code{threshold_min}, ...). The stored names the
#'   disposition readers use (\code{tracker_client}, ...) work too, and the
#'   result's column keeps the name you passed.
#' @param rates Append the funnel rates via \code{\link{funnel_rates}} (default
#'   \code{TRUE}).
#' @param percent Passed to \code{\link{funnel_rates}}: proportions (default) or
#'   \code{0-100}.
#' @return A data frame, one row per \code{by} group: the \code{by} columns,
#'   \code{campaigns} (distinct campaign count), the summed \code{n_sent},
#'   \code{n_engaged}, \code{n_opted_in}, \code{n_completed}, and (when
#'   \code{rates}) \code{engagement_rate}, \code{opted_in_rate},
#'   \code{opted_in_engaged_rate}, \code{completion_rate}.
#' @seealso \code{\link{campaign_metrics_records}}, \code{\link{funnel_rates}}
#' @examples
#' \dontrun{
#' s160_gcs_init()
#' path <- campaign_metrics_pull()
#' campaign_metrics_summary(path, by = "registration_id", percent = TRUE)
#' campaign_metrics_summary(path, by = c("brand", "mode"))
#' }
#' @export
campaign_metrics_summary <- function(x, by = "campaign_id", rates = TRUE,
                                     percent = FALSE) {
  asked <- as.character(by)
  # the latency columns repeat each cell's sends once per segment and threshold
  latency <- intersect(asked, .CAMPAIGN_METRICS_LATENCY_GRAIN)
  if (length(latency)) {
    stop_s160(sprintf(paste0("`by` cannot name %s: the sends repeat on every segment and ",
                             "threshold row. Use campaign_metrics_latency() for latency."),
                      paste(latency, collapse = ", ")), fn = "campaign_metrics_summary")
  }
  d <- .campaign_metrics_one_grain(.campaign_metrics_cells(
    x, dedup = TRUE, fn = "campaign_metrics_records", extra = .campaign_metrics_by_columns(asked)))
  if (!"campaign_id" %in% names(d)) {
    stop_s160("`x` has no `campaign_id` column.", fn = "campaign_metrics_summary")
  }
  by <- .campaign_metrics_by(asked, d, "campaign_metrics_summary")
  g <- dplyr::summarise(
    dplyr::group_by(d, dplyr::across(dplyr::all_of(by))),
    campaigns   = dplyr::n_distinct(.data$campaign_id),
    n_sent      = sum(.data$n_sent, na.rm = TRUE),
    n_engaged   = sum(.data$n_engaged, na.rm = TRUE),
    n_opted_in  = sum(.data$n_opted_in, na.rm = TRUE),
    n_completed = sum(.data$n_completed, na.rm = TRUE),
    .groups = "drop")
  g <- as.data.frame(g)
  names(g)[seq_along(by)] <- asked
  if (isTRUE(rates)) g <- funnel_rates(g, percent = percent)
  g
}

# The latency columns of the projection: the cell keys, the segment and threshold,
# and the two values that combine across cells (n, and pct_le / mean_delta_min
# weighted by it).
# The latency rows of one cell: every column that differs between them (and so
# repeats the cell's funnel counts).
.CAMPAIGN_METRICS_LATENCY_GRAIN <- c("segment", "segment_index", "threshold_min", "n", "pct_le",
                                     "pct_resp_hit_gt", "n_respondents", "pct_resp_worst_gt",
                                     "mean_delta_min", "p50_delta_min", "p90_delta_min",
                                     "p95_delta_min", "n_na_parse", "n_na_missing", "n_na_chain")

.CAMPAIGN_METRICS_LATENCY <- c("segment", "segment_index", "threshold_min", "n", "pct_le",
                               "mean_delta_min")

# A mean of `x` weighted by `w` over the cells where `x` is known (NA if none).
.weighted_mean_na <- function(x, w) {
  ok <- !is.na(x)
  if (!any(ok)) return(NA_real_)
  sum(x[ok] * w[ok]) / sum(w[ok])
}

#' Summarize the latency cells of campaign metrics by dimension
#'
#' Rolls the recipient-latency cells of the campaign-metrics projection up to
#' one row per group, segment and threshold. Each cell holds \code{n} timed
#' follow-ups and \code{pct_le}, the percent of them sent within
#' \code{threshold_min} minutes of the reply before them; a group's
#' \code{pct_le} is the mean of its cells' values weighted by \code{n}, so it
#' is the percent of the group's follow-ups. \code{mean_delta_min} is weighted
#' the same way. The stored percentiles (\code{p50_delta_min}, ...) are not
#' returned: a percentile of a group cannot be computed from its cells'
#' percentiles.
#'
#' As in \code{\link{campaign_metrics_summary}}, each \code{(campaign_id, date)}
#' is counted at one grain: its day-total cells (\code{hour_local = NA}) when
#' present, else its hour cells; with \code{by} including \code{hour_local},
#' always the hour cells. Cells with no timed follow-up (\code{n = 0},
#' the funnel-only rows) and cells with a missing \code{pct_le} add nothing.
#'
#' Segments are numbered within each campaign: \code{segment_index} 1 is the
#' time from the reply to the first question to the send of the second, 2 the
#' next pair, and so on, and the questions differ between campaigns. The
#' result has the \code{segment} label (the two question names) only when
#' \code{by} includes \code{campaign_id}, where each index has one label.
#'
#' @param x A path to a campaign-metrics Parquet (from
#'   \code{\link{campaign_metrics_pull}}), or a data frame with its columns.
#' @param by Character vector of grouping columns, as in
#'   \code{\link{campaign_metrics_summary}}: \code{campaign_id} (default),
#'   \code{date}, \code{hour_local}, \code{registration_id}, \code{brand},
#'   \code{client}, \code{fielding_location}, \code{mode}, or any stored
#'   column (\code{tracker_mode}, \code{tracker_topic}, \code{segment}, ...).
#'   Not \code{segment_index} or \code{threshold_min}: the result is always
#'   grouped by them.
#' @param segment_index Optional integer vector: keep only these segments.
#'   \code{NULL} (default) keeps every segment.
#' @param threshold_min Optional numeric vector: keep only these thresholds
#'   (stored ones are 1, 3, 5 and 10 minutes). \code{NULL} (default) keeps all.
#' @return A data frame, one row per \code{by} group, \code{segment_index} and
#'   \code{threshold_min}: the \code{by} columns, \code{segment_index},
#'   \code{segment} (only when \code{by} includes \code{campaign_id}),
#'   \code{threshold_min}, \code{campaigns} (distinct campaigns with a timed
#'   follow-up), \code{n} (timed follow-ups), \code{pct_le} (0-100) and
#'   \code{mean_delta_min}. Sorted by the grouping columns.
#' @seealso \code{\link{campaign_metrics_summary}} (the funnel counts of the same
#'   cells), \code{\link{latency_report}} (how the cells are computed)
#' @examples
#' cells <- data.frame(
#'   campaign_id = c(1L, 1L, 2L),
#'   date = as.Date("2026-01-10"),
#'   hour_local = c(9L, 10L, 9L),
#'   tracker_client = c("a", "a", "b"),
#'   segment = "intro to q1", segment_index = 1L, threshold_min = 3L,
#'   n = c(10L, 30L, 20L), pct_le = c(50, 90, 75), mean_delta_min = c(4, 1, 2)
#' )
#' campaign_metrics_latency(cells)                        # per campaign
#' campaign_metrics_latency(cells, by = "client")         # per client
#' \dontrun{
#' s160_gcs_init()
#' campaign_metrics_latency(campaign_metrics_pull(), by = "mode",
#'                          segment_index = 1L, threshold_min = 3L)
#' }
#' @export
campaign_metrics_latency <- function(x, by = "campaign_id", segment_index = NULL,
                                     threshold_min = NULL) {
  fn <- "campaign_metrics_latency"
  asked <- as.character(by)
  d <- if (is.data.frame(x)) {
    as.data.frame(x)
  } else {
    # every stored column `by` can name, not only the five renamed dimensions
    .campaign_metrics_read_parquet(x, fn = fn, latency = TRUE,
                                   extra = .campaign_metrics_by_columns(asked))
  }
  d <- .campaign_metrics_rename(d)
  need <- c("campaign_id", setdiff(.CAMPAIGN_METRICS_LATENCY, c("segment", "mean_delta_min")))
  miss <- setdiff(need, names(d))
  if (length(miss)) {
    stop_s160(sprintf("`x` is missing latency column(s): %s (%s).",
                      paste(miss, collapse = ", "), .columns_hint(d, "x")), fn = fn)
  }
  by <- .campaign_metrics_by(asked, d, fn)
  fixed <- intersect(by, c("segment_index", "threshold_min"))
  if (length(fixed)) {
    stop_s160(sprintf("`by` cannot name %s: the result is always grouped by it.",
                      paste(fixed, collapse = ", ")), fn = fn)
  }
  for (arg in c("segment_index", "threshold_min")) {
    v <- get(arg)
    if (!is.null(v) && (!is.numeric(v) || length(v) == 0L || anyNA(v))) {
      stop_s160(sprintf("`%s` must be a numeric vector with no NA, or NULL%s.", arg, .not_got(v)),
                fn = fn)
    }
    if (!is.null(v)) d <- d[d[[arg]] %in% v, , drop = FALSE]
  }
  # cells without a timed follow-up go first, so a day total with none never
  # displaces measured hour cells
  if (!"mean_delta_min" %in% names(d)) d$mean_delta_min <- rep(NA_real_, nrow(d))
  d <- d[!is.na(d$n) & d$n > 0 & !is.na(d$pct_le), , drop = FALSE]
  d <- if ("hour_local" %in% by) {
    # grouped by hour: the hour cells, never the day totals (hour_local = NA)
    d[!is.na(d$hour_local), , drop = FALSE]
  } else {
    .campaign_metrics_one_grain(d, c("campaign_id", "date", "segment_index", "threshold_min"))
  }
  # one label per group when grouped by campaign; a `by` segment is its own key
  labelled <- "campaign_id" %in% by && "segment" %in% names(d) && !"segment" %in% by
  keys <- c(by, "segment_index", "threshold_min")
  g <- dplyr::summarise(
    dplyr::group_by(d, dplyr::across(dplyr::all_of(keys))),
    s160_label = if (labelled) dplyr::first(.data$segment) else NA_character_,
    campaigns = dplyr::n_distinct(.data$campaign_id),
    pct_le = sum(.data$pct_le * .data$n) / sum(.data$n),
    mean_delta_min = .weighted_mean_na(.data$mean_delta_min, .data$n),
    n = sum(.data$n),
    .groups = "drop")
  g <- as.data.frame(g)
  if (labelled) g$segment <- g$s160_label
  ord <- do.call(order, c(unname(as.list(g[keys])), list(method = "radix")))
  g <- g[ord, c(by, "segment_index", if (labelled) "segment", "threshold_min", "campaigns", "n",
                "pct_le", "mean_delta_min"), drop = FALSE]
  names(g)[seq_along(by)] <- asked
  rownames(g) <- NULL
  g
}
