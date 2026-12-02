# campaign_metrics_latency(): n-weighted latency cells by dimension.

# Campaign 1 has hour cells and a day-total cell on 2026-01-10 (the day total
# wins); campaign 2 has hour cells only; a funnel-only row (n = 0) and a cell with
# no pct_le add nothing.
latency_cells <- function() {
  data.frame(
    campaign_id    = c(1L, 1L, 1L, 2L, 2L, 2L, 2L, 1L),
    date           = as.Date("2026-01-10"),
    hour_local     = c(9L, 10L, NA, 9L, 10L, 11L, 12L, 9L),
    tracker_client = c("a", "a", "a", "b", "b", "b", "b", "a"),
    segment        = c("intro to q1", "intro to q1", "intro to q1", "intro to q2",
                       "intro to q2", "intro to q2", "intro to q2", "q1 to q2"),
    segment_index  = c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 2L),
    threshold_min  = 3L,
    n              = c(10L, 30L, 40L, 20L, 20L, 0L, 5L, 8L),
    pct_le         = c(50, 90, 80, 75, 25, 0, NA, 100),
    mean_delta_min = c(4, 1, 2, 2, NA, 0, 1, 0.5),
    stringsAsFactors = FALSE)
}

test_that("one row per campaign, segment and threshold, n-weighted at one grain", {
  out <- campaign_metrics_latency(latency_cells())
  expect_identical(names(out), c("campaign_id", "segment_index", "segment", "threshold_min",
                                 "campaigns", "n", "pct_le", "mean_delta_min"))
  expect_identical(out$campaign_id, c(1L, 1L, 2L))
  expect_identical(out$segment, c("intro to q1", "q1 to q2", "intro to q2"))
  c1 <- out[out$campaign_id == 1L & out$segment_index == 1L, ]
  expect_identical(c1$n, 40L)                         # the day total, not 10 + 30 + 40
  expect_equal(c1$pct_le, 80)
  c2 <- out[out$campaign_id == 2L, ]
  expect_identical(c2$n, 40L)                         # n = 0 and pct_le NA rows dropped
  expect_equal(c2$pct_le, (75 * 20 + 25 * 20) / 40)
  expect_equal(c2$mean_delta_min, 2)                  # the NA mean is left out
})

test_that("by a stored or short dimension, without segment labels", {
  short <- campaign_metrics_latency(latency_cells(), by = "client", segment_index = 1L)
  stored <- campaign_metrics_latency(latency_cells(), by = "tracker_client",
                                     segment_index = 1L)
  expect_identical(names(short), c("client", "segment_index", "threshold_min", "campaigns",
                                   "n", "pct_le", "mean_delta_min"))
  expect_identical(names(stored)[1], "tracker_client")
  expect_identical(unname(stored[-1]), unname(short[-1]))
  expect_identical(short$client, c("a", "b"))
  expect_identical(campaign_metrics_latency(latency_cells(), by = "client",
                                            threshold_min = 5)$n, integer(0))
})

test_that("a group whose cells have no mean delta has an NA mean", {
  d <- latency_cells()
  d$mean_delta_min <- NULL
  out <- campaign_metrics_latency(d)
  expect_true(all(is.na(out$mean_delta_min)))
  expect_equal(out$pct_le[out$campaign_id == 1L & out$segment_index == 1L], 80)
})

test_that("reads the latency columns from a Parquet path", {
  path <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(latency_cells(), path)
  expect_equal(campaign_metrics_latency(path), campaign_metrics_latency(latency_cells()))
})

test_that("rejects missing columns and bad filters", {
  expect_error(campaign_metrics_latency(latency_cells()[c("campaign_id", "n")]),
               "missing latency column\\(s\\): segment_index, threshold_min, pct_le",
               class = "s160_error")
  expect_error(campaign_metrics_latency(latency_cells(), segment_index = "1"),
               "`segment_index` must be a numeric vector", class = "s160_error")
  expect_error(campaign_metrics_latency(latency_cells(), threshold_min = NA_real_),
               "`threshold_min` must be a numeric vector", class = "s160_error")
  expect_error(campaign_metrics_latency(latency_cells(), by = "tracker_carrier"),
               "not in `x`: tracker_carrier", class = "s160_error")
  d <- latency_cells()
  d$carrier <- "x"
  expect_error(campaign_metrics_latency(d, by = "carrier"), "not carrier", class = "s160_error")
})

test_that("by hour_local uses the hour cells, not the day totals", {
  out <- campaign_metrics_latency(latency_cells(), by = c("campaign_id", "hour_local"),
                                  segment_index = 1L)
  expect_false(anyNA(out$hour_local))
  c1 <- out[out$campaign_id == 1L, ]
  expect_identical(c1$hour_local, c(9L, 10L))
  expect_identical(c1$n, c(10L, 30L))
  expect_equal(c1$pct_le, c(50, 90))
})

test_that("a filter that keeps no cell gives an empty result, with or without mean delays", {
  d <- latency_cells()
  d$mean_delta_min <- NULL
  out <- campaign_metrics_latency(d, threshold_min = 5)
  expect_identical(nrow(out), 0L)
  expect_true("mean_delta_min" %in% names(out))
})

test_that("a day total without a timed follow-up leaves the hour cells in (codex-review F4)", {
  d <- latency_cells()[4:5, ]                    # campaign 2, hours 9 and 10
  day <- d[1, ]
  day$hour_local <- NA_integer_
  day$n <- 40L
  day$pct_le <- NA_real_
  out <- campaign_metrics_latency(rbind(d, day))
  expect_identical(out$n, 40L)
  expect_equal(out$pct_le, 50)
})

test_that("a Parquet path reads any stored `by` column, not only the renamed ones (codex-review F2)", {
  d <- latency_cells()
  d$tracker_topic <- c("x", "x", "x", "y", "y", "y", "y", "x")
  path <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(d, path)
  expect_equal(campaign_metrics_latency(path, by = "tracker_topic"),
               campaign_metrics_latency(d, by = "tracker_topic"))
  expect_identical(campaign_metrics_latency(path, by = "tracker_topic")$tracker_topic, c("x", "x", "y"))
  expect_identical(campaign_metrics_latency(path, by = "client")$client, c("a", "a", "b"))
})

test_that("by segment keeps the label as its key; segment_index and threshold_min are refused (codex-review F6)", {
  out <- campaign_metrics_latency(latency_cells(), by = "segment")
  expect_identical(out$segment, c("intro to q1", "intro to q2", "q1 to q2"))
  expect_identical(names(out)[1:3], c("segment", "segment_index", "threshold_min"))
  both <- campaign_metrics_latency(latency_cells(), by = c("campaign_id", "segment"))
  expect_identical(both$segment, c("intro to q1", "q1 to q2", "intro to q2"))
  expect_error(campaign_metrics_latency(latency_cells(), by = "threshold_min"),
               "only cell dimensions.*not threshold_min", class = "s160_error")
  # codex-review F9: a summed column cannot be a key
  expect_error(campaign_metrics_latency(latency_cells(), by = "n"),
               "project_id, survey_mode, segment\\), not n:", class = "s160_error")
})

test_that("a Parquet holding only the short name answers its tracker_* alias (codex-review F7)", {
  d <- latency_cells()
  names(d)[names(d) == "tracker_client"] <- "client"
  path <- withr::local_tempfile(fileext = ".parquet")
  nanoparquet::write_parquet(d, path)
  expect_identical(campaign_metrics_latency(path, by = "tracker_client")$tracker_client,
                   c("a", "a", "b"))
})
