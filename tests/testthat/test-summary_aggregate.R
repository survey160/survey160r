# Coverage for R/summary_primitives.R and R/summary_aggregate.R.
# Hand-computed counts against the synthetic fixtures + ineligible
# scenarios constructed inline.

test_that("build_summary_frame: send-anchored counts on the synthetic fixture", {
  d <- load_synthetic_data()
  cfg <- synthetic_config()
  frame <- build_summary_frame(d, cfg)
  day <- collapse_summary_to_day(frame)

  # All 4 rows were SENT the intro (id.intro.scriptDate) -> texted = 4:
  # r3 sent @h15, r1 @h16, r2 @h17, r4 @h17. r1/r2/r3 replied (batchDate),
  # said "Yes", and reached close. r4 was texted but never replied and said
  # "No" -- the texted-but-no-reply recipient the old batchDate key dropped.
  expect_setequal(frame$hour_local, c(15L, 16L, 17L))
  expect_equal(unique(frame$campaign_id), 1L)
  expect_equal(unique(as.character(frame$date)), "2026-01-26")
  expect_equal(day$n_sent, 4L)
  expect_equal(day$n_engaged, 3L)
  expect_equal(day$n_opted_in, 3L)
  expect_equal(day$n_completed, 3L)
  # Hour 17 holds two sends (r2 @22:00Z, r4 @22:30Z) but only r2 replied.
  h17 <- frame[frame$hour_local == 17L, ]
  expect_equal(h17$n_sent, 2L)
  expect_equal(h17$n_engaged, 1L)
  # Schema-6 no-dual-emit contract: the renamed-away legacy names are gone from
  # both grains. (n_completed is a KEPT column, not a legacy alias.)
  expect_false(any(c("n_texted", "n_consented") %in% names(frame)))
  expect_false(any(c("n_texted", "n_consented") %in% names(day)))
})

test_that("build_summary_frame: a replying 'No' respondent is engaged but not consented", {
  d <- load_synthetic_data(mutate = function(d) {
    # r4 now replies (gets a batchDate) but its finalText stays "No", so the
    # population filter rejects it: engaged but not consented.
    d$id.intro.batchDate[4] <- "2026-01-26 22:30:30.000000Z"
    d
  })
  cfg <- synthetic_config()
  day <- collapse_summary_to_day(build_summary_frame(d, cfg))

  expect_equal(day$n_sent, 4L)        # all 4 were sent the intro
  expect_equal(day$n_engaged, 4L)       # all 4 now replied
  expect_equal(day$n_opted_in, 3L)     # 3 said "Yes", 1 said "No"
  expect_equal(day$n_completed, 3L)     # 3 reached close (No-respondent didn't)
})

test_that("build_summary_frame: zero rows returns empty schema", {
  cfg <- synthetic_config()
  d <- minimal_synthetic_data(with_rows = FALSE)
  frame <- build_summary_frame(d, cfg)
  expect_equal(nrow(frame), 0L)
  expect_named(frame, c("campaign_id", "date", "hour_local",
                        "n_sent", "n_engaged", "n_opted_in", "n_completed",
                        reason_columns()$columns))
})

test_that("build_summary_frame: data without close.scriptDate column treats n_completed as zero", {
  cfg <- synthetic_config()
  d <- load_synthetic_data(mutate = function(d) {
    d$id.close.scriptDate <- NULL
    d
  })
  day <- collapse_summary_to_day(build_summary_frame(d, cfg))
  expect_equal(day$n_completed, 0L)
  expect_equal(day$n_sent, 4L)        # all 4 sent
  expect_equal(day$n_engaged, 3L)       # r1/r2/r3 replied
})

test_that("build_summary_frame: all-zero rows yield empty frame", {
  cfg <- synthetic_config()
  d <- load_synthetic_data(mutate = function(d) {
    # Strip the send timestamp the funnel keys off -- no row was texted, so
    # nothing contributes (every mask is gated on texted).
    d$id.intro.scriptDate <- ""
    d
  })
  frame <- build_summary_frame(d, cfg)
  expect_equal(nrow(frame), 0L)
})

test_that("collapse_summary_to_day: sums hourly counts per (campaign, date)", {
  hourly <- data.frame(
    campaign_id = c(1L, 1L, 1L),
    date = as.Date(c("2026-01-26", "2026-01-26", "2026-01-26")),
    hour_local = c(15L, 16L, 17L),
    n_sent = c(2L, 3L, 5L),
    n_engaged = c(2L, 2L, 4L),
    n_opted_in = c(1L, 2L, 4L),
    n_completed = c(1L, 1L, 3L),
    stringsAsFactors = FALSE
  )
  day <- collapse_summary_to_day(hourly)
  expect_equal(nrow(day), 1L)
  expect_true(is.na(day$hour_local))
  expect_equal(day$n_sent, 10L)
  expect_equal(day$n_engaged, 8L)
  expect_equal(day$n_opted_in, 7L)
  expect_equal(day$n_completed, 5L)
})

test_that("collapse_summary_to_day: empty frame in -> empty frame out", {
  expect_equal(nrow(collapse_summary_to_day(empty_summary_frame())), 0L)
})

# The refusal and ineligible terminals share one shape: a per-segment count of
# respondents sent the terminal question, keyed by the last flow question they
# reached. Each case runs against both.
terminal_cases <- list(
  ineligible = list(build = build_ineligible_frame, collapse = collapse_ineligible_to_day,
                    empty = empty_ineligible_frame, count = "n_ineligible"),
  refusal = list(build = build_refusal_frame, collapse = collapse_refusal_to_day,
                 empty = empty_refusal_frame, count = "n_refused")
)

for (terminal in names(terminal_cases)) {
  tc <- terminal_cases[[terminal]]
  terminal_col <- sprintf("id.%s.scriptDate", terminal)

  test_that(sprintf("build_%s_frame: per-segment counts", terminal), {
    cfg <- synthetic_config()
    # Inline 3-respondent frame: r1 sent the terminal after q1, r2 after q2,
    # r3 never. Bucketed by intro.batchDate at hour 16 EST.
    d <- data.frame(
      campaignid = c(1L, 1L, 1L),
      userid = c("r1", "r2", "r3"),
      id.intro.finalText = c("Yes", "Yes", "Yes"),
      id.intro.scriptDate = rep("2026-01-26 21:00:00.000000Z", 3),
      id.intro.batchDate = rep("2026-01-26 21:00:30.000000Z", 3),
      id.q1.scriptDate = rep("2026-01-26 21:01:00.000000Z", 3),
      id.q1.batchDate = c("",                                       # r1 stops here
                         "2026-01-26 21:01:30.000000Z",
                         "2026-01-26 21:01:30.000000Z"),
      id.q2.scriptDate = c("",
                           "2026-01-26 21:02:00.000000Z",
                           "2026-01-26 21:02:00.000000Z"),
      id.q2.batchDate = c("", "", "2026-01-26 21:02:30.000000Z"),
      id.close.scriptDate = c("", "", "2026-01-26 21:03:00.000000Z"),
      stringsAsFactors = FALSE
    )
    d[[terminal_col]] <- c("2026-01-26 21:01:05.000000Z", "2026-01-26 21:02:05.000000Z", "")
    out <- tc$build(d, cfg)
    # r1 last reached = q1 (index 2 in questions), segment_index = 1 (intro->q1)
    # r2 last reached = q2 (index 3), segment_index = 2 (q1->q2)
    expect_setequal(out$segment_index, c(1L, 2L))
    expect_identical(out[[tc$count]][order(out$segment_index)], c(1L, 1L))
  })

  test_that(sprintf("build_%s_frame: zero rows / no %s column / no %s values",
                    terminal, terminal, terminal), {
    cfg <- synthetic_config()
    expect_identical(nrow(tc$build(minimal_synthetic_data(with_rows = FALSE), cfg)), 0L)
    d_no_col <- load_synthetic_data(mutate = function(d) {
      d[[terminal_col]] <- NULL
      d
    })
    expect_identical(nrow(tc$build(d_no_col, cfg)), 0L)
    d_all_blank <- load_synthetic_data(mutate = function(d) {
      d[[terminal_col]] <- ""
      d
    })
    expect_identical(nrow(tc$build(d_all_blank, cfg)), 0L)
  })

  test_that(sprintf("build_%s_frame: respondent who only reached intro is dropped", terminal), {
    cfg <- synthetic_config()
    d <- data.frame(
      campaignid = 1L,
      userid = "r1",
      id.intro.finalText = "Yes",
      id.intro.scriptDate = "2026-01-26 21:00:00.000000Z",
      id.intro.batchDate = "2026-01-26 21:00:30.000000Z",
      id.q1.scriptDate = "",  # never reached q1
      id.q1.batchDate = "",
      id.q2.scriptDate = "",
      id.q2.batchDate = "",
      id.close.scriptDate = "",
      stringsAsFactors = FALSE
    )
    d[[terminal_col]] <- "2026-01-26 21:00:45.000000Z"
    expect_identical(nrow(tc$build(d, cfg)), 0L)
  })

  test_that(sprintf("collapse_%s_to_day: sums hourly per (campaign, date, segment)", terminal), {
    hourly <- data.frame(
      campaign_id = c(1L, 1L, 1L),
      date = as.Date(c("2026-01-26", "2026-01-26", "2026-01-26")),
      hour_local = c(15L, 16L, 16L),
      segment_index = c(1L, 1L, 2L),
      stringsAsFactors = FALSE
    )
    hourly[[tc$count]] <- c(2L, 3L, 5L)
    day <- tc$collapse(hourly)
    expect_setequal(day$segment_index, c(1L, 2L))
    expect_identical(day[[tc$count]][order(day$segment_index)], c(5L, 5L))
    expect_true(all(is.na(day$hour_local)))
  })

  test_that(sprintf("collapse_%s_to_day: empty frame in -> empty frame out", terminal), {
    expect_identical(nrow(tc$collapse(tc$empty())), 0L)
  })
}

test_that("population_filter_mask: NULL / empty expr returns all-TRUE", {
  d <- load_synthetic_data()
  expect_true(all(population_filter_mask(d, NULL)))
  expect_true(all(population_filter_mask(d, "")))
})

test_that("population_filter_mask: invalid expression aborts", {
  d <- load_synthetic_data()
  expect_error(population_filter_mask(d, "this is not R"),
               "`filters.population` is not valid R")
  expect_error(population_filter_mask(d, "no_such_column == 1"),
               paste0("config: `filters.population` references column\\(s\\) not in ",
                      "`data`: no_such_column \\(expression: \"no_such_column == 1\"; ",
                      "`data` has 10 column\\(s\\): campaignid, userid, "))
  # A lambda parameter or a `$` field is not a column: no false rejection.
  expect_length(population_filter_mask(d, "vapply(campaignid, function(v) v > 0, logical(1))"),
                nrow(d))
  expect_length(population_filter_mask(d, "campaignid > .Machine$integer.max"), nrow(d))
  # A column that exists but whose comparison fails at eval time.
  expect_error(population_filter_mask(d, "campaignid + \"a\""),
               paste0("config: `filters.population` evaluation failed: non-numeric ",
                      "argument to binary operator \\(expression: ",
                      "\"campaignid \\+ \\\\\"a\\\\\"\"\\)."))
  # Expression that returns a non-logical / wrong length
  expect_error(population_filter_mask(d, "42"),
               paste0("must evaluate to a logical vector of length nrow\\(data\\) = 4, ",
                      "not 42 \\(expression: \"42\"\\)."))
  err <- tryCatch(population_filter_mask(d, "this is not R"), error = identity)
  expect_s3_class(err, c("s160_config_error", "s160_error"))
  expect_match(conditionMessage(err),
               "^config: `filters.population` is not valid R: \"this is not R\" \\(")
})

test_that("population_filter_mask: NA in expression becomes FALSE", {
  d <- load_synthetic_data(mutate = function(d) {
    d$id.intro.finalText[1] <- NA_character_
    d
  })
  mask <- population_filter_mask(d, 'id.intro.finalText == "Yes"')
  # Row 1 has NA finalText: NA == "Yes" is NA, which we coerce to FALSE.
  expect_false(mask[1])
})

test_that("last_reached_question_index: tracks max k with non-NA scriptDate", {
  d <- data.frame(
    id.intro.scriptDate = as.POSIXct(c("2026-01-26 21:00", NA,
                                        "2026-01-26 21:00"),
                                      tz = "UTC"),
    id.q1.scriptDate = as.POSIXct(c("2026-01-26 21:01", NA, NA),
                                    tz = "UTC"),
    id.q2.scriptDate = as.POSIXct(c("2026-01-26 21:02", NA, NA),
                                    tz = "UTC"),
    stringsAsFactors = FALSE
  )
  idx <- last_reached_question_index(d, c("intro", "q1", "q2"))
  expect_equal(idx, c(3L, NA, 1L))
})

test_that("last_reached_question_index: missing columns skipped gracefully", {
  d <- data.frame(
    id.intro.scriptDate = as.POSIXct(c("2026-01-26 21:00"), tz = "UTC"),
    stringsAsFactors = FALSE
  )
  # questions vector includes ones not in the frame; those are skipped.
  idx <- last_reached_question_index(d, c("intro", "q_missing"))
  expect_equal(idx, 1L)
})

test_that("latency_report integrates summary columns into consolidated", {
  d <- load_synthetic_data()
  cfg <- synthetic_config()
  result <- latency_report(d, cfg, run_at = as.POSIXct("2026-05-21", tz = "UTC"))
  cons <- result$consolidated

  # Day rollup row: 4 texted (all sent); 3 engaged/consented/completed.
  day <- cons[is.na(cons$hour_local), ]
  expect_true(all(day$n_sent == 4L))
  expect_true(all(day$n_engaged == 3L))
  expect_true(all(day$n_opted_in == 3L))
  expect_true(all(day$n_completed == 3L))
  expect_true(all(day$n_ineligible == 0L))

  # Hour rows: h15/h16 each have 1 texted; h17 has 2 sends (r2 + the
  # texted-but-no-reply r4) with 1 engaged/consented/completed.
  hr <- cons[!is.na(cons$hour_local), ]
  for (h in c(15L, 16L)) {
    cell <- hr[hr$hour_local == h, ]
    expect_true(all(cell$n_sent == 1L))
    expect_true(all(cell$n_engaged == 1L))
    expect_true(all(cell$n_opted_in == 1L))
    expect_true(all(cell$n_completed == 1L))
  }
  h17 <- hr[hr$hour_local == 17L, ]
  expect_true(all(h17$n_sent == 2L))
  expect_true(all(h17$n_engaged == 1L))
  expect_true(all(h17$n_opted_in == 1L))
  expect_true(all(h17$n_completed == 1L))
})

test_that("build_consolidated_scaffold: latency-only buckets produce full grid", {
  cfg <- synthetic_config()
  thresholds <- c(1L, 3L, 5L, 10L)
  bucketed <- data.frame(
    campaign_id = c(1L, 1L),
    date = as.Date(c("2026-01-26", "2026-01-26")),
    hour_local = c(15L, 16L),
    stringsAsFactors = FALSE
  )
  scaffold <- build_consolidated_scaffold(bucketed, empty_summary_frame(),
                                          cfg, thresholds)
  # 2 hours × 3 segments × 4 thresholds = 24 rows
  expect_equal(nrow(scaffold), 24L)
  expect_setequal(scaffold$segment_index, c(1L, 2L, 3L))
  expect_setequal(scaffold$threshold_min, thresholds)
  expect_setequal(scaffold$hour_local, c(15L, 16L))
})

test_that("build_consolidated_scaffold: summary-only buckets included in scaffold", {
  cfg <- synthetic_config()
  thresholds <- c(1L, 3L, 5L, 10L)
  empty_bucketed <- data.frame(campaign_id = integer(0),
                               date = as.Date(character(0)),
                               hour_local = integer(0),
                               stringsAsFactors = FALSE)
  summary_only <- data.frame(
    campaign_id = c(1L, 1L),
    date = as.Date(c("2026-01-26", "2026-01-26")),
    hour_local = c(20L, 21L),
    n_sent = c(50L, 75L),
    n_opted_in = c(0L, 0L),
    n_completed = c(0L, 0L),
    stringsAsFactors = FALSE
  )
  scaffold <- build_consolidated_scaffold(empty_bucketed, summary_only,
                                          cfg, thresholds)
  # Latency empty + 2 summary hours -> 2 × 3 × 4 = 24
  expect_equal(nrow(scaffold), 24L)
  expect_setequal(scaffold$hour_local, c(20L, 21L))
})

test_that("build_consolidated_scaffold: union of latency + summary buckets, deduped", {
  cfg <- synthetic_config()
  thresholds <- c(1L, 3L, 5L, 10L)
  bucketed <- data.frame(
    campaign_id = c(1L, 1L),
    date = as.Date(c("2026-01-26", "2026-01-26")),
    hour_local = c(15L, 16L),  # overlap with summary on 16, latency-only on 15
    stringsAsFactors = FALSE
  )
  summary <- data.frame(
    campaign_id = c(1L, 1L),
    date = as.Date(c("2026-01-26", "2026-01-26")),
    hour_local = c(16L, 17L),  # overlap on 16, summary-only on 17
    n_sent = c(5L, 5L),
    n_opted_in = c(5L, 5L),
    n_completed = c(5L, 5L),
    stringsAsFactors = FALSE
  )
  scaffold <- build_consolidated_scaffold(bucketed, summary, cfg, thresholds)
  # Union {15, 16, 17} × 3 segments × 4 thresholds = 36 rows; hour 16
  # MUST NOT appear twice (rbind+unique semantics).
  expect_equal(nrow(scaffold), 36L)
  expect_setequal(scaffold$hour_local, c(15L, 16L, 17L))
})

test_that("detect_survey_mode: web completes -> t2w (3-way classifier)", {
  d <- load_synthetic_data()
  expect_equal(detect_survey_mode(d), "sms")        # no web, no link
  d$web_complete <- rep("0", nrow(d))
  expect_equal(detect_survey_mode(d), "sms")        # web col all zero, no link
  d$web_complete[1] <- "1"
  expect_equal(detect_survey_mode(d), "t2w")        # at least one callback
})

test_that("detect_survey_mode: personalized close link + no web -> t2w_external", {
  d <- load_synthetic_data()
  d$web_complete <- rep("0", nrow(d))
  # Distinct per-respondent survey URLs (personalized -> t2w_external).
  d$id.close.scriptText <- sprintf(
    "Finish here https://survey.example.org/s?uid=%s", seq_len(nrow(d)))
  expect_equal(detect_survey_mode(d), "t2w_external")
})

test_that("detect_survey_mode: single static stimulus link -> sms", {
  d <- load_synthetic_data()
  d$web_complete <- rep("0", nrow(d))
  # Same URL for everyone (a stimulus video, not a personalized survey link).
  d$id.close.scriptText <- "Watch https://youtube.com/shorts/abc123"
  expect_equal(detect_survey_mode(d), "sms")
})

test_that("build_summary_frame: t2w completion counts web_complete, not close", {
  d <- load_synthetic_data(mutate = function(d) {
    # All three consenters reach `close` (fixture sets close.scriptDate), but
    # only r1 returned a web-completion callback. sms would count 3, t2w 1.
    d$web_complete <- rep("0", nrow(d))
    d$web_complete[1] <- "1"
    d
  })
  cfg <- synthetic_config()
  day_sms <- collapse_summary_to_day(build_summary_frame(d, cfg, "sms"))
  day_t2w <- collapse_summary_to_day(build_summary_frame(d, cfg, "t2w"))

  expect_equal(day_sms$n_completed, 3L)   # reached close
  expect_equal(day_t2w$n_completed, 1L)   # only r1 web_complete==1
  expect_equal(day_t2w$n_sent, 4L)      # texted/consented unaffected by mode
  expect_equal(day_t2w$n_opted_in, 3L)
})

test_that("build_summary_frame: t2w with no web_complete column -> 0 completed", {
  # Defensive path: if a caller passes survey_mode="t2w" but the data has no
  # web_complete column, completion is zero (not an error). detect_survey_mode
  # never produces this pairing, but build_summary_frame must not assume it.
  d <- load_synthetic_data()  # synthetic fixture has no web_complete column
  cfg <- synthetic_config()
  day <- collapse_summary_to_day(build_summary_frame(d, cfg, "t2w"))
  expect_equal(day$n_completed, 0L)
  expect_equal(day$n_sent, 4L)
})

test_that("latency_report stamps survey_mode on every consolidated row", {
  cfg <- synthetic_config()
  run_at <- as.POSIXct("2026-05-21", tz = "UTC")

  # sms (default): no web_complete column.
  cons_sms <- latency_report(load_synthetic_data(), cfg, run_at)$consolidated
  expect_contains(names(cons_sms), "survey_mode")
  expect_equal(unique(cons_sms$survey_mode), "sms")
  expect_true(all(cons_sms[is.na(cons_sms$hour_local), ]$n_completed == 3L))

  # t2w: web_complete present with a callback; completion drops to web count.
  d_t2w <- load_synthetic_data(mutate = function(d) {
    d$web_complete <- rep("0", nrow(d))
    d$web_complete[1] <- "1"
    d
  })
  cons_t2w <- latency_report(d_t2w, cfg, run_at)$consolidated
  expect_equal(unique(cons_t2w$survey_mode), "t2w")
  expect_true(all(cons_t2w[is.na(cons_t2w$hour_local), ]$n_completed == 1L))
})

test_that("latency_report: t2w_external nulls n_completed to NA, keeps texted", {
  cfg <- synthetic_config()
  run_at <- as.POSIXct("2026-05-21", tz = "UTC")
  d <- load_synthetic_data(mutate = function(d) {
    d$web_complete <- rep("0", nrow(d))   # external platform, no webhook
    d$id.close.scriptText <- sprintf(
      "Finish here https://survey.example.org/s?uid=%s", seq_len(nrow(d)))
    d
  })
  cons <- latency_report(d, cfg, run_at)$consolidated
  expect_equal(unique(cons$survey_mode), "t2w_external")
  expect_true(all(is.na(cons$n_completed)))          # completion not computable
  day <- cons[is.na(cons$hour_local) & cons$threshold_min == 1L, ]
  expect_true(all(day$n_sent == 4L))               # texted/consented still valid
  expect_true(all(day$n_opted_in == 3L))
})

test_that("build_consolidated_scaffold: NA hour_local dedups (day-rollup grain)", {
  cfg <- synthetic_config()
  thresholds <- c(1L, 3L, 5L, 10L)
  # Both frames carry hour_local = NA (day rollup). unique.data.frame
  # must collapse these to a single row -- otherwise the day rollup
  # double-counts.
  bucketed <- data.frame(
    campaign_id = 1L,
    date = as.Date("2026-01-26"),
    hour_local = NA_integer_,
    stringsAsFactors = FALSE
  )
  summary <- data.frame(
    campaign_id = 1L,
    date = as.Date("2026-01-26"),
    hour_local = NA_integer_,
    n_sent = 10L, n_opted_in = 8L, n_completed = 6L,
    stringsAsFactors = FALSE
  )
  scaffold <- build_consolidated_scaffold(bucketed, summary, cfg, thresholds)
  # 1 bucket × 3 segments × 4 thresholds = 12, not 24
  expect_equal(nrow(scaffold), 12L)
  expect_true(all(is.na(scaffold$hour_local)))
})

# The latency frame aggregate_consolidated() takes, built from an export.
reason_latency_frame <- function(d, cfg) {
  data <- apply_population_filter(na_if_blank(d), cfg$filters$population)
  parsed <- parse_timestamps(data, required_timestamp_columns(cfg$flow$questions))
  build_latency_frame(parsed$data, cfg, parsed$parse_failed_mask)
}

test_that("aggregate_consolidated tolerates NULL summary/ineligible/refusal (defensive default)", {
  # Synthetic config + a single-respondent frame to exercise the
  # `is.null(summary_frame)` defaulting path. The frame still needs the
  # full latency-frame columns build_latency_frame() produces.
  d <- load_synthetic_data()
  cfg <- synthetic_config()
  cons <- aggregate_consolidated(reason_latency_frame(d, cfg), cfg, cfg_hash = "h",
                                 run_at = as.POSIXct("2026-05-21", tz = "UTC"))
  # NULL inputs default to empty frames; every summary count is then
  # filled with 0 in assemble_consolidated -- symmetric with n_ineligible.
  # "No summary row for this bucket" semantically means "no respondents
  # in this bucket" -> 0, not "unknown".
  expect_true(all(cons$n_sent == 0L))
  expect_true(all(cons$n_engaged == 0L))
  expect_true(all(cons$n_opted_in == 0L))
  expect_true(all(cons$n_completed == 0L))
  expect_true(all(cons$n_ineligible == 0L))
  expect_true(all(cons$n_refused == 0L))
})

# Synthetic fixture + export drop-off sources. Send hours: r3 @15, r1 @16,
# r2 + r4 @17 (see the first test). r4 is the never-replied recipient.
reason_fixture <- function(error_code = c("", "4780", " 4753 ", "5620"),
                           status = c("closed", "4780", "terminated", "opted-out")) {
  load_synthetic_data(mutate = function(d) {
    if (!is.null(error_code)) d$error_code <- error_code
    if (!is.null(status)) d$status <- status
    d
  })
}

test_that("build_summary_frame counts reasons per send hour", {
  frame <- build_summary_frame(reason_fixture(), synthetic_config())
  expect_identical(names(frame)[8:25], reason_columns()$columns)
  by_hour <- function(col) setNames(frame[[col]], frame$hour_local)[c("15", "16", "17")]
  # rows in order r1 (h16), r2 (h17), r3 (h15), r4 (h17)
  expect_equal(unname(by_hour("n_error")), c(1L, 0L, 2L))        # r3 4753, r2 4780 + r4 5620
  expect_equal(unname(by_hour("n_error_4780")), c(0L, 0L, 1L))
  expect_equal(unname(by_hour("n_error_4753")), c(1L, 0L, 0L))
  expect_equal(unname(by_hour("n_error_other")), c(0L, 0L, 1L))
  expect_equal(unname(by_hour("n_terminated")), c(1L, 0L, 0L))
  expect_equal(unname(by_hour("n_opted_out")), c(0L, 0L, 1L))
  # Stages: r3 (h15) and r2 (h17) replied and opted in; r4 (h17) never replied.
  expect_equal(unname(by_hour("n_error_engaged")), c(1L, 0L, 1L))      # r4 drops out
  expect_equal(unname(by_hour("n_error_opted_in")), c(1L, 0L, 1L))
  expect_equal(unname(by_hour("n_terminated_engaged")), c(1L, 0L, 0L))
  expect_equal(unname(by_hour("n_terminated_opted_in")), c(1L, 0L, 0L))
  expect_equal(unname(by_hour("n_opted_out_engaged")), c(0L, 0L, 0L))  # r4 opted out unreplied
  expect_equal(unname(by_hour("n_opted_out_opted_in")), c(0L, 0L, 0L))
  expect_true(all(vapply(frame[reason_columns()$columns], is.integer, logical(1))))
})

test_that("collapse_summary_to_day sums reasons, keeps NA when unknown", {
  day <- collapse_summary_to_day(build_summary_frame(reason_fixture(), synthetic_config()))
  expect_equal(day$n_error, 3L)
  expect_equal(day$n_error_other, 1L)
  expect_equal(day$n_terminated, 1L)
  expect_equal(day$n_opted_out, 1L)
  expect_equal(day$n_error_engaged, 2L)
  expect_equal(day$n_terminated_opted_in, 1L)

  no_status <- collapse_summary_to_day(
    build_summary_frame(reason_fixture(status = NULL), synthetic_config()))
  expect_true(is.na(no_status$n_terminated))
  expect_true(is.na(no_status$n_opted_out))
  expect_true(is.na(no_status$n_terminated_engaged))
  expect_true(is.na(no_status$n_opted_out_opted_in))
  expect_equal(no_status$n_error, 3L)
  expect_equal(no_status$n_error_opted_in, 2L)
})

test_that("build_summary_frame reasons are NA when the export lacks status/error_code", {
  frame <- build_summary_frame(load_synthetic_data(), synthetic_config())
  expect_true(all(is.na(unlist(frame[reason_columns()$columns]))))
  expect_equal(sum(frame$n_sent), 4L)
})

test_that("collapse_summary_to_day gives NA reasons for a funnel-only hourly frame", {
  # A caller's funnel-only hourly frame: 7 columns, no reason columns.
  hourly <- data.frame(campaign_id = 1L, date = as.Date("2026-01-26"),
                       hour_local = 15L, n_sent = 2L, n_engaged = 1L,
                       n_opted_in = 1L, n_completed = 0L)
  day <- collapse_summary_to_day(hourly)
  expect_identical(names(day)[8:25], reason_columns()$columns)
  expect_true(all(is.na(unlist(day[reason_columns()$columns]))))
})

test_that("aggregate_consolidated with a funnel-only summary frame gives NA reasons", {
  d <- load_synthetic_data()
  cfg <- synthetic_config()
  sf <- build_summary_frame(d, cfg)[, 1:7]   # a funnel-only frame
  cons <- aggregate_consolidated(reason_latency_frame(d, cfg), cfg, cfg_hash = "h",
                                 run_at = as.POSIXct("2026-05-21", tz = "UTC"),
                                 summary_frame = sf)
  expect_true(all(reason_columns()$columns %in% names(cons)))
  expect_true(all(is.na(unlist(cons[reason_columns()$columns]))))
})

test_that("a bucket with no summary row gets 0 reasons when known, NA when unknown", {
  d <- reason_fixture()
  cfg <- synthetic_config()
  known <- build_summary_frame(d, cfg)
  # Drop hour 16's summary row: its latency rows stay on the scaffold.
  run <- function(sf) {
    aggregate_consolidated(reason_latency_frame(d, cfg), cfg, cfg_hash = "h",
                           run_at = as.POSIXct("2026-05-21", tz = "UTC"),
                           summary_frame = sf[sf$hour_local != 16L, ])
  }
  cons <- run(known)
  expect_true(all(reason_columns()$columns %in% names(cons)))
  h16 <- cons[cons$hour_local %in% 16L, ]
  expect_gt(nrow(h16), 0L)
  expect_true(all(h16$n_error == 0L))
  expect_true(all(h16$n_terminated == 0L))

  unknown <- known
  unknown[reason_columns()$columns] <- NA_integer_
  h16u <- run(unknown)
  h16u <- h16u[h16u$hour_local %in% 16L, ]
  expect_true(all(is.na(h16u$n_error)))
  expect_true(all(is.na(h16u$n_terminated)))
})

test_that("empty_consolidated carries the reason columns after n_refused", {
  e <- empty_consolidated(NA_integer_, "h", as.POSIXct("2026-05-21", tz = "UTC"))
  cols <- reason_columns()$columns
  expect_identical(names(e)[match("n_refused", names(e)) + seq_along(cols)], cols)
})
