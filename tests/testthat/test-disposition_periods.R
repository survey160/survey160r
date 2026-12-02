# disposition_periods(): one row per number and period sent. Fixtures:
# sequence_records() (helper-sequence.R) -- five phones over campaigns 1-4,
# whose earliest dates are 2026-01-01, 01-15, 02-01 and 03-01.

# Collect a lazy periods table into a base data frame sorted by its keys.
collect_periods <- function(tbl, keys) {
  d <- as.data.frame(dplyr::collect(tbl))
  d <- d[do.call(order, c(unname(as.list(d[keys])), list(method = "radix"))), , drop = FALSE]
  rownames(d) <- NULL
  d
}

# One row per campaign: two one-campaign projects, then project b of campaigns 3 and 4.
periods_labels <- function() {
  data.frame(campaign_id = 1:4, project = c("a1", "a2", "b", "b"), stringsAsFactors = FALSE)
}

periods_history_names <- c("prior_periods", "prior_completes", "prior_replies", "prior_refusals",
                           "prev_label", "periods_since_last", "days_since_last")

test_that("by campaign: one row per stored row, with the period columns and the label", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  d <- collect_periods(disposition_periods(p), c("phone", "campaign_id"))
  s <- as.data.frame(dplyr::collect(disposition_steps(p, columns = NULL)))
  s <- s[order(s$phone, s$campaign_id), ]
  expect_identical(names(d)[1:8], c("phone", "campaign_id", "period_index", "period_start",
                                    "first_date", "last_date", "n_sent", "label"))
  expect_identical(names(d)[9:15], .DISPOSITION_PERIOD_FLAGS)
  expect_identical(names(d)[-(1:15)], periods_history_names)
  expect_identical(nrow(d), 13L)
  expect_identical(d$phone, s$phone)
  expect_identical(d$label, s$label)
  expect_identical(d$period_index, d$campaign_id)
  expect_equal(unique(d[order(d$campaign_id), c("campaign_id", "period_start")])$period_start,
               as.Date(c("2026-01-01", "2026-01-15", "2026-02-01", "2026-03-01")))
  expect_identical(d$n_sent, rep(1L, 13L))
  expect_equal(d$first_date, d$last_date)
  expect_identical(d$completed, s$completed)   # NA stays NA (t2w_external)
})

test_that("two campaigns of one period become one row", {
  skip_if_no_sequence()
  d <- collect_periods(disposition_periods(write_sequence_parquet(), "project",
                                           labels = periods_labels()), c("phone", "project"))
  expect_identical(nrow(d), 12L)
  one <- d[d$phone == "2015550102" & d$project == "b", ]
  expect_identical(one$n_sent, 2L)
  expect_identical(one$label, "terminated")      # terminated outranks non_response
  expect_identical(c(one$engaged, one$terminated), c(1L, 1L))
  expect_equal(c(one$first_date, one$last_date), as.Date(c("2026-02-01", "2026-03-01")))
  expect_identical(one$period_index, 3L)
})

test_that("period_index and period_start do not change under phones or sample_frac", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  full <- collect_periods(disposition_periods(p), c("phone", "campaign_id"))
  part <- collect_periods(disposition_periods(p, phones = "2015550103"), c("phone", "campaign_id"))
  expect_identical(part$period_index, c(1L, 2L))
  expect_equal(part$period_start, as.Date(c("2026-01-01", "2026-01-15")))
  key <- function(x) paste(x$phone, x$campaign_id)
  # on this fixture 0.3 keeps three of the five phones and 0.5 four (asserted,
  # so the comparison is never over an empty or a full table)
  for (frac in c(0.3, 0.5)) {
    some <- collect_periods(disposition_periods(p, sample_frac = frac), c("phone", "campaign_id"))
    kept <- length(unique(some$phone))
    expect_true(kept > 0L && kept < 5L, info = paste(frac, kept))
    expect_identical(some$period_index, full$period_index[match(key(some), key(full))])
    expect_equal(some$period_start, full$period_start[match(key(some), key(full))])
  }
})

test_that("the scope filters decide which campaigns exist", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  d <- collect_periods(disposition_periods(p, campaign_ids = 2:3), c("phone", "campaign_id"))
  expect_setequal(d$campaign_id, 2:3)
  expect_identical(sort(unique(d$period_index)), 1:2)
  expect_identical(d$period_index, d$campaign_id - 1L)
  d <- collect_periods(disposition_periods(p, date_from = "2026-02-01"), c("phone", "campaign_id"))
  expect_false(anyNA(d$first_date))
  expect_true(all(d$first_date >= as.Date("2026-02-01")))
  expect_identical(nrow(d), 8L)
  # campaigns 1-3 now all start on 02-01: the tie goes to the lower id
  expect_identical(unique(d[order(d$campaign_id), c("campaign_id", "period_index")])$period_index,
                   1:4)
})

test_that("an empty scope gives zero rows with the same columns", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  empty <- dplyr::collect(disposition_periods(p, campaign_ids = 999L))
  expect_identical(nrow(empty), 0L)
  expect_identical(names(empty), names(dplyr::collect(disposition_periods(p))))
})

test_that("only the flags the dataset stores are returned", {
  skip_if_no_sequence()
  rows <- sequence_records()
  rows <- rows[setdiff(names(rows), c("web_complete", "refused", "ineligible", "terminated",
                                      "error"))]
  p <- write_sequence_parquet(rows)
  d <- collect_periods(disposition_periods(p), c("phone", "campaign_id"))
  expect_identical(names(d)[9:11], c("engaged", "opted_in", "completed"))
  expect_identical(names(d)[-(1:11)], periods_history_names)
  s <- as.data.frame(dplyr::collect(disposition_steps(p, columns = NULL)))
  s <- s[order(s$phone, s$campaign_id), ]
  expect_identical(d$label, s$label)
})

test_that("a campaign without a label is a period of its own", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  part <- collect_periods(disposition_periods(p, "project", labels = periods_labels()[1:3, ]),
                          c("phone", "project"))
  full <- collect_periods(disposition_periods(p, "project", labels = periods_labels()),
                          c("phone", "project"))
  missing <- part[part$phone == "2015550102" & is.na(part$project), ]
  expect_identical(nrow(missing), 1L)
  expect_identical(missing$label, "terminated")
  expect_identical(missing$period_index, 4L)
  a1 <- function(x) {
    x <- x[!is.na(x$project) & x$project == "a1", ]
    rownames(x) <- NULL
    x
  }
  expect_identical(a1(part), a1(full))
})

test_that("text campaign ids give the same labels and indexes", {
  skip_if_no_sequence()
  rows <- sequence_records()
  rows$campaign_id <- as.character(rows$campaign_id)
  txt <- collect_periods(disposition_periods(write_sequence_parquet(rows)),
                         c("phone", "campaign_id"))
  int <- collect_periods(disposition_periods(write_sequence_parquet()), c("phone", "campaign_id"))
  expect_type(txt$campaign_id, "character")
  expect_identical(txt$label, int$label)
  expect_identical(txt$period_index, int$period_index)
})

test_that("terminal = \"engaged\" folds an unsplit terminal back", {
  skip_if_no_sequence()
  d <- collect_periods(disposition_periods(write_sequence_parquet(), terminal = "engaged"),
                       c("phone", "campaign_id"))
  expect_identical(d$label[d$phone == "2015550102" & d$campaign_id == 4L], "engaged")
})

test_that("the arguments are validated", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  expect_error(disposition_periods(p, by = "nope"),
               "neither the dataset nor `labels` has: nope", class = "s160_error")
  expect_error(disposition_periods(p, by = "phone"), "cannot use phone", class = "s160_error")
  expect_error(disposition_periods(p, by = "label"),
               "neither the dataset nor `labels` has: label", class = "s160_error")
  expect_error(disposition_periods(p, by = "label",
                                   labels = data.frame(campaign_id = 1:4, label = "a")),
               "named like a stored or generated column: label", class = "s160_error")
  expect_error(disposition_periods(p, by = "engaged"), "cannot use engaged", class = "s160_error")
  expect_error(disposition_periods(p, by = "Period_Index"), "Period_Index", class = "s160_error")
  expect_error(disposition_periods(p, by = character(0)),
               "`by` must be a non-empty character vector", class = "s160_error")
  expect_error(disposition_periods(p, "n_sent",
                                   labels = data.frame(campaign_id = 1:4, n_sent = "a")),
               "named like a stored or generated column: n_sent", class = "s160_error")
  expect_error(disposition_periods(p, period = "day"), "should be one of")
  expect_error(disposition_periods(p, terminal = "x"), "should be one of")
  expect_error(disposition_periods(p, sample_frac = 2), "`sample_frac` must be a single number",
               class = "s160_error")
  expect_error(disposition_periods(p, undeliverable_codes = NA),
               "`undeliverable_codes` must be", class = "s160_error")
  expect_error(disposition_periods(sequence_records()),
               "must be the disposition Parquet path", class = "s160_error")
})

test_that("by campaign, the history agrees with disposition_steps()", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  d <- collect_periods(disposition_periods(p), c("phone", "campaign_id"))
  s <- as.data.frame(dplyr::collect(disposition_steps(p, columns = c("neighbors", "history"))))
  s <- s[order(s$phone, s$campaign_id), ]
  expect_identical(d$prior_periods, s$step - 1L)
  expect_identical(d$prior_completes, s$prior_completes)
  expect_identical(d$prior_replies, s$prior_replies)
  expect_identical(d$prev_label, s$prev_label)
  r <- d[d$phone == "2015550105", ]
  expect_identical(r$prior_refusals, c(0L, 1L))
  expect_identical(r$periods_since_last, c(NA, 1L))
  expect_type(r$days_since_last, "integer")
  expect_identical(r$days_since_last, c(NA, 31L))
})

test_that("with labels, earlier contact agrees with disposition_recontact()", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  d <- collect_periods(disposition_periods(p, "project", labels = periods_labels()),
                       c("phone", "project"))
  r <- collect_periods(disposition_recontact(p, "project", labels = periods_labels(),
                                             grain = "phone"), c("phone", "project"))
  expect_identical(d$prior_periods > 0L, r$contacted_before)
  expect_identical(d$n_sent, r$n_sent)
  expect_equal(d$first_date, r$first_date)
  expect_equal(d$last_date, r$last_date)
})

test_that("history follows period_index when periods overlap in time", {
  skip_if_no_sequence()
  rows <- rbind(.sequence_row("2015550201", 1L, "2026-01-01"),
                .sequence_row("2015550201", 2L, "2026-01-05"),
                .sequence_row("2015550202", 1L, "2026-01-10", engaged = 1L),
                .sequence_row("2015550202", 2L, "2026-01-05"))
  d <- collect_periods(disposition_periods(write_sequence_parquet(rows)),
                       c("phone", "campaign_id"))
  late <- d[d$phone == "2015550202" & d$campaign_id == 2L, ]
  expect_identical(late$prior_periods, 1L)          # disposition_steps() calls this step 1
  expect_identical(late$prev_label, "engaged")
  expect_identical(as.integer(late$days_since_last), -5L)
})

test_that("without the optional flags, prior_refusals is 0 on every row", {
  skip_if_no_sequence()
  rows <- sequence_records()
  rows <- rows[setdiff(names(rows), c("web_complete", "refused", "ineligible", "terminated",
                                      "error"))]
  d <- collect_periods(disposition_periods(write_sequence_parquet(rows)),
                       c("phone", "campaign_id"))
  expect_identical(d$prior_refusals, rep(0L, nrow(d)))
})

test_that("disposition_recontact() still accepts a `labels` column named `label`", {
  skip_if_no_sequence()
  labels <- data.frame(campaign_id = 1:4, label = c("a", "a", "b", "b"))
  d <- dplyr::collect(disposition_recontact(write_sequence_parquet(), "label", labels = labels))
  expect_identical(d$label[order(d$label)], c("a", "b"))
})

test_that("period = \"week\": Monday weeks, an index that counts empty weeks, merged campaigns", {
  skip_if_no_sequence()
  d <- collect_periods(disposition_periods(write_sequence_parquet(), period = "week"),
                       c("phone", "period_index"))
  expect_false("campaign_id" %in% names(d))
  expect_identical(nrow(d), 12L)
  one <- d[d$phone == "2015550102", ]
  expect_equal(one$period_start, as.Date(c("2025-12-29", "2026-01-12", "2026-01-26", "2026-02-23")))
  expect_identical(one$period_index, c(1L, 3L, 5L, 9L))
  expect_identical(one$periods_since_last, c(NA, 2L, 2L, 4L))
  two <- d[d$phone == "2015550103", ]                # two campaigns on one date
  expect_identical(c(nrow(two), two$n_sent), c(1L, 2L))
  expect_identical(two$label, "web_complete")
  none <- d[d$phone == "2015550104", ]               # a row with no date sorts first
  expect_identical(none$period_index, c(0L, 9L))
  expect_true(is.na(none$period_start[1]))
  expect_true(is.na(none$days_since_last[2]))
})

test_that("period = \"month\"", {
  skip_if_no_sequence()
  d <- collect_periods(disposition_periods(write_sequence_parquet(), period = "month"),
                       c("phone", "period_index"))
  expect_identical(nrow(d), 11L)
  jan <- d[d$phone == "2015550102" & d$period_index == 1L, ]
  expect_identical(jan$n_sent, 2L)
  expect_identical(jan$label, "undeliverable")
  expect_equal(jan$period_start, as.Date("2026-01-01"))
})

test_that("a calendar period rejects `by` and `labels`", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  expect_error(disposition_periods(p, by = "tracker_project", period = "week"),
               "`period` = \"week\".*`by`.*tracker_project", class = "s160_error")
  expect_error(disposition_periods(p, labels = periods_labels(), period = "month"),
               "`period` = \"month\".*`labels`", class = "s160_error")
})

test_that("the calendar index does not change under phones", {
  skip_if_no_sequence()
  d <- collect_periods(disposition_periods(write_sequence_parquet(), period = "week",
                                           phones = "2015550104"), "period_index")
  expect_identical(d$period_index, c(0L, 9L))
})

test_that("a calendar period with no dated row in scope is index 0, not an error", {
  skip_if_no_sequence()
  d <- dplyr::collect(disposition_periods(write_sequence_parquet(), period = "month",
                                          campaign_ids = 1L, phones = "2015550104"))
  expect_identical(nrow(d), 1L)
  expect_identical(d$period_index, 0L)
  expect_true(is.na(d$period_start))
  expect_s3_class(d$period_start, "Date")
})
