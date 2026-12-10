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
                           "prior_refused", "prior_terminated", "prior_ineligible",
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
  for (f in c("prior_refused", "prior_terminated", "prior_ineligible")) {
    expect_identical(d[[f]], s[[f]], info = f)
  }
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
  for (f in c("prior_refused", "prior_terminated", "prior_ineligible")) {
    expect_identical(d[[f]], rep(0L, nrow(d)), info = f)
  }
})

test_that("the flag counts follow the stored flag, whatever the label", {
  skip_if_no_sequence()
  # 0301 refuses and is terminated (label refused), then is terminated after a
  # reply (label terminated); campaigns 1 and 2 are one period, so the flags
  # of a period are its maximum
  rows <- rbind(.sequence_row("2015550301", 1L, "2026-01-01", engaged = 1L, refused = 1L,
                              terminated = 1L),
                .sequence_row("2015550301", 2L, "2026-01-02"),
                .sequence_row("2015550301", 3L, "2026-02-01", engaged = 1L, terminated = 1L),
                .sequence_row("2015550301", 4L, "2026-03-01"))
  labels <- data.frame(campaign_id = 1:4, wave = c("w1", "w1", "w2", "w3"))
  p <- write_sequence_parquet(rows)
  on.exit(unlink(p), add = TRUE)
  d <- collect_periods(disposition_periods(p, "wave", labels = labels),
                       c("phone", "wave"))
  expect_identical(d$label, c("refused", "terminated", "non_response"))
  expect_identical(d$prior_refusals, c(0L, 1L, 1L))
  expect_identical(d$prior_refused, c(0L, 1L, 1L))
  expect_identical(d$prior_terminated, c(0L, 1L, 2L))   # the refusal was terminated too
  expect_identical(d$prior_ineligible, c(0L, 0L, 0L))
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
  # an empty or missing `by` shows what was received, not an empty string
  expect_error(disposition_periods(p, by = NULL, period = "week"),
               "received by = NULL, labels NULL", class = "s160_error")
  expect_error(disposition_periods(p, by = character(0), period = "week"),
               "received by = character\\(0\\)", class = "s160_error")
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

# The opt-out list: 0101 two weeks into campaign 2; 0105 42 days after its last
# send; 0103 listed twice with a leading 1, earliest 02-03 (both its periods match).
periods_opt_outs <- function() {
  data.frame(phone = c("2015550101", "2015550105", "12015550103", "12015550103"),
             date_added = as.Date(c("2026-02-10", "2026-03-15", "2026-02-05", "2026-02-03")))
}

test_that("an opt-out marks one period inside the window", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  d <- collect_periods(disposition_periods(p, opt_outs = periods_opt_outs()),
                       c("phone", "campaign_id"))
  expect_identical(tail(names(d), 2L), c("opted_out", "opt_out_date"))
  expect_identical(d$opted_out[d$phone == "2015550101"], c(FALSE, TRUE, FALSE))
  expect_equal(unique(d$opt_out_date[d$phone == "2015550101"]), as.Date("2026-02-10"))
  expect_identical(d$opted_out[d$phone == "2015550105"], c(FALSE, FALSE))   # 42 days after
  expect_equal(unique(d$opt_out_date[d$phone == "2015550105"]), as.Date("2026-03-15"))
  three <- d[d$phone == "2015550103", ]              # listed twice, stored with a leading 1
  expect_equal(unique(three$opt_out_date), as.Date("2026-02-03"))
  expect_identical(three$opted_out, c(FALSE, TRUE))  # both match: the later period
  expect_identical(unique(d$opted_out[d$phone == "2015550102"]), FALSE)
  expect_true(all(is.na(d$opt_out_date[d$phone == "2015550102"])))
  plain <- collect_periods(disposition_periods(p), c("phone", "campaign_id"))
  expect_identical(d$label, plain$label)             # the label does not change
  expect_false("opted_out" %in% names(plain))
})

test_that("opt_out_window widens the match on both sides", {
  skip_if_no_sequence()
  d <- collect_periods(disposition_periods(write_sequence_parquet(), opt_outs = periods_opt_outs(),
                                           opt_out_window = c(21, 14)), c("phone", "campaign_id"))
  expect_identical(d$opted_out[d$phone == "2015550101"], c(FALSE, FALSE, TRUE))
  none <- collect_periods(disposition_periods(write_sequence_parquet(), opt_outs = periods_opt_outs(),
                                              opt_out_window = c(0, 0)), c("phone", "campaign_id"))
  expect_identical(sum(none$opted_out), 0L)
})

test_that("a Parquet list, a timestamp, a text date and a numeric phone give the same result", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  read <- function(opt_outs) {
    collect_periods(disposition_periods(p, opt_outs = opt_outs), c("phone", "campaign_id"))
  }
  by_date <- read(data.frame(phone = "2015550101", date_added = as.Date("2026-02-10")))
  stamp <- data.frame(phone = "2015550101",
                      date_added = as.POSIXct("2026-02-10 23:30:00", tz = "UTC"))
  path <- tempfile(fileext = ".parquet")
  on.exit(unlink(path), add = TRUE)
  nanoparquet::write_parquet(stamp, path)
  from_path <- read(path)
  expect_equal(unique(from_path$opt_out_date[from_path$phone == "2015550101"]),
               as.Date("2026-02-10"))
  expect_identical(from_path, by_date)
  expect_identical(read(stamp), by_date)
  expect_identical(read(data.frame(phone = 2015550101, date_added = "2026-02-10")), by_date)
  expect_identical(read(data.frame(phone = "2015550101", date_added = factor("2026-02-10"))),
                   by_date)
  expect_s3_class(by_date$opt_out_date, "Date")
  expect_type(by_date$opted_out, "logical")
})

test_that("a timestamp floors to its UTC date, before 1970 and at nanoseconds too", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  dates <- function(opt_outs) {
    d <- collect_periods(disposition_periods(p, opt_outs = opt_outs), c("phone", "campaign_id"))
    d <- unique(d[!is.na(d$opt_out_date), c("phone", "opt_out_date")])
    d$opt_out_date[order(d$phone)]
  }
  half <- as.POSIXct("1969-12-31 23:59:59", tz = "UTC") + 0.5
  expect_equal(dates(data.frame(phone = c("2015550101", "2015550102"),
                                date_added = c(half, as.POSIXct("1965-03-01 12:00:00", tz = "UTC")))),
               as.Date(c("1969-12-31", "1965-03-01")))
  path <- tempfile(fileext = ".parquet")
  on.exit(unlink(path), add = TRUE)
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, sprintf(paste0(
    "COPY (SELECT * FROM (VALUES ('2015550101', TIMESTAMP_NS '1969-12-31 23:59:59.999999999'), ",
    "('2015550102', TIMESTAMP_NS '2026-02-10 23:59:59.999999999')) AS t(phone, date_added)) ",
    "TO '%s' (FORMAT parquet)"), path))
  expect_equal(dates(path), as.Date(c("1969-12-31", "2026-02-10")))
})

test_that("a list that matches no number, or an empty one, adds the columns all FALSE", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  plain <- collect_periods(disposition_periods(p), c("phone", "campaign_id"))
  lists <- list(data.frame(phone = "2015559999", date_added = as.Date("2026-02-10")),
                data.frame(phone = character(0), date_added = as.Date(character(0))))
  for (opt_outs in lists) {
    d <- collect_periods(disposition_periods(p, opt_outs = opt_outs), c("phone", "campaign_id"))
    expect_identical(tail(names(d), 2L), c("opted_out", "opt_out_date"))
    expect_identical(d$opted_out, rep(FALSE, nrow(plain)))
    expect_true(all(is.na(d$opt_out_date)))
    expect_s3_class(d$opt_out_date, "Date")
    expect_identical(d[names(plain)], plain)
  }
})

test_that("with a calendar period, a row with no date is never the opted-out one", {
  skip_if_no_sequence()
  d <- collect_periods(disposition_periods(write_sequence_parquet(), period = "week",
                                           opt_outs = data.frame(phone = "2015550104",
                                                                 date_added = as.Date("2026-03-05"))),
                       c("phone", "period_index"))
  four <- d[d$phone == "2015550104", ]
  expect_identical(four$period_index, c(0L, 9L))
  expect_identical(four$opted_out, c(FALSE, TRUE))
  expect_equal(four$opt_out_date, as.Date(c("2026-03-05", "2026-03-05")))
})

test_that("the opt-out arguments are validated", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  expect_error(disposition_periods(p, opt_outs = 1),
               "`opt_outs` must be an opt-out Parquet path .*, not 1\\.", class = "s160_error")
  expect_error(disposition_periods(p, opt_outs = "no-such-opt-outs.parquet"),
               "`opt_outs` file not found: no-such-opt-outs.parquet", class = "s160_error")
  expect_error(disposition_periods(p, opt_outs = data.frame(phone = "2015550101")),
               "`opt_outs` is missing column\\(s\\): date_added \\(it has 1: phone\\)",
               class = "s160_error")
  expect_error(disposition_periods(p, opt_outs = data.frame(x = 1)),
               "`opt_outs` is missing column\\(s\\): phone, date_added \\(it has 1: x\\)",
               class = "s160_error")
  no_date <- tempfile(fileext = ".parquet")
  on.exit(unlink(no_date), add = TRUE)
  nanoparquet::write_parquet(data.frame(phone = "2015550101", added = 1L), no_date)
  expect_error(disposition_periods(p, opt_outs = no_date),
               "missing column\\(s\\): date_added \\(it has 2: phone, added\\)", class = "s160_error")
  dir <- file.path(tempfile(), "list[1]")
  dir.create(dir, recursive = TRUE)
  on.exit(unlink(dirname(dir), recursive = TRUE), add = TRUE)
  nanoparquet::write_parquet(periods_opt_outs(), file.path(dir, "o.parquet"))
  expect_error(disposition_periods(p, opt_outs = file.path(dir, "o.parquet")),
               "`opt_outs` must resolve to a literal file path", class = "s160_error")
  expect_error(disposition_periods(p, opt_outs = periods_opt_outs(), opt_out_window = c(-1, 14)),
               "`opt_out_window` must be two whole non-negative numbers.*, not c\\(-1, 14\\)",
               class = "s160_error")
  expect_error(disposition_periods(p, opt_outs = periods_opt_outs(), opt_out_window = 7),
               "`opt_out_window` must be two whole non-negative numbers.*, not 7\\.",
               class = "s160_error")
  expect_error(disposition_periods(p, opt_outs = periods_opt_outs(), opt_out_window = c(0, 1.5)),
               "`opt_out_window` must be two whole", class = "s160_error")
  expect_error(disposition_periods(p, opt_outs = periods_opt_outs(), opt_out_window = c("0", "7")),
               "`opt_out_window` must be two whole.*, not a character vector of length 2",
               class = "s160_error")
  expect_error(disposition_periods(p, opt_out_window = c(0, 7)),
               "`opt_out_window` applies only with `opt_outs`.*c\\(0, 7\\)", class = "s160_error")
  # the default, written as integers, is the default
  expect_false("opted_out" %in% names(dplyr::collect(disposition_periods(p, opt_out_window = c(0L, 14L)))))
})

test_that("a stored period_start column does not change the result", {
  skip_if_no_sequence()
  rows <- sequence_records()
  rows$period_start <- as.Date("2000-01-01")
  stored <- write_sequence_parquet(rows)
  plain <- write_sequence_parquet()
  read <- function(p, period, keys) collect_periods(disposition_periods(p, period = period), keys)
  expect_identical(read(stored, "week", c("phone", "period_index")),
                   read(plain, "week", c("phone", "period_index")))
  expect_identical(read(stored, "group", c("phone", "campaign_id")),
                   read(plain, "group", c("phone", "campaign_id")))
})

test_that("a group period whose rows all lack a date has no start and sorts first", {
  skip_if_no_sequence()
  rows <- rbind(sequence_records(), .sequence_row("2015550104", 5L, NA))
  d <- collect_periods(disposition_periods(write_sequence_parquet(rows)),
                       c("phone", "campaign_id"))
  five <- d[d$campaign_id == 5L, ]
  expect_identical(five$period_index, 1L)
  expect_true(is.na(five$period_start))
  dated <- d[d$campaign_id != 5L, ]
  expect_identical(dated$period_index, dated$campaign_id + 1L)
})

test_that("`by` on two columns: one period per combination", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  labels <- data.frame(campaign_id = 1:4, project = c("a", "b", "a", "b"),
                       wave = c("1", "1", "2", "2"))
  d <- collect_periods(disposition_periods(p, c("project", "wave"), labels = labels),
                       c("phone", "period_index"))
  by_campaign <- collect_periods(disposition_periods(p), c("phone", "period_index"))
  expect_identical(names(d)[1:4], c("phone", "project", "wave", "period_index"))
  campaign <- by_campaign$campaign_id
  expect_identical(d$project, labels$project[campaign])
  expect_identical(d$wave, labels$wave[campaign])
  expect_identical(d[-(2:3)], by_campaign[-2])
})

test_that("an opt-out exactly on a window edge matches, one day past it does not", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  marked <- function(phone, date, window = c(0, 14)) {
    d <- collect_periods(disposition_periods(p, opt_outs = data.frame(phone = phone,
                                                                      date_added = as.Date(date)),
                                             opt_out_window = window),
                         c("phone", "campaign_id"))
    d$campaign_id[d$phone == phone & d$opted_out]
  }
  expect_identical(marked("2015550101", "2026-02-01", c(0, 0)), 2L)       # the send day
  expect_identical(marked("2015550105", "2026-02-15"), 2L)                # last_date + 14
  expect_identical(marked("2015550105", "2026-02-16"), integer(0))        # last_date + 15
  expect_identical(marked("2015550101", "2026-02-08", c(21, 0)), 3L)      # first_date - 21
  expect_identical(marked("2015550101", "2026-02-07", c(21, 0)), integer(0))
})

test_that("a date_added that is not a date, a timestamp or text is rejected", {
  skip_if_no_sequence()
  expect_error(disposition_periods(write_sequence_parquet(),
                                   opt_outs = data.frame(phone = "2015550101",
                                                         date_added = 20260210)),
               "`date_added` must be a date, a timestamp or text.*DOUBLE", class = "s160_error")
})

test_that("a list whose dates cannot be read is an error; one unreadable entry is dropped", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  expect_error(disposition_periods(p, opt_outs = data.frame(phone = c("2015550101", "2015550105"),
                                                            date_added = c("02/10/2026", "x"))),
               "2 entries .*none can be read as a date.*YYYY-MM-DD", class = "s160_error")
  expect_error(disposition_periods(p, opt_outs = data.frame(phone = "2015550101",
                                                            date_added = c("02/10/2026", NA))),
               "has 1 entry with a `date_added`", class = "s160_error")
  read <- function(opt_outs) {
    collect_periods(disposition_periods(p, opt_outs = opt_outs), c("phone", "campaign_id"))
  }
  mixed <- read(data.frame(phone = c("2015550101", "2015550105"),
                           date_added = c("2026-02-10", "02/01/2026")))
  expect_identical(mixed, read(data.frame(phone = "2015550101", date_added = "2026-02-10")))
  expect_identical(sum(mixed$opted_out), 1L)
  plain <- collect_periods(disposition_periods(p), c("phone", "campaign_id"))
  for (opt_outs in list(data.frame(phone = character(0), date_added = character(0)),
                        data.frame(phone = "2015550101", date_added = as.Date(NA)),
                        data.frame(phone = "2015550101", date_added = NA_character_))) {
    d <- read(opt_outs)
    expect_identical(d$opted_out, rep(FALSE, nrow(plain)))
    expect_true(all(is.na(d$opt_out_date)))
  }
})

test_that("a directory is not an opt-out list", {
  skip_if_no_sequence()
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  nanoparquet::write_parquet(periods_opt_outs(), file.path(dir, "o.parquet"))
  expect_error(disposition_periods(write_sequence_parquet(), opt_outs = dir),
               "`opt_outs` is a directory", class = "s160_error")
})

# A plain-R reference for disposition_periods(period = "group"): the row labels
# come from disposition_steps(); everything else (period order, the reduction to
# one row per number and period, the history) is computed here, independently of
# the SQL.
periods_reference <- function(path, labels, by) {
  s <- as.data.frame(dplyr::collect(disposition_steps(path, columns = NULL)))
  s[[by]] <- labels[[by]][match(s$campaign_id, labels$campaign_id)]
  keys <- unique(s[[by]])
  start <- vapply(keys, function(k) {
    d <- s$disposition_date[s[[by]] %in% k]
    if (all(is.na(d))) NA_real_ else as.numeric(min(d, na.rm = TRUE))
  }, numeric(1))
  ord <- order(is.na(start) == FALSE, start, keys, method = "radix")
  index <- match(keys, keys[ord])
  s$period_index <- index[match(s[[by]], keys)]
  rank <- match(s$label, names(.DISPOSITION_PATH_CODES))
  cells <- lapply(split(seq_len(nrow(s)), list(s$phone, s$period_index), drop = TRUE), function(i) {
    flag <- function(f) {
      v <- s[[f]][i]
      if (all(is.na(v))) NA_integer_ else as.integer(max(v, na.rm = TRUE))
    }
    dates <- s$disposition_date[i]
    data.frame(phone = s$phone[i[1]], period_index = s$period_index[i[1]],
               first_date = if (all(is.na(dates))) as.Date(NA) else min(dates, na.rm = TRUE),
               last_date = if (all(is.na(dates))) as.Date(NA) else max(dates, na.rm = TRUE),
               n_sent = length(i), rank = max(rank[i]),
               refused = flag("refused"), terminated = flag("terminated"),
               ineligible = flag("ineligible"))
  })
  d <- do.call(rbind, cells)
  d <- d[order(d$phone, d$period_index), ]
  out <- lapply(split(d, d$phone), function(x) {
    before <- function(v) c(0L, cumsum(as.integer(v))[-nrow(x)])
    x$label <- names(.DISPOSITION_PATH_CODES)[x$rank]
    x$prior_periods <- seq_len(nrow(x)) - 1L
    x$prior_completes <- before(x$rank >= match("completed", names(.DISPOSITION_PATH_CODES)))
    x$prior_replies <- before(x$rank >= match("engaged", names(.DISPOSITION_PATH_CODES)))
    x$prior_refusals <- before(x$rank == match("refused", names(.DISPOSITION_PATH_CODES)))
    for (f in c("refused", "terminated", "ineligible")) {
      x[[paste0("prior_", f)]] <- before(x[[f]] %in% 1L)
    }
    x$prev_label <- c(NA, x$label[-nrow(x)])
    x$periods_since_last <- c(NA, diff(x$period_index))
    x$days_since_last <- c(NA, as.integer(x$first_date[-1] - x$last_date[-nrow(x)]))
    x
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

test_that("on random data, every column agrees with a plain-R reference", {
  skip_if_no_sequence()
  withr::local_seed(20261210)
  n <- 400L
  flag <- function(p) rbinom(n, 1L, p)
  rows <- .sequence_row(sprintf("20155503%02d", sample(0:39, n, replace = TRUE)),
                        sample(1:12, n, replace = TRUE),
                        as.Date("2026-01-01") + sample(c(0:120, NA), n, replace = TRUE),
                        engaged = flag(0.4), opted_in = flag(0.2), completed = flag(0.1),
                        refused = flag(0.1), ineligible = flag(0.05), terminated = flag(0.2),
                        error = sample(c(NA, NA, NA, "4720", "4740"), n, replace = TRUE))
  rows <- rows[!duplicated(rows[c("phone", "campaign_id")]), ]
  path <- write_sequence_parquet(rows)
  on.exit(unlink(path), add = TRUE)
  waves <- data.frame(campaign_id = 1:12,
                      wave = sprintf("w%02d", c(1, 1, 2, 3, 3, 3, 4, 5, 5, 6, 7, 7)))
  cases <- list(
    campaign = list(got = disposition_periods(path),
                    want = periods_reference(path, data.frame(campaign_id = 1:12, key = 1:12),
                                             "key")),
    wave = list(got = disposition_periods(path, "wave", labels = waves),
                want = periods_reference(path, waves, "wave")))
  for (case in names(cases)) {
    got <- collect_periods(cases[[case]]$got, c("phone", "period_index"))
    want <- cases[[case]]$want
    # the random rows reach the edge cases: undated rows, overlapping periods
    # (a negative gap) and, by wave, several sends in one period
    expect_true(anyNA(want$first_date) && any(want$days_since_last < 0L, na.rm = TRUE),
                info = case)
    expect_identical(any(want$n_sent > 1L), case == "wave")
    expect_identical(nrow(got), nrow(want), info = case)
    for (col in c("phone", "period_index", "first_date", "last_date", "n_sent", "label",
                  periods_history_names)) {
      expect_equal(got[[col]], want[[col]], info = paste(case, col), ignore_attr = TRUE)
    }
  }
})

test_that("phones and sample_frac keep a number's opt-out match unchanged", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  full <- collect_periods(disposition_periods(p, opt_outs = periods_opt_outs()),
                          c("phone", "campaign_id"))
  one <- collect_periods(disposition_periods(p, opt_outs = periods_opt_outs(),
                                             phones = "2015550101"), c("phone", "campaign_id"))
  expect_identical(one$opted_out, full$opted_out[full$phone == "2015550101"])
  expect_equal(one$opt_out_date, full$opt_out_date[full$phone == "2015550101"])
  all_frac <- collect_periods(disposition_periods(p, opt_outs = periods_opt_outs(),
                                                  sample_frac = 1), c("phone", "campaign_id"))
  expect_identical(all_frac$opted_out, full$opted_out)
})

test_that("a period of several campaigns matches from its first send to its last", {
  skip_if_no_sequence()
  # wave w1 sends on 01-01 and 02-01: an opt-out on 01-20 is 19 days after the
  # first send (outside a one-campaign window) but inside the wave's
  rows <- rbind(.sequence_row("2015550401", 1L, "2026-01-01"),
                .sequence_row("2015550401", 2L, "2026-02-01"),
                .sequence_row("2015550401", 3L, "2026-04-01"))
  waves <- data.frame(campaign_id = 1:3, wave = c("w1", "w1", "w2"))
  opt <- data.frame(phone = "2015550401", date_added = as.Date("2026-01-20"))
  p <- write_sequence_parquet(rows)
  on.exit(unlink(p), add = TRUE)
  by_wave <- collect_periods(disposition_periods(p, "wave", labels = waves, opt_outs = opt),
                             c("phone", "wave"))
  expect_identical(by_wave$opted_out, c(TRUE, FALSE))
  by_campaign <- collect_periods(disposition_periods(p, opt_outs = opt),
                                 c("phone", "campaign_id"))
  expect_identical(by_campaign$opted_out, c(FALSE, FALSE, FALSE))
})

test_that("calendar indexes: months across a year, a Sunday ends its week, the scope's first unit is 1", {
  skip_if_no_sequence()
  rows <- rbind(.sequence_row("2015550501", 1L, "2025-11-30"),            # a Sunday
                .sequence_row("2015550501", 2L, "2025-12-01"),            # the Monday after
                .sequence_row("2015550501", 3L, "2026-02-14", engaged = 1L),
                .sequence_row("2015550502", 4L, "2026-02-28"))
  p <- write_sequence_parquet(rows)
  on.exit(unlink(p), add = TRUE)
  month <- collect_periods(disposition_periods(p, period = "month"), c("phone", "period_index"))
  one <- month[month$phone == "2015550501", ]
  expect_equal(one$period_start, as.Date(c("2025-11-01", "2025-12-01", "2026-02-01")))
  expect_identical(one$period_index, c(1L, 2L, 4L))                       # January counts, empty
  expect_identical(one$periods_since_last, c(NA, 1L, 2L))
  expect_identical(one$days_since_last, c(NA, 1L, 75L))
  week <- collect_periods(disposition_periods(p, period = "week"), c("phone", "period_index"))
  expect_equal(week$period_start[week$phone == "2015550501"][1:2],
               as.Date(c("2025-11-24", "2025-12-01")))
  scoped <- collect_periods(disposition_periods(p, period = "month", date_from = "2026-01-01"),
                            c("phone", "period_index"))
  expect_identical(scoped$period_index, c(1L, 1L))                        # February is now 1
  expect_identical(scoped$prior_periods, c(0L, 0L))
})

test_that("period = \"month\" equals `by` on a stored month column, but for the index", {
  skip_if_no_sequence()
  withr::local_seed(20261211)
  n <- 300L
  rows <- .sequence_row(sprintf("20155506%02d", sample(0:29, n, replace = TRUE)),
                        sample(1:10, n, replace = TRUE),
                        as.Date("2025-11-01") + sample(0:150, n, replace = TRUE),
                        engaged = rbinom(n, 1L, 0.4), completed = rbinom(n, 1L, 0.1),
                        refused = rbinom(n, 1L, 0.1), terminated = rbinom(n, 1L, 0.2))
  rows <- rows[!duplicated(rows[c("phone", "campaign_id")]), ]
  rows$disposition_date[1:3] <- NA
  rows$send_month <- format(rows$disposition_date, "%Y-%m")
  p <- write_sequence_parquet(rows)
  on.exit(unlink(p), add = TRUE)
  cal <- collect_periods(disposition_periods(p, period = "month"), c("phone", "period_index"))
  grp <- collect_periods(disposition_periods(p, "send_month"), c("phone", "period_index"))
  expect_identical(nrow(cal), nrow(grp))
  expect_identical(sum(cal$n_sent), nrow(rows))
  expect_true(any(cal$period_index == 0L))                      # undated rows are reached
  same <- c("phone", "first_date", "last_date", "n_sent", "label", "prior_periods",
            "prior_completes", "prior_replies", "prior_refusals", "prior_refused",
            "prior_terminated", "prior_ineligible", "prev_label", "days_since_last")
  for (col in same) expect_equal(cal[[col]], grp[[col]], info = col)
  # the calendar index counts empty months; the group index only months with a row
  expect_equal(cal$period_start, as.Date(ifelse(is.na(grp$send_month), NA,
                                                paste0(grp$send_month, "-01"))))
  expect_true(all(cal$periods_since_last >= grp$periods_since_last, na.rm = TRUE))
})
