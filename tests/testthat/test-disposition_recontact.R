# disposition_recontact(): per group of campaigns, the numbers another group had
# contacted earlier. Fixtures: sequence_records() (helper-sequence.R) -- five
# phones over campaigns 1-4; campaign 1 is every phone's first.

# Collect a lazy recontact table into a base data frame sorted by its keys.
collect_recontact <- function(tbl, keys) {
  d <- as.data.frame(dplyr::collect(tbl))
  d <- d[do.call(order, c(unname(as.list(d[keys])), list(method = "radix"))), , drop = FALSE]
  rownames(d) <- NULL
  d
}

# One row per campaign: two projects of client A, one project of two campaigns
# whose second campaign has no client.
recontact_labels <- function() {
  data.frame(campaign_id = 1:4, project = c("a1", "a2", "b", "b"),
             client = c("A", "A", "B", NA), stringsAsFactors = FALSE)
}

test_that("by campaign: numbers, sends and the numbers an earlier campaign contacted", {
  skip_if_no_sequence()
  d <- collect_recontact(disposition_recontact(write_sequence_parquet()), "campaign_id")
  expect_named(d, c("campaign_id", "first_date", "last_date", "campaigns", "n_sent", "n_phones",
                    "n_contacted_before", "contacted_before_rate"))
  expect_identical(d$campaign_id, 1:4)
  expect_equal(d$first_date, as.Date(c("2026-01-01", "2026-01-15", "2026-02-01", "2026-03-01")))
  expect_equal(d$last_date, as.Date(c("2026-02-01", "2026-02-01", "2026-03-01", "2026-03-01")))
  expect_identical(d$campaigns, rep(1L, 4L))
  expect_identical(d$n_sent, c(5L, 4L, 3L, 1L))
  expect_identical(d$n_phones, c(5L, 4L, 3L, 1L))
  expect_identical(d$n_contacted_before, c(0L, 4L, 3L, 1L))
  expect_equal(d$contacted_before_rate, c(0, 1, 1, 1))
})

test_that("by campaign, a number is contacted before exactly when the send is not its step 1", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  pairs <- collect_recontact(disposition_recontact(p, grain = "phone"), c("phone", "campaign_id"))
  steps <- as.data.frame(dplyr::collect(disposition_steps(p, columns = NULL)))
  steps <- steps[order(steps$phone, steps$campaign_id), ]
  expect_identical(pairs$phone, steps$phone)
  expect_identical(pairs$contacted_before, steps$step > 1L)
  expect_identical(pairs$n_sent, rep(1L, nrow(pairs)))
})

test_that("labels group campaigns; `within` counts earlier groups with the same value", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  d <- collect_recontact(disposition_recontact(p, "project", within = "client",
                                               labels = recontact_labels()), "project")
  expect_named(d, c("project", "first_date", "last_date", "campaigns", "n_sent", "n_phones",
                    "n_contacted_before", "n_before_same_client", "contacted_before_rate"))
  expect_identical(d$project, c("a1", "a2", "b"))
  # project b: phone 0102 has campaigns 3 and 4 -- two sends, one number
  expect_identical(d$campaigns, c(1L, 1L, 2L))
  expect_identical(d$n_sent, c(5L, 4L, 4L))
  expect_identical(d$n_phones, c(5L, 4L, 3L))
  expect_identical(d$n_contacted_before, c(0L, 4L, 3L))
  # a2 follows a1 of the same client; b's numbers came from client A only
  expect_identical(d$n_before_same_client, c(0L, 4L, 0L))
  # every send is a first send, a repeat within the group, or a first send of
  # the group to a number another group contacted
  expect_identical(sum(d$n_phones - d$n_contacted_before) + sum(d$n_sent - d$n_phones) +
                     sum(d$n_contacted_before), nrow(sequence_records()))
})

test_that("grain = \"phone\" gives one row per number and group with the flags", {
  skip_if_no_sequence()
  d <- collect_recontact(disposition_recontact(write_sequence_parquet(), "project",
                                               within = "client", labels = recontact_labels(),
                                               grain = "phone"), c("phone", "project"))
  expect_named(d, c("phone", "project", "first_date", "last_date", "n_sent", "contacted_before",
                    "before_same_client"))
  expect_identical(nrow(d), 12L)
  one <- d[d$phone == "2015550102", ]
  expect_identical(one$project, c("a1", "a2", "b"))
  expect_identical(one$n_sent, c(1L, 1L, 2L))
  expect_equal(one$first_date, as.Date(c("2026-01-01", "2026-01-15", "2026-02-01")))
  expect_equal(one$last_date, as.Date(c("2026-01-01", "2026-01-15", "2026-03-01")))
  expect_identical(one$contacted_before, c(FALSE, TRUE, TRUE))
  expect_identical(one$before_same_client, c(FALSE, TRUE, FALSE))
  # a stored 11-digit phone is normalized; two campaigns on one date order by id
  same_day <- d[d$phone == "2015550103", ]
  expect_identical(same_day$contacted_before, c(FALSE, TRUE))
})

test_that("a missing label is one group; a missing `within` value never matches", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  labels <- data.frame(campaign_id = c(1, 3), project = c("a", "c"), client = c("A", "A"))
  d <- collect_recontact(disposition_recontact(p, "project", within = "client", labels = labels),
                         "project")
  # campaigns 2 and 4 have no row in `labels`: they form the NA group
  expect_identical(d$project, c("a", "c", NA))
  expect_identical(d$campaigns, c(1L, 1L, 2L))
  expect_identical(d$n_sent, c(5L, 3L, 5L))
  expect_identical(d$n_phones, c(5L, 3L, 4L))
  expect_identical(d$n_contacted_before, c(0L, 3L, 4L))
  expect_identical(d$n_before_same_client, c(0L, 3L, 0L))
})

test_that("stored columns work for `by` and `within`, and several `within` columns stack", {
  skip_if_no_sequence()
  rows <- sequence_records()
  rows$tracker_client <- ifelse(rows$campaign_id <= 2L, "A", "B")
  rows$tracker_project <- paste0("p", rows$campaign_id)
  p <- write_sequence_parquet(rows)
  labels <- data.frame(campaign_id = 1:4, series = c("s", "s", "t", "t"))
  d <- collect_recontact(
    disposition_recontact(p, c("tracker_client", "tracker_project"),
                          within = c("tracker_client", "series"), labels = labels),
    "tracker_project")
  expect_named(d, c("tracker_client", "tracker_project", "first_date", "last_date", "campaigns", "n_sent",
                    "n_phones", "n_contacted_before", "n_before_same_tracker_client",
                    "n_before_same_series", "contacted_before_rate"))
  expect_identical(d$tracker_client, c("A", "A", "B", "B"))
  expect_identical(d$n_contacted_before, c(0L, 4L, 3L, 1L))
  expect_identical(d$n_before_same_tracker_client, c(0L, 4L, 0L, 1L))
  expect_identical(d$n_before_same_series, d$n_before_same_tracker_client)
  # `within` equal to `by`: no earlier group shares the value
  same <- collect_recontact(disposition_recontact(p, "tracker_project",
                                                  within = "tracker_project"), "tracker_project")
  expect_identical(same$n_before_same_tracker_project, rep(0L, 4L))
})

test_that("a `within` column with several values in a group takes the first send's", {
  skip_if_no_sequence()
  # one number: campaign 1 (client A), then project b = campaigns 2 (client B)
  # and 3 (client A). Its first send in b is campaign 2, so b reads as client B.
  rows <- rbind(.sequence_row("2015550101", 1L, "2026-01-01"),
                .sequence_row("2015550101", 2L, "2026-02-01"),
                .sequence_row("2015550101", 3L, "2026-03-01"))
  labels <- data.frame(campaign_id = 1:3, project = c("a", "b", "b"), client = c("A", "B", "A"))
  d <- collect_recontact(disposition_recontact(write_sequence_parquet(rows), "project",
                                               within = "client", labels = labels), "project")
  expect_identical(d$n_contacted_before, c(0L, 1L))
  expect_identical(d$n_before_same_client, c(0L, 0L))
  # a missing value on the first send stays missing: b does not take campaign 3's A
  labels$client <- c("A", NA, "A")
  d <- collect_recontact(disposition_recontact(write_sequence_parquet(rows), "project",
                                               within = "client", labels = labels), "project")
  expect_identical(d$n_before_same_client, c(0L, 0L))
})

test_that("the scope filters decide which campaigns exist", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  # from February on, a number's first February campaign is its first of all
  d <- collect_recontact(disposition_recontact(p, date_from = "2026-02-01"), "campaign_id")
  expect_identical(d$campaign_id, c(1L, 2L, 3L, 4L))
  expect_identical(d$n_phones, c(1L, 3L, 3L, 1L))
  expect_identical(d$n_contacted_before, c(0L, 1L, 1L, 1L))
  d <- collect_recontact(disposition_recontact(p, campaign_ids = 2:3, date_to = "2026-03-01"),
                         "campaign_id")
  expect_identical(d$campaign_id, 2:3)
  expect_identical(d$n_contacted_before, c(0L, 2L))
  d <- collect_recontact(disposition_recontact(p, phones = "(201) 555-0101", sample_frac = 1),
                         "campaign_id")
  expect_identical(d$n_phones, c(1L, 1L, 1L))
  expect_identical(nrow(dplyr::collect(disposition_recontact(p, phones = character(0)))), 0L)
})

test_that("a `labels` column that `by` / `within` do not name is not read", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  labels <- recontact_labels()
  expected <- collect_recontact(disposition_recontact(p, "project", labels = labels), "project")
  labels$notes <- I(replicate(4L, list(1:2), simplify = FALSE))
  expect_identical(collect_recontact(disposition_recontact(p, "project", labels = labels),
                                     "project"), expected)
  # no label column named: the stored columns alone
  expect_identical(collect_recontact(disposition_recontact(p, labels = labels), "campaign_id"),
                   collect_recontact(disposition_recontact(p), "campaign_id"))
})

test_that("text campaign ids join `labels` as text", {
  skip_if_no_sequence()
  rows <- sequence_records()
  rows$campaign_id <- as.character(rows$campaign_id)
  labels <- recontact_labels()
  d <- collect_recontact(disposition_recontact(write_sequence_parquet(rows), "project",
                                               labels = labels), "project")
  expect_identical(d$project, c("a1", "a2", "b"))
  expect_identical(d$n_contacted_before, c(0L, 4L, 3L))
})

test_that("text campaign ids join numeric `labels` ids of 100,000 and above", {
  skip_if_no_sequence()
  # as.character(1e5) is "1e+05": a double id must still read as "100000"
  rows <- sequence_records()
  rows$campaign_id <- as.character(rows$campaign_id * 100000L)
  expected <- c(0L, 4L, 3L)
  for (id in list(1:4 * 1e5, 1:4 * 100000L, as.character(1:4 * 100000L),
                  factor(1:4 * 100000L))) {
    labels <- recontact_labels()
    labels$campaign_id <- id
    d <- collect_recontact(disposition_recontact(write_sequence_parquet(rows), "project",
                                                 labels = labels), "project")
    expect_identical(d$project, c("a1", "a2", "b"))
    expect_identical(d$n_contacted_before, expected)
  }
})

test_that("numeric `labels` ids join a text id as R spells it, a zero and an id over 2^53", {
  skip_if_no_sequence()
  rows <- sequence_records()
  # in the text order of campaigns 1 to 4, which decides same-date sends
  stored <- c("0", "10000000000000000", "1e+05", "400000")
  rows$campaign_id <- stored[rows$campaign_id]
  labels <- recontact_labels()
  for (id in list(c(-0, 1e16, 1e5, 4e5), I(c(0, 1e16, 1e5, 4e5)))) {
    labels$campaign_id <- id
    d <- collect_recontact(disposition_recontact(write_sequence_parquet(rows), "project",
                                                 labels = labels), "project")
    expect_identical(d$project, c("a1", "a2", "b"))
    expect_identical(d$campaigns, c(1L, 1L, 2L))
    expect_identical(d$n_contacted_before, c(0L, 4L, 3L))
  }
  # R spells 1e16 and 1e16 + 2 alike ("1e+16"): only 1e16 takes that stored id
  labels$campaign_id <- c(0, 1e16, 1e16 + 2, 4e5)
  rows$campaign_id[rows$campaign_id == "10000000000000000"] <- "1e+16"
  d <- collect_recontact(disposition_recontact(write_sequence_parquet(rows), "project",
                                               labels = labels), "project")
  expect_identical(sum(d$n_sent), nrow(rows))
  expect_identical(d$project, c("a1", "a2", "b", NA))
  expect_identical(d$campaigns, rep(1L, 4L))
  # a classed double keeps its own text
  expect_identical(.disposition_id_text(as.Date("2026-01-01")), "2026-01-01")
})

test_that("`by` and `within` are validated", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  expect_error(disposition_recontact(p, by = character(0)),
               "`by` must be a non-empty character vector of column name", class = "s160_error")
  expect_error(disposition_recontact(p, within = 1L),
               "`within` must be a non-empty character vector", class = "s160_error")
  # a repeated name counts once, as in disposition_funnel()
  expect_named(dplyr::collect(disposition_recontact(p, by = c("campaign_id", "campaign_id"),
                                                    within = c("survey_mode", "survey_mode"))),
               c("campaign_id", "first_date", "last_date", "campaigns", "n_sent", "n_phones",
                 "n_contacted_before", "n_before_same_survey_mode", "contacted_before_rate"))
  expect_error(disposition_recontact(p, by = "project"),
               "neither the dataset nor `labels` has: project", class = "s160_error")
  expect_error(disposition_recontact(p, by = "phone"),
               "cannot use phone", class = "s160_error")
  rows <- sequence_records()
  rows$before_same_survey_mode <- 1L
  expect_error(disposition_recontact(write_sequence_parquet(rows), by = "before_same_survey_mode"),
               "cannot use before_same_survey_mode", class = "s160_error")
  # a stored name that differs from a generated one only by case
  rows$N_Phones <- 1L
  expect_error(disposition_recontact(write_sequence_parquet(rows), by = "N_Phones"),
               "cannot use N_Phones", class = "s160_error")
  expect_error(disposition_recontact(p, grain = "campaign"), "should be one of")
  expect_error(disposition_recontact(sequence_records()),
               "must be the disposition Parquet path", class = "s160_error")
})

test_that("`labels` is validated", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  expect_error(disposition_recontact(p, "project", labels = "x"),
               "`labels` must be a data frame with a `campaign_id` column.*not \"x\"",
               class = "s160_error")
  expect_error(disposition_recontact(p, "project", labels = data.frame(id = 1, project = "a")),
               "`labels` must be a data frame.*`labels` has 2 column", class = "s160_error")
  expect_error(disposition_recontact(p, "project", labels = data.frame(campaign_id = 1)),
               "at least one label column", class = "s160_error")
  expect_error(disposition_recontact(p, "survey_mode",
                                     labels = data.frame(campaign_id = 1, survey_mode = "a")),
               "named like a stored or generated column: survey_mode", class = "s160_error")
  expect_error(disposition_recontact(p, "n_phones",
                                     labels = data.frame(campaign_id = 1, n_phones = "a",
                                                         s160_x = 1, before_same_x = 1,
                                                         Completion_Known = "a")),
               paste("named like a stored or generated column: n_phones, s160_x,",
                     "before_same_x, Completion_Known"),
               class = "s160_error")
  expect_error(disposition_recontact(p, "project",
                                     labels = data.frame(campaign_id = c(1, 1, NA),
                                                         project = "a")),
               "one row per campaign, with no missing or non-numeric id: 1 missing.*1 duplicated",
               class = "s160_error")
  expect_error(disposition_recontact(p, "Project",
                                     labels = data.frame(campaign_id = 1, project = "a",
                                                         Project = "b", series = "s")),
               "must be distinct, whatever the case: project, Project\\.", class = "s160_error")
  repeated <- data.frame(campaign_id = 1, project = "a", project = "b", check.names = FALSE)
  expect_error(disposition_recontact(p, "project", labels = repeated),
               "must be distinct, whatever the case: project, project\\.", class = "s160_error")
  rows <- sequence_records()
  rows$campaign_id <- as.character(rows$campaign_id)
  expect_error(disposition_recontact(write_sequence_parquet(rows), "project",
                                     labels = data.frame(campaign_id = c("1", "1"),
                                                         project = "a")),
               "with no missing id: 0 missing.*1 duplicated", class = "s160_error")
})

test_that("the shared group checks use the reserved-name test they are given", {
  skip_if_no_sequence()
  con <- .disposition_lazy_con()
  source <- .disposition_lazy_source(con, write_sequence_parquet(), "t")
  none <- function(x) rep(FALSE, length(x))
  labels <- data.frame(campaign_id = 1:4, n_sent = c("a", "a", "b", "b"))
  expect_error(.disposition_check_labels(labels, source, "t",
                                         reserved = .disposition_recontact_reserved),
               "stored or generated")
  ok <- .disposition_check_labels(labels, source, "t", reserved = none)
  expect_identical(ok$cols, "n_sent")
  expect_identical(.disposition_check_group_cols("n_sent", NULL, source, ok, "t", reserved = none),
                   "n_sent")
})
