# disposition_steps(): one row per (phone, campaign) with the phone's history up
# to that campaign, as a lazy dbplyr table on the shared DuckDB connection.
# Fixtures: sequence_records() / write_sequence_parquet() (helper-sequence.R).

test_that("steps order each phone's campaigns and label them", {
  skip_if_no_sequence()
  d <- collect_sorted(disposition_steps(write_sequence_parquet()))
  by_phone <- split(d, d$phone)
  expect_named(by_phone, paste0("201555010", 1:5))
  expect_equal(by_phone[["2015550101"]]$label, c("non_response", "engaged", "completed"))
  # 4720 is a hard rejection (undeliverable); 4740 is not in the default list
  expect_equal(by_phone[["2015550102"]]$label,
               c("undeliverable", "non_response", "non_response", "terminated"))
  # same-date tie broken by campaign_id; a leading-1 stored phone is normalized
  expect_equal(by_phone[["2015550103"]]$campaign_id, c(1L, 2L))
  expect_equal(by_phone[["2015550103"]]$label, c("opted_in", "web_complete"))
  # a missing date counts as the oldest (as in disposition_summary); completed NA
  # (t2w_external) is engaged, completion unknown
  expect_equal(by_phone[["2015550104"]]$campaign_id, c(1L, 3L))
  expect_equal(by_phone[["2015550104"]]$label, c("non_response", "engaged"))
  expect_equal(by_phone[["2015550104"]]$completion_known, c(TRUE, FALSE))
  # stored out of date order: refused (Jan) precedes ineligible (Feb)
  expect_equal(by_phone[["2015550105"]]$label, c("refused", "ineligible"))
  expect_identical(d$step, c(1:3, 1:4, 1:2, 1:2, 1:2))
  expect_identical(d$n_campaigns, rep(c(3L, 4L, 2L, 2L, 2L), c(3, 4, 2, 2, 2)))
})

test_that("history columns: neighbours, gaps, running counts, run length, path", {
  skip_if_no_sequence()
  d <- collect_sorted(disposition_steps(write_sequence_parquet()))
  a <- d[d$phone == "2015550101", ]
  expect_equal(a$prev_label, c(NA, "non_response", "engaged"))
  expect_equal(a$next_label, c("engaged", "completed", NA))
  expect_equal(a$next_date, as.Date(c("2026-02-01", "2026-03-01", NA)))
  expect_equal(a$gap_prev_days, c(NA, 31L, 28L))
  expect_equal(a$gap_next_days, c(31L, 28L, NA))
  expect_identical(a$completes_so_far, c(0L, 0L, 1L))
  expect_identical(a$replies_so_far, c(0L, 1L, 2L))
  expect_equal(a$path_so_far, c("N", "NE", "NEC"))
  b <- d[d$phone == "2015550102", ]
  expect_equal(b$path_so_far, c("X", "XN", "XNN", "XNNT"))
  expect_identical(b$non_responses_so_far, c(1L, 2L, 3L, 3L))
  # the trailing run of THIS step's letter: X, then N N, then T
  expect_equal(b$run_length, c(1L, 1L, 2L, 1L))
  # stored columns ride along after the generated ones
  expect_true(all(c("survey_mode", "error", "engaged", "sent") %in% names(d)))
  expect_identical(names(d)[1:7], c("phone", "campaign_id", "disposition_date", "step",
                                    "n_campaigns", "label", "completion_known"))
})

test_that("`columns` picks the history groups; NULL keeps only identity and label", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  base <- collect_sorted(disposition_steps(p, columns = NULL))
  expect_false(any(c("prev_label", "run_length", "path_so_far", "completes_so_far") %in% names(base)))
  only_run <- collect_sorted(disposition_steps(p, columns = "run_length"))
  expect_true("run_length" %in% names(only_run))
  expect_false("path_so_far" %in% names(only_run))
  expect_error(disposition_steps(p, columns = "foo"),
               "`columns` must be NULL or any of neighbors, so_far, run_length, path_so_far, history, context",
               class = "s160_error")
})

test_that("the history group counts what came before and names the segment", {
  skip_if_no_sequence()
  rows <- rbind(sequence_records(),
                .sequence_row("2015550106", 1L, "2026-01-01", engaged = 1L, opted_in = 1L, completed = 1L),
                .sequence_row("2015550106", 2L, "2026-02-01", engaged = 1L, opted_in = 1L, completed = 1L),
                .sequence_row("2015550106", 3L, "2026-03-01"))
  d <- collect_sorted(disposition_steps(write_sequence_parquet(rows), columns = "history"))
  expect_false(any(c("completes_so_far", "replies_so_far", "path_so_far") %in% names(d)))
  a <- d[d$phone == "2015550101", ]                          # N E C
  expect_identical(a$prior_completes, c(0L, 0L, 0L))
  expect_identical(a$prior_replies, c(0L, 0L, 1L))
  expect_identical(a$prior_unanswered, c(0L, 1L, 1L))
  expect_equal(a$history_segment, c("first_contact", "unanswered_1_2", "replied"))
  b <- d[d$phone == "2015550102", ]                          # X N N T: X counts as unanswered
  expect_identical(b$prior_unanswered, c(0L, 1L, 2L, 3L))
  expect_equal(b$history_segment, c("first_contact", "unanswered_1_2", "unanswered_1_2", "unanswered_3_plus"))
  f <- d[d$phone == "2015550106", ]                          # C C N
  expect_identical(f$prior_completes, c(0L, 1L, 2L))
  expect_equal(f$history_segment, c("first_contact", "completer_1", "completer_2_plus"))
  # a stored completion of unknown outcome (t2w_external) is a reply, not a complete
  g <- d[d$phone == "2015550104", ]
  expect_identical(g$prior_replies, c(0L, 0L))
  # the clocks: contacts and days since the last reply / complete / undeliverable before this step
  expect_identical(a$steps_since_reply, c(NA, NA, 0L))               # N E C: E is the previous step of C
  expect_identical(a$days_since_reply, c(NA, NA, 28L))
  expect_true(all(is.na(a$steps_since_complete)) && all(is.na(a$days_since_complete)))
  expect_identical(b$steps_since_undeliverable, c(NA, 0L, 1L, 2L))  # X N N T
  expect_identical(b$days_since_undeliverable, c(NA, 14L, 31L, 59L))
  expect_true(all(is.na(b$steps_since_reply)))
  expect_identical(f$steps_since_complete, c(NA, 0L, 0L))           # C C N
  expect_identical(f$steps_since_reply, c(NA, 0L, 0L))
  expect_identical(f$days_since_complete, c(NA, 31L, 28L))
  expect_identical(g$days_since_reply, c(NA_integer_, NA_integer_))  # never replied; a missing date
  expect_false("path_so_far" %in% names(d))                        # the clocks read the path but do not expose it
  # the group composes with the others, and the running counts agree with it
  both <- collect_sorted(disposition_steps(write_sequence_parquet(rows), columns = c("so_far", "history")))
  expect_identical(both$prior_replies + as.integer(!both$label %in% c("non_response", "undeliverable")),
                   both$replies_so_far)
  expect_identical(both$prior_completes + as.integer(both$label %in% c("completed", "web_complete")),
                   both$completes_so_far)
})

test_that("a pattern flags steps whose history matches, whatever the columns", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  d <- collect_sorted(disposition_steps(p, pattern = "non_response|undeliverable{2,}$"))
  expect_equal(d$history_matched[d$phone == "2015550102"], c(FALSE, TRUE, TRUE, FALSE))
  expect_false(any(d$history_matched[d$phone != "2015550102"]))
  d <- collect_sorted(disposition_steps(p, columns = "so_far", pattern = "N > E", phones = "2015550101"))
  expect_equal(d$history_matched, c(FALSE, TRUE, TRUE))
  expect_false("path_so_far" %in% names(d))
})

test_that("undeliverable_codes and terminal change the labels", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  lab <- function(...) collect_sorted(disposition_steps(p, phones = "2015550102", ...))$label
  expect_equal(lab(undeliverable_codes = NULL),
               c("non_response", "non_response", "non_response", "terminated"))
  expect_equal(lab(undeliverable_codes = c(4720, 4740)),
               c("undeliverable", "undeliverable", "non_response", "terminated"))
  expect_equal(lab(terminal = "engaged"),
               c("undeliverable", "non_response", "non_response", "engaged"))
  # a split terminal (refused / ineligible) is not folded back
  r <- collect_sorted(disposition_steps(p, phones = "2015550105", terminal = "engaged"))
  expect_equal(r$label, c("refused", "ineligible"))
  # an unsplit terminal that opted in folds to opted_in
  t2 <- write_sequence_parquet(.sequence_row("2015550199", 1L, "2026-01-01", engaged = 1L,
                                             opted_in = 1L, terminated = 1L))
  expect_equal(collect_sorted(disposition_steps(t2, terminal = "engaged"))$label, "opted_in")
  expect_error(disposition_steps(p, undeliverable_codes = c("4720", NA)),
               "`undeliverable_codes` must be a character vector", class = "s160_error")
  expect_error(disposition_steps(p, terminal = "drop"), "should be one of")
})

test_that("phones and sample_frac scope whole phones before the history", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  d <- collect_sorted(disposition_steps(p, phones = c("(201) 555-0103", "12015550101", NA)))
  expect_equal(unique(d$phone), c("2015550101", "2015550103"))
  # A request with a number that is not ten digits takes the general match on
  # the normalized phone: the same rows for the ten-digit numbers in it.
  expect_identical(collect_sorted(disposition_steps(p, phones = c("2015550103", "555-0101"))),
                   collect_sorted(disposition_steps(p, phones = "2015550103")))
  expect_equal(nrow(collect_sorted(disposition_steps(p, phones = character(0)))), 0L)
  expect_equal(nrow(collect_sorted(disposition_steps(p, phones = NA))), 0L)
  expect_equal(nrow(collect_sorted(disposition_steps(p, sample_frac = 1))), 13L)
  half <- collect_sorted(disposition_steps(p, sample_frac = 0.5))
  expect_identical(half, collect_sorted(disposition_steps(p, sample_frac = 0.5)))
  # whole phones: every kept phone keeps all of its campaigns
  expect_true(all(table(half$phone) == half$n_campaigns[match(names(table(half$phone)), half$phone)]))
  expect_lt(length(unique(half$phone)), 5L)
  expect_error(disposition_steps(p, sample_frac = 0), "`sample_frac` must be a single number in \\(0, 1\\]",
               class = "s160_error")
  expect_error(disposition_steps(p, sample_frac = c(0.1, 0.2)), "`sample_frac`", class = "s160_error")
})

test_that("campaign and date filters scope the history, as in the other readers", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  d <- collect_sorted(disposition_steps(p, campaign_ids = c(2, 3), phones = "2015550101"))
  expect_equal(d$step, 1:2)
  expect_equal(d$n_campaigns, c(2L, 2L))
  expect_equal(d$path_so_far, c("E", "EC"))
  d <- collect_sorted(disposition_steps(p, date_from = "2026-02-15", date_to = as.Date("2026-03-01"),
                                        phones = "2015550102"))
  expect_equal(d$step, 1L)
  expect_equal(d$non_responses_so_far, 0L)
  expect_true(is.na(d$prev_label))
  # the full history for some rows: filter the result instead
  d <- collect_sorted(dplyr::filter(disposition_steps(p, phones = "2015550102"),
                                    disposition_date >= as.Date("2026-02-15")))
  expect_equal(d$step, 4L)
  expect_equal(d$non_responses_so_far, 3L)
  # a scoped table reconciles with the equally scoped summary
  s <- disposition_summary(p, date_from = "2026-02-01")
  st <- collect_sorted(disposition_steps(p, date_from = "2026-02-01"))
  st <- st[st$step == st$n_campaigns, ]
  expect_equal(st$n_campaigns, s$n_campaigns[match(st$phone, s$phone)])
  # a DOUBLE id column (an extract built from c(1, 2)) still matches campaign_ids = 3
  rows <- sequence_records()
  rows$campaign_id <- as.numeric(rows$campaign_id)
  d <- collect_sorted(disposition_steps(write_sequence_parquet(rows), campaign_ids = 3,
                                        phones = "2015550101"))
  expect_equal(d$path_so_far, "C")
  # a VARCHAR id column is matched as text
  rows$campaign_id <- as.character(sequence_records()$campaign_id)
  d <- collect_sorted(disposition_steps(write_sequence_parquet(rows), campaign_ids = "3",
                                        phones = "2015550101"))
  expect_equal(d$path_so_far, "C")
  expect_error(disposition_steps(p, date_from = "2026-03-01", date_to = "2026-02-01"),
               "is after `date_to`", class = "s160_error")
  expect_error(disposition_steps(p, campaign_ids = c(1, NA)), "`campaign_ids` must be a vector",
               class = "s160_error")
  expect_error(disposition_steps(p, date_from = "not a date"), "`date_from` must be a single date",
               class = "s160_error")
})

test_that("an older projection without the optional columns still reads", {
  skip_if_no_sequence()
  rows <- sequence_records()[, c("phone", "campaign_id", "engaged", "opted_in", "completed",
                                 "disposition_date")]
  d <- collect_sorted(disposition_steps(write_sequence_parquet(rows)))
  expect_setequal(unique(d$label), c("non_response", "engaged", "opted_in", "completed"))
  expect_equal(d$label[d$phone == "2015550102"], rep(c("non_response", "engaged"), c(3, 1)))
})

test_that("dataset problems are reported", {
  skip_if_no_sequence()
  rows <- sequence_records()
  expect_error(disposition_steps(write_sequence_parquet(rows[, setdiff(names(rows), "opted_in")])),
               "`dataset` is missing required column\\(s\\): opted_in", class = "s160_error")
  rows$label <- "x"
  expect_error(disposition_steps(write_sequence_parquet(rows)),
               "named like the sequence columns these readers add: label", class = "s160_error")
  rows$label <- NULL
  rows$days_since_reply <- 1L
  expect_error(disposition_steps(write_sequence_parquet(rows)),
               "named like the sequence columns these readers add: days_since_reply", class = "s160_error")
  rows$days_since_reply <- NULL
  rows$S160_CODE <- "C"
  expect_error(disposition_paths(write_sequence_parquet(rows)),
               "named like the sequence columns these readers add: S160_CODE", class = "s160_error")
  globbed <- file.path(tempdir(), "seq[1].parquet")
  file.copy(write_sequence_parquet(), globbed)
  expect_error(disposition_steps(globbed), "must resolve to a literal file path", class = "s160_error")
  expect_error(disposition_steps(file.path(tempdir(), "absent.parquet")),
               class = "s160_not_found")
  expect_error(disposition_paths(rows),
               "disposition_paths: `dataset` must be the disposition Parquet path .*not a data frame \\(13 x",
               class = "s160_error")
})

test_that("a missing dependency is named with the install command", {
  local_mocked_bindings(.disposition_lazy_missing = function() c("dbplyr"))
  expect_error(disposition_steps("x.parquet"),
               "disposition_steps: needs dbplyr installed: install.packages\\(c\\(\"dbplyr\"\\)\\)",
               class = "s160_error")
  expect_error(disposition_paths("x.parquet"), "disposition_paths: needs dbplyr", class = "s160_error")
})

test_that("an interactive session is offered the install, then re-checked", {
  # mockery::stub, not a base rebind: covr's non-interactive subprocess ignores
  # a mocked base::interactive (see tests/CLAUDE.md, Mocking).
  captured <- new_capture()
  captured$missing <- "dbplyr"
  check <- .disposition_lazy_check
  mockery::stub(check, ".disposition_lazy_missing", function() captured$missing)
  mockery::stub(check, "interactive", function() TRUE)
  mockery::stub(check, "rlang::check_installed", function(pkg, reason = NULL, ...) {
    captured$pkg <- pkg
    captured$missing <- character(0)   # the user accepted the install
  })
  expect_null(check("disposition_steps"))
  expect_equal(captured$pkg, "dbplyr")
  # declined: still missing after the offer -> the classed error
  declined <- .disposition_lazy_check
  mockery::stub(declined, ".disposition_lazy_missing", function() "dbplyr")
  mockery::stub(declined, "interactive", function() TRUE)
  mockery::stub(declined, "rlang::check_installed", function(pkg, reason = NULL, ...) NULL)
  expect_error(declined("disposition_steps"), "needs dbplyr installed", class = "s160_error")
})

test_that("tables share one session connection, configured from options", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  a <- disposition_steps(p)
  b <- disposition_paths(p)
  expect_identical(dbplyr::remote_con(a), dbplyr::remote_con(b))
  con <- dbplyr::remote_con(a)
  limit <- function() DBI::dbGetQuery(con, "SELECT current_setting('memory_limit') AS m")$m
  withr::local_options(survey160r.duckdb_memory = "1GB")
  disposition_steps(p)
  one <- limit()
  withr::local_options(survey160r.duckdb_memory = "2GB")
  disposition_steps(p)
  expect_false(identical(limit(), one))
  withr::local_options(survey160r.duckdb_memory = "lots")
  expect_error(disposition_steps(p), "DuckDB rejected the connection settings \\(memory lots",
               class = "s160_error")
  withr::local_options(survey160r.duckdb_memory = 4)
  expect_error(disposition_steps(p), "option `survey160r.duckdb_memory` must be a single non-empty string",
               class = "s160_error")
})

test_that("closing the session connection reopens it on the next call", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  old <- dbplyr::remote_con(disposition_steps(p))
  .disposition_lazy_close()
  expect_false(DBI::dbIsValid(old))
  .disposition_lazy_close()   # idempotent
  fresh <- disposition_steps(p)
  expect_true(DBI::dbIsValid(dbplyr::remote_con(fresh)))
  expect_equal(nrow(collect_sorted(fresh)), 13L)
})

test_that("ids order as numbers and numeric phone / error columns read as text", {
  skip_if_no_sequence()
  # a text campaign id: "10" follows "9", as disposition_summary() orders them
  rows <- rbind(.sequence_row("2015550101", 9L, "2026-01-01"),
                .sequence_row("2015550101", 10L, "2026-01-01", engaged = 1L))
  rows$campaign_id <- as.character(rows$campaign_id)
  p <- write_sequence_parquet(rows)
  d <- collect_sorted(disposition_steps(p))
  expect_equal(d$campaign_id, c("9", "10"))
  expect_equal(d$label[d$step == d$n_campaigns], disposition_summary(p)$latest_disposition)
  # numeric phone and error columns (a hand-built extract)
  rows <- sequence_records()
  rows$phone <- as.numeric(sub("^1", "", rows$phone))
  rows$error <- as.numeric(rows$error)
  d <- collect_sorted(disposition_paths(write_sequence_parquet(rows)))
  expect_equal(d$phone, paste0("201555010", 1:5))
  expect_equal(d$path, c("NEC", "XNNT", "OW", "NE", "RI"))
})

test_that("on a full tie the first stored row is the latest step, as in the summary", {
  skip_if_no_sequence()
  rows <- rbind(.sequence_row("2015550101", 1L, "2026-01-01", engaged = 1L),
                .sequence_row("12015550101", 1L, "2026-01-01"))
  for (r in list(rows, rows[2:1, ])) {
    p <- write_sequence_parquet(r)
    last <- collect_sorted(disposition_steps(p))$label[2]
    first_stored <- if (r$engaged[1] == 1L) "engaged" else "non_response"
    expect_equal(last, first_stored)
    expect_equal(last, disposition_summary(p)$latest_disposition)
  }
  rows$file_row_number <- 1:2
  expect_error(disposition_steps(write_sequence_parquet(rows)),
               "named like the sequence columns these readers add: file_row_number",
               class = "s160_error")
})

test_that("the last step's label is disposition_summary()'s latest_disposition", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  last <- collect_sorted(dplyr::filter(disposition_steps(p, undeliverable_codes = NULL),
                                       step == n_campaigns))
  summ <- disposition_summary(p)
  expect_equal(last$phone, summ$phone)
  expect_equal(last$label, summ$latest_disposition)
  expect_equal(last$n_campaigns, summ$n_campaigns)
})

test_that("repeated phone scopes reuse one registration", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  con <- dbplyr::remote_con(disposition_steps(p))
  views <- function() sum(startsWith(DBI::dbListTables(con), "s160_phones_"))
  disposition_steps(p, phones = c("2015550101", "2015550102"))
  before <- views()
  disposition_paths(p, phones = c("2015550101", "2015550102"))
  disposition_steps(p, phones = c("2015550101", "2015550102"))
  expect_equal(views(), before)
  disposition_steps(p, phones = "2015550105")
  expect_equal(views(), before + 1L)
})

test_that("each connection spills into its own subdirectory, created with its parents", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  .disposition_lazy_close()
  root <- file.path(tempdir(), "fresh-cache", "nested", "duckdb_tmp")
  withr::local_options(survey160r.duckdb_temp_dir = root)
  con <- dbplyr::remote_con(disposition_steps(p))
  spill <- DBI::dbGetQuery(con, "SELECT current_setting('temp_directory') AS d")$d
  expect_true(dir.exists(spill))
  expect_identical(
    normalizePath(dirname(spill), winslash = "/"),
    normalizePath(root, winslash = "/")
  )
  expect_match(basename(spill), sprintf("^session-%d-", Sys.getpid()))
  # a new root moves this connection to a fresh subdirectory and drops the old one
  withr::local_options(survey160r.duckdb_temp_dir = file.path(tempdir(), "other-root"))
  disposition_steps(p)
  expect_false(dir.exists(spill))
  moved <- DBI::dbGetQuery(con, "SELECT current_setting('temp_directory') AS d")$d
  .disposition_lazy_close()
  expect_false(dir.exists(moved))
})

test_that("glob characters in the resolved path are refused", {
  skip_if_no_sequence()
  dir <- file.path(tempdir(), "run[1]")
  dir.create(dir, showWarnings = FALSE)
  file.copy(write_sequence_parquet(), file.path(dir, "disposition.parquet"), overwrite = TRUE)
  withr::local_dir(dir)
  expect_error(disposition_steps("disposition.parquet"), "must resolve to a literal file path",
               class = "s160_error")
})

test_that("DECIMAL ids filter as numbers; ids tied as numbers keep the summary's order", {
  skip_if_no_sequence()
  src <- write_sequence_parquet()
  dec <- tempfile(fileext = ".parquet")
  con <- DBI::dbConnect(duckdb::duckdb())
  DBI::dbExecute(con, sprintf(paste0(
    "COPY (SELECT * REPLACE (CAST(campaign_id AS DECIMAL(10, 1)) AS campaign_id) ",
    "FROM read_parquet('%s')) TO '%s' (FORMAT parquet)"), src, dec))
  DBI::dbDisconnect(con, shutdown = TRUE)
  d <- collect_sorted(disposition_steps(dec, campaign_ids = 3, phones = "2015550101"))
  expect_equal(d$path_so_far, "C")
  # "01" and "1" are the same campaign number: the first stored row is the latest
  rows <- rbind(.sequence_row("2015550101", 1L, "2026-01-01", engaged = 1L),
                .sequence_row("2015550101", 1L, "2026-01-01"))
  rows$campaign_id <- c("01", "1")
  p <- write_sequence_parquet(rows)
  last <- collect_sorted(disposition_paths(p))
  expect_equal(last$path, "NE")
  expect_equal(disposition_summary(p)$latest_disposition, "engaged")
})

test_that("sample_frac keeps the same phones in steps and paths", {
  skip_if_no_sequence()
  rows <- do.call(rbind, lapply(sprintf("20155501%02d", 1:60), function(ph) .sequence_row(ph, 1L, "2026-01-01")))
  p <- write_sequence_parquet(rows)
  steps <- unique(collect_sorted(disposition_steps(p, sample_frac = 0.3, columns = NULL))$phone)
  paths <- collect_sorted(disposition_paths(p, sample_frac = 0.3))$phone
  expect_identical(steps, paths)
  expect_gt(length(paths), 0L)
  expect_lt(length(paths), 60L)
})

test_that("stale spill directories of other sessions are pruned", {
  root <- file.path(tempdir(), "prune-root")
  old <- file.path(root, "session-1-old")
  fresh <- file.path(root, "session-2-fresh")
  other <- file.path(root, "keep-me")
  for (d in c(old, fresh, other)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  writeLines("x", file.path(old, "duckdb_temp_storage_S64K-0.tmp"))
  Sys.setFileTime(old, Sys.time() - 3 * 86400)
  Sys.setFileTime(other, Sys.time() - 30 * 86400)
  expect_equal(.disposition_prune_spill(root), old)
  expect_false(dir.exists(old))
  expect_true(dir.exists(fresh))
  expect_true(dir.exists(other))
})

test_that("label counts reconcile with disposition_summary(), flag overlaps included", {
  skip_if_no_sequence()
  # on top of the fixture: a row flagged both completed and web_complete (0103,
  # counted twice by the summary), completed + ineligible, and opted_in without engaged
  rows <- rbind(sequence_records(),
                .sequence_row("2015550106", 1L, "2026-01-01", engaged = 1L, completed = 1L,
                              ineligible = 1L),
                .sequence_row("2015550106", 2L, "2026-02-01", opted_in = 1L))
  p <- write_sequence_parquet(rows)
  steps <- collect_sorted(disposition_steps(p, columns = NULL, undeliverable_codes = NULL))
  summ <- disposition_summary(p)
  per_phone <- function(x) as.integer(tapply(x, steps$phone, sum)[summ$phone])
  expect_equal(per_phone(steps$label == "web_complete"), summ$n_web_complete)
  expect_equal(per_phone(steps$label == "refused"), summ$n_refused)
  # exact identities on the stored flags; the summary's own n_* differ only where
  # one row sets two of them
  rows$phone <- sub("^1", "", rows$phone)
  flag_count <- function(x) as.integer(tapply(x, rows$phone, sum)[summ$phone])
  expect_equal(per_phone(steps$label %in% c("completed", "web_complete")),
               flag_count(rows$completed %in% 1L | rows$web_complete %in% 1L))
  expect_equal(per_phone(steps$label != "non_response"),
               flag_count(rows$engaged %in% 1L | rows$opted_in %in% 1L))
  expect_false(identical(per_phone(steps$label %in% c("completed", "web_complete")),
                         summ$n_completed + summ$n_web_complete))
  expect_equal(per_phone(steps$label == "ineligible"), summ$n_ineligible - c(0L, 0L, 0L, 0L, 0L, 1L))
})

test_that("neighbor_columns carry stored columns to the previous and next campaign", {
  skip_if_no_sequence()
  rows <- sequence_records()
  rows$tracker_topic <- c("Brand", NA, "Brand", "Policy", "Policy", "Brand", "Brand",
                          "Electoral", "Electoral", NA, NA, "Brand", "Policy")
  p <- write_sequence_parquet(rows)
  d <- collect_sorted(disposition_steps(p, neighbor_columns = c("survey_mode", "tracker_topic")))
  # after the neighbors group, before so_far
  at <- match("gap_next_days", names(d))
  expect_equal(names(d)[at + 1:5], c("prev_survey_mode", "next_survey_mode", "prev_tracker_topic",
                                     "next_tracker_topic", "completes_so_far"))
  a <- d[d$phone == "2015550101", ]
  expect_equal(a$prev_tracker_topic, c(NA, "Brand", NA))
  expect_equal(a$next_tracker_topic, c(NA, "Brand", NA))
  b <- d[d$phone == "2015550103", ]   # campaign 1 then 2 (same date, id order)
  expect_equal(b$prev_survey_mode, c(NA, "sms"))
  expect_equal(b$next_survey_mode, c("t2w", NA))
  # comparing with dplyr: unknown on either side stays NA
  same <- collect_sorted(dplyr::mutate(
    disposition_steps(p, columns = NULL, neighbor_columns = "tracker_topic"),
    same_topic = tracker_topic == next_tracker_topic))
  expect_equal(same$same_topic[same$phone == "2015550102"], c(TRUE, FALSE, TRUE, NA))
  expect_equal(same$same_topic[same$phone == "2015550101"], c(NA, NA, NA))
  # without the neighbors group they still come, after the label columns
  d <- collect_sorted(disposition_steps(p, columns = NULL, neighbor_columns = "survey_mode"))
  expect_equal(names(d)[8:9], c("prev_survey_mode", "next_survey_mode"))
})

test_that("neighbor_columns are checked", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  for (bad in list(1L, NA_character_, c("survey_mode", "survey_mode"))) {
    expect_error(disposition_steps(p, neighbor_columns = bad), "distinct column names",
                 class = "s160_error")
  }
  expect_error(disposition_steps(p, neighbor_columns = c("survey_mode", "campaign_id")),
               "cannot include campaign_id", class = "s160_error")
  expect_error(disposition_steps(p, neighbor_columns = "tracker_topic"),
               "does not have: tracker_topic", class = "s160_error")
  rows <- sequence_records()
  rows$next_survey_mode <- "sms"
  expect_error(disposition_steps(write_sequence_parquet(rows), neighbor_columns = "survey_mode"),
               "already has: next_survey_mode", class = "s160_error")
  # a generated name too: neighbor "date" would repeat next_date
  rows <- sequence_records()
  rows$date <- "x"
  expect_error(disposition_steps(write_sequence_parquet(rows), neighbor_columns = "date"),
               "already has: next_date", class = "s160_error")
  # without the neighbors group there is no next_date to collide with
  d <- collect_sorted(disposition_steps(write_sequence_parquet(rows), columns = "so_far",
                                        neighbor_columns = "date"))
  expect_equal(d$next_date[d$phone == "2015550101"], c("x", "x", NA))
  expect_error(disposition_steps(p, neighbor_columns = "Campaign_ID"), "cannot include Campaign_ID",
               class = "s160_error")
})

test_that("the context group: the previous three outcomes, newest first, in the coarse letters", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  d <- collect_sorted(disposition_steps(p, columns = "context"))
  expect_false("path_so_far" %in% names(d))
  expect_equal(d$context[d$phone == "2015550101"], c("___", "N__", "EN_"))
  expect_equal(d$context[d$phone == "2015550102"], c("___", "X__", "NX_", "NNX"))
  # terminated reads as engaged, ineligible as refused, web_complete as completed
  p2 <- write_sequence_parquet(rbind(
    .sequence_row("2015550109", 1L, "2024-01-01", engaged = 1L, terminated = 1L),
    .sequence_row("2015550109", 2L, "2024-02-01", engaged = 1L, ineligible = 1L),
    .sequence_row("2015550109", 3L, "2024-03-01", engaged = 1L, opted_in = 1L, web_complete = 1L),
    .sequence_row("2015550109", 4L, "2024-04-01"),
    .sequence_row("2015550109", 5L, "2024-05-01")))
  d2 <- collect_sorted(disposition_steps(p2, columns = c("context", "path_so_far")))
  expect_equal(d2$path_so_far, c("T", "TI", "TIW", "TIWN", "TIWNN"))
  expect_equal(d2$context, c("___", "E__", "RE_", "CRE", "NCR"))
  expect_true(all(c("context") %in% .DISPOSITION_SEQUENCE_GENERATED))
})

# --- history: stored-flag counts and `history_days` windows ----------------

# One number with an undated send, two sends on one date, and gaps of 30 and 70 days.
.window_rows <- function() {
  rbind(sequence_records(),
        .sequence_row("2015550107", 1L, NA, engaged = 1L, terminated = 1L),
        .sequence_row("2015550107", 2L, "2026-01-01", engaged = 1L, refused = 1L, terminated = 1L),
        .sequence_row("2015550107", 3L, "2026-01-01", engaged = 1L, opted_in = 1L, completed = 1L),
        .sequence_row("2015550107", 4L, "2026-01-31", engaged = 1L),
        .sequence_row("2015550107", 5L, "2026-04-11"))
}

test_that("the history group counts the stored refused / terminated / ineligible flags", {
  skip_if_no_sequence()
  d <- collect_sorted(disposition_steps(write_sequence_parquet(.window_rows()), columns = "history"))
  e <- d[d$phone == "2015550105", ]            # refused + terminated, then ineligible + terminated
  expect_identical(e$prior_refused, c(0L, 1L))
  expect_identical(e$prior_terminated, c(0L, 1L))
  expect_identical(e$prior_ineligible, c(0L, 0L))
  expect_identical(e$days_since_refused, c(NA, 31L))
  expect_identical(e$days_since_terminated, c(NA, 31L))
  w <- d[d$phone == "2015550107", ]
  # a send that is both refused and terminated counts in both; the label is one of them
  expect_identical(w$prior_refused, c(0L, 0L, 1L, 1L, 1L))
  expect_identical(w$prior_terminated, c(0L, 1L, 2L, 2L, 2L))
  expect_identical(w$days_since_refused, c(NA, NA, 0L, 30L, 100L))
  # the last terminated before step 2 has no date
  expect_identical(w$days_since_terminated, c(NA, NA, 0L, 30L, 100L))
  expect_true(all(d$prior_ineligible[d$phone != "2015550105"] == 0L))
  expect_false(any(grepl("_\\d+d$", names(d))))
})

test_that("`history_days` counts the earlier steps dated within each window", {
  skip_if_no_sequence()
  p <- write_sequence_parquet(.window_rows())
  d <- collect_sorted(disposition_steps(p, columns = "history", history_days = c(30, 100)))
  new <- c(.disposition_history_day_cols(30L), .disposition_history_day_cols(100L))
  expect_identical(new, c("prior_sends_30d", "prior_completes_30d", "prior_replies_30d",
                          "prior_refused_30d", "prior_terminated_30d", "prior_sends_100d",
                          "prior_completes_100d", "prior_replies_100d", "prior_refused_100d",
                          "prior_terminated_100d"))
  at <- match("days_since_terminated", names(d))
  expect_identical(names(d)[at + seq_along(new)], new)
  w <- d[d$phone == "2015550107", ]
  # an undated step has no window; an undated earlier step is in none; a window
  # includes its first day and an earlier step of the same date
  expect_identical(w$prior_sends_30d, c(NA, 0L, 1L, 2L, 0L))
  expect_identical(w$prior_completes_30d, c(NA, 0L, 0L, 1L, 0L))
  expect_identical(w$prior_replies_30d, c(NA, 0L, 1L, 2L, 0L))
  expect_identical(w$prior_refused_30d, c(NA, 0L, 1L, 1L, 0L))
  expect_identical(w$prior_terminated_30d, c(NA, 0L, 1L, 1L, 0L))
  expect_identical(w$prior_sends_100d, c(NA, 0L, 1L, 2L, 3L))
  expect_identical(w$prior_completes_100d, c(NA, 0L, 0L, 1L, 1L))
  expect_identical(w$prior_replies_100d, c(NA, 0L, 1L, 2L, 3L))
  expect_identical(w$prior_refused_100d, c(NA, 0L, 1L, 1L, 1L))
  expect_identical(w$prior_terminated_100d, c(NA, 0L, 1L, 1L, 1L))

  # every number, against a count written out row by row
  for (days in c(30L, 100L)) {
    for (i in seq_len(nrow(d))) {
      earlier <- d[d$phone == d$phone[i] & d$step < d$step[i], ]
      age <- as.integer(d$disposition_date[i] - earlier$disposition_date)
      inside <- earlier[!is.na(age) & age <= days, ]
      want <- if (is.na(d$disposition_date[i])) {
        rep(NA_integer_, 5)
      } else {
        c(nrow(inside), sum(inside$label %in% c("completed", "web_complete")),
          sum(!inside$label %in% c("non_response", "undeliverable")),
          sum(inside$refused == 1L), sum(inside$terminated == 1L))
      }
      expect_identical(unlist(d[i, .disposition_history_day_cols(days)], use.names = FALSE),
                       as.integer(want))
    }
  }
  # a window never holds more than the whole history
  ok <- !is.na(d$prior_sends_100d)
  expect_true(all(d$prior_sends_30d[ok] <= d$prior_sends_100d[ok]))
  expect_true(all(d$prior_sends_100d[ok] <= d$step[ok] - 1L))
  expect_true(all(d$prior_terminated_100d[ok] <= d$prior_terminated[ok]))
})

test_that("a projection without the optional flags counts none of them", {
  skip_if_no_sequence()
  rows <- .window_rows()
  rows$refused <- rows$ineligible <- rows$terminated <- NULL
  d <- collect_sorted(disposition_steps(write_sequence_parquet(rows), columns = "history",
                                        history_days = 30))
  expect_identical(unique(d$prior_refused), 0L)
  expect_identical(unique(d$prior_terminated), 0L)
  expect_identical(unique(d$prior_ineligible), 0L)
  expect_true(all(is.na(d$days_since_refused)) && all(is.na(d$days_since_terminated)))
  expect_type(d$days_since_refused, "integer")
  dated <- !is.na(d$disposition_date)
  expect_identical(unique(d$prior_refused_30d[dated]), 0L)
  expect_identical(unique(d$prior_terminated_30d[dated]), 0L)
  expect_true(all(is.na(d$prior_refused_30d[!dated])))
  expect_identical(d$prior_sends_30d[d$phone == "2015550107"], c(NA, 0L, 1L, 2L, 0L))
})

test_that("`history_days` is checked", {
  skip_if_no_sequence()
  p <- write_sequence_parquet()
  for (bad in list("30", 0, 1.5, c(30, 30), numeric(0), NA_real_, 40000)) {
    expect_error(disposition_steps(p, columns = "history", history_days = bad),
                 "`history_days` must be NULL or distinct whole numbers of days from 1 to 36500",
                 class = "s160_error")
  }
  expect_error(disposition_steps(p, history_days = 30),
               "`history_days` adds to the history columns: put \"history\" in `columns`",
               class = "s160_error")
})
