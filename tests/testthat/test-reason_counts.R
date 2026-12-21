# Coverage for R/reason_counts.R: the drop-off reason definition and the
# per-row flags build_summary_frame() sums per send hour.

test_that("reason_columns() pins the 18 columns, 8 codes, stages and status values", {
  rc <- reason_columns()
  codes <- c("4720", "4753", "4750", "9902", "4702", "4700", "4701", "4780")
  expect_identical(rc$error_codes, codes)
  expect_identical(rc$columns, c("n_error", paste0("n_error_", codes),
                                 "n_error_other", "n_terminated", "n_opted_out",
                                 "n_error_engaged", "n_terminated_engaged",
                                 "n_opted_out_engaged", "n_error_opted_in",
                                 "n_terminated_opted_in", "n_opted_out_opted_in"))
  expect_identical(rc$stages, c("engaged", "opted_in"))
  # stages is appended last, so the 0.95.0 elements keep their positions
  expect_identical(names(rc), c("columns", "error_codes", "terminated_status",
                                "opted_out_status", "no_code_values", "stages"))
  expect_identical(rc$terminated_status, "terminated")
  expect_identical(rc$opted_out_status, "opted-out")
  expect_identical(rc$no_code_values, c("", "None", "NA"))
})

test_that(".disposition_error() treats exactly the no_code_values as no code", {
  values <- c(reason_columns()$no_code_values, "none", "4720")
  expect_identical(.disposition_error(data.frame(error_code = values)),
                   c(NA, NA, NA, "none", "4720"))
})

test_that(".reason_flags counts codes, other, terminated, opted-out among sends", {
  data <- data.frame(
    error_code = c("4780", " 4753 ", "5620", "None", "", NA, NA, NA, "4780"),
    status = c("4780", "4753", "5620", "limbo", "limbo", "terminated",
               " opted-out ", NA, "terminated"),
    stringsAsFactors = FALSE)
  sent <- c(rep(TRUE, 8), FALSE)
  f <- .reason_flags(data, sent, engaged = rep(FALSE, 9), opted_in = rep(FALSE, 9))
  expect_identical(names(f), reason_columns()$columns)
  expect_true(all(vapply(f, is.integer, logical(1))))
  expect_equal(nrow(f), 9L)
  expect_equal(sum(f$n_error_4780), 1L)   # the unsent 4780 is excluded
  expect_equal(sum(f$n_error_4753), 1L)   # whitespace trimmed
  expect_equal(sum(f$n_error_other), 1L)  # 5620 is outside the list
  expect_equal(sum(f$n_error), 3L)        # "None" / "" / NA are not errors
  expect_equal(sum(f$n_terminated), 1L)   # the unsent terminated is excluded
  expect_equal(sum(f$n_opted_out), 1L)    # whitespace trimmed
  expect_false(anyNA(f$n_terminated))     # an NA status is not terminated
  codes <- paste0("n_error_", c(reason_columns()$error_codes, "other"))
  expect_equal(rowSums(f[codes]), f$n_error)
})

test_that(".reason_flags is NA without the source column", {
  no_status <- .reason_flags(data.frame(error_code = c("4780", "")), c(TRUE, TRUE),
                             engaged = c(TRUE, TRUE), opted_in = c(TRUE, TRUE))
  expect_true(all(is.na(no_status$n_terminated)))
  expect_true(all(is.na(no_status$n_opted_out)))
  expect_true(all(is.na(no_status$n_terminated_engaged)))
  expect_true(all(is.na(no_status$n_opted_out_opted_in)))
  expect_equal(sum(no_status$n_error_opted_in), 1L)
  expect_equal(sum(no_status$n_error), 1L)

  no_error <- .reason_flags(data.frame(status = c("terminated", "x")), c(TRUE, TRUE),
                            engaged = c(TRUE, FALSE), opted_in = c(FALSE, FALSE))
  err_cols <- grep("^n_error", reason_columns()$columns, value = TRUE)
  expect_true(all(is.na(unlist(no_error[err_cols]))))
  expect_equal(sum(no_error$n_terminated), 1L)
  expect_equal(sum(no_error$n_terminated_engaged), 1L)
  expect_equal(sum(no_error$n_terminated_opted_in), 0L)
})

test_that(".reason_flags places each reason at the stage it was reached", {
  # rows: no reply, replied, opted in, opted in but never sent
  data <- data.frame(error_code = c("4720", "4720", "4720", "4720"),
                     status = c("terminated", "opted-out", "terminated", "terminated"),
                     stringsAsFactors = FALSE)
  sent <- c(TRUE, TRUE, TRUE, FALSE)
  engaged <- c(FALSE, TRUE, TRUE, TRUE)
  opted_in <- c(FALSE, FALSE, TRUE, TRUE)
  f <- .reason_flags(data, sent, engaged, opted_in)
  expect_identical(f$n_error_engaged, c(0L, 1L, 1L, 0L))
  expect_identical(f$n_error_opted_in, c(0L, 0L, 1L, 0L))
  expect_identical(f$n_terminated_engaged, c(0L, 0L, 1L, 0L))
  expect_identical(f$n_terminated_opted_in, c(0L, 0L, 1L, 0L))
  expect_identical(f$n_opted_out_engaged, c(0L, 1L, 0L, 0L))
  expect_identical(f$n_opted_out_opted_in, c(0L, 0L, 0L, 0L))
  # each stage column is a subset of its reason
  for (r in c("n_error", "n_terminated", "n_opted_out")) {
    expect_true(all(f[[paste0(r, "_engaged")]] <= f[[r]]))
    expect_true(all(f[[paste0(r, "_opted_in")]] <= f[[r]]))
  }
})

test_that(".reason_flags counts an opted-in recipient with no reply at the opt-in stage only", {
  # a web completer or population opt-in can be opted in without a reply
  f <- .reason_flags(data.frame(status = "terminated"), TRUE, engaged = FALSE, opted_in = TRUE)
  expect_identical(f$n_terminated_engaged, 0L)
  expect_identical(f$n_terminated_opted_in, 1L)
})

test_that(".reason_flags returns a typed zero-row frame for no rows", {
  f <- .reason_flags(data.frame(status = character(0)), logical(0), logical(0), logical(0))
  expect_equal(nrow(f), 0L)
  expect_identical(names(f), reason_columns()$columns)
})

test_that("?reason_columns renders as Rd, not literal Markdown", {
  rd <- test_path("..", "..", "man", "reason_columns.Rd")
  skip_if_not(file.exists(rd))  # installed-package check: the source Rd is gone
  text <- paste(capture.output(tools::Rd2txt(rd)), collapse = "\n")
  expect_false(grepl("`", text, fixed = TRUE))
  expect_false(grepl("[latency_run()]", text, fixed = TRUE))
  expect_false(grepl("\\n\\s*\\* ", text))
})

test_that(".reason_frame coerces counts to integer and fills a missing column with NA", {
  f <- .reason_frame(data.frame(n_error = c(1, 2)))
  expect_identical(f$n_error, c(1L, 2L))
  expect_identical(f$n_opted_out, c(NA_integer_, NA_integer_))
})

test_that("empty_consolidated types the reason counts as integer", {
  e <- empty_consolidated(1L, "h", as.POSIXct("2026-01-01", tz = "UTC"))
  expect_true(all(vapply(e[reason_columns()$columns], is.integer, NA)))
})
