test_that("clean_completes keeps finished, non-preview responses", {
  raw <- fixture()
  expect_message(out <- clean_completes(raw), "Kept 51 of 60 responses")

  expect_s3_class(out, "tbl_df")
  expect_equal(nrow(out), sum(raw$Finished & raw$Status == "IP Address"))
  expect_true(all(out$Finished))
  expect_false(any(out$Status == "Survey Preview"))
})

test_that("clean_completes drops display-order columns", {
  raw <- fixture()
  out <- quiet(clean_completes(raw))

  expect_false(any(grepl("_DO_", names(out))))
  expect_equal(
    names(out),
    c(names(raw)[!grepl("_DO_", names(raw))], "doi", "loi")
  )
})

test_that("clean_completes adds doi and loi", {
  raw <- fixture()
  out <- quiet(clean_completes(raw))

  expect_s3_class(out$doi, "Date")
  expect_equal(
    as.character(out$doi),
    format(out$StartDate, "%Y-%m-%d", tz = "America/Denver")
  )
  expect_equal(as.numeric(out$loi), out$`Duration (in seconds)` / 60, ignore_attr = TRUE)
  expect_identical(labelled::var_label(out$doi), "Date of interview")
  expect_identical(labelled::var_label(out$loi), "Length of interview (minutes)")
})

test_that("doi uses StartDate's own time zone, not UTC", {
  df <- tibble::tibble(
    StartDate = as.POSIXct("2026-03-01 23:30:00", tz = "America/Los_Angeles"),
    `Duration (in seconds)` = 300,
    Finished = TRUE,
    Status = "IP Address"
  )
  expect_equal(quiet(clean_completes(df))$doi, as.Date("2026-03-01"), ignore_attr = TRUE)

  df$StartDate <- as.Date("2026-03-01")
  expect_equal(quiet(clean_completes(df))$doi, as.Date("2026-03-01"), ignore_attr = TRUE)
})

test_that("clean_completes can keep incompletes and previews", {
  raw <- fixture()

  expect_equal(nrow(quiet(clean_completes(raw, finished_only = FALSE))), 57)
  expect_equal(nrow(quiet(clean_completes(raw, drop_previews = FALSE))), 54)
  expect_equal(
    nrow(quiet(clean_completes(raw, finished_only = FALSE, drop_previews = FALSE))),
    60
  )
})

test_that("clean_completes gives the same rows for labels and codes", {
  raw <- fixture()
  labels <- quiet(clean_completes(raw))

  codes <- raw
  codes$Finished <- as.numeric(raw$Finished)
  codes$Status <- ifelse(raw$Status == "Survey Preview", 1, 0)
  expect_equal(quiet(clean_completes(codes))$ResponseId, labels$ResponseId)

  text <- raw
  text$Finished <- ifelse(raw$Finished, "True", "False")
  text$Status <- ifelse(raw$Status == "Survey Preview", "1", "0")
  expect_equal(quiet(clean_completes(text))$ResponseId, labels$ResponseId)
})

test_that("is_finished and is_preview handle every representation", {
  expect_equal(is_finished(c(TRUE, FALSE, NA)), c(TRUE, FALSE, FALSE))
  expect_equal(is_finished(c(1, 0, NA)), c(TRUE, FALSE, FALSE))
  expect_equal(is_finished(c("TRUE", "False", "1", "0", NA)), c(TRUE, FALSE, TRUE, FALSE, FALSE))
  expect_equal(is_finished(factor(c("True", "False"))), c(TRUE, FALSE))

  expect_equal(is_preview(c(0, 1, 2, 8, 16, NA)), c(FALSE, TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_equal(
    is_preview(c("IP Address", "Survey Preview", "Survey Test", "Spam", "Imported", NA)),
    c(FALSE, TRUE, TRUE, TRUE, FALSE, FALSE)
  )
  expect_equal(is_preview(c("0", "1", "16")), c(FALSE, TRUE, FALSE))
})

test_that("clean_completes simplifies _selected_choice_ names", {
  df <- tibble::tibble(
    StartDate = as.POSIXct("2026-03-01 10:00:00", tz = "UTC"),
    `Duration (in seconds)` = 120,
    Finished = TRUE,
    Status = "IP Address",
    Q8_Selected_Choice_1 = "A",
    q8_selected_choice_2 = "B",
    q9_selected_choice = "C",
    Q8_DO_1 = 1
  )
  out <- quiet(clean_completes(df))
  expect_equal(names(out)[5:7], c("Q8_1", "q8_2", "q9"))

  df$Q8_1 <- "clash"
  expect_error(clean_completes(df), "duplicate column name.*Q8_1")
})

test_that("clean_completes works on cleaned (snake_case) names", {
  df <- tibble::tibble(
    start_date = as.POSIXct(c("2026-03-01 10:00:00", "2026-03-02 10:00:00"), tz = "UTC"),
    duration_in_seconds = c(120, 600),
    finished = c(1, 0),
    status = c(0, 0),
    q7_do_1 = c(1, 2)
  )
  out <- quiet(clean_completes(df))
  expect_equal(nrow(out), 1)
  expect_equal(out$loi, 2, ignore_attr = TRUE)
  expect_false("q7_do_1" %in% names(out))
})

test_that("clean_completes keeps the survey metadata for build_codebook", {
  raw <- fixture()
  out <- quiet(clean_completes(raw))

  expect_equal(attr(out, "questions"), attr(raw, "questions"))
  expect_equal(attr(out, "column_map"), attr(raw, "column_map"))
  expect_no_error(build_codebook(out))
})

test_that("clean_completes errors when a needed column is missing or malformed", {
  raw <- fixture()
  drop <- function(col) raw[setdiff(names(raw), col)]

  expect_error(clean_completes(drop("Finished")), "no .*Finished.* column")
  expect_error(clean_completes(drop("Finished")), "finished_only = FALSE")
  expect_error(clean_completes(drop("Status")), "drop_previews = FALSE")
  expect_error(clean_completes(drop("StartDate")), "StartDate")
  expect_error(clean_completes(drop("Duration (in seconds)")), "Duration")

  # Skipping the step makes the column optional
  expect_no_error(quiet(clean_completes(drop("Finished"), finished_only = FALSE)))
  expect_no_error(quiet(clean_completes(drop("Status"), drop_previews = FALSE)))

  bad_date <- raw
  bad_date$StartDate <- as.character(raw$StartDate)
  expect_error(clean_completes(bad_date), "must be a date-time")

  bad_duration <- raw
  bad_duration$`Duration (in seconds)` <- as.character(raw$`Duration (in seconds)`)
  expect_error(clean_completes(bad_duration), "must be numeric")
})

test_that("clean_completes validates its arguments", {
  expect_error(clean_completes("x"), "must be a data frame")
  expect_error(clean_completes(fixture(), finished_only = "yes"), "finished_only")
  expect_error(clean_completes(fixture(), drop_previews = NA), "drop_previews")
})

test_that("the quick-start pipeline runs end to end", {
  path <- withr::local_tempfile(fileext = ".csv")
  raw <- quiet(clean_completes(strip_pii(fixture())))

  cb <- build_codebook(raw)
  cb$name[cb$column == "Q3"] <- "satisfaction"
  cb$scale[cb$column == "Q3"] <- "satisfaction_5"
  quiet(write_codebook(cb, path))

  cb <- read_codebook(path)
  df <- quiet(raw |> apply_codebook(cb) |> apply_scales(cb))

  f <- as_scale_factor(df$satisfaction)
  expect_s3_class(f, "ordered")
  expect_equal(length(f), 51)
  expect_false(any(c("recipient_email", "RecipientEmail") %in% names(df)))
})
