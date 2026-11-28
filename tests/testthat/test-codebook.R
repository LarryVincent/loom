# --- build_codebook -----------------------------------------------------------

test_that("build_codebook returns one row per column", {
  raw <- fixture_clean()
  cb <- build_codebook(raw)

  expect_s3_class(cb, "tbl_df")
  expect_named(cb, c("column", "qid", "name", "question", "item_text", "scale"))
  expect_equal(cb$column, names(raw))
  expect_true(all(is.na(cb$scale)))
  expect_true(all(purrr::map_lgl(cb, is.character)))
  expect_false(anyDuplicated(cb$name) > 0)
})

test_that("build_codebook fills qid, question and item text", {
  cb <- build_codebook(fixture_clean())
  row <- function(col) as.list(cb[cb$column == col, ])

  # Matrix item: HTML stripped from the question, item text from the row
  expect_equal(row("Q2_3")$qid, "QID2")
  expect_equal(
    row("Q2_3")$question,
    "How much do you agree or disagree with each statement about the service?"
  )
  expect_equal(row("Q2_3")$item_text, "It is reliable")

  # Loop and merge: the loop label is the item text
  expect_equal(row("1_Q4")$qid, "QID4")
  expect_equal(row("1_Q4")$name, "x1_q4")
  expect_equal(row("1_Q4")$question, "How well does this name fit the service?")
  expect_equal(row("2_Q4")$item_text, "Concept B")

  # NPS and its group column share a question
  expect_equal(row("Q5_NPS_GROUP")$qid, "QID5")
  expect_equal(row("Q5")$question, row("Q5_NPS_GROUP")$question)
  expect_false(grepl("<", row("Q5")$question))

  # Multi-select: "Selected Choice" is removed from the item text
  expect_equal(row("Q6_1")$item_text, "Mobile app")
  expect_equal(row("Q6_4_TEXT")$item_text, "Other (please specify) - Text")

  # Single questions have no item text
  expect_identical(row("Q1")$item_text, NA_character_)

  # Metadata: no qid, description as the question
  expect_identical(row("StartDate")$qid, NA_character_)
  expect_equal(row("Duration (in seconds)")$name, "duration_in_seconds")
  expect_equal(row("Status")$question, "Response Type")

  # Columns the column map does not know fall back to their variable label
  expect_equal(row("doi")$question, "Date of interview")
  expect_identical(row("doi")$qid, NA_character_)
})

test_that("build_codebook accepts explicit questions and colmap", {
  raw <- fixture()
  questions <- attr(raw, "questions")
  colmap <- attr(raw, "column_map")
  expected <- build_codebook(raw)

  bare <- tibble::as_tibble(as.data.frame(raw, check.names = FALSE))
  attr(bare, "questions") <- NULL
  attr(bare, "column_map") <- NULL
  expect_equal(build_codebook(bare, questions = questions, colmap = colmap), expected)
})

test_that("build_codebook errors when metadata is missing or malformed", {
  raw <- fixture()
  questions <- attr(raw, "questions")
  colmap <- attr(raw, "column_map")
  bare <- raw
  attr(bare, "questions") <- NULL
  attr(bare, "column_map") <- NULL

  expect_error(build_codebook(bare), "questions.*colmap")
  expect_error(build_codebook(bare, questions = questions), "colmap")
  expect_error(build_codebook(bare, colmap = colmap), "questions")
  expect_error(build_codebook("x"), "must be a data frame")
  expect_error(build_codebook(bare, questions = questions["qid"], colmap = colmap), "question")
  expect_error(build_codebook(bare, questions = questions, colmap = colmap["qname"]), "ImportId")
  expect_error(build_codebook(bare, questions = "x", colmap = colmap), "must be a data frame")
})

# --- write_codebook / read_codebook -------------------------------------------

test_that("the codebook round-trips through CSV", {
  cb <- fixture_codebook()
  path <- withr::local_tempfile(fileext = ".csv")

  expect_message(out <- write_codebook(cb, path), "Wrote codebook")
  expect_identical(out, cb)
  expect_invisible(quiet(write_codebook(cb, path, overwrite = TRUE)))
  expect_equal(read_codebook(path), cb)
})

test_that("write_codebook will not clobber an edited file by default", {
  cb <- fixture_codebook()
  path <- withr::local_tempfile(fileext = ".csv")
  quiet(write_codebook(cb, path))

  expect_error(write_codebook(cb, path), "already exists")
  expect_no_error(quiet(write_codebook(cb, path, overwrite = TRUE)))
})

test_that("write_codebook validates its input", {
  path <- withr::local_tempfile(fileext = ".csv")
  cb <- fixture_codebook()

  expect_error(write_codebook(cb["column"], path), "missing required column")
  expect_error(write_codebook("x", path), "must be a data frame")
  expect_error(write_codebook(cb, 1), "path")
  expect_error(write_codebook(cb, path, overwrite = NA), "overwrite")
  expect_false(file.exists(path))
})

test_that("read_codebook reads hand-edited files", {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c(
    "column,qid,name,question,item_text,scale,notes",
    "Q1,QID1, used ,Used it?,,yes_no,my note",
    "Q3,QID3,satisfaction,How satisfied?,,  ,"
  ), path)

  cb <- read_codebook(path)
  expect_equal(cb$name, c("used", "satisfaction"))
  expect_identical(cb$scale, c("yes_no", NA))
  expect_identical(cb$item_text, c(NA_character_, NA_character_))
  expect_equal(cb$notes, c("my note", NA))
})

test_that("read_codebook errors on missing or malformed files", {
  expect_error(read_codebook(withr::local_tempfile()), "does not exist")
  expect_error(read_codebook(1), "path")

  no_scale <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("column,qid,name,question,item_text", "Q1,QID1,q1,Text,"), no_scale)
  expect_error(read_codebook(no_scale), "scale")

  dupes <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("column,qid,name,question,item_text,scale", "Q1,,a,,,", "Q1,,b,,,"), dupes)
  expect_error(read_codebook(dupes), "more than once")

  blank <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("column,qid,name,question,item_text,scale", ",,a,,,", "Q1,,b,,,"), blank)
  expect_error(read_codebook(blank), "no")
})

# --- apply_codebook -----------------------------------------------------------

test_that("apply_codebook renames columns to the codebook names", {
  raw <- fixture_clean()
  cb <- fixture_codebook()
  df <- apply_codebook(raw, cb)

  expect_equal(names(df), cb$name)
  expect_equal(nrow(df), nrow(raw))
  expect_equal(unclass(df$satisfaction), unclass(raw$Q3), ignore_attr = TRUE)
})

test_that("apply_codebook sets variable labels from question and item text", {
  df <- apply_codebook(fixture_clean(), fixture_codebook())

  expect_identical(
    labelled::var_label(df$satisfaction),
    "Overall, how satisfied are you with the service?"
  )
  expect_identical(
    labelled::var_label(df$q2_1),
    "How much do you agree or disagree with each statement about the service? - It is easy to use"
  )
  expect_identical(
    labelled::var_label(df$x1_q4),
    "How well does this name fit the service? - Concept A"
  )
})

test_that("labels set by apply_codebook survive dplyr verbs", {
  df <- apply_codebook(fixture_clean(), fixture_codebook()) |>
    dplyr::filter(!is.na(satisfaction)) |>
    dplyr::arrange(dplyr::desc(start_date)) |>
    dplyr::select(response_id, satisfaction)

  expect_identical(
    labelled::var_label(df$satisfaction),
    "Overall, how satisfied are you with the service?"
  )
})

test_that("apply_codebook leaves unlisted columns and blank fields alone", {
  raw <- fixture_clean()
  cb <- fixture_codebook()
  cb <- cb[cb$column %in% c("Q1", "Q3", "Q7"), ]
  cb$name[cb$column == "Q7"] <- NA
  cb$question[cb$column == "Q7"] <- NA
  cb$question[cb$column == "Q1"] <- NA
  cb$item_text[cb$column == "Q1"] <- "Item only"

  df <- apply_codebook(raw, cb)
  expect_equal(
    names(df),
    replace(names(raw), match(c("Q1", "Q3"), names(raw)), c("used_recently", "satisfaction"))
  )
  expect_identical(df$StartDate, raw$StartDate)
  # Blank name keeps the column name; no question keeps the existing label
  expect_identical(df$Q7, raw$Q7)
  expect_identical(labelled::var_label(df$used_recently), "Item only")
})

test_that("apply_codebook errors on codebook columns missing from the data", {
  raw <- fixture_clean()
  cb <- build_codebook(fixture())

  expect_error(apply_codebook(raw, cb), "Q2_DO_1")
  expect_error(apply_codebook(raw, cb), "not found")
})

test_that("apply_codebook errors on duplicate names", {
  raw <- fixture_clean()
  cb <- fixture_codebook()

  twice <- cb
  twice$name[twice$column %in% c("Q5", "Q7")] <- "same"
  expect_error(apply_codebook(raw, twice), "duplicate column name.*same")

  # A name that collides with a column the codebook does not list
  clash <- cb[cb$column == "Q3", ]
  clash$name <- "Q1"
  expect_error(apply_codebook(raw, clash), "duplicate column name")
})

test_that("apply_codebook validates its arguments", {
  cb <- fixture_codebook()
  expect_error(apply_codebook("x", cb), "must be a data frame")
  expect_error(apply_codebook(fixture_clean(), cb[c("column", "name")]), "missing required column")
  expect_error(apply_codebook(fixture_clean(), rbind(cb, cb[1, ])), "more than once")
})
