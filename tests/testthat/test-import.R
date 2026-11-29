# --- qualtrics_auth -----------------------------------------------------------

test_that("qualtrics_auth registers credentials from the environment", {
  seen <- NULL
  local_mocked_bindings(
    qualtrics_api_credentials = function(api_key, base_url, ...) {
      seen <<- list(api_key = api_key, base_url = base_url)
    }
  )
  withr::local_envvar(QUALTRICS_API_KEY = "fake-key", QUALTRICS_BASE_URL = "example.qualtrics.com")

  expect_message(out <- qualtrics_auth(), "registered")
  expect_true(out)
  expect_equal(seen, list(api_key = "fake-key", base_url = "example.qualtrics.com"))
})

test_that("qualtrics_auth accepts explicit overrides", {
  seen <- NULL
  local_mocked_bindings(
    qualtrics_api_credentials = function(api_key, base_url, ...) {
      seen <<- c(api_key, base_url)
    }
  )
  withr::local_envvar(QUALTRICS_API_KEY = "env-key", QUALTRICS_BASE_URL = "env.example.com")

  quiet(qualtrics_auth(api_key = "other-key", base_url = "other.example.com"))
  expect_equal(seen, c("other-key", "other.example.com"))
})

test_that("qualtrics_auth errors when credentials are missing", {
  local_mocked_bindings(
    qualtrics_api_credentials = function(...) stop("should not be called")
  )
  withr::local_envvar(QUALTRICS_API_KEY = NA, QUALTRICS_BASE_URL = NA)

  expect_error(qualtrics_auth(), "QUALTRICS_API_KEY.*QUALTRICS_BASE_URL")
  expect_error(qualtrics_auth(api_key = "k"), "QUALTRICS_BASE_URL")
  expect_error(qualtrics_auth(base_url = "u"), "QUALTRICS_API_KEY")
})

# --- fetch_qualtrics ----------------------------------------------------------

# Mock the three qualtRics calls with the synthetic fixture. No network.
local_mock_qualtrics <- function(calls = new.env(), env = parent.frame()) {
  raw <- fixture()
  questions <- attr(raw, "questions")
  colmap <- attr(raw, "column_map")
  attr(raw, "questions") <- NULL

  local_mocked_bindings(
    fetch_survey = function(surveyID, ...) {
      calls$fetch <- list(surveyID = surveyID, ...)
      raw
    },
    survey_questions = function(surveyID) {
      calls$questions <- surveyID
      questions
    },
    extract_colmap = function(respdata) colmap,
    .env = env
  )
  calls
}

test_that("fetch_qualtrics saves the three files and returns data invisibly", {
  calls <- local_mock_qualtrics()
  dir <- file.path(withr::local_tempdir(), "data", "raw")

  expect_invisible(quiet(fetch_qualtrics("SV_test", dir = dir)))
  out <- quiet(fetch_qualtrics("SV_test", dir = dir))

  expect_setequal(
    list.files(dir),
    c("SV_test--RAW.rds", "SV_test--QUESTIONS.rds", "SV_test--COLMAP.rds")
  )
  expect_s3_class(out, "tbl_df")
  expect_equal(nrow(out), 60)
  expect_equal(attr(out, "questions"), attr(fixture(), "questions"))
  expect_equal(attr(out, "column_map"), attr(fixture(), "column_map"))
  expect_equal(readRDS(file.path(dir, "SV_test--QUESTIONS.rds")), attr(out, "questions"))
  expect_equal(readRDS(file.path(dir, "SV_test--COLMAP.rds")), attr(out, "column_map"))
})

test_that("fetch_qualtrics requests labels and passes ... through", {
  calls <- local_mock_qualtrics()
  quiet(fetch_qualtrics("SV_test", dir = withr::local_tempdir(), verbose = FALSE))

  expect_equal(calls$fetch$surveyID, "SV_test")
  expect_true(calls$fetch$label)
  expect_false(calls$fetch$convert)
  expect_true(calls$fetch$add_column_map)
  expect_true(calls$fetch$add_var_labels)
  expect_false(calls$fetch$verbose)
  expect_equal(calls$questions, "SV_test")
})

test_that("fetch_qualtrics strips PII before anything reaches disk", {
  local_mock_qualtrics()
  dir <- withr::local_tempdir()

  out <- quiet(fetch_qualtrics("SV_test", dir = dir))
  saved <- readRDS(file.path(dir, "SV_test--RAW.rds"))

  expect_false(any(pii_cols() %in% names(out)))
  expect_false(any(pii_cols() %in% names(saved)))
  expect_true("ExternalReference" %in% names(saved))
})

test_that("fetch_qualtrics keeps PII when asked", {
  local_mock_qualtrics()
  out <- quiet(fetch_qualtrics("SV_test", dir = withr::local_tempdir(), strip_pii = FALSE))
  expect_true(all(pii_cols() %in% names(out)))
})

test_that("fetch_qualtrics rejects bad arguments", {
  local_mock_qualtrics()
  dir <- withr::local_tempdir()

  expect_error(fetch_qualtrics(123, dir = dir), "survey_id")
  expect_error(fetch_qualtrics("SV_test", dir = NULL), "dir")
  expect_error(fetch_qualtrics("SV_test", dir = dir, strip_pii = "yes"), "strip_pii")
  expect_error(fetch_qualtrics("SV_test", dir = dir, label = FALSE), "cannot be overridden")
  expect_length(list.files(dir), 0)
})

# --- read_cached --------------------------------------------------------------

test_that("read_cached round-trips a fetched pull", {
  local_mock_qualtrics()
  dir <- withr::local_tempdir()
  fetched <- quiet(fetch_qualtrics("SV_test", dir = dir))

  expect_equal(read_cached("SV_test", dir = dir), fetched)
})

test_that("read_cached restores metadata from the companion files", {
  dir <- withr::local_tempdir()
  raw <- fixture()
  bare <- raw
  attr(bare, "questions") <- NULL
  attr(bare, "column_map") <- NULL
  saveRDS(bare, file.path(dir, "SV_test--RAW.rds"))

  expect_null(attr(read_cached("SV_test", dir = dir), "questions"))

  saveRDS(attr(raw, "questions"), file.path(dir, "SV_test--QUESTIONS.rds"))
  saveRDS(attr(raw, "column_map"), file.path(dir, "SV_test--COLMAP.rds"))
  out <- read_cached("SV_test", dir = dir)
  expect_equal(attr(out, "questions"), attr(raw, "questions"))
  expect_equal(attr(out, "column_map"), attr(raw, "column_map"))
})

test_that("read_cached errors informatively when the pull is absent", {
  dir <- withr::local_tempdir()
  expect_error(read_cached("SV_missing", dir = dir), "No cached pull")
  expect_error(read_cached("SV_missing", dir = dir), "fetch_qualtrics")
  expect_error(read_cached(1), "survey_id")
  expect_error(read_cached("SV_missing", dir = 1), "dir")
})

# --- strip_pii ----------------------------------------------------------------

test_that("pii_cols lists the default identifying columns", {
  expect_setequal(
    pii_cols(),
    c(
      "RecipientLastName", "RecipientFirstName", "RecipientEmail",
      "IPAddress", "LocationLatitude", "LocationLongitude"
    )
  )
  expect_false("ExternalReference" %in% pii_cols())
})

test_that("strip_pii drops the defaults and keeps everything else", {
  raw <- fixture()
  expect_message(out <- strip_pii(raw), "Dropped 6 PII columns")

  expect_equal(names(out), setdiff(names(raw), pii_cols()))
  expect_equal(nrow(out), nrow(raw))
  expect_equal(attr(out, "questions"), attr(raw, "questions"))
  expect_equal(attr(out, "column_map"), attr(raw, "column_map"))
})

test_that("strip_pii honours a custom drop list", {
  raw <- fixture()
  out <- quiet(strip_pii(raw, drop = "ExternalReference"))
  expect_false("ExternalReference" %in% names(out))
  expect_true("RecipientEmail" %in% names(out))
})

test_that("strip_pii matches cleaned names and ignores absent ones", {
  df <- data.frame(recipient_email = "a@example.com", ip_address = "192.0.2.1", q1 = 1)
  expect_equal(names(quiet(strip_pii(df))), "q1")

  expect_no_message(out <- strip_pii(data.frame(q1 = 1)))
  expect_equal(names(out), "q1")
})

test_that("strip_pii validates its arguments", {
  expect_error(strip_pii("not a df"), "must be a data frame")
  expect_error(strip_pii(data.frame(a = 1), drop = 1), "character vector")
})

# --- example_survey -----------------------------------------------------------

test_that("example_survey has the shape of a Qualtrics pull", {
  raw <- fixture()
  meta <- c(
    "StartDate", "EndDate", "Status", "IPAddress", "Progress",
    "Duration (in seconds)", "Finished", "RecordedDate", "ResponseId",
    "RecipientLastName", "RecipientFirstName", "RecipientEmail",
    "ExternalReference", "LocationLatitude", "LocationLongitude",
    "DistributionChannel", "UserLanguage", "Q_RecaptchaScore",
    "Q_DuplicateRespondent"
  )

  expect_s3_class(raw, "tbl_df")
  expect_equal(nrow(raw), 60)
  expect_equal(names(raw)[1:19], meta)
  expect_true(all(c(
    paste0("Q2_", 1:5), paste0("Q2_DO_", 1:5), "1_Q4", "2_Q4",
    "Q5", "Q5_NPS_GROUP", "Q6_4_TEXT", "Q1", "Q7"
  ) %in% names(raw)))
  expect_s3_class(raw$StartDate, "POSIXct")
  expect_type(raw$Finished, "logical")
  expect_true(any(!raw$Finished))
  expect_true(anyNA(raw$Q3))
  expect_true(all(raw$Q5 %in% c(0:10, NA)))

  expect_named(attr(raw, "questions"), c("qid", "qname", "question", "force_resp"))
  expect_named(
    attr(raw, "column_map"),
    c("qname", "description", "main", "sub", "ImportId", "timeZone", "choiceId")
  )
  expect_equal(attr(raw, "column_map")$qname, names(raw))
})

test_that("the fixture contains only reserved, synthetic identifiers", {
  raw <- fixture()
  expect_true(all(grepl("@example\\.com$", raw$RecipientEmail)))
  expect_true(all(grepl("^(192\\.0\\.2|198\\.51\\.100|203\\.0\\.113)\\.", raw$IPAddress)))
})
