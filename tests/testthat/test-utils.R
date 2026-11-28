test_that("norm_name ignores case and punctuation", {
  expect_equal(norm_name("Duration (in seconds)"), norm_name("duration_in_seconds"))
  expect_equal(norm_name("IPAddress"), "ipaddress")
})

test_that("find_col finds a column or returns NULL", {
  df <- data.frame(`Duration (in seconds)` = 1, check.names = FALSE)
  expect_equal(find_col(df, "duration_in_seconds"), "Duration (in seconds)")
  expect_null(find_col(df, "Finished"))
})

test_that("strip_html removes tags and entities", {
  expect_equal(
    strip_html("<div>How <strong>likely</strong>&nbsp;are  you?</div>"),
    "How likely are you?"
  )
  expect_equal(strip_html("Fish &amp; chips"), "Fish & chips")
  expect_equal(strip_html("It&#39;s &quot;fine&quot;"), "It's \"fine\"")
  expect_identical(strip_html(NA_character_), NA_character_)
})

test_that("snake_stub suggests clean, unique names", {
  expect_equal(
    snake_stub(c(
      "StartDate", "IPAddress", "Duration (in seconds)", "Q_RecaptchaScore",
      "Q5_NPS_GROUP", "1_Q4", "Q6_4_TEXT", "ResponseId"
    )),
    c(
      "start_date", "ip_address", "duration_in_seconds", "q_recaptcha_score",
      "q5_nps_group", "x1_q4", "q6_4_text", "response_id"
    )
  )
  expect_equal(snake_stub(c("Q1", "q1", "??")), c("q1", "q1_1", "x"))
})

test_that("blank_to_na trims and blanks", {
  expect_identical(blank_to_na(c(" a ", "  ", "", NA)), c("a", NA, NA, NA))
})

test_that("argument checks fail with clear errors", {
  expect_error(check_data_frame(1), "must be a data frame")
  expect_error(check_string(c("a", "b")), "single non-empty string")
  expect_error(check_string(""), "single non-empty string")
  expect_error(check_string(NA_character_), "single non-empty string")
  expect_error(check_flag(NA), "`TRUE` or `FALSE`")
  expect_invisible(check_flag(TRUE))
})

test_that("plain_var_label returns a bare string or NA", {
  x <- structure(1:2, label = c(Q1 = "A question"))
  expect_identical(plain_var_label(x), "A question")
  expect_identical(plain_var_label(1:2), NA_character_)
})
