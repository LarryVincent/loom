# --- scales_lib ---------------------------------------------------------------

test_that("scales_lib holds the expected, well-formed scales", {
  expect_named(scales_lib, c(
    "agree_4", "agree_5", "satisfaction_5", "importance_5", "intent_5",
    "likelihood_5", "favorability_5", "believability_5", "relevance_5",
    "differentiation_5", "well_5", "fit_5", "expectation_5", "extent_5",
    "resonance_5", "yes_no", "yes_no_unsure"
  ))

  purrr::iwalk(scales_lib, \(scale, name) {
    expect_type(scale, "integer")
    expect_false(is.null(names(scale)), label = name)
    expect_false(anyDuplicated(names(scale)) > 0, label = name)
    expect_false(is.unsorted(scale, strictly = TRUE), label = name)
    expect_identical(resolve_scale(scale), scale, label = name)
  })

  five <- grep("_5$", names(scales_lib), value = TRUE)
  purrr::walk(scales_lib[five], \(scale) expect_equal(unname(scale), 1:5))
  expect_equal(unname(scales_lib$agree_4), 1:4)
})

test_that("scale wording is exact", {
  expect_equal(names(scales_lib$agree_4)[c(1, 4)], c("Disagree extremely", "Agree extremely"))
  expect_equal(names(scales_lib$agree_5)[3], "Neither agree nor disagree")
  expect_equal(names(scales_lib$satisfaction_5)[c(1, 3)], c("Extremely dissatisfied", "Neutral"))
  expect_equal(names(scales_lib$intent_5)[2:3], c("A little likely", "Somewhat likely"))
  expect_equal(names(scales_lib$likelihood_5)[2:3], c("Slightly likely", "Moderately likely"))
  expect_equal(names(scales_lib$well_5)[1], "Not well at all")
  expect_equal(names(scales_lib$expectation_5)[3], "Met my expectations")
  expect_equal(scales_lib$yes_no, c("No" = 0L, "Yes" = 1L))
  expect_equal(scales_lib$yes_no_unsure, c("Yes" = 1L, "No" = 2L, "Unsure" = 3L))
})

# --- recode_scale -------------------------------------------------------------

test_that("recode_scale returns a labelled integer", {
  x <- c("Somewhat agree", "Strongly disagree", NA, "Strongly agree")
  out <- recode_scale(x, "agree_5")

  expect_s3_class(out, "haven_labelled")
  expect_type(unclass(out), "integer")
  expect_equal(as.integer(out), c(4L, 1L, NA, 5L))
  expect_identical(attr(out, "labels"), scales_lib$agree_5)
})

test_that("recode_scale matches the whole label, not the first word", {
  # The audited first-word matcher turned "Very unfavorable" into 4.
  x <- c("Very unfavorable", "Very favorable", "Somewhat unfavorable", "Somewhat favorable")
  expect_equal(as.integer(recode_scale(x, "favorability_5")), c(1L, 5L, 2L, 4L))
})

test_that("recode_scale trims whitespace but is otherwise exact", {
  expect_equal(as.integer(recode_scale(c("  Yes", "No  ", " Yes "), "yes_no")), c(1L, 0L, 1L))
  expect_error(recode_scale("yes", "yes_no"), class = "tartan_error_unmatched_label")
  expect_error(recode_scale("", "yes_no"), class = "tartan_error_unmatched_label")
})

test_that("recode_scale lists every unmatched label", {
  x <- c("Very favorable", "Sort of favorable", "Meh", "Meh", NA)
  expect_error(recode_scale(x, "favorability_5"), "2 response labels are not on the scale")
  expect_error(recode_scale(x, "favorability_5"), "Sort of favorable")
  expect_error(recode_scale(x, "favorability_5"), "Meh")
  expect_error(recode_scale(x, "favorability_5"), "Very unfavorable")
})

test_that("recode_scale keeps the variable label", {
  raw <- fixture()
  out <- recode_scale(raw$Q3, "satisfaction_5")
  expect_identical(
    labelled::var_label(out),
    "Overall, how satisfied are you with the service?"
  )
  expect_equal(sum(is.na(out)), sum(is.na(raw$Q3)))

  expect_null(labelled::var_label(recode_scale(c("Yes", "No"), "yes_no")))
})

test_that("recode_scale accepts factors and custom named vectors", {
  x <- factor(c("High", "Low", NA, "High"))
  out <- recode_scale(x, c("Low" = 1, " High " = 2))

  expect_equal(as.integer(out), c(2L, 1L, NA, 2L))
  expect_identical(attr(out, "labels"), c("Low" = 1L, "High" = 2L))
})

test_that("recode_scale is idempotent", {
  once <- recode_scale(c("Yes", "No", NA), "yes_no")
  expect_identical(recode_scale(once, "yes_no"), once)
  expect_error(recode_scale(once, "yes_no_unsure"), "different scale")
})

test_that("recode_scale rejects input that is not text", {
  expect_error(recode_scale(1:3, "agree_5"), "character vector or factor")
  expect_error(recode_scale(c(TRUE, NA), "yes_no"), "character vector or factor")
})

test_that("recode_scale rejects bad scales", {
  x <- c("a", "b")
  expect_error(recode_scale(x, "no_such_scale"), "Unknown scale")
  expect_error(recode_scale(x, "no_such_scale"), "agree_5")
  expect_error(recode_scale(x, c(1, 2)), "named vector")
  expect_error(recode_scale(x, c(a = "1", b = "2")), "named vector")
  expect_error(recode_scale(x, c(a = 1.5, b = 2)), "whole-number")
  expect_error(recode_scale(x, c(a = 1, b = NA)), "named vector")
  expect_error(recode_scale(x, stats::setNames(1:2, c("a", ""))), "named vector")
  expect_error(recode_scale(x, numeric()), "named vector")
  expect_error(recode_scale(x, c(a = 1, a = 2)), "repeat")
  expect_error(recode_scale(x, c(a = 1, b = 1)), "repeat")
})

# --- apply_scales -------------------------------------------------------------

test_that("apply_scales recodes every column with a scale", {
  cb <- fixture_codebook()
  renamed <- apply_codebook(fixture_clean(), cb)
  expect_message(df <- apply_scales(renamed, cb), "Recoded 9 columns")

  scaled <- cb$name[!is.na(cb$scale)]
  expect_true(all(purrr::map_lgl(df[scaled], haven::is.labelled)))
  expect_identical(attr(df$satisfaction, "labels"), scales_lib$satisfaction_5)
  expect_identical(attr(df$q2_1, "labels"), scales_lib$agree_5)
  expect_identical(attr(df$used_recently, "labels"), scales_lib$yes_no)

  # Columns without a scale are untouched
  expect_identical(df[setdiff(names(df), scaled)], renamed[setdiff(names(df), scaled)])
  # The variable label from apply_codebook is kept
  expect_identical(
    labelled::var_label(df$satisfaction),
    "Overall, how satisfied are you with the service?"
  )
  # Values agree with the text
  expect_equal(
    as.character(as_scale_factor(df$satisfaction)),
    as.character(renamed$satisfaction)
  )
})

test_that("apply_scales works before renaming and can be run twice", {
  raw <- fixture_clean()
  cb <- fixture_codebook()

  df <- quiet(apply_scales(raw, cb))
  expect_s3_class(df$Q3, "haven_labelled")
  expect_identical(quiet(apply_scales(df, cb)), df)
})

test_that("apply_scales does nothing when no scale is filled in", {
  raw <- fixture_clean()
  expect_message(out <- apply_scales(raw, build_codebook(raw)), "nothing recoded")
  expect_identical(out, raw)
})

test_that("apply_scales accepts an extended scale list", {
  raw <- fixture_clean()
  cb <- build_codebook(raw)
  cb$scale[cb$column == "Q5_NPS_GROUP"] <- "nps_group"
  scales <- c(scales_lib, list(nps_group = c("Detractor" = 1, "Passive" = 2, "Promoter" = 3)))

  expect_error(apply_scales(raw, cb), "Unknown scale.*nps_group")
  df <- quiet(apply_scales(raw, cb, scales = scales))
  expect_equal(names(attr(df$Q5_NPS_GROUP, "labels")), c("Detractor", "Passive", "Promoter"))
})

test_that("apply_scales names the column when a label does not match", {
  raw <- fixture_clean()
  cb <- build_codebook(raw)
  cb$scale[cb$column == "Q3"] <- "agree_5"

  err <- expect_error(apply_scales(raw, cb), "Can't recode column")
  expect_match(conditionMessage(err), "Q3")
  expect_s3_class(err$parent, "tartan_error_unmatched_label")
})

test_that("apply_scales errors on missing columns and bad arguments", {
  raw <- fixture_clean()
  cb <- fixture_codebook()

  expect_error(apply_scales(raw[setdiff(names(raw), "Q3")], cb), "not found.*Q3")
  expect_error(apply_scales("x", cb), "must be a data frame")
  expect_error(apply_scales(raw, cb["column"]), "missing required column")
  expect_error(apply_scales(raw, cb, scales = list(1:3)), "named list")
  expect_error(apply_scales(raw, cb, scales = "agree_5"), "named list")
})

# --- as_scale_factor ----------------------------------------------------------

test_that("as_scale_factor returns an ordered factor in scale order", {
  x <- recode_scale(c("Satisfied", "Neutral", NA, "Extremely satisfied"), "satisfaction_5")
  f <- as_scale_factor(x)

  expect_s3_class(f, "ordered")
  expect_equal(levels(f), names(scales_lib$satisfaction_5))
  expect_equal(as.character(f), c("Satisfied", "Neutral", NA, "Extremely satisfied"))
  expect_true(f[1] > f[2])
})

test_that("as_scale_factor orders by code, not by position", {
  x <- recode_scale(c("Yes", "No"), c("Yes" = 1, "No" = 0))
  expect_equal(levels(as_scale_factor(x)), c("No", "Yes"))
})

test_that("as_scale_factor can reverse the levels", {
  x <- recode_scale(c("Satisfied", "Neutral"), "satisfaction_5")
  f <- as_scale_factor(x, reverse = TRUE)

  expect_equal(levels(f), rev(names(scales_lib$satisfaction_5)))
  expect_equal(as.character(f), c("Satisfied", "Neutral"))
  expect_true(f[1] < f[2])
})

test_that("as_scale_factor fails loudly on unusable input", {
  expect_error(as_scale_factor(1:3), "labelled vector")
  expect_error(as_scale_factor(c("a", "b")), "labelled vector")
  expect_error(as_scale_factor(haven::labelled(1:3)), "labelled vector")
  expect_error(
    as_scale_factor(haven::labelled(c(1L, 2L, 9L), c("Low" = 1L, "High" = 2L))),
    "no value label.*9"
  )
  expect_error(as_scale_factor(recode_scale("Yes", "yes_no"), reverse = "no"), "reverse")
})
