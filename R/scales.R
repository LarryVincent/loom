#' Library of response scales
#'
#' A named list of the response scales that recur across studies. Each scale
#' is a named integer vector of `label = code`, in scale order. Use a scale by
#' name in the codebook's `scale` column or in [recode_scale()].
#'
#' Labels are matched exactly, so the wording below is the wording a survey
#' must use. If a survey words a scale differently, pass your own named vector
#' to [recode_scale()], or extend the library through the `scales` argument of
#' [apply_scales()].
#'
#' @format A named list of 17 named integer vectors:
#' \describe{
#'   \item{`agree_4`}{1 "Disagree extremely", 2 "Disagree somewhat",
#'     3 "Agree somewhat", 4 "Agree extremely". A forced-choice agreement
#'     scale with no midpoint.}
#'   \item{`agree_5`}{1 "Strongly disagree", 2 "Somewhat disagree",
#'     3 "Neither agree nor disagree", 4 "Somewhat agree", 5 "Strongly agree".}
#'   \item{`satisfaction_5`}{1 "Extremely dissatisfied", 2 "Dissatisfied",
#'     3 "Neutral", 4 "Satisfied", 5 "Extremely satisfied".}
#'   \item{`importance_5`}{1 "Not at all important", 2 "Slightly important",
#'     3 "Moderately important", 4 "Very important", 5 "Extremely important".}
#'   \item{`intent_5`}{1 "Not at all likely", 2 "A little likely",
#'     3 "Somewhat likely", 4 "Very likely", 5 "Extremely likely".}
#'   \item{`likelihood_5`}{1 "Not at all likely", 2 "Slightly likely",
#'     3 "Moderately likely", 4 "Very likely", 5 "Extremely likely". The same
#'     construct as `intent_5` with different wording for points 2 and 3.}
#'   \item{`favorability_5`}{1 "Very unfavorable", 2 "Somewhat unfavorable",
#'     3 "Neither favorable nor unfavorable", 4 "Somewhat favorable",
#'     5 "Very favorable".}
#'   \item{`believability_5`}{1 "Not at all believable",
#'     2 "Slightly believable", 3 "Somewhat believable", 4 "Very believable",
#'     5 "Extremely believable".}
#'   \item{`relevance_5`}{1 "Not at all relevant", 2 "Slightly relevant",
#'     3 "Somewhat relevant", 4 "Very relevant", 5 "Extremely relevant".}
#'   \item{`differentiation_5`}{1 "Not at all different",
#'     2 "Slightly different", 3 "Somewhat different", 4 "Very different",
#'     5 "Extremely different".}
#'   \item{`well_5`}{"How well" scale: 1 "Not well at all", 2 "Slightly well",
#'     3 "Moderately well", 4 "Very well", 5 "Extremely well".}
#'   \item{`fit_5`}{1 "Does not fit at all", 2 "Fits a little",
#'     3 "Fits somewhat", 4 "Fits very well", 5 "Fits extremely well".}
#'   \item{`expectation_5`}{1 "Significantly fell short of my expectations",
#'     2 "Somewhat fell short of my expectations", 3 "Met my expectations",
#'     4 "Somewhat exceeded my expectations",
#'     5 "Significantly exceeded my expectations".}
#'   \item{`extent_5`}{1 "Not at all", 2 "To a small extent",
#'     3 "To a moderate extent", 4 "To a large extent",
#'     5 "To a very large extent".}
#'   \item{`resonance_5`}{A comparative scale: 1 "Resonates much less",
#'     2 "Resonates somewhat less", 3 "Resonates about the same",
#'     4 "Resonates somewhat more", 5 "Resonates much more".}
#'   \item{`yes_no`}{0 "No", 1 "Yes". Coded 0/1 so that the mean is the
#'     share answering yes.}
#'   \item{`yes_no_unsure`}{1 "Yes", 2 "No", 3 "Unsure". Nominal: the codes
#'     follow the questionnaire order and are not a ranking.}
#' }
#' @seealso [recode_scale()], [apply_scales()]
#' @export
#' @examples
#' names(scales_lib)
#' scales_lib$agree_5
#'
#' x <- c("Somewhat agree", "Strongly disagree", NA)
#' recode_scale(x, "agree_5")
scales_lib <- list(
  agree_4 = c(
    "Disagree extremely" = 1L,
    "Disagree somewhat" = 2L,
    "Agree somewhat" = 3L,
    "Agree extremely" = 4L
  ),
  agree_5 = c(
    "Strongly disagree" = 1L,
    "Somewhat disagree" = 2L,
    "Neither agree nor disagree" = 3L,
    "Somewhat agree" = 4L,
    "Strongly agree" = 5L
  ),
  satisfaction_5 = c(
    "Extremely dissatisfied" = 1L,
    "Dissatisfied" = 2L,
    "Neutral" = 3L,
    "Satisfied" = 4L,
    "Extremely satisfied" = 5L
  ),
  importance_5 = c(
    "Not at all important" = 1L,
    "Slightly important" = 2L,
    "Moderately important" = 3L,
    "Very important" = 4L,
    "Extremely important" = 5L
  ),
  intent_5 = c(
    "Not at all likely" = 1L,
    "A little likely" = 2L,
    "Somewhat likely" = 3L,
    "Very likely" = 4L,
    "Extremely likely" = 5L
  ),
  likelihood_5 = c(
    "Not at all likely" = 1L,
    "Slightly likely" = 2L,
    "Moderately likely" = 3L,
    "Very likely" = 4L,
    "Extremely likely" = 5L
  ),
  favorability_5 = c(
    "Very unfavorable" = 1L,
    "Somewhat unfavorable" = 2L,
    "Neither favorable nor unfavorable" = 3L,
    "Somewhat favorable" = 4L,
    "Very favorable" = 5L
  ),
  believability_5 = c(
    "Not at all believable" = 1L,
    "Slightly believable" = 2L,
    "Somewhat believable" = 3L,
    "Very believable" = 4L,
    "Extremely believable" = 5L
  ),
  relevance_5 = c(
    "Not at all relevant" = 1L,
    "Slightly relevant" = 2L,
    "Somewhat relevant" = 3L,
    "Very relevant" = 4L,
    "Extremely relevant" = 5L
  ),
  differentiation_5 = c(
    "Not at all different" = 1L,
    "Slightly different" = 2L,
    "Somewhat different" = 3L,
    "Very different" = 4L,
    "Extremely different" = 5L
  ),
  well_5 = c(
    "Not well at all" = 1L,
    "Slightly well" = 2L,
    "Moderately well" = 3L,
    "Very well" = 4L,
    "Extremely well" = 5L
  ),
  fit_5 = c(
    "Does not fit at all" = 1L,
    "Fits a little" = 2L,
    "Fits somewhat" = 3L,
    "Fits very well" = 4L,
    "Fits extremely well" = 5L
  ),
  expectation_5 = c(
    "Significantly fell short of my expectations" = 1L,
    "Somewhat fell short of my expectations" = 2L,
    "Met my expectations" = 3L,
    "Somewhat exceeded my expectations" = 4L,
    "Significantly exceeded my expectations" = 5L
  ),
  extent_5 = c(
    "Not at all" = 1L,
    "To a small extent" = 2L,
    "To a moderate extent" = 3L,
    "To a large extent" = 4L,
    "To a very large extent" = 5L
  ),
  resonance_5 = c(
    "Resonates much less" = 1L,
    "Resonates somewhat less" = 2L,
    "Resonates about the same" = 3L,
    "Resonates somewhat more" = 4L,
    "Resonates much more" = 5L
  ),
  yes_no = c(
    "No" = 0L,
    "Yes" = 1L
  ),
  yes_no_unsure = c(
    "Yes" = 1L,
    "No" = 2L,
    "Unsure" = 3L
  )
)

# Turn a scale name or a named vector into a validated named integer vector.
resolve_scale <- function(scale, scales = scales_lib, call = rlang::caller_env()) {
  if (rlang::is_string(scale) && is.null(names(scale))) {
    if (!scale %in% names(scales)) {
      cli::cli_abort(c(
        "Unknown scale {.val {scale}}.",
        i = "Available scales: {.val {names(scales)}}."
      ), call = call)
    }
    scale <- scales[[scale]]
  }

  labels <- names(scale)
  ok <- is.numeric(scale) && length(scale) > 0 &&
    !is.null(labels) && !anyNA(labels) && all(nzchar(labels)) &&
    !anyNA(scale) && all(scale == trunc(scale))
  if (!ok) {
    cli::cli_abort(c(
      "{.arg scale} must be the name of a scale or a named vector of whole-number codes.",
      i = "For example {.code c(\"No\" = 0, \"Yes\" = 1)}."
    ), call = call)
  }
  labels <- stringr::str_trim(labels)
  if (anyDuplicated(labels) > 0 || anyDuplicated(scale) > 0) {
    cli::cli_abort("{.arg scale} must not repeat a label or a code.", call = call)
  }
  stats::setNames(as.integer(scale), labels)
}

#' Recode text labels to a labelled integer
#'
#' Converts the text responses in `x` to their integer codes on `scale`. The
#' whole label must match, after trimming surrounding whitespace: nothing is
#' matched on a first word or a partial string. Any response that is not on
#' the scale is an error that lists the offending values, never a silent
#' `NA`. Missing values stay missing.
#'
#' @param x A character vector or factor of response labels.
#' @param scale Either the name of a scale in [scales_lib], such as
#'   `"agree_5"`, or a named vector of `label = code`.
#'
#' @return A [haven::labelled()] integer vector with the scale as its value
#'   labels. The variable label of `x`, if any, is kept. A vector that already
#'   carries exactly this scale is returned unchanged, so recoding twice is
#'   harmless.
#' @seealso [apply_scales()] to recode every column named in a codebook,
#'   [as_scale_factor()] to turn the result into an ordered factor.
#' @export
#' @examples
#' raw <- example_survey()
#' recode_scale(raw$Q3, "satisfaction_5")
#'
#' # A custom scale
#' recode_scale(c("Low", "High", NA), c("Low" = 1, "High" = 2))
#'
#' # Labels that are not on the scale are an error
#' try(recode_scale(c("Very unfavorable", "Sort of favorable"), "favorability_5"))
recode_scale <- function(x, scale) {
  scale <- resolve_scale(scale)

  if (haven::is.labelled(x)) {
    if (identical(attr(x, "labels", exact = TRUE), scale)) {
      return(x)
    }
    cli::cli_abort("{.arg x} is already labelled with a different scale.")
  }
  if (!is.character(x) && !is.factor(x)) {
    cli::cli_abort(c(
      "{.arg x} must be a character vector or factor of response labels, not {.obj_type_friendly {x}}.",
      i = "Was the survey pulled with numeric codes instead of labels?"
    ))
  }

  values <- stringr::str_trim(as.character(x))
  codes <- unname(scale[match(values, names(scale))])
  unmatched <- unique(values[!is.na(values) & is.na(codes)])
  if (length(unmatched) > 0) {
    cli::cli_abort(
      c(
        "{length(unmatched)} response label{?s} {?is/are} not on the scale: {.val {unmatched}}.",
        i = "Scale labels: {.val {names(scale)}}."
      ),
      class = "tartan_error_unmatched_label"
    )
  }

  label <- plain_var_label(x)
  haven::labelled(codes, labels = scale, label = if (is.na(label)) NULL else label)
}

#' Recode every scaled column named in a codebook
#'
#' Runs [recode_scale()] on each column whose codebook `scale` is filled in.
#' Columns are looked up by the codebook's `name`, so call this after
#' [apply_codebook()]; if a `name` is not in `df` the original `column` name
#' is tried instead. Rows with a blank `scale` are skipped.
#'
#' @param df A data frame of survey responses.
#' @param codebook A codebook from [read_codebook()] or [build_codebook()]
#'   with the `scale` column filled in.
#' @param scales The named list that scale names are looked up in. Defaults
#'   to [scales_lib]; extend it for project-specific scales with
#'   `c(scales_lib, list(my_scale = c("Low" = 1, "High" = 2)))`.
#'
#' @return `df` with the scaled columns recoded to [haven::labelled()]
#'   integers.
#' @export
#' @examples
#' raw <- example_survey() |>
#'   clean_completes()
#' cb <- build_codebook(raw)
#'
#' # Normally you fill these in by editing the CSV. Here, in code:
#' cb$name[cb$column == "Q3"] <- "satisfaction"
#' cb$scale[cb$column == "Q3"] <- "satisfaction_5"
#' cb$scale[cb$qid %in% "QID2"] <- "agree_5"
#'
#' df <- raw |>
#'   apply_codebook(cb) |>
#'   apply_scales(cb)
#'
#' df$satisfaction
apply_scales <- function(df, codebook, scales = scales_lib) {
  check_data_frame(df)
  codebook <- validate_codebook(codebook)
  if (!rlang::is_list(scales) || !rlang::is_named(scales)) {
    cli::cli_abort("{.arg scales} must be a named list of scales.")
  }

  todo <- codebook[!is.na(codebook$scale), ]
  if (nrow(todo) == 0) {
    cli::cli_inform(c(i = "No codebook rows have a {.field scale}; nothing recoded."))
    return(df)
  }

  unknown <- setdiff(todo$scale, names(scales))
  if (length(unknown) > 0) {
    cli::cli_abort(c(
      "Unknown scale{?s} in the codebook: {.val {unknown}}.",
      i = "Available scales: {.val {names(scales)}}."
    ))
  }

  cols <- dplyr::case_when(
    todo$name %in% names(df) ~ todo$name,
    todo$column %in% names(df) ~ todo$column
  )
  if (anyNA(cols)) {
    cli::cli_abort(
      "Codebook column{?s} not found in {.arg df}: {.val {todo$column[is.na(cols)]}}."
    )
  }

  # A loop rather than purrr::map2(), which would wrap each error in its own
  # "In index: i" layer and bury the column name.
  for (i in seq_along(cols)) {
    col <- cols[[i]]
    scale <- todo$scale[[i]]
    df[[col]] <- rlang::try_fetch(
      recode_scale(df[[col]], scales[[scale]]),
      error = function(cnd) {
        cli::cli_abort(
          "Can't recode column {.field {col}} with scale {.val {scale}}.",
          parent = cnd
        )
      }
    )
  }
  cli::cli_inform(c(v = "Recoded {length(cols)} column{?s} to labelled integers."))
  df
}

#' Convert a labelled integer to an ordered factor
#'
#' Turns the output of [recode_scale()] into an ordered factor whose levels
#' are the scale labels in code order, ready for plotting or tabulating.
#' Scale points nobody chose are kept as empty levels.
#'
#' @param x A [haven::labelled()] vector, as returned by [recode_scale()].
#' @param reverse If `TRUE`, the level order is reversed (highest code
#'   first).
#'
#' @return An ordered factor.
#' @export
#' @examples
#' raw <- example_survey()
#' sat <- recode_scale(raw$Q3, "satisfaction_5")
#'
#' table(as_scale_factor(sat))
#' levels(as_scale_factor(sat, reverse = TRUE))
as_scale_factor <- function(x, reverse = FALSE) {
  check_flag(reverse)
  labels <- attr(x, "labels", exact = TRUE)
  if (!haven::is.labelled(x) || is.null(labels)) {
    cli::cli_abort(c(
      "{.arg x} must be a labelled vector with value labels.",
      i = "Recode it first with {.fn recode_scale} or {.fn apply_scales}."
    ))
  }

  labels <- sort(labels, decreasing = reverse)
  values <- unclass(x)
  unlabelled <- unique(values[!is.na(values) & !values %in% labels])
  if (length(unlabelled) > 0) {
    cli::cli_abort("{.arg x} contains code{?s} with no value label: {.val {unlabelled}}.")
  }

  factor(
    names(labels)[match(values, labels)],
    levels = names(labels),
    ordered = TRUE
  )
}
