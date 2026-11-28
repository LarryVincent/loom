#' Keep completed responses and tidy the raw columns
#'
#' The first cleaning step after import. It runs on the raw Qualtrics column
#' names, before [build_codebook()], and:
#'
#' * drops display-order columns (names containing `_DO_`);
#' * simplifies `_selected_choice_` in column names, so
#'   `Q8_Selected_Choice_1` becomes `Q8_1`;
#' * keeps finished responses, if `finished_only = TRUE`;
#' * drops survey previews, tests and spam, if `drop_previews = TRUE`;
#' * adds `doi`, the date of interview, and `loi`, the length of interview
#'   in minutes.
#'
#' `doi` is the date of `StartDate` in `StartDate`'s own time zone. qualtRics
#' sets that to the R session's time zone unless [fetch_qualtrics()] is called
#' with `time_zone = ...`, so the same response can land on a different date
#' on a machine in another time zone. Pass `time_zone` to pin it.
#'
#' `Finished` and `Status` are understood whether they arrive as labels
#' (`TRUE`, `"IP Address"`, `"Survey Preview"`) or as numeric codes (`1`,
#' `0`, `1`). A response whose `Finished` value is missing counts as
#' unfinished.
#'
#' The `"questions"` and `"column_map"` attributes from [fetch_qualtrics()]
#' are kept, so the result can go straight to [build_codebook()].
#'
#' @param df A raw data frame from [fetch_qualtrics()] or [read_cached()].
#' @param finished_only Keep only responses with `Finished` true?
#' @param drop_previews Drop responses whose `Status` marks a survey preview,
#'   test or spam? Set to `FALSE` to build a pipeline on preview data before
#'   a survey goes to field.
#'
#' @return A tibble with fewer rows and columns than `df`, plus `doi` and
#'   `loi`.
#' @export
#' @examples
#' raw <- example_survey()
#' dim(raw)
#'
#' completes <- clean_completes(raw)
#' dim(completes)
#' completes[c("ResponseId", "doi", "loi")]
#'
#' # Keep everything, including previews and partial responses
#' everyone <- clean_completes(raw, finished_only = FALSE, drop_previews = FALSE)
#' nrow(everyone)
clean_completes <- function(df, finished_only = TRUE, drop_previews = TRUE) {
  check_data_frame(df)
  check_flag(finished_only)
  check_flag(drop_previews)

  out <- tibble::as_tibble(df)
  is_do <- grepl("_DO_", names(out), ignore.case = TRUE)
  out <- out[!is_do]

  new_names <- stringr::str_replace(
    names(out),
    stringr::regex("_selected_choice(_|$)", ignore_case = TRUE),
    "\\1"
  )
  dupes <- unique(new_names[duplicated(new_names)])
  if (length(dupes) > 0) {
    cli::cli_abort(
      "Simplifying {.code _selected_choice_} would create duplicate column name{?s}: {.val {dupes}}."
    )
  }
  names(out) <- new_names

  keep <- rep(TRUE, nrow(out))
  if (finished_only) {
    keep <- keep & is_finished(out[[need_col(out, "Finished", "finished_only")]])
  }
  if (drop_previews) {
    keep <- keep & !is_preview(out[[need_col(out, "Status", "drop_previews")]])
  }
  out <- out[keep, ]

  start <- out[[need_col(out, "StartDate")]]
  if (!inherits(start, c("POSIXct", "Date"))) {
    cli::cli_abort("{.field StartDate} must be a date-time, not {.obj_type_friendly {start}}.")
  }
  duration <- out[[need_col(out, "Duration (in seconds)")]]
  if (!is.numeric(duration)) {
    cli::cli_abort("{.field Duration (in seconds)} must be numeric, not {.obj_type_friendly {duration}}.")
  }
  out$doi <- if (inherits(start, "Date")) {
    start
  } else {
    as.Date(start, tz = attr(start, "tzone", exact = TRUE) %||% "")
  }
  out$loi <- as.numeric(duration) / 60
  labelled::var_label(out$doi) <- "Date of interview"
  labelled::var_label(out$loi) <- "Length of interview (minutes)"

  cli::cli_inform(c(
    i = "Kept {nrow(out)} of {nrow(df)} response{?s}; dropped {sum(is_do)} display-order column{?s}."
  ))
  keep_survey_meta(out, df)
}

# Name of a required column, or an informative error.
need_col <- function(df, target, arg = NULL, call = rlang::caller_env()) {
  col <- find_col(df, target)
  if (is.null(col)) {
    cli::cli_abort(c(
      "{.arg df} has no {.field {target}} column.",
      i = if (!is.null(arg)) "Set {.code {arg} = FALSE} to skip this step."
    ), call = call)
  }
  col
}

# TRUE where a response is finished. Handles logical, 0/1 and text.
is_finished <- function(x) {
  if (is.logical(x)) {
    out <- x
  } else if (is.numeric(x)) {
    out <- x == 1
  } else {
    out <- tolower(stringr::str_trim(as.character(x))) %in% c("true", "1")
  }
  !is.na(out) & out
}

# TRUE where Status marks a preview, test or spam response, as a label
# ("Survey Preview") or as a Qualtrics status code.
is_preview <- function(x) {
  # 1 preview, 2 test, 8 spam, 9 preview spam, 12 imported spam,
  # 17 offline preview, 40 EX spam
  bad_codes <- c(1, 2, 8, 9, 12, 17, 40)
  if (is.numeric(x)) {
    out <- x %in% bad_codes
  } else {
    x <- stringr::str_trim(as.character(x))
    out <- grepl("preview|test|spam", x, ignore.case = TRUE) |
      x %in% as.character(bad_codes)
  }
  !is.na(out) & out
}
