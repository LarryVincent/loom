codebook_cols <- c("column", "qid", "name", "question", "item_text", "scale")

#' Build a codebook from a raw Qualtrics pull
#'
#' Creates the codebook: one row per column of `raw`, ready to be written to
#' CSV with [write_codebook()], edited by hand, and applied with
#' [apply_codebook()] and [apply_scales()].
#'
#' @details
#' The codebook has these columns:
#'
#' * `column`: the original column name in `raw`. Do not edit.
#' * `qid`: the Qualtrics question ID (`QID…`), `NA` for metadata columns.
#' * `name`: a suggested clean name in snake_case. Edit this to the name you
#'   want to analyse with.
#' * `question`: the question text with HTML removed. For columns that are
#'   not questions (metadata, embedded data) this is the column's
#'   description.
#' * `item_text`: the row or choice text for matrix and multi-select columns,
#'   or the loop label for loop-and-merge columns. `NA` otherwise.
#' * `scale`: `NA` for now. Fill in a [scales_lib] name for every column that
#'   should be recoded.
#'
#' Columns of `raw` that the column map does not know (for example `doi` and
#' `loi` from [clean_completes()]) still get a row, with their variable label
#' as the question if they have one.
#'
#' @param raw A data frame from [fetch_qualtrics()], [read_cached()] or
#'   [clean_completes()].
#' @param questions The question list from [qualtRics::survey_questions()].
#'   Defaults to the `"questions"` attribute that [fetch_qualtrics()] attached
#'   to `raw`.
#' @param colmap The column map from [qualtRics::extract_colmap()]. Defaults
#'   to the `"column_map"` attribute of `raw`.
#'
#' @return A tibble with one row per column of `raw` and the character
#'   columns `column`, `qid`, `name`, `question`, `item_text` and `scale`.
#' @export
#' @examples
#' raw <- example_survey() |>
#'   clean_completes()
#'
#' cb <- build_codebook(raw)
#' cb[20:30, ]
build_codebook <- function(raw, questions = NULL, colmap = NULL) {
  check_data_frame(raw)
  questions <- questions %||% attr(raw, "questions", exact = TRUE)
  colmap <- colmap %||% attr(raw, "column_map", exact = TRUE)

  if (is.null(questions) || is.null(colmap)) {
    absent <- c(if (is.null(questions)) "questions", if (is.null(colmap)) "colmap")
    cli::cli_abort(c(
      "Can't find the survey's {.arg {absent}}.",
      x = "{.arg raw} no longer carries the metadata {.fn fetch_qualtrics} attached.",
      i = "Reload the pull with {.fn read_cached}, or pass {.arg questions} and {.arg colmap}."
    ))
  }
  check_has_cols(questions, c("qid", "question"), "questions")
  check_has_cols(colmap, c("qname", "main", "sub", "ImportId"), "colmap")

  column <- names(raw)
  cm <- colmap[match(column, colmap$qname), ]
  qid <- stringr::str_extract(cm$ImportId, "QID\\d+")
  is_loop <- grepl("^\\d+_", column)

  # Loop-and-merge columns carry the loop label in `main` and the question
  # text in `sub`; everything else is the other way round.
  question <- dplyr::coalesce(
    as.character(questions$question[match(qid, questions$qid)]),
    ifelse(is_loop, cm$sub, cm$main),
    purrr::map_chr(raw, plain_var_label)
  )
  item_text <- ifelse(is_loop, cm$main, cm$sub) |>
    stringr::str_remove("^Selected Choice( - )?")

  tibble::tibble(
    column = column,
    qid = qid,
    name = snake_stub(column),
    question = blank_to_na(strip_html(question)),
    item_text = blank_to_na(strip_html(item_text)),
    scale = NA_character_
  )
}

check_has_cols <- function(x, cols, arg, call = rlang::caller_env()) {
  check_data_frame(x, arg = arg, call = call)
  absent <- setdiff(cols, names(x))
  if (length(absent) > 0) {
    cli::cli_abort(
      "{.arg {arg}} is missing required column{?s} {.field {absent}}.",
      call = call
    )
  }
  invisible(x)
}

# A codebook is valid when it has the right columns and no column is listed
# twice. Returns it with every column as trimmed character, blanks as NA.
validate_codebook <- function(codebook, call = rlang::caller_env()) {
  check_has_cols(codebook, codebook_cols, "codebook", call = call)
  codebook <- tibble::as_tibble(codebook)
  codebook[codebook_cols] <- purrr::map(codebook[codebook_cols], blank_to_na)

  if (anyNA(codebook$column)) {
    cli::cli_abort(
      "Codebook row{?s} {which(is.na(codebook$column))} {?has/have} no {.field column}.",
      call = call
    )
  }
  dupes <- unique(codebook$column[duplicated(codebook$column)])
  if (length(dupes) > 0) {
    cli::cli_abort(
      "Codebook lists {.field column} more than once: {.val {dupes}}.",
      call = call
    )
  }
  codebook
}

#' Write and read the codebook CSV
#'
#' The codebook CSV is the editable source of truth for a project.
#' `write_codebook()` saves the codebook from [build_codebook()];
#' `read_codebook()` loads it back after you have filled in clean names and
#' scale names.
#'
#' `write_codebook()` refuses to replace an existing file unless
#' `overwrite = TRUE`, so re-running a script cannot wipe out hand edits.
#'
#' @param codebook A codebook from [build_codebook()].
#' @param path Path to the CSV file.
#' @param overwrite Replace `path` if it already exists? Defaults to `FALSE`.
#'
#' @return `write_codebook()` returns `codebook`, invisibly.
#'   `read_codebook()` returns the codebook as a tibble of character columns,
#'   with blank cells read as `NA`.
#' @export
#' @examples
#' cb <- example_survey() |>
#'   clean_completes() |>
#'   build_codebook()
#'
#' path <- tempfile(fileext = ".csv")
#' write_codebook(cb, path)
#'
#' # ...edit the CSV by hand, then:
#' cb <- read_codebook(path)
#' cb
#'
#' unlink(path)
write_codebook <- function(codebook, path, overwrite = FALSE) {
  check_string(path)
  check_flag(overwrite)
  out <- validate_codebook(codebook)

  if (file.exists(path) && !overwrite) {
    cli::cli_abort(c(
      "{.file {path}} already exists.",
      i = "Use {.code overwrite = TRUE} to replace it. Any hand edits will be lost."
    ))
  }
  readr::write_csv(out, path, na = "")
  cli::cli_inform(c(v = "Wrote codebook ({nrow(out)} row{?s}) to {.file {path}}."))
  invisible(codebook)
}

#' @rdname write_codebook
#' @export
read_codebook <- function(path) {
  check_string(path)
  if (!file.exists(path)) {
    cli::cli_abort("Codebook file {.file {path}} does not exist.")
  }
  codebook <- readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    na = c("", "NA"),
    progress = FALSE
  )
  validate_codebook(codebook)
}

#' Rename columns and attach question text from a codebook
#'
#' Renames each column listed in the codebook from `column` to `name`, and
#' sets its variable label to the question text, followed by the item text
#' where there is one (`"question - item_text"`). Labels are set with
#' [labelled::var_label()], so they survive dplyr operations and are visible
#' in the RStudio viewer.
#'
#' Columns of `df` that the codebook does not list are left untouched. A
#' codebook row with a blank `name` keeps its original column name, and a row
#' with no question text keeps its existing label.
#'
#' @param df A data frame of survey responses with the original column names.
#' @param codebook A codebook from [build_codebook()] or [read_codebook()].
#'
#' @return `df` with renamed, labelled columns.
#' @export
#' @examples
#' raw <- example_survey() |>
#'   clean_completes()
#' cb <- build_codebook(raw)
#'
#' # Normally you edit names in the CSV. Here, in code:
#' cb$name[cb$column == "Q3"] <- "satisfaction"
#'
#' df <- apply_codebook(raw, cb)
#' labelled::var_label(df$satisfaction)
#' labelled::var_label(df$q2_1)
apply_codebook <- function(df, codebook) {
  check_data_frame(df)
  codebook <- validate_codebook(codebook)

  absent <- setdiff(codebook$column, names(df))
  if (length(absent) > 0) {
    cli::cli_abort(c(
      "Codebook column{?s} not found in {.arg df}: {.val {absent}}.",
      i = "Was the codebook built from a different pull, or before {.fn clean_completes}?"
    ))
  }

  idx <- match(codebook$column, names(df))
  new_names <- names(df)
  new_names[idx] <- dplyr::coalesce(codebook$name, codebook$column)
  dupes <- unique(new_names[duplicated(new_names)])
  if (length(dupes) > 0) {
    cli::cli_abort(c(
      "Applying the codebook would create duplicate column name{?s}: {.val {dupes}}.",
      i = "Every {.field name} must be unique and must not clash with an unlisted column."
    ))
  }

  labels <- ifelse(
    is.na(codebook$item_text),
    codebook$question,
    paste(dplyr::coalesce(codebook$question, ""), codebook$item_text, sep = " - ")
  ) |>
    stringr::str_remove("^ - ")
  has_label <- !is.na(labels)
  df[idx[has_label]] <- purrr::map2(
    df[idx[has_label]], labels[has_label],
    \(x, lab) {
      labelled::var_label(x) <- lab
      x
    }
  )

  names(df) <- new_names
  df
}
