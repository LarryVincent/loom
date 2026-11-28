#' Register Qualtrics API credentials for the session
#'
#' Reads the API key and base URL from the environment variables that
#' qualtRics itself uses, `QUALTRICS_API_KEY` and `QUALTRICS_BASE_URL`, and
#' registers them for the current R session. Keep both in `.Renviron`, out of
#' version control.
#'
#' If you keep several sets of credentials under other variable names, pass
#' them explicitly, for example
#' `qualtrics_auth(Sys.getenv("QUALTRICS_API_KEY_ALT"), Sys.getenv("QUALTRICS_BASE_URL_ALT"))`.
#'
#' @param api_key Qualtrics API key. Defaults to the `QUALTRICS_API_KEY`
#'   environment variable.
#' @param base_url Qualtrics base URL, such as `"yourorg.yourdc.qualtrics.com"`.
#'   Defaults to the `QUALTRICS_BASE_URL` environment variable.
#'
#' @return `TRUE`, invisibly. Called for its side effect.
#' @export
#' @examples
#' # Needs real credentials, so it is not run here.
#' \dontrun{
#' qualtrics_auth()
#' }
#'
#' # Without credentials it fails with a clear error:
#' try(qualtrics_auth(api_key = "", base_url = ""))
qualtrics_auth <- function(api_key = Sys.getenv("QUALTRICS_API_KEY"),
                           base_url = Sys.getenv("QUALTRICS_BASE_URL")) {
  ok <- function(x) rlang::is_string(x) && !is.na(x) && nzchar(x)
  missing_vars <- c(
    if (!ok(api_key)) "QUALTRICS_API_KEY",
    if (!ok(base_url)) "QUALTRICS_BASE_URL"
  )
  if (length(missing_vars) > 0) {
    cli::cli_abort(c(
      "Qualtrics credentials are missing: {.envvar {missing_vars}}.",
      i = "Add them to {.file .Renviron} and restart R, or pass {.arg api_key} and {.arg base_url}."
    ))
  }

  suppressMessages(
    qualtrics_api_credentials(api_key = api_key, base_url = base_url)
  )
  cli::cli_inform(c(v = "Qualtrics credentials registered for this session."))
  invisible(TRUE)
}

#' Fetch a Qualtrics survey and cache the raw pull
#'
#' Downloads the responses, the question list and the column map for one
#' survey, and saves all three in `dir`:
#'
#' * `{survey_id}--RAW.rds`, the response data
#' * `{survey_id}--QUESTIONS.rds`, from [qualtRics::survey_questions()]
#' * `{survey_id}--COLMAP.rds`, from [qualtRics::extract_colmap()]
#'
#' Responses are always pulled with `label = TRUE`, `convert = FALSE`,
#' `add_column_map = TRUE` and `add_var_labels = TRUE`, because the rest of
#' tartan (the codebook and [recode_scale()]) expects text labels.
#'
#' @section How the metadata is attached:
#' The returned data frame carries two attributes: `"questions"` (the question
#' list) and `"column_map"` (the column map). [build_codebook()] reads them by
#' default. [strip_pii()] and [clean_completes()] keep them, but other
#' operations (grouping, summarising, joins) may drop them. They are a
#' convenience for the first steps of a pipeline, not long-term storage: build
#' the codebook early, and treat the codebook as the source of truth. If the
#' attributes are gone, [read_cached()] restores them from disk.
#'
#' @param survey_id Qualtrics survey ID, such as `"SV_xxxxxxxxxxxx"`.
#' @param dir Directory for the cached files. Created if needed.
#' @param strip_pii If `TRUE` (the default), [strip_pii()] is applied before
#'   anything is written, so recipient names, email, IP address and location
#'   never reach disk.
#' @param ... Other arguments passed to [qualtRics::fetch_survey()], such as
#'   `include_display_order`, `time_zone` or `verbose`.
#'
#' @return The response data as a tibble, invisibly, with the `"questions"`
#'   and `"column_map"` attributes described above.
#' @seealso [read_cached()] to reload a saved pull, [example_survey()] for a
#'   synthetic pull to experiment with.
#' @export
#' @examples
#' # Needs credentials and a network connection, so it is not run here.
#' \dontrun{
#' qualtrics_auth()
#' raw <- fetch_qualtrics("SV_xxxxxxxxxxxx")
#' }
#'
#' # example_survey() returns a synthetic pull with the same shape:
#' raw <- example_survey()
#' names(attributes(raw))
fetch_qualtrics <- function(survey_id, dir = "data/raw", strip_pii = TRUE, ...) {
  check_string(survey_id)
  check_string(dir)
  check_flag(strip_pii)

  fixed <- c("surveyID", "label", "convert", "add_column_map", "add_var_labels")
  clash <- intersect(names(list(...)), fixed)
  if (length(clash) > 0) {
    cli::cli_abort(c(
      "{.fn fetch_qualtrics} sets {.arg {clash}} itself; it cannot be overridden.",
      i = "tartan needs text labels, a column map and variable labels to build the codebook."
    ))
  }

  cli::cli_inform(c(i = "Fetching survey {.val {survey_id}} from Qualtrics."))
  raw <- fetch_survey(
    surveyID = survey_id,
    label = TRUE,
    convert = FALSE,
    add_column_map = TRUE,
    add_var_labels = TRUE,
    ...
  )
  colmap <- extract_colmap(raw)
  questions <- survey_questions(surveyID = survey_id)

  if (strip_pii) {
    raw <- drop_pii_cols(raw, pii_cols())
  }
  attr(raw, "column_map") <- colmap
  attr(raw, "questions") <- questions

  paths <- cache_paths(survey_id, dir)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  readr::write_rds(raw, paths[["raw"]])
  readr::write_rds(questions, paths[["questions"]])
  readr::write_rds(colmap, paths[["colmap"]])
  cli::cli_inform(c(
    v = "Saved {nrow(raw)} response{?s} to {.file {paths[['raw']]}}.",
    v = "Saved questions and column map alongside."
  ))

  invisible(raw)
}

#' Load a cached Qualtrics pull
#'
#' Reads the `{survey_id}--RAW.rds` file that [fetch_qualtrics()] saved. If
#' the matching `--QUESTIONS.rds` and `--COLMAP.rds` files are present they
#' are re-attached as the `"questions"` and `"column_map"` attributes.
#'
#' @inheritParams fetch_qualtrics
#' @param dir Directory holding the cached files.
#'
#' @return The response data as a tibble, shaped like the return value of
#'   [fetch_qualtrics()].
#' @export
#' @examples
#' # Cache the synthetic pull in a temporary directory, then read it back.
#' dir <- tempfile("tartan-")
#' dir.create(dir)
#' saveRDS(example_survey(), file.path(dir, "SV_example--RAW.rds"))
#'
#' raw <- read_cached("SV_example", dir = dir)
#' dim(raw)
#'
#' unlink(dir, recursive = TRUE)
read_cached <- function(survey_id, dir = "data/raw") {
  check_string(survey_id)
  check_string(dir)

  paths <- cache_paths(survey_id, dir)
  if (!file.exists(paths[["raw"]])) {
    cli::cli_abort(c(
      "No cached pull for survey {.val {survey_id}}.",
      x = "{.file {paths[['raw']]}} does not exist.",
      i = "Download it first with {.code fetch_qualtrics(\"{survey_id}\", dir = \"{dir}\")}."
    ))
  }

  raw <- readr::read_rds(paths[["raw"]])
  if (file.exists(paths[["questions"]])) {
    attr(raw, "questions") <- readr::read_rds(paths[["questions"]])
  }
  if (file.exists(paths[["colmap"]])) {
    attr(raw, "column_map") <- readr::read_rds(paths[["colmap"]])
  }
  raw
}

cache_paths <- function(survey_id, dir) {
  stems <- c(raw = "RAW", questions = "QUESTIONS", colmap = "COLMAP")
  purrr::map_chr(stems, \(s) file.path(dir, paste0(survey_id, "--", s, ".rds")))
}

#' Drop personally identifying columns
#'
#' Removes the Qualtrics columns that identify a respondent. By default these
#' are the recipient's first and last name, email address, IP address and
#' location latitude and longitude. `ExternalReference` is kept because it is
#' commonly used to join survey data to a sample file; add it to `drop` if
#' yours is identifying.
#'
#' Column names are matched without regard to case or punctuation, so
#' `RecipientEmail` and `recipient_email` are both dropped. Names in `drop`
#' that are not in the data are ignored.
#'
#' @param df A data frame of survey responses.
#' @param drop Character vector of columns to remove. Defaults to
#'   [pii_cols()].
#'
#' @return `df` without the `drop` columns.
#' @export
#' @examples
#' raw <- example_survey()
#' ncol(raw)
#'
#' safe <- strip_pii(raw)
#' setdiff(names(raw), names(safe))
#'
#' # Also drop the external reference
#' safer <- strip_pii(raw, drop = c(pii_cols(), "ExternalReference"))
strip_pii <- function(df, drop = pii_cols()) {
  check_data_frame(df)
  if (!is.character(drop)) {
    cli::cli_abort("{.arg drop} must be a character vector of column names.")
  }
  drop_pii_cols(df, drop)
}

drop_pii_cols <- function(df, drop) {
  hit <- names(df)[norm_name(names(df)) %in% norm_name(drop)]
  if (length(hit) > 0) {
    out <- dplyr::select(df, -dplyr::all_of(hit))
    cli::cli_inform(c(i = "Dropped {length(hit)} PII column{?s}: {.field {hit}}."))
    df <- keep_survey_meta(out, df)
  }
  df
}

#' @rdname strip_pii
#' @return `pii_cols()` returns the default column names as a character
#'   vector.
#' @export
#' @examples
#'
#' pii_cols()
pii_cols <- function() {
  c(
    "RecipientLastName", "RecipientFirstName", "RecipientEmail",
    "IPAddress", "LocationLatitude", "LocationLongitude"
  )
}

#' A synthetic Qualtrics pull
#'
#' Returns the small, entirely made-up survey that ships with tartan. It has
#' the shape of a [fetch_qualtrics()] result with `strip_pii = FALSE`: about
#' 60 responses, the usual Qualtrics metadata columns, an agree matrix with
#' display-order columns, a loop-and-merge pair, an NPS item, a multi-select,
#' a yes/no item and an open end, plus the `"questions"` and `"column_map"`
#' attributes. Names, email addresses and IP addresses in it are fake.
#'
#' The fixture is generated by `data-raw/make-fixture.R`.
#'
#' @return A tibble.
#' @export
#' @examples
#' raw <- example_survey()
#' dim(raw)
#' head(names(raw), 10)
example_survey <- function() {
  path <- function(stem) {
    system.file("extdata", paste0("fixture-", stem, ".rds"), package = "tartan", mustWork = TRUE)
  }
  raw <- readr::read_rds(path("raw"))
  attr(raw, "questions") <- readr::read_rds(path("questions"))
  attr(raw, "column_map") <- readr::read_rds(path("colmap"))
  raw
}
