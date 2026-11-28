# Internal helpers. Nothing here is exported.

# Compare column names without regard to case or punctuation, so
# "Duration (in seconds)" and "duration_in_seconds" are the same column.
norm_name <- function(x) {
  tolower(gsub("[^A-Za-z0-9]", "", x))
}

# Name of the column in `df` that matches `target`, or NULL.
find_col <- function(df, target) {
  hit <- names(df)[norm_name(names(df)) == norm_name(target)]
  if (length(hit) == 0) NULL else hit[[1]]
}

# Remove HTML tags and common entities, then squish whitespace.
strip_html <- function(x) {
  x |>
    stringr::str_replace_all("<[^>]+>", " ") |>
    stringr::str_replace_all("&nbsp;", " ") |>
    stringr::str_replace_all("&amp;", "&") |>
    stringr::str_replace_all("&quot;", "\"") |>
    stringr::str_replace_all("&#39;|&rsquo;|&lsquo;", "'") |>
    stringr::str_squish()
}

# Suggest a snake_case stub for a raw column name.
snake_stub <- function(x) {
  out <- x |>
    stringr::str_replace_all("([a-z0-9])([A-Z])", "\\1_\\2") |>
    stringr::str_replace_all("([A-Z]+)([A-Z][a-z])", "\\1_\\2") |>
    tolower() |>
    stringr::str_replace_all("[^a-z0-9]+", "_") |>
    stringr::str_replace_all("^_+|_+$", "")
  out <- ifelse(grepl("^[a-z]", out), out, paste0("x", out))
  make.unique(out, sep = "_")
}

# Blank or whitespace-only strings become NA.
blank_to_na <- function(x) {
  x <- stringr::str_trim(as.character(x))
  x[!is.na(x) & x == ""] <- NA_character_
  x
}

check_data_frame <- function(x, arg = rlang::caller_arg(x), call = rlang::caller_env()) {
  if (!is.data.frame(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a data frame, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  invisible(x)
}

check_string <- function(x, arg = rlang::caller_arg(x), call = rlang::caller_env()) {
  if (!rlang::is_string(x) || is.na(x) || !nzchar(x)) {
    cli::cli_abort("{.arg {arg}} must be a single non-empty string.", call = call)
  }
  invisible(x)
}

check_flag <- function(x, arg = rlang::caller_arg(x), call = rlang::caller_env()) {
  if (!rlang::is_bool(x)) {
    cli::cli_abort("{.arg {arg}} must be `TRUE` or `FALSE`.", call = call)
  }
  invisible(x)
}

# Carry the survey metadata that fetch_qualtrics() attaches from `old` to
# `new`. dplyr verbs do not promise to keep data-frame attributes.
keep_survey_meta <- function(new, old) {
  for (a in c("questions", "column_map")) {
    if (!is.null(attr(old, a, exact = TRUE))) {
      attr(new, a) <- attr(old, a, exact = TRUE)
    }
  }
  new
}

# Variable label as a plain string, or NA.
plain_var_label <- function(x) {
  lab <- attr(x, "label", exact = TRUE)
  if (is.null(lab) || length(lab) != 1) NA_character_ else unname(as.character(lab))
}
