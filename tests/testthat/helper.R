# Shared fixtures for the tests. Everything is synthetic.

quiet <- function(expr) suppressMessages(expr)

fixture <- function() example_survey()

fixture_clean <- function() quiet(clean_completes(example_survey()))

# A codebook for the cleaned fixture with a few names and scales filled in,
# as a user would after editing the CSV.
fixture_codebook <- function() {
  cb <- build_codebook(fixture_clean())
  cb$name[cb$column == "Q1"] <- "used_recently"
  cb$name[cb$column == "Q3"] <- "satisfaction"
  cb$scale[cb$column == "Q1"] <- "yes_no"
  cb$scale[cb$column == "Q3"] <- "satisfaction_5"
  cb$scale[cb$qid %in% "QID2"] <- "agree_5"
  cb$scale[cb$qid %in% "QID4"] <- "fit_5"
  cb
}
