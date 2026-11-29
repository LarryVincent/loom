# Build the synthetic survey fixture shipped in inst/extdata/.
#
# The fixture imitates what
#   qualtRics::fetch_survey(label = TRUE, convert = FALSE,
#                           add_column_map = TRUE, add_var_labels = TRUE)
# returns, together with the matching survey_questions() and extract_colmap()
# outputs. Every value is made up: no respondent, client or survey here is
# real. Run from the package root with:
#
#   Rscript data-raw/make-fixture.R

library(tibble)

set.seed(20261128)
n <- 60
tz <- "America/Denver"

pick <- function(x, prob = NULL) sample(x, n, replace = TRUE, prob = prob)

# --- Scales used by the fixture ------------------------------------------------

agree <- c(
  "Strongly disagree", "Somewhat disagree", "Neither agree nor disagree",
  "Somewhat agree", "Strongly agree"
)
satisfaction <- c(
  "Extremely dissatisfied", "Dissatisfied", "Neutral", "Satisfied",
  "Extremely satisfied"
)
fit <- c(
  "Does not fit at all", "Fits a little", "Fits somewhat", "Fits very well",
  "Fits extremely well"
)

# --- Question text ---------------------------------------------------------------

q_text <- c(
  Q1 = "Have you used the service in the past 30 days?",
  Q2 = "How much do you agree or disagree with each statement about the service?",
  Q3 = "Overall, how satisfied are you with the service?",
  Q4 = "How well does this name fit the service?",
  Q5 = "How likely are you to recommend the service to a friend or colleague?",
  Q6 = "Which of these features have you used? Select all that apply.",
  Q7 = "What is one thing we could do better?"
)
q2_items <- c(
  "It is easy to use", "It is good value for money", "It is reliable",
  "It saves me time", "It is a brand I trust"
)
q4_loops <- c("Concept A", "Concept B")
q6_choices <- c("Mobile app", "Online chat", "Email newsletter", "Other (please specify)")

# --- Metadata columns ------------------------------------------------------------

# Rows 1-3 are survey previews; six later rows are incompletes.
is_preview <- seq_len(n) <= 3
incomplete <- seq_len(n) %in% sample(4:n, 6)

start <- as.POSIXct("2026-01-12 08:00:00", tz = tz) +
  sort(round(runif(n, 0, 14 * 24 * 3600)))
duration <- round(ifelse(incomplete, runif(n, 40, 200), rlnorm(n, log(420), 0.35)))
progress <- ifelse(incomplete, sample(seq(15, 85, by = 10), n, replace = TRUE), 100)

rand_id <- function() {
  paste0("R_", paste(sample(c(letters, LETTERS, 0:9), 15, replace = TRUE), collapse = ""))
}
first <- pick(c("Alex", "Sam", "Jordan", "Taylor", "Morgan", "Casey", "Riley", "Quinn"))
last <- pick(c("Example", "Sample", "Tester", "Placeholder", "Specimen", "Fixture"))

meta <- tibble(
  StartDate = start,
  EndDate = start + duration,
  Status = ifelse(is_preview, "Survey Preview", "IP Address"),
  # Addresses from the ranges reserved for documentation (RFC 5737)
  IPAddress = paste0(pick(c("192.0.2.", "198.51.100.", "203.0.113.")), sample(1:254, n, replace = TRUE)),
  Progress = progress,
  `Duration (in seconds)` = duration,
  Finished = !incomplete,
  RecordedDate = start + duration + 1,
  ResponseId = replicate(n, rand_id()),
  RecipientLastName = last,
  RecipientFirstName = first,
  RecipientEmail = tolower(paste0(first, ".", last, seq_len(n), "@example.com")),
  ExternalReference = sprintf("EXT%04d", sample(1000:9999, n)),
  LocationLatitude = round(runif(n, 30, 48), 4),
  LocationLongitude = round(runif(n, -120, -75), 4),
  DistributionChannel = ifelse(is_preview, "preview", "email"),
  UserLanguage = "EN",
  Q_RecaptchaScore = round(runif(n, 0.3, 1), 1),
  Q_DuplicateRespondent = NA
)

# --- Question columns ------------------------------------------------------------

lean_high <- c(0.06, 0.12, 0.22, 0.35, 0.25)

q1 <- pick(c("Yes", "No"), prob = c(0.7, 0.3))

q2 <- replicate(5, pick(agree, prob = lean_high), simplify = FALSE)
names(q2) <- paste0("Q2_", 1:5)
# Display order: each respondent sees the five rows in a random order.
q2_do <- t(replicate(n, sample(1:5)))
colnames(q2_do) <- paste0("Q2_DO_", 1:5)

q3 <- pick(satisfaction, prob = lean_high)
q4_1 <- pick(fit, prob = c(0.10, 0.20, 0.30, 0.25, 0.15))
q4_2 <- pick(fit, prob = c(0.05, 0.15, 0.25, 0.35, 0.20))

q5 <- sample(0:10, n, replace = TRUE, prob = c(1, 1, 1, 1, 2, 3, 4, 7, 9, 8, 7))
q5_group <- ifelse(q5 >= 9, "Promoter", ifelse(q5 >= 7, "Passive", "Detractor"))

# Multi-select with label = TRUE: the choice label where selected, else NA.
q6 <- lapply(seq_along(q6_choices), function(i) {
  ifelse(runif(n) < c(0.6, 0.35, 0.45, 0.12)[i], q6_choices[i], NA_character_)
})
names(q6) <- paste0("Q6_", 1:4)
q6_text <- ifelse(
  !is.na(q6$Q6_4),
  pick(c("Phone support", "In-store kiosk", "Browser extension")),
  NA_character_
)

q7 <- pick(c(
  "Nothing comes to mind.", "Faster delivery would help.",
  "Lower the price a little.", "The app could be simpler.",
  "More payment options, please.", "Better customer support hours.",
  NA_character_
), prob = c(2, 2, 2, 2, 1, 1, 3))

questions_df <- tibble(
  Q1 = q1,
  !!!q2,
  !!!as_tibble(q2_do),
  Q3 = q3,
  `1_Q4` = q4_1,
  `2_Q4` = q4_2,
  Q5_NPS_GROUP = q5_group,
  Q5 = as.numeric(q5),
  !!!q6,
  Q6_4_TEXT = q6_text,
  Q7 = q7
)

# Incompletes stop part-way: everything after a random break-off column is NA.
# Display-order columns are blanked with the matrix they belong to.
answer_cols <- setdiff(names(questions_df), colnames(q2_do))
for (i in which(incomplete)) {
  stop_at <- sample(2:(length(answer_cols) - 2), 1)
  gone <- answer_cols[stop_at:length(answer_cols)]
  if ("Q2_1" %in% gone) gone <- c(gone, colnames(q2_do))
  questions_df[i, gone] <- NA
}

# A few item non-responses among people who finished
questions_df$Q3[sample(which(!incomplete), 2)] <- NA
questions_df$`2_Q4`[sample(which(!incomplete), 1)] <- NA

raw <- dplyr::bind_cols(meta, questions_df)

# --- Column map (extract_colmap() shape) -----------------------------------------

meta_map <- tribble(
  ~qname,                  ~description,             ~ImportId,               ~timeZone,
  "StartDate",             "Start Date",             "startDate",             tz,
  "EndDate",               "End Date",               "endDate",               tz,
  "Status",                "Response Type",          "status",                NA,
  "IPAddress",             "IP Address",             "ipAddress",             NA,
  "Progress",              "Progress",               "progress",              NA,
  "Duration (in seconds)", "Duration (in seconds)",  "duration",              NA,
  "Finished",              "Finished",               "finished",              NA,
  "RecordedDate",          "Recorded Date",          "recordedDate",          tz,
  "ResponseId",            "Response ID",            "_recordId",             NA,
  "RecipientLastName",     "Recipient Last Name",    "recipientLastName",     NA,
  "RecipientFirstName",    "Recipient First Name",   "recipientFirstName",    NA,
  "RecipientEmail",        "Recipient Email",        "recipientEmail",        NA,
  "ExternalReference",     "External Data Reference", "externalDataReference", NA,
  "LocationLatitude",      "Location Latitude",      "locationLatitude",      NA,
  "LocationLongitude",     "Location Longitude",     "locationLongitude",     NA,
  "DistributionChannel",   "Distribution Channel",   "distributionChannel",   NA,
  "UserLanguage",          "User Language",          "userLanguage",          NA,
  "Q_RecaptchaScore",      "Q_RecaptchaScore",       "Q_RecaptchaScore",      NA,
  "Q_DuplicateRespondent", "Q_DuplicateRespondent",  "Q_DuplicateRespondent", NA
)
meta_map$main <- meta_map$description
meta_map$sub <- NA_character_
meta_map$choiceId <- NA_character_

q_map <- dplyr::bind_rows(
  tibble(qname = "Q1", main = q_text[["Q1"]], sub = NA, ImportId = "QID1", choiceId = NA),
  tibble(qname = paste0("Q2_", 1:5), main = q_text[["Q2"]], sub = q2_items,
         ImportId = paste0("QID2_", 1:5), choiceId = NA),
  tibble(qname = paste0("Q2_DO_", 1:5), main = q_text[["Q2"]],
         sub = paste("Display Order -", q2_items), ImportId = "QID2_DO",
         choiceId = as.character(1:5)),
  tibble(qname = "Q3", main = q_text[["Q3"]], sub = NA, ImportId = "QID3", choiceId = NA),
  # Loop and merge: the loop label leads the description
  tibble(qname = paste0(1:2, "_Q4"), main = q4_loops, sub = q_text[["Q4"]],
         ImportId = paste0(1:2, "_QID4"), choiceId = NA),
  tibble(qname = "Q5_NPS_GROUP", main = q_text[["Q5"]], sub = "Group",
         ImportId = "QID5_NPS_GROUP", choiceId = NA),
  tibble(qname = "Q5", main = q_text[["Q5"]], sub = NA, ImportId = "QID5", choiceId = NA),
  tibble(qname = paste0("Q6_", 1:4), main = q_text[["Q6"]],
         sub = paste("Selected Choice -", q6_choices), ImportId = "QID6",
         choiceId = as.character(1:4)),
  tibble(qname = "Q6_4_TEXT", main = q_text[["Q6"]],
         sub = "Other (please specify) - Text", ImportId = "QID6_4_TEXT", choiceId = NA),
  tibble(qname = "Q7", main = q_text[["Q7"]], sub = NA, ImportId = "QID7_TEXT", choiceId = NA)
)
q_map$description <- ifelse(is.na(q_map$sub), q_map$main, paste(q_map$main, q_map$sub, sep = " - "))
q_map$timeZone <- NA_character_

cols <- c("qname", "description", "main", "sub", "ImportId", "timeZone", "choiceId")
colmap <- dplyr::bind_rows(meta_map[cols], q_map[cols])
stopifnot(identical(colmap$qname, names(raw)))

# --- Question list (survey_questions() shape) --------------------------------------

# Qualtrics stores question text as HTML; a couple of questions keep theirs.
questions <- tibble(
  qid = paste0("QID", 1:7),
  qname = names(q_text),
  question = unname(q_text),
  force_resp = c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE)
)
questions$question[2] <- paste0(
  "<div>How much do you <strong>agree or disagree</strong> with each statement",
  " about the service?</div>"
)
questions$question[5] <- paste0(
  "<span style=\"font-size:16px;\">How likely are you to recommend the service",
  " to a friend or colleague?</span>"
)

# --- Variable labels and column map attribute, as fetch_survey() adds them -----------

for (i in seq_along(raw)) {
  attr(raw[[i]], "label") <- stats::setNames(colmap$description[i], colmap$qname[i])
}
attr(raw, "column_map") <- colmap

dir.create("inst/extdata", recursive = TRUE, showWarnings = FALSE)
saveRDS(raw, "inst/extdata/fixture-raw.rds", version = 2)
saveRDS(questions, "inst/extdata/fixture-questions.rds", version = 2)
saveRDS(colmap, "inst/extdata/fixture-colmap.rds", version = 2)
