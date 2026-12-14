# Offline preparation only. No translation, scoring, API calls, or source-data writes.
# Usage: Rscript prepare_mandarin_bundle.R ORIGINAL_ESSAY_PROMPT.txt OUTPUT_BUNDLE.json
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Supply a verified original Mandarin essay prompt file and a new private output path.")
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
repo <- dirname(normalizePath(script, mustWork = TRUE)); private <- dirname(repo)
output <- file.path(normalizePath(dirname(args[2]), mustWork = TRUE), basename(args[2]))
if (startsWith(output, paste0(repo, "/")) || file.exists(output)) stop("Output must be new and outside the repository.")
question <- paste(readLines(args[1], encoding = "UTF-8", warn = FALSE), collapse = "\n")
if (!nzchar(trimws(question))) stop("Original essay prompt is required; do not substitute a translated title.")
suppressPackageStartupMessages({library(readxl); library(jsonlite)})
train <- read.csv(file.path(private, "cdftlm_train_pur_d2UPDATED.csv"))
test <- read.csv(file.path(private, "cdftlm_test_d2UPDATED.csv"))
stopifnot(nrow(train) == 461L, nrow(test) == 231L, !anyDuplicated(train$ID),
          !anyDuplicated(test$ID), length(intersect(train$ID, test$ID)) == 0L)
cohort <- rbind(train[, c("ID", "gender", "age")], test[, c("ID", "gender", "age")])
essays <- as.data.frame(read_excel(file.path(private, "data_Joe_30052024.xlsx"), .name_repair = "minimal"))
sentences <- as.data.frame(read_excel(file.path(private, "data_Joe_13112024.xlsx"), .name_repair = "minimal"))
stopifnot(all(c("ID", "gender", "age", "text") %in% names(essays)), ncol(sentences) >= 28L)
# Match the same ID/gender/age keys used by the historical preparation script.
key <- function(x) do.call(paste, c(x[, c("ID", "gender", "age")], sep = "\r"))
select <- function(x) {
  relevant <- x[key(x) %in% key(cohort), , drop = FALSE]
  if (anyDuplicated(key(relevant))) stop("Ambiguous source rows; review privately before extraction.")
  i <- match(key(cohort), key(relevant))
  if (anyNA(i)) stop("Source mapping incomplete; review privately before extraction.")
  relevant[i, , drop = FALSE]
}
e <- select(essays); s <- select(sentences)
tasks <- list(E = list(question = question, verified_original = TRUE,
                      source = "User-verified original survey prompt file"))
for (i in 1:12) tasks[[paste0("SC", i)]] <- list(question = names(sentences)[16 + i],
  verified_original = TRUE, source = paste0("data_Joe_13112024.xlsx column ", 16 + i))
text_value <- function(x) if (is.na(x)) NULL else as.character(x)
records <- lapply(seq_len(nrow(cohort)), function(i) {
  responses <- list(E = text_value(e$text[i]))
  for (j in 1:12) responses[[paste0("SC", j)]] <- text_value(s[i, 16 + j])
  list(ID = as.character(cohort$ID[i]), split = if (i <= nrow(train)) "train" else "test", responses = responses)
})
Sys.umask("0077")
write_json(list(tasks = tasks, records = records), output, auto_unbox = TRUE, null = "null", pretty = TRUE)
cat("Private bundle prepared; no participant data displayed.\n")
