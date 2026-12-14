# Read the established exclusions without embedding or logging respondent identifiers.
aes_exclude_human_cohort <- function(cohort, repo) {
  path <- Sys.getenv("AES_HUMAN_EXCLUSIONS")
  if (!nzchar(path) || !file.exists(path) || dir.exists(path)) {
    stop("Set AES_HUMAN_EXCLUSIONS to the authorised private exclusion CSV.", call. = FALSE)
  }
  path <- normalizePath(path, mustWork = TRUE)
  repo <- normalizePath(repo, mustWork = TRUE)
  if (startsWith(path, paste0(repo, "/")) &&
      !startsWith(path, paste0(repo, "/private_data/"))) {
    stop("Store the exclusion CSV outside the checkout or under ignored private_data/.", call. = FALSE)
  }
  exclusions <- tryCatch(read.csv(path, colClasses = "character", check.names = FALSE),
                         error = function(e) stop("Could not read the private exclusion CSV.", call. = FALSE))
  if (!identical(names(exclusions), "ID") || nrow(exclusions) != 2L ||
      anyNA(exclusions$ID) || any(!nzchar(exclusions$ID)) ||
      anyDuplicated(exclusions$ID) || !all(exclusions$ID %in% as.character(cohort$ID))) {
    stop("The private exclusion CSV must contain two unique IDs from the authorised cohort.", call. = FALSE)
  }
  cohort[!as.character(cohort$ID) %in% exclusions$ID, , drop = FALSE]
}
