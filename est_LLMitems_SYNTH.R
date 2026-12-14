# Resolve paths relative to this script, independently of the working directory.
.aes_script_dir <- local({
  source_files <- lapply(sys.frames(), function(frame) frame$ofile)
  source_files <- Filter(function(path) is.character(path) && length(path) == 1L, source_files)
  if (length(source_files)) {
    script_path <- tail(source_files, 1L)[[1L]]
  } else {
    script_args <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
    if (length(script_args)) {
      script_path <- sub("^--file=", "", script_args[[1L]])
    } else if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
      script_path <- rstudioapi::getActiveDocumentContext()$path
    } else {
      stop("Run this script with source(), Rscript, or from its saved RStudio document.")
    }
  }
  if (!nzchar(script_path)) stop("Save the script before resolving private workbook paths.")
  dirname(normalizePath(script_path, mustWork = TRUE))
})

# The common IDS fitter selects a verified synthetic condition when this path is set.
if (!nzchar(Sys.getenv("AES_SYNTH_OUTPUT_DIR"))) {
  stop("Set AES_SYNTH_OUTPUT_DIR before fitting synthetic scores.")
}
source(file.path(.aes_script_dir, "est_LLMitems.R"))
