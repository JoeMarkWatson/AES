# Refit and evaluate one archived synthetic scoring condition, without API calls.
args <- commandArgs(TRUE)
if (length(args) != 2L || !args[1] %in% c("jev", "deepseek", "qwen", "original_deepseek"))
  stop("Usage: Rscript reproduction/synthetic.R {jev|deepseek|qwen|original_deepseek} NEW_EXTERNAL_DIR")
repo <- normalizePath(".", mustWork = TRUE)
stopifnot(file.exists(file.path(repo, "est_LLMitems_SYNTH.R")))
requested <- path.expand(args[2])
destination <- file.path(normalizePath(dirname(requested), mustWork = TRUE), basename(requested))
stopifnot(!file.exists(destination), !startsWith(paste0(destination, "/"), paste0(repo, "/")))
Sys.setenv(OMP_NUM_THREADS = 1, OPENBLAS_NUM_THREADS = 1, VECLIB_MAXIMUM_THREADS = 1)
suppressPackageStartupMessages(library(mirt))
input <- file.path(repo, "data", "synthetic")
train <- read.csv(file.path(input, "train.csv"))
closed <- paste0("q", c(1:15, 17:20), "p")
stopifnot(nrow(train) == 1955L, !anyDuplicated(train$ID), all(as.matrix(train[closed]) %in% 0:1))
if (packageVersion("mirt") != package_version("1.48"))
  stop("The definitive results used mirt 1.48.")
stopifnot(dir.create(destination, mode = "0700"))
fitc <- mirt(train[closed], model = 1, itemtype = "2PL", method = "EM", quadpts = 61, TOL = 1e-4,
             technical = list(NCYCLES = 3000), verbose = FALSE)
stopifnot(extract.mirt(fitc, "converged"))
actual <- mod2values(fitc)
reference <- read.csv(file.path(input, "baseline_parameters.csv"))
stopifnot(identical(actual$item, reference$item), identical(actual$name, reference$name))
if (!isTRUE(all.equal(actual$value, reference$value, tolerance = 1e-8)))
  stop("Refitted anchor differs from the publication anchor. Check the computational environment.")
save(fitc, file = file.path(destination, "fit_closed_d2_synth.RData"))
settings <- c(AES_SYNTH_OUTPUT_DIR = destination, AES_SYNTH_SCORER = args[1],
              AES_CAT_OUTPUT_PARENT = file.path(destination, "evaluations"),
              AES_IRT_MAX_ITER = 10000, AES_IRT_EM_TOL = "1e-6")
for (entry in c("est_LLMitems_SYNTH.R", "test_scriptSYNTH_DS.R")) {
  status <- system2("Rscript", c("--vanilla", shQuote(file.path(repo, entry))),
                    env = paste0(names(settings), "=", shQuote(settings)))
  if (status != 0L) stop("Failed: ", entry)
}
