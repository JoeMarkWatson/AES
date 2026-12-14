# Load the frozen, screened numeric publication inputs. No text or LLM access is required.
aes_synthetic_condition <- function(repo, fitting = FALSE) {
  root <- normalizePath(Sys.getenv("AES_SYNTH_OUTPUT_DIR"), mustWork = TRUE)
  repo <- normalizePath(repo, mustWork = TRUE)
  stopifnot(!identical(root, repo), !startsWith(paste0(root, "/"), paste0(repo, "/")))
  input <- file.path(repo, "data", "synthetic")
  model <- Sys.getenv("AES_SYNTH_SCORER")
  stopifnot(model %in% c("jev", "deepseek", "qwen", "original_deepseek"))
  anchor_file <- "fit_closed_d2_synth.RData"
  anchor_path <- file.path(root, anchor_file)
  score_file <- file.path(input, paste0("scores_", model, ".csv"))
  train_path <- file.path(input, "train.csv")
  test_path <- file.path(input, "test.csv")
  train <- read.csv(train_path)
  test <- read.csv(test_path)
  scores <- read.csv(score_file, check.names = FALSE)
  closed <- paste0("q", c(1:15, 17:20), "p")
  candidates <- unlist(lapply(c("E", paste0("SC", 1:12)), function(task) paste0(task, letters[1:4])))
  for (df in list(train, test, scores)) {
    stopifnot(!anyNA(df$ID), !anyDuplicated(df$ID), !anyDuplicated(names(df)))
  }
  stopifnot(nrow(train) == 1955L, nrow(test) == 976L,
            !length(intersect(train$ID, test$ID)), setequal(scores$ID, c(train$ID, test$ID)),
            identical(names(scores), c("ID", candidates)))
  for (df in list(train, test)) {
    stopifnot(identical(names(df), c("ID", closed, "true_theta")),
              all(is.finite(df$true_theta)), all(as.matrix(df[closed]) %in% 0:1))
  }
  stopifnot(all(vapply(scores[candidates], function(x) all(is.na(x)) ||
    (is.numeric(x) && all(is.na(x) | x %in% 1:5)), logical(1))))
  inputs <- c(score_file, train_path, test_path, anchor_path)
  identity <- list(model = model,
                   hashes = setNames(vapply(inputs, function(p) digest::digest(file = p, algo = "sha256"),
                                            character(1)), basename(inputs)))
  models <- file.path(root, "models")
  if (fitting) {
    if (dir.exists(models)) stop("Use a fresh condition directory.")
    stopifnot(dir.create(models, mode = "0700"))
  } else {
    saved <- readRDS(file.path(models, "condition.rds"))
    stopifnot(identical(saved$identity, identity),
              identical(saved$fit_fingerprint, aes_fit_fingerprint(models, identity, anchor_file)))
  }
  list(scores = scores, score_file = score_file, training = train, test = test,
       model_dir = models, eval_parent = file.path(root, "evaluations"), identity = identity,
       anchor_file = anchor_file, anchor_path = anchor_path, input_files = inputs)
}
