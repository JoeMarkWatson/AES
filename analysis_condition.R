# Path and identity checks only; no scientific calculations.
aes_condition <- function(repo, fitting = FALSE, validate_only = FALSE) {
  run <- Sys.getenv("AES_SCORE_RUN", "")
  fit_run <- Sys.getenv("AES_FIT_RUN", "")
  historical <- !nzchar(run)
  if (nzchar(fit_run) && !grepl("^[A-Za-z0-9][A-Za-z0-9_-]*$", fit_run)) {
    stop("AES_FIT_RUN must use letters, digits, underscores or hyphens.")
  }
  if (historical && fitting && !nzchar(fit_run)) {
    stop("Set AES_FIT_RUN to a new private refit label before fitting historical scores.")
  }
  parent <- dirname(repo)
  score_file <- if (historical) file.path(parent,"DS_sentsOutput_4prompts_incremental_d2.csv") else file.path(run,"scores.csv")
  candidates <- unlist(lapply(c("E",paste0("SC",1:12)), function(t) paste0(t,letters[1:4])))
  scores <- read.csv(score_file, check.names = FALSE)
  stopifnot(!anyDuplicated(names(scores)), !anyNA(scores$ID), !anyDuplicated(scores$ID),
            setequal(setdiff(names(scores),c("ID","split")), candidates))
  stopifnot(all(vapply(scores[candidates],function(x)all(is.na(x)) || (is.numeric(x) && all(is.na(x)|x %in% 1:5)),logical(1))))
  if (historical && !nzchar(fit_run)) return(list(scores=scores,score_file=score_file,model_dir=file.path(repo,"output"),eval_parent=file.path(parent,"corrected_split_evaluation"),historical=TRUE))
  score_hash <- digest::digest(file=score_file,algo="sha256")
  train<-read.csv(file.path(parent,"cdftlm_train_pur_d2UPDATED.csv")); test<-read.csv(file.path(parent,"cdftlm_test_d2UPDATED.csv"))
  stopifnot(nrow(train)==461L,nrow(test)==231L,!anyNA(train$ID),!anyNA(test$ID),
            !anyDuplicated(train$ID),!anyDuplicated(test$ID),!length(intersect(train$ID,test$ID)))
  if (historical) {
    cohort_ids <- c(train$ID, test$ID)
    stopifnot(all(cohort_ids %in% scores$ID))
    scores <- scores[scores$ID %in% cohort_ids, ]
    source_fingerprint <- digest::digest(list(source="historical_english_scores",sha256=score_hash),algo="sha256")
    fit_root <- file.path(parent, "historical_english_refits", fit_run)
  } else {
    run <- normalizePath(run,mustWork=TRUE)
    stopifnot(!startsWith(paste0(run,"/"),paste0(normalizePath(repo),"/")))
    manifest <- jsonlite::fromJSON(file.path(run,"manifest.json"),simplifyVector=FALSE)
    status <- jsonlite::fromJSON(file.path(run,"status.json"))
    stopifnot(identical(status$status,"complete"),nzchar(manifest$fingerprint),
              identical(status$run_fingerprint,manifest$fingerprint),
              identical(status$scores_sha256,score_hash),
              nrow(scores)==692L, "split" %in% names(scores),
              setequal(scores$ID[scores$split=="train"],train$ID),
              setequal(scores$ID[scores$split=="test"],test$ID))
    source_fingerprint <- manifest$fingerprint
    fit_root <- file.path(run, "psychometrics")
    if (nzchar(fit_run)) fit_root <- file.path(fit_root, "refits", fit_run)
  }
  identity <- list(run_fingerprint=source_fingerprint,score_hash=score_hash,
                   train_hash=digest::digest(file=file.path(parent,"cdftlm_train_pur_d2UPDATED.csv"),algo="sha256"),
                   test_hash=digest::digest(file=file.path(parent,"cdftlm_test_d2UPDATED.csv"),algo="sha256"))
  models <- file.path(fit_root, "models")
  if (validate_only) {
    return(invisible(identity))
  }
  if(fitting) {
    if(dir.exists(models))stop("Condition model directory exists; inspect incomplete/prior fit rather than overwrite it.")
    stopifnot(dir.create(models,recursive=TRUE,mode="0700"))
  } else {
    saved<-readRDS(file.path(models,"condition.rds"));stopifnot(identical(saved$identity,identity))
    stopifnot(identical(saved$hashes,tools::md5sum(file.path(models,names(saved$hashes))) |> setNames(names(saved$hashes))))
    if (!is.null(saved$fit_fingerprint)) {
      current <- aes_fit_fingerprint(models, identity)
      stopifnot(identical(saved$fit_fingerprint, current))
    } else if (nzchar(fit_run)) {
      stop("Named refit is missing its model fingerprint.")
    }
  }
  list(scores=scores[c("ID",candidates)],score_file=score_file,model_dir=models,
       eval_parent=file.path(fit_root,"evaluations"),identity=identity,historical=historical)
}
aes_fit_fingerprint <- function(models, identity, anchor_file = "fit_closed_d2_real.RData") {
  paths <- file.path(models, c(anchor_file, "fit_bciai_incremental.RData",
                              "fit_top5_incremental.RData", "numerical_settings.csv"))
  stopifnot(all(file.exists(paths)))
  hashes <- vapply(paths, function(path) digest::digest(file = path, algo = "sha256"),
                   character(1), USE.NAMES = FALSE)
  digest::digest(list(identity = identity, hashes = setNames(hashes, basename(paths))),
                 algo = "sha256")
}
aes_finish_fit <- function(condition) {
  anchor_file <- condition$anchor_file
  if (is.null(anchor_file)) anchor_file <- "fit_closed_d2_real.RData"
  files<-c(anchor_file,"fit_bciai_incremental.RData","fit_top5_incremental.RData")
  paths<-file.path(condition$model_dir,files);stopifnot(all(file.exists(paths)))
  writeLines(capture.output(sessionInfo()),file.path(condition$model_dir,"sessionInfo.txt"))
  saveRDS(list(identity=condition$identity,hashes=setNames(tools::md5sum(paths),files),
               fit_fingerprint=aes_fit_fingerprint(condition$model_dir,condition$identity,anchor_file)),
          file.path(condition$model_dir,"condition.rds"))
}
