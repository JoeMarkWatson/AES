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
# # # A run for "Best All Items" and "Top 5" models using the incremental scores CSV # # #

# # 1. Load packages and Define Functions ----

library(mirt)
library(dplyr)
library(plyr)

fit_cycles <- suppressWarnings(as.numeric(Sys.getenv("AES_IRT_MAX_ITER", "10000")))
fit_tol <- suppressWarnings(as.numeric(Sys.getenv("AES_IRT_EM_TOL", "1e-6")))
if (!is.finite(fit_cycles) || fit_cycles < 1 || fit_cycles > .Machine$integer.max ||
    fit_cycles != floor(fit_cycles) || !is.finite(fit_tol) || fit_tol <= 0) {
  stop("Set AES_IRT_MAX_ITER to a positive integer and AES_IRT_EM_TOL to a positive finite number.")
}
fit_cycles <- as.integer(fit_cycles)
fit_diagnostics <- list()
fit_ids <- function(data, itemtype, pars, label, stage, verbose = TRUE) {
  warnings <- character()
  fit <- withCallingHandlers(
    mirt(data, model = 1, itemtype = itemtype, pars = pars, verbose = verbose,
         TOL = fit_tol, technical = list(NCYCLES = fit_cycles)),
    warning = function(w) {
      warnings <<- c(warnings, gsub("[[:space:]]+", " ", conditionMessage(w)))
      invokeRestart("muffleWarning")
    })
  cycles <- fit@OptimInfo$iter
  fit_diagnostics[[label]] <<- data.frame(
    stage = stage, fit = label, cycles = cycles, reached_limit = cycles >= fit_cycles,
    converged = extract.mirt(fit, "converged"), logLik = as.numeric(logLik(fit)),
    warning = paste(warnings, collapse = " | "))
  if (length(warnings)) message(label, ": ", paste(warnings, collapse = " | "))
  fit
}

# This helper function creates the parameter structure for new graded items.
make_new_rows <- function(item_name, n_unique) {
  rows <- data.frame(
    group = "all",
    item = rep(item_name, n_unique),
    class = "graded",
    name = c('a1', paste0('d', c(1:(n_unique-1)))),
    parnum = NA,
    value = c(n_unique:1),
    lbound = -Inf,
    ubound = Inf,
    est = TRUE,
    prior.type = "none",
    prior_1 = NaN,
    prior_2 = NaN
  )
  # Recent mirt versions include these fields even for unconstrained parameters.
  for (field in intersect(c("const", "nconst"), names(fitc_params))) rows[[field]] <- "none"
  rows[names(fitc_params)]
}

# REVISED FUNCTION: Now only returns the performance of ALL candidate items.
find_all_candidate_performance <- function(df, fitc, fitc_params, item_prefixes, item_suffixes) {
  
  all_versions_list <- list() 
  theta_range <- fscores(fitc)
  
  # Loop over each base item (E, SC1, SC2, etc.)
  for (prefix in item_prefixes) {
    # Loop over the four versions (a, b, c, d)
    for (suffix in item_suffixes) {
      
      item_name <- paste0(prefix, suffix)
      if (!item_name %in% names(df)) next
      
      nunique <- length(unique(na.omit(df[[item_name]])))
      n_value <- sum(!is.na(df[[item_name]]))
      
      if (nunique > 2) {
        new_item_params <- make_new_rows(item_name = item_name, n_unique = nunique)
        all_params <- rbind(
          fitc_params[fitc_params$item != "GROUP", ],
          new_item_params,
          fitc_params[fitc_params$item == "GROUP", ]
        )
        all_params$parnum <- 1:nrow(all_params)
        
        fit <- fit_ids(df[c(closed_items, item_name)],
                       c(rep("2PL", length(closed_items)), "graded"),
                       all_params, item_name, "Candidate", verbose = FALSE)
        
        coefs <- coef(fit, IRTpar = TRUE, simplify = TRUE)
        item_params <- data.frame(coefs$items)
        
        tinfo_gain <- sum(testinfo(fit, theta_range)) - sum(testinfo(fitc, theta_range))
        
        key_item_param <- tail(item_params, 1)
        key_item_param$tinfo_gain <- tinfo_gain
        key_item_param$item <- row.names(key_item_param)
        key_item_param$n_value <- n_value
        key_item_param$converged <- extract.mirt(fit, "converged")
        
        all_versions_list[[item_name]] <- key_item_param
      }
    }
  }
  
  # Prepare the comprehensive output of all versions
  all_versions_df <- do.call(rbind.fill, all_versions_list) %>%
    mutate(
      b3 = if (!"b3" %in% names(.)) NA else b3,
      b4 = if (!"b4" %in% names(.)) NA else b4
    ) %>%
    select(any_of(c('a', 'b', 'g', 'u', 'b1', 'b2', 'b3', 'b4', 'n_value', 'tinfo_gain', 'item', 'converged')))
  
  # Return the single, comprehensive dataframe
  return(all_versions_df)
}


# # 2. Setup and Data Loading ----

root <- paste0(dirname(.aes_script_dir), "/")
source(file.path(.aes_script_dir, "analysis_condition.R"))
synthetic <- nzchar(Sys.getenv("AES_SYNTH_OUTPUT_DIR"))
if (synthetic) {
  source(file.path(.aes_script_dir, "analysis_condition_synth.R"))
  condition <- aes_synthetic_condition(.aes_script_dir, fitting = TRUE)
} else {
  condition <- aes_condition(.aes_script_dir, fitting = TRUE)
}
pdf(file.path(condition$model_dir, "model_diagnostics.pdf"))

# Load the closed items and the new incremental scores CSV
closed_items_df <- if (synthetic) condition$training else read.csv(paste0(root, 'cdftlm_train_pur_d2UPDATED.csv'))
incremental_df <- condition$scores

# Define item names
closed_items <- paste0('q', c(1:15, 17:20), 'p')
item_prefixes <- c("E", paste0("SC", 1:12))
item_suffixes <- c("a", "b", "c", "d")

# Prepare closed items data
closed_items_df <- closed_items_df[c('ID', closed_items)]

# Merge closed items with the new incremental data
all_train <- merge(closed_items_df, incremental_df, by = "ID")


# # 3. Run Base Model and Calculate Performance for All Candidates ----

# Reuse the historical closed-item anchor fit and verify its training inputs.
anchor_file <- if (synthetic) condition$anchor_file else "fit_closed_d2_real.RData"
anchor_path <- if (synthetic) condition$anchor_path else file.path(.aes_script_dir, "output", anchor_file)
load(anchor_path)
stopifnot(identical(colnames(fitc@Data$data), closed_items),
          isTRUE(all.equal(as.matrix(fitc@Data$data), as.matrix(closed_items_df[closed_items]),
                           check.attributes = FALSE)),
          isTRUE(extract.mirt(fitc, "converged")))
save(fitc, file = file.path(condition$model_dir, anchor_file))
fitc_params <- mod2values(fitc)
attr(fitc_params, "itemtype") <- NULL # The saved fit's 19-item metadata does not describe augmented fits.
fitc_params$est <- FALSE # Fix these parameters

# Call the simplified function to get performance of ALL candidates
all_candidate_items_performance <- find_all_candidate_performance(
  df = all_train, 
  fitc = fitc, 
  fitc_params = fitc_params,
  item_prefixes = item_prefixes,
  item_suffixes = item_suffixes)

# --- Inspect the comprehensive output ---
print("Performance of all candidate item versions (for inspection):")
print(all_candidate_items_performance %>% arrange(gsub(".$", "", item)))

# Optional: Save this comprehensive file for later analysis
write.csv(all_candidate_items_performance, 
          file.path(condition$model_dir, "all_candidate_items_performance.csv"),
          row.names = FALSE)


# # 4. Derive Best Versions from All Candidates Using New Rules ----

# Create the all_best_versions dataframe from the comprehensive results
all_best_versions <- all_candidate_items_performance %>%
  # NEW RULE 1: Disqualify any candidate that is not sufficiently graded.
  # We require at least 5 response categories (b4 is the 4th threshold).
  filter(!is.na(b4)) %>%
  
  # Create a base item column for grouping (e.g., 'SC1a' -> 'SC1')
  mutate(item_base = gsub(".$", "", item)) %>%
  
  # Group by the base item
  group_by(item_base) %>%
  
  # NEW RULE 2: Within each group of valid candidates, select the one 
  # with the maximum test information gain.
  filter(tinfo_gain == max(tinfo_gain, na.rm = TRUE)) %>%
  
  # Ungroup for subsequent steps
  ungroup()

print("Best performing version selected for each base item (after applying rules):")
print(all_best_versions)


# # 5. Use each eligible task's most informative version for All Texts ----

items_to_keep_bciai <- all_best_versions

print("Final set of items selected for the 'Best All Items' model:")
print(items_to_keep_bciai)


# # 6. Build, Check, and Save the `fit_bciai` Model ----

# Prepare the final dataframe with only the columns to be used in the model
final_item_names_bciai <- items_to_keep_bciai$item
final_df_bciai <- all_train %>% select(all_of(closed_items), all_of(final_item_names_bciai))

# Generate the parameter specifications for the new items
new_item_params_bciai <- data.frame()
for (item in final_item_names_bciai) {
  nunique <- length(unique(na.omit(final_df_bciai[[item]])))
  new_item_params_bciai <- rbind(new_item_params_bciai, make_new_rows(item_name = item, n_unique = nunique))
}

# Combine fixed parameters for closed items with free parameters for new items
all_final_params_bciai <- rbind(
  fitc_params[fitc_params$item != "GROUP", ],
  new_item_params_bciai,
  fitc_params[fitc_params$item == "GROUP", ]
)
all_final_params_bciai$parnum <- 1:nrow(all_final_params_bciai)

# Fit the final "Best All Items" model
fit_bciai <- fit_ids(final_df_bciai,
                     c(rep("2PL", length(closed_items)), rep("graded", length(final_item_names_bciai))),
                     all_final_params_bciai, "All Texts", "Final")

# --- Model Checking and Saving ---

print("Model Coefficients for fit_bciai:")
print(coef(fit_bciai, IRTpar = TRUE, simplify = TRUE)$items)

theta_range <- fscores(fitc)
fitc_tinfo <- sum(testinfo(fitc, theta_range))
bciai_tinfo_gain <- sum(testinfo(fit_bciai, theta_range)) - fitc_tinfo
print(paste("Total Test Information Gain for fit_bciai:", round(bciai_tinfo_gain, 2)))

diagnostic_theta <- seq(-4, 4, 0.1)
plot(diagnostic_theta, testinfo(fit_bciai, diagnostic_theta), type = "l",
     xlab = "Theta", ylab = "Test information", main = "Test Information for All Texts")
lines(diagnostic_theta, testinfo(fitc, diagnostic_theta), col = 'red')
legend("topright", legend = c("fit_bciai", "Closed Items Only"), col = c("black", "red"), lty = 1)

save(fit_bciai, file = file.path(condition$model_dir, "fit_bciai_incremental.RData"))
print("Successfully created, checked, and saved fit_bciai_incremental.RData")


# # 7. Build and Save an Alternative "Top 5" Efficiency Model ----

# Filter for the top 5 most informative items from the pool of qualified best versions
items_to_keep_top5 <- items_to_keep_bciai %>%
  arrange(desc(tinfo_gain)) %>%
  slice_head(n = 5)

print("Final set of items selected for the 'Top 5' model:")
print(items_to_keep_top5)

# Build the model only if there are items to add
if (nrow(items_to_keep_top5) > 0) {
  
  # Prepare the final dataframe
  final_item_names_top5 <- items_to_keep_top5$item
  final_df_top5 <- all_train %>% select(all_of(closed_items), all_of(final_item_names_top5))
  
  # Generate parameter specifications
  new_item_params_top5 <- data.frame()
  for (item in final_item_names_top5) {
    nunique <- length(unique(na.omit(final_df_top5[[item]])))
    new_item_params_top5 <- rbind(new_item_params_top5, make_new_rows(item_name = item, n_unique = nunique))
  }
  
  # Combine parameters
  all_final_params_top5 <- rbind(
    fitc_params[fitc_params$item != "GROUP", ],
    new_item_params_top5,
    fitc_params[fitc_params$item == "GROUP", ]
  )
  all_final_params_top5$parnum <- 1:nrow(all_final_params_top5)
  
  # Fit the "Top 5" model
  fit_top5 <- fit_ids(final_df_top5,
                      c(rep("2PL", length(closed_items)), rep("graded", length(final_item_names_top5))),
                      all_final_params_top5, "Top 5 Texts", "Final")
  
  # --- Model Checking and Saving ---
  print("Model Coefficients for fit_top5:")
  print(coef(fit_top5, IRTpar = TRUE, simplify = TRUE)$items)
  
  top5_tinfo_gain <- sum(testinfo(fit_top5, theta_range)) - fitc_tinfo
  print(paste("Total Test Information Gain for fit_top5:", round(top5_tinfo_gain, 2)))
  
  plot(diagnostic_theta, testinfo(fit_top5, diagnostic_theta), type = "l",
       xlab = "Theta", ylab = "Test information", main = "Test Information for Top 5")
  lines(diagnostic_theta, testinfo(fitc, diagnostic_theta), col = 'red')
  legend("topright", legend = c("fit_top5", "Closed Items Only"), col = c("black", "red"), lty = 1)
  
  save(fit_top5, file = file.path(condition$model_dir, "fit_top5_incremental.RData"))
  print("Successfully created, checked, and saved fit_top5_incremental.RData")
  
}


# 8. Local Dependence Check (Q3) ---
check_local_dependence <- function(fit_object, model_name) {
  
  print(paste("--- Q3 Local Dependence Check for:", model_name, "---"))
  q3_matrix <- residuals(fit_object, type = 'Q3')
  q3_df <- as.data.frame(as.table(q3_matrix), stringsAsFactors = FALSE)
  names(q3_df) <- c("Item1", "Item2", "Q3")
  
  # Filter out self-comparisons and duplicate pairs, then sort to find the highest values
  top_q3_pairs <- q3_df %>%
    filter(as.character(Item1) < as.character(Item2)) %>%
    arrange(desc(Q3)) %>%
    slice_head(n = 15)
  
  print(paste("Top 15 item pairs with highest Q3 values for", model_name, ":"))
  print(top_q3_pairs)
  cat("\n")
}

check_local_dependence(fit_bciai, "Best All Items (bciai)")
check_local_dependence(fit_top5, "Top 5 Items")

source(file.path(.aes_script_dir, "information_equivalence.R"))
equivalence_file <- if (synthetic) "synth_infoEquivSummary.csv" else "real_infoEquivSummary.csv"
write.csv(aes_training_equivalence(fitc, fit_bciai, fit_top5, closed_items),
          file.path(condition$model_dir, equivalence_file), row.names = FALSE)
write.csv(data.frame(model = c("Baseline", "All Texts", "Top 5 Texts"),
                     converged = vapply(list(fitc, fit_bciai, fit_top5),
                                        extract.mirt, logical(1), what = "converged")),
          file.path(condition$model_dir, "fit_convergence.csv"), row.names = FALSE)
writeLines(digest::digest(file = anchor_path, algo = "sha256"),
           file.path(condition$model_dir, "historical_anchor_sha256.txt"))
write.csv(do.call(rbind, fit_diagnostics),
          file.path(condition$model_dir, "optimization_diagnostics.csv"), row.names = FALSE)
write.csv(data.frame(max_iterations = fit_cycles, em_tolerance = fit_tol,
                     mirt_version = as.character(packageVersion("mirt")),
                     fitting_script_sha256 = digest::digest(
                       file = file.path(.aes_script_dir, "est_LLMitems.R"), algo = "sha256")),
          file.path(condition$model_dir, "numerical_settings.csv"), row.names = FALSE)
aes_finish_fit(condition)
invisible(dev.off())
