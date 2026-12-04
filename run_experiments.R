# 1. Setup ----------------------------------------------------

library(jsonlite)

source("R/preprocessing.R")
source("R/minhash.R")
source("R/lsh.R")
source("R/duplicate_detection.R")
source("R/evaluation.R")

results_dir <- "results/weighted_hybrid_simplified"
figures_dir <- file.path(results_dir, "figures")

dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)

dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)

# Experimental settings
n_bootstraps <- 5L
shingle_length <- 3L
n_hashes <- 120L

band_grid <- c(10L, 15L, 20L, 24L, 30L, 40L, 60L, 120L)

# Representation weights
shingle_weight <- 1L
model_weight <- 20L
specification_weight <- 2L
brand_weight <- 5L

# Classification threshold grid
threshold_grid <- expand.grid(
  title_threshold = seq(0.35, 0.85, by = 0.025),
  specification_threshold = seq(0.40, 1, by = 0.05)
)

# Include exact-only matching
threshold_grid <- rbind(
  threshold_grid,
  data.frame(title_threshold = Inf, specification_threshold = Inf)
)


# 2. Load products --------------------------------------------

cat("Loading products...\n")

tv_data <- fromJSON("data/TVs-all-merged.json", simplifyVector = FALSE)

products <- do.call(c, unname(tv_data))

product_table <- data.frame(
  product_id = seq_along(products),
  
  shop = vapply(products, function(x) x$shop, character(1)),
  
  title = vapply(products, function(x) x$title, character(1)),
  
  model_id = vapply(products, function(x) x$modelID, character(1)),
  
  stringsAsFactors = FALSE
)

stopifnot(!anyNA(product_table$shop), !anyNA(product_table$model_id))

n <- nrow(product_table)

model_ids <- product_table$model_id
shops <- product_table$shop

cat("Number of products:", n, "\n")


# 3. Product representations ----------------------------------

cat("Constructing product representations...\n")

product_table$clean_title <- clean_title(product_table$title)

product_representations <- lapply(
  seq_len(n),
  function(i) {
    make_product_representation(
      title = product_table$title[i],
      features_map = products[[i]]$featuresMap,
      k = shingle_length
    )
  }
)

# Verify product alignment
stopifnot(
  length(product_representations) == n,
  
  identical(
    unname(vapply(product_representations, function(x) x$title, character(1))),
    unname(product_table$clean_title)
  )
)

# Weighted hybrid representation
weighted_tokens <- lapply(
  product_representations,
  function(x) {
    make_weighted_tokens(
      representation = x,
      shingle_weight = shingle_weight,
      model_weight = model_weight,
      specification_weight = specification_weight,
      brand_weight = brand_weight
    )
  }
)

# Extract screen sizes
screen_sizes <- vapply(product_table$title, extract_screen_size, numeric(1))

# 4. Weighted MinHash -----------------------------------------

cat("Constructing weighted MinHash signatures...\n")

hash_parameters <- make_hash_parameters(n_hashes = n_hashes, seed = 2026L)

# Shared, label-free token encoding
weighted_signatures <- make_minhash(weighted_tokens, hash_parameters)

stopifnot(identical(dim(weighted_signatures), c(n_hashes, n)))

saveRDS(hash_parameters, file.path(results_dir, "hash_parameters.rds"))

cat("MinHash construction completed.\n")


# 5. Bootstrap splits -----------------------------------------

bootstrap_splits <- lapply(
  seq_len(n_bootstraps),
  function(b) {
    make_bootstrap_split(n, seed = 100L + b)
  }
)

saveRDS(bootstrap_splits, file.path(results_dir, "bootstrap_splits.rds"))

# Save experimental settings
settings <- list(
  n_bootstraps = n_bootstraps,
  bootstrap_seeds = 100L + seq_len(n_bootstraps),
  shingle_length = shingle_length,
  n_hashes = n_hashes,
  hash_seed = 2026L,
  band_grid = band_grid,
  shingle_weight = shingle_weight,
  model_weight = model_weight,
  specification_weight = specification_weight,
  brand_weight = brand_weight,
  threshold_grid = threshold_grid,
  screen_size_tolerance = 1,
  cross_shop = TRUE
)

saveRDS(settings, file.path(results_dir, "settings.rds"))


# 6. Helper functions -----------------------------------------

# Generate canonical pair identifiers
candidate_keys <- function(pairs) {
  paste(pmin(pairs$id1, pairs$id2), pmax(pairs$id1, pairs$id2), sep = "_")
}


# Generate candidate sets for every band configuration
prepare_candidates <- function(ids) {
  
  candidate_sets <- lapply(
    band_grid,
    function(bands) {
      
      cat(sprintf("  Generating candidates | bands = %d\n", bands))
      
      lsh_candidates(signatures = weighted_signatures, ids = ids, bands = bands)
    }
  )
  
  names(candidate_sets) <- as.character(band_grid)
  
  candidate_sets
}


# Score each unique cross-shop candidate only once
prepare_features <- function(candidate_sets) {
  
  all_candidates <- unique(do.call(rbind, unname(candidate_sets)))
  
  rownames(all_candidates) <- NULL
  
  # Cross-shop restriction
  eligible <- (shops[all_candidates$id1] != shops[all_candidates$id2])
  
  all_candidates <- all_candidates[
    eligible,
    ,
    drop = FALSE
  ]
  
  cat("  Unique cross-shop candidates:", nrow(all_candidates), "\n")
  
  # Handle empty candidate sets
  if (nrow(all_candidates) == 0L) {
    
    feature_names <- c("title_similarity", "specification_similarity",
                       "exact_model", "both_models", "brand_match",
                       "brand_conflict", "size_conflict")
    
    for (field in feature_names) {
      all_candidates[[field]] <- numeric(0)
    }
    
    return(all_candidates)
  }
  
  score_candidate_features(
    candidates = all_candidates,
    representations = product_representations,
    screen_sizes = screen_sizes
  )
}


# Retrieve scored candidates for a specific band configuration
get_band_features <- function(
    candidates,
    all_features,
    feature_keys
) {
  
  keys <- candidate_keys(candidates)
  
  positions <- match(keys, feature_keys)
  
  positions <- positions[!is.na(positions)]
  
  all_features[
    positions,
    ,
    drop = FALSE
  ]
}


# 7. Training-only threshold optimization ---------------------

tune_hybrid_thresholds <- function(scored, true_pairs, threshold_grid) {
  truth <- model_ids[scored$id1] == model_ids[scored$id2]
  total_duplicates <- nrow(true_pairs)
  compatible <- scored$brand_conflict == 0 & scored$size_conflict == 0
  exact <- scored$exact_model == 1
  fallback <- scored$both_models == 0 & scored$brand_match == 1
  safe_divide <- function(a, b) if (b == 0) 0 else a / b
  
  tuning <- do.call(rbind, lapply(seq_len(nrow(threshold_grid)), function(i) {
    title <- threshold_grid$title_threshold[i]
    spec <- threshold_grid$specification_threshold[i]
    selected <- compatible & (exact | (fallback &
                                         scored$title_similarity >= title & scored$specification_similarity >= spec))
    tp <- sum(selected & truth)
    fp <- sum(selected & !truth)
    fn <- total_duplicates - tp
    data.frame(title_threshold = title, specification_threshold = spec,
               precision = safe_divide(tp, tp + fp),
               recall = safe_divide(tp, total_duplicates),
               f1 = safe_divide(2 * tp, 2 * tp + fp + fn),
               tp = tp, fp = fp, fn = fn)
  }))
  
  # Maximize F1, then precision, then prefer stricter thresholds.
  tuning <- tuning[order(-tuning$f1, -tuning$precision,
                         -tuning$title_threshold, -tuning$specification_threshold), , drop = FALSE]
  rownames(tuning) <- NULL
  tuning
}


# 8. Bootstrap experiments -----------------------------------
training_rows <- test_rows <- list()

# Prepare a split once and reuse scores across band settings.
prepare_split <- function(ids) {
  candidates <- prepare_candidates(ids)
  features <- prepare_features(candidates)
  list(ids = ids, truth = make_true_pairs(ids, model_ids),
       candidates = candidates, features = features,
       keys = candidate_keys(features))
}

# Evaluate one band using the supplied thresholds.
evaluate_band <- function(split_data, bands, best, bootstrap) {
  candidates <- split_data$candidates[[as.character(bands)]]
  scored <- get_band_features(candidates, split_data$features, split_data$keys)
  predictions <- predict_hybrid_duplicates(
    scored, best$title_threshold, best$specification_threshold)
  metrics <- evaluate_pipeline(split_data$truth, candidates, predictions,
                               length(split_data$ids))
  data.frame(bootstrap = bootstrap, bands = bands,
             rows_per_band = n_hashes %/% bands,
             title_threshold = best$title_threshold,
             specification_threshold = best$specification_threshold,
             metrics)
}

for (b in seq_along(bootstrap_splits)) {
  cat(sprintf("\nBootstrap %d/%d\n", b, n_bootstraps))
  split <- bootstrap_splits[[b]]
  stopifnot(length(intersect(split$train_ids, split$test_ids)) == 0L)
  
  # Train: optimize thresholds separately for each band setting.
  train <- prepare_split(split$train_ids)
  selected_thresholds <- list()
  for (bands in band_grid) {
    key <- as.character(bands)
    scored <- get_band_features(train$candidates[[key]], train$features, train$keys)
    tuning <- tune_hybrid_thresholds(scored, train$truth, threshold_grid)
    best <- tuning[1L, , drop = FALSE]
    selected_thresholds[[key]] <- best
    result <- evaluate_band(train, bands, best, b)
    stopifnot(isTRUE(all.equal(best$f1, result$f1, tolerance = 1e-10)))
    training_rows[[length(training_rows) + 1L]] <- result
    cat(sprintf("  Training | bands %d | F1 %.4f\n", bands, result$f1))
  }
  rm(train, scored)
  invisible(gc())
  
  # Test: apply the training-selected thresholds unchanged.
  test <- prepare_split(split$test_ids)
  for (bands in band_grid) {
    result <- evaluate_band(test, bands, selected_thresholds[[as.character(bands)]], b)
    test_rows[[length(test_rows) + 1L]] <- result
    cat(sprintf("  Test | bands %d | F1 %.4f | comparisons %.2f%%\n",
                bands, result$f1, 100 * result$fraction_comparisons))
  }
  rm(test)
  invisible(gc())
  
  # Save intermediate results after each bootstrap.
  write.csv(do.call(rbind, training_rows), file.path(results_dir, "training_results.csv"), row.names = FALSE)
  write.csv(do.call(rbind, test_rows), file.path(results_dir, "lsh_test_results.csv"), row.names = FALSE)
}


# 9. Summarize held-out results -------------------------------

training_results <- do.call(rbind, training_rows)

lsh_test_results <- do.call(rbind, test_rows)

stopifnot(nrow(lsh_test_results) == n_bootstraps * length(band_grid))

metrics <- c(
  "fraction_comparisons",
  "pair_quality",
  "pair_completeness",
  "f1_star",
  "precision",
  "recall",
  "f1"
)

# Mean performance
lsh_test_summary <- aggregate(lsh_test_results[metrics], list(bands = lsh_test_results$bands), mean)

# Standard deviations
lsh_test_sd <- aggregate(lsh_test_results[metrics], list(bands = lsh_test_results$bands), sd)

write.csv(lsh_test_summary, file.path(results_dir, "lsh_test_summary.csv"), row.names = FALSE)

write.csv(lsh_test_sd, file.path(results_dir, "lsh_test_sd.csv"), row.names = FALSE)

# Selected classification thresholds
selected_thresholds_table <- training_results[, c(
  "bootstrap",
  "bands",
  "title_threshold",
  "specification_threshold",
  "f1"
)]

write.csv(
  selected_thresholds_table,
  file.path(results_dir, "selected_thresholds.csv"),
  row.names = FALSE
)


# 10. Print final results -------------------------------------

cat("\n========================================\n")
cat("FINAL OUT-OF-BAG TEST RESULTS\n")
cat("========================================\n\n")

print(lsh_test_summary, digits = 4, row.names = FALSE)

cat("\nStandard deviations:\n\n")

print(lsh_test_sd, digits = 4, row.names = FALSE)

# 11. Reproducibility  -----------------------------------------

writeLines(capture.output(sessionInfo()), file.path(results_dir, "session_info.txt"))

cat("\n========================================\n")
cat("EXPERIMENTS COMPLETED\n")
cat("========================================\n")

cat("Results saved in:", results_dir, "\n")
