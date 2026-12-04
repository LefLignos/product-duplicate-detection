# Create bootstrap training and test samples
make_bootstrap_split <- function(n, seed) {
  set.seed(seed)
  
  sampled_ids <- sample.int(n, size = n, replace = TRUE)
  train_ids <- sort(unique(sampled_ids))
  test_ids <- setdiff(seq_len(n), train_ids)
  
  list(
    sampled_ids = sampled_ids,
    train_ids = train_ids,
    test_ids = test_ids
  )
}


# Generate all true duplicate pairs
make_true_pairs <- function(ids, model_ids) {
  ids <- sort(unique(ids))
  stopifnot(!anyNA(model_ids[ids]))
  
  groups <- split(ids, model_ids[ids])
  groups <- groups[lengths(groups) >= 2]
  
  if (length(groups) == 0) {
    return(data.frame(id1 = integer(), id2 = integer()))
  }
  
  do.call(rbind, lapply(groups, function(group) {
    pairs <- combn(group, 2)
    data.frame(id1 = pairs[1, ], id2 = pairs[2, ])
  }))
}


# Convert product pairs to unique identifiers
pair_keys <- function(pairs) {
  if (nrow(pairs) == 0) return(character(0))
  
  unique(paste(
    pmin(pairs$id1, pairs$id2),
    pmax(pairs$id1, pairs$id2),
    sep = "_"
  ))
}


# Evaluate candidate generation and duplicate classification
evaluate_pipeline <- function(true_pairs, candidates,
                              predictions, n_products) {
  
  D <- pair_keys(true_pairs)
  C <- pair_keys(candidates)
  P <- pair_keys(predictions)
  
  stopifnot(all(P %in% C))
  
  safe_divide <- function(a, b) {
    if (b == 0) 0 else a / b
  }
  
  # LSH performance
  candidate_tp <- length(intersect(C, D))
  
  fraction_comparisons <- safe_divide(length(C), choose(n_products, 2))
  pair_quality <- safe_divide(candidate_tp, length(C))
  pair_completeness <- safe_divide(candidate_tp, length(D))
  f1_star <- safe_divide(2 * pair_quality * pair_completeness,
                         pair_quality + pair_completeness)
  
  # Classification performance
  tp <- length(intersect(P, D))
  fp <- length(P) - tp
  fn <- length(D) - tp
  
  precision <- safe_divide(tp, tp + fp)
  recall <- safe_divide(tp, tp + fn)
  f1 <- safe_divide(2 * precision * recall, precision + recall)
  
  data.frame(
    fraction_comparisons, pair_quality, pair_completeness,
    f1_star, precision, recall, f1, tp, fp, fn,
    n_candidates = length(C),
    n_predictions = length(P),
    total_duplicates = length(D)
  )
}
