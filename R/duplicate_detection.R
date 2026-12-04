# Calculate Jaccard similarity
jaccard_similarity <- function(a, b) {
  combined <- union(a, b)
  
  if (length(combined) == 0) return(0)
  
  length(intersect(a, b)) / length(combined)
}


# Extract screen size from product title
extract_screen_size <- function(title) {
  if (is.na(title) || !nzchar(title)) return(NA_real_)
  
  title <- clean_title(title)
  pattern <- "\\b([0-9]+(?:\\.[0-9]+)?)inch\\b"
  
  matches <- regmatches(
    title, gregexpr(pattern, title, perl = TRUE)
  )[[1]]
  
  sizes <- unique(as.numeric(sub("inch$", "", matches)))
  
  # Retain plausible television screen sizes
  sizes <- sizes[!is.na(sizes) & sizes >= 10 & sizes <= 120]
  
  if (length(sizes) == 0) return(NA_real_)
  
  # Allow differences between nominal and measured sizes
  if (max(sizes) - min(sizes) <= 1) return(max(sizes))
  
  NA_real_
}


# Check whether products share a model identifier
exact_model_match <- function(models1, models2) {
  length(intersect(models1, models2)) > 0
}


# Calculate classification features for candidate pairs
score_candidate_features <- function(candidates,
                                     representations,
                                     screen_sizes) {
  
  feature_names <- c(
    "title_similarity",
    "specification_similarity",
    "exact_model",
    "both_models",
    "brand_match",
    "brand_conflict",
    "size_conflict"
  )
  
  features <- t(vapply(seq_len(nrow(candidates)), function(i) {
    
    id1 <- candidates$id1[i]
    id2 <- candidates$id2[i]
    
    p1 <- representations[[id1]]
    p2 <- representations[[id2]]
    
    # Model identifier availability
    both_models <- length(p1$model_words) > 0 &&
      length(p2$model_words) > 0
    
    # Brand compatibility
    both_brands <- !is.na(p1$brand) && !is.na(p2$brand)
    
    brand_match <- both_brands && p1$brand == p2$brand
    brand_conflict <- both_brands && p1$brand != p2$brand
    
    # Screen-size compatibility
    size1 <- screen_sizes[id1]
    size2 <- screen_sizes[id2]
    
    size_conflict <- !is.na(size1) && !is.na(size2) &&
      abs(size1 - size2) > 1
    
    # Return classification features
    c(
      title_similarity = jaccard_similarity(
        p1$shingles, p2$shingles
      ),
      specification_similarity = jaccard_similarity(
        p1$specifications, p2$specifications
      ),
      exact_model = exact_model_match(
        p1$model_words, p2$model_words
      ),
      both_models = both_models,
      brand_match = brand_match,
      brand_conflict = brand_conflict,
      size_conflict = size_conflict
    )
    
  }, numeric(7)))
  
  colnames(features) <- feature_names
  
  cbind(candidates, as.data.frame(features))
}


# Classify candidate pairs as duplicates
predict_hybrid_duplicates <- function(scored_candidates,
                                      title_threshold = 0.60,
                                      specification_threshold = 0.80) {
  
  x <- scored_candidates
  
  # Reject incompatible products
  compatible <- x$brand_conflict == 0 &
    x$size_conflict == 0
  
  # Rule 1: Matching model identifiers
  exact <- x$exact_model == 1
  
  # Rule 2: Missing identifiers but strong supporting evidence
  fallback <- x$both_models == 0 &
    x$brand_match == 1 &
    x$title_similarity >= title_threshold &
    x$specification_similarity >= specification_threshold
  
  x[compatible & (exact | fallback),
    c("id1", "id2"), drop = FALSE]
}
