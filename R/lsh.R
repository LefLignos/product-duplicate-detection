lsh_candidates <- function(signatures, ids, bands = 20L) {
  
  n_hashes <- nrow(signatures)
  stopifnot(bands >= 1L, n_hashes %% bands == 0L,
            !anyDuplicated(ids))
  
  rows_per_band <- n_hashes / bands
  empty <- data.frame(id1 = integer(), id2 = integer())
  
  # Exclude invalid signatures
  ids <- sort(ids[vapply(ids, function(id) {
    all(is.finite(signatures[, id]))
  }, logical(1))])
  
  if (length(ids) < 2L) return(empty)
  
  band_pairs <- vector("list", bands)
  
  for (b in seq_len(bands)) {
    
    # Select the rows belonging to this band
    rows <- ((b - 1) * rows_per_band + 1):(b * rows_per_band)
    
    # Group products with identical band signatures
    keys <- apply(signatures[rows, ids, drop = FALSE],
                  2, paste, collapse = "_")
    
    buckets <- split(ids, keys)
    buckets <- buckets[lengths(buckets) >= 2]
    
    # Generate candidate pairs within each bucket
    band_pairs[[b]] <- do.call(rbind, lapply(buckets, function(x) {
      pairs <- combn(x, 2)
      data.frame(id1 = pairs[1, ], id2 = pairs[2, ])
    }))
  }
  
  # Combine bands and remove duplicate pairs
  result <- unique(do.call(rbind, c(list(empty), band_pairs)))
  rownames(result) <- NULL
  
  result
}
