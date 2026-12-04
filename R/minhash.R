# Create a shared vocabulary of unique shingles
make_vocabulary <- function(shingle_sets) {
  sort(unique(unlist(shingle_sets, use.names = FALSE)))
}


# Generate reproducible hash parameters
make_hash_parameters <- function(n_hashes = 120L, seed = 2026L) {
  set.seed(seed)
  prime <- 1000003
  
  list(
    a = as.double(sample.int(prime - 1L, n_hashes)),
    b = as.double(sample.int(prime, n_hashes) - 1L),
    prime = prime
  )
}


# Construct MinHash signature matrix
make_minhash <- function(shingle_sets, parameters) {
  n_hashes <- length(parameters$a)
  vocabulary <- make_vocabulary(shingle_sets)
  
  stopifnot(length(vocabulary) < parameters$prime)
  
  vapply(shingle_sets, function(shingles) {
    
    # Convert shingles to numerical IDs
    ids <- match(shingles, vocabulary)
    stopifnot(!anyNA(ids))
    
    if (length(ids) == 0L) return(rep(Inf, n_hashes))
    
    # Find the minimum value for each hash function
    vapply(seq_len(n_hashes), function(h) {
      min((parameters$a[h] * ids + parameters$b[h]) %%
            parameters$prime)
    }, numeric(1))
    
  }, numeric(n_hashes))
}
