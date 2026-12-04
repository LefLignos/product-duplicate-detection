# Clean and normalize product titles
clean_title <- function(x) {
  x <- tolower(x)
  
  # Remove shop names
  x <- gsub(
    "newegg\\.com|amazon\\.com|bestbuy\\.com|thenerds\\.net|best buy",
    " ", x
  )
  
  # Normalize screen sizes
  x <- gsub(
    '([0-9]+(?:\\.[0-9]+)?)[[:space:]-]*(inches\\b|inch\\b|["“”″])',
    "\\1inch", x, perl = TRUE
  )
  
  # Normalize refresh rates and resolutions
  x <- gsub("([0-9]+)[[:space:]-]*hz\\b",
            "\\1hz", x, perl = TRUE)
  
  x <- gsub("([0-9]+)\\s*[x×]\\s*([0-9]+)",
            "\\1x\\2", x, perl = TRUE)
  
  x <- gsub("\\b([0-9]+)\\s+p\\b",
            "\\1p", x, perl = TRUE)
  
  # Normalize model identifiers
  x <- gsub("(?<=[a-z])-(?=[0-9])|(?<=[0-9])-(?=[a-z])",
            "", x, perl = TRUE)
  
  # Remove punctuation and unnecessary spaces
  x <- gsub("(?<![0-9])\\.|\\.(?![0-9])",
            " ", x, perl = TRUE)
  
  x <- gsub("[^a-z0-9.[:space:]]", " ", x)
  x <- gsub("[[:space:]]+", " ", x)
  
  trimws(x)
}


# Generate character shingles
make_shingles <- function(text, k = 3L) {
  stopifnot(length(text) == 1L, length(k) == 1L,
            k >= 1L, k == as.integer(k))
  
  if (is.na(text) || !nzchar(text)) return(character(0))
  
  n <- nchar(text)
  if (n < k) return(text)
  
  starts <- seq_len(n - k + 1L)
  unique(substring(text, starts, starts + k - 1L))
}


# Clean text and split it into words
get_words <- function(text) {
  if (is.na(text) || !nzchar(text)) return(character(0))
  
  strsplit(clean_title(text), "[[:space:]]+")[[1]]
}


# Extract potential model identifiers
extract_model_words <- function(text) {
  words <- get_words(text)
  
  # Require both letters and digits
  models <- words[
    grepl("[a-z]", words) &
      grepl("[0-9]", words) &
      nchar(words) >= 4
  ]
  
  # Exclude ordinary specifications and resolutions
  specifications <- grepl(
    "^[0-9]+(\\.[0-9]+)?(inch|hz|p|i|k|w|v|mm|cm|gb|mb|lbs)$",
    models
  )
  
  resolutions <- grepl("^[0-9]+x[0-9]+$", models)
  
  unique(models[!specifications & !resolutions])
}


# Extract technical specifications
extract_specifications <- function(text) {
  words <- get_words(text)
  
  specifications <- grepl(
    "^[0-9]+(\\.[0-9]+)?(inch|hz|p|i)$", words
  )
  
  resolutions <- grepl("^[0-9]+x[0-9]+$", words)
  
  technologies <- words %in% c(
    "led", "lcd", "oled", "plasma",
    "hdtv", "uhd", "4k", "3d"
  )
  
  result <- unique(words[
    specifications | resolutions | technologies
  ])
  
  # Remove implausible screen sizes
  is_size <- grepl("inch$", result)
  sizes <- suppressWarnings(as.numeric(sub("inch$", "", result)))
  
  invalid_size <- is_size &
    (is.na(sizes) | sizes < 10 | sizes > 120)
  
  result[!invalid_size]
}


# Extract brand from product title
extract_brand <- function(title) {
  if (is.na(title) || !nzchar(title)) return(NA_character_)
  
  title <- clean_title(title)
  
  brands <- c(
    "samsung", "lg", "sony", "panasonic", "sharp",
    "toshiba", "philips", "vizio", "hisense", "tcl",
    "sanyo", "jvc", "rca", "insignia", "magnavox",
    "haier", "supersonic", "sansui", "sceptre",
    "westinghouse", "element", "nec", "mitsubishi",
    "hitachi", "seiki", "coby", "dynex", "proscan",
    "akai", "emerson", "viewsonic", "pioneer",
    "polaroid", "curtis", "optoma"
  )
  
  matches <- brands[vapply(brands, function(brand) {
    grepl(paste0("\\b", brand, "\\b"), title, perl = TRUE)
  }, logical(1))]
  
  # Return a brand only when exactly one is identified
  if (length(matches) != 1) return(NA_character_)
  
  matches[1]
}


# Extract model identifiers and specifications from attributes
extract_attribute_features <- function(features_map) {
  empty <- list(
    model_words = character(0),
    specifications = character(0)
  )
  
  if (length(features_map) == 0 || is.null(names(features_map))) {
    return(empty)
  }
  
  # Normalize attribute keys and values
  keys <- trimws(gsub("[^a-z0-9]+", " ", 
                      tolower(names(features_map))))
  
  values <- vapply(features_map, function(x) {
    paste(unlist(x), collapse = " ")
  }, character(1))
  
  # Select relevant model attributes
  model_keys <- grepl(paste0(
    "^(model|model number|model no|model name|",
    "item model number|manufacturer model number|",
    "manufacturer part number|mfr part number|",
    "part number|mpn)$"
  ), keys)
  
  # Select relevant specification attributes
  spec_keys <- grepl(paste0(
    "screen size|display size|diagonal|",
    "resolution|refresh rate|",
    "display type|display technology|tv type"
  ), keys)
  
  list(
    model_words = unique(as.character(unlist(
      lapply(values[model_keys], extract_model_words),
      use.names = FALSE
    ))),
    
    specifications = unique(as.character(unlist(
      lapply(values[spec_keys], extract_specifications),
      use.names = FALSE
    )))
  )
}


# Construct a hybrid product representation
make_product_representation <- function(title,
                                        features_map = NULL,
                                        k = 3L) {
  
  cleaned_title <- clean_title(title)
  shingles <- make_shingles(cleaned_title, k)
  title_models <- extract_model_words(title)
  title_specs <- extract_specifications(title)
  brand <- extract_brand(title)
  
  attributes <- extract_attribute_features(features_map)
  
  model_words <- union(title_models, attributes$model_words)
  specifications <- union(title_specs, attributes$specifications)
  
  # Combine different token types
  tokens <- c(
    paste0("shingle:", shingles),
    if (length(model_words) > 0) paste0("model:", model_words),
    if (length(specifications) > 0) paste0("spec:", specifications),
    if (!is.na(brand)) paste0("brand:", brand)
  )
  
  tokens <- tokens[tokens != "shingle:"]
  
  list(
    title = cleaned_title,
    brand = brand,
    shingles = shingles,
    title_models = title_models,
    attribute_models = attributes$model_words,
    model_words = model_words,
    specifications = specifications,
    tokens = unique(tokens)
  )
}


# Construct the weighted hybrid representation
make_weighted_tokens <- function(representation,
                                 shingle_weight = 1L,
                                 model_weight = 20L,
                                 specification_weight = 2L,
                                 brand_weight = 5L) {
  
  # Represent each weight using distinct copies of a token
  expand_tokens <- function(tokens, weight, prefix) {
    if (length(tokens) == 0 || weight == 0) {
      return(character(0))
    }
    
    unlist(lapply(tokens, function(token) {
      paste0(prefix, ":", token, ":", seq_len(weight))
    }), use.names = FALSE)
  }
  
  unique(c(
    expand_tokens(representation$shingles, shingle_weight, "shingle"),
    expand_tokens(representation$model_words, model_weight, "model"),
    expand_tokens(representation$specifications, specification_weight, "spec"),
    if (!is.na(representation$brand)) {
      expand_tokens(representation$brand, brand_weight, "brand")
    }
  ))
}
