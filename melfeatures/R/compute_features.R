

mel_feature_similarity <- function(feature_matrix) {
  
  d <- dist(feature_matrix)
  
  sim <- 1 / (1 + d)
  
  as.matrix(sim)
}

mel_feature_matrix <- function(mel_list, features = feature_names()) {
  
  purrr::map_dfr(
    mel_list,
    mel_features,
    features = features,
    .id = "melody"
  )
}

mel_features <- function(mel, features = feature_names()) {
  
  vals <- sapply(
    features,
    function(f) compute_feature(mel, f)
  )
  
  tibble::as_tibble_row(vals)
}

compute_feature <- function(mel, feature_name) {
  
  f <- feature_registry[[feature_name]]
  
  transforms <- f$transform
  
  if(length(transforms) == 1) {
    
    x <- resolve_transform(mel, transforms)
    
    return(f$fun(x))
    
  } else {
    
    args <- lapply(transforms, resolve_transform, mel = mel)
    
    return(do.call(f$fun, args))
    
  }
}


resolve_transform <- function(mel, name) {
  
  if(name %in% names(mel$data))
    return(mel$data[[name]])
  
  stop("Transform not found: ", name)
}
