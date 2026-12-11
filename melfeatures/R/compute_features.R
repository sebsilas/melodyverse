

# NB: Should the below be in melsim?

#' Compute melodic feature similarity
#'
#' @param feature_matrix 
#' @param method 
#' @param scale_numeric 
#'
#' @returns
#' @export
#'
#' @examples
compute_mel_feature_similarity <- function(
    feature_matrix,
    method = c("auto", "euclidean", "gower"),
    scale_numeric = TRUE
) {
  
  feature_matrix <- feature_matrix %>% 
    dplyr::select(-melody) %>% 
    dplyr::select(-dplyr::where(is.character))
  
  method <- match.arg(method)
  
  # Ensure data.frame (tibbles can have list-cols etc.)
  feature_matrix <- as.data.frame(feature_matrix)
  
  # Detect numeric vs mixed
  is_num <- vapply(feature_matrix, is.numeric, logical(1))
  is_all_numeric <- all(is_num)
  
  if(is_all_numeric) {
    message("All numeric columns, so using euclidean method.")
  } else {
    message("Mixed types detected. Using gower method.")
  }
  
  
  # ----------------------------------------
  # Auto mode
  # ----------------------------------------
  if (method == "auto") {
    method <- if (is_all_numeric) "euclidean" else "gower"
  }
  
  # ----------------------------------------
  # Euclidean (numeric only)
  # ----------------------------------------
  if (method == "euclidean") {
    
    if (!is_all_numeric) {
      message("Dropping non-numeric columns for euclidean distance")
      feature_matrix <- feature_matrix[, is_num, drop = FALSE]
    }
    
    if (ncol(feature_matrix) == 0) {
      stop("No numeric features available for euclidean distance")
    }
    
    if (scale_numeric) {
      feature_matrix <- scale(feature_matrix)
    }
    
    d <- stats::dist(feature_matrix)
    
    # scale by number of features
    sim <- exp(-as.matrix(d) / ncol(feature_matrix))
    
    return(sim)
  }
  
  # ----------------------------------------
  # Gower (mixed types)
  # ----------------------------------------
  if (method == "gower") {
    
    if (!requireNamespace("cluster", quietly = TRUE)) {
      stop("Package 'cluster' required for gower distance")
    }
    
    d <- cluster::daisy(feature_matrix, metric = "gower")
    
    d <- as.matrix(d)
    
    # Gower already in [0,1]
    sim <- 1 - d
    
    return(sim)
  }
}

#' Compute melodic feature matrix
#'
#' @param mel_list 
#' @param features 
#'
#' @returns
#' @export
#'
#' @examples
compute_mel_feature_matrix <- function(mel_list, features = feature_names()) {
  
  purrr::map_dfr(
    mel_list,
    compute_mel_features,
    features = features,
    .id = "melody"
  )
}

#' Compute melodic features
#'
#' @param mel 
#' @param features 
#'
#' @returns
#' @export
#'
#' @examples
compute_mel_features <- function(mel, features = feature_names()) {
  
  vals <- purrr::map_dfc(features, function(f) {
    tryCatch(compute_feature(mel, f), error = function(err) logging::logerror("Error: %s", err) )
    })
}


compute_feature <- function(mel, feature_name) {
  
  if(!feature_name %in% available_mel_feats) {
    stop(sprintf("%s not in feature registry."))
  }
  
  f <- feature_registry[[feature_name]]
  
  transforms <- f$transform
  
  if(length(transforms) == 1) {
    
    x <- resolve_transform(mel, transforms)
    
    res <- f$fun(x)
    
    res <- tibble::tibble('{feature_name}':= res)
    
    return(res)
    
  } else {
    
    args <- lapply(transforms, resolve_transform, mel = mel)
    
    res <- do.call(f$fun, args)
    
    res <- tibble::tibble('{feature_name}':= res)
    
    return(res)
    
  }
}


resolve_transform <- function(mel, name) {
  
  if(name %in% names(mel$data))
    return(mel$data[[name]])
  
  stop("Transform not found: ", name)
}
