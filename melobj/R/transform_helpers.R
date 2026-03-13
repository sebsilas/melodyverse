
# ------------------------------------------------------------
# Fuzzy interval classification
# ------------------------------------------------------------

#' Fuzzy interval class
#'
#' Discretises intervals into coarse melodic motion classes
#' similar to interval classes used in melodic similarity.
#'
#' @export
fuzzyint_class <- Vectorize(
  function(x){
    if(is.na(x)) return(NA)
    class_vec <- list("0" = 0, "1" = 1, "2" = 1, "3" = 2, "4" = 2, "5" = 3, "6" = 3, "7" = 3)
    s <- sign(x)
    a <- abs(x)
    if(a > 7){
      return(s * 4)
    }
    return(s * class_vec[[as.character(a)]])
    
  })


# ------------------------------------------------------------
# Duration classification
# ------------------------------------------------------------

#' Classify durations
#'
#' @export
classify_duration <- Vectorize(
  function(dur_vec, ref_duration = .5){
    rel_dur <- dur_vec/ref_duration
    rhythm_class <- rep(NA, length(rel_dur))
    rhythm_class[rel_dur > 0 & !is.na(rel_dur)] <- -2
    rhythm_class[rel_dur > 0.45] <- -1
    rhythm_class[rel_dur > 0.9] <- 0
    rhythm_class[rel_dur > 1.8] <- 1
    rhythm_class[rel_dur > 3.3] <- 2
    rhythm_class
  })


# ------------------------------------------------------------
# Absolute summary helpers
# ------------------------------------------------------------

#' Absolute mean
#' @export
abs_mean <- function(x, na.rm = TRUE){
  mean(abs(x), na.rm = na.rm)
}

#' Absolute SD
#' @export
abs_sd <- function(x, na.rm = TRUE){
  stats::sd(abs(x), na.rm = na.rm)
}


# ------------------------------------------------------------
# Entropy wrapper
# ------------------------------------------------------------

#' Entropy wrapper
#'
#' Computes Shannon entropy of a vector.
#'
#' @export
entropy_wrapper <- function(vec, norm = FALSE, domain = NULL, na.rm = TRUE) {
  norm_factor <- 1
  if(na.rm) {
    vec <- vec[!is.na(vec)]
  }
  if(norm){
    if(is.null(domain)){
      domain <- vec
    }
    norm_factor <- 1/log2(length(unique(domain)))
  }
  norm_factor * entropy::entropy(table(vec), unit = "log2")
}


# ------------------------------------------------------------
# Safe append for metadata
# ------------------------------------------------------------

#' Safe append lists
#' @export
safe_append <- function(x,y){
  
  if(is.null(x))
    return(y)
  
  if(is.null(y))
    return(x)
  
  c(x,y)
  
}


# ------------------------------------------------------------
# Align onsets
# ------------------------------------------------------------

#' Align onsets
#'
#' Normalises melody to start at onset 0.
#'
#' @export
align_onsets <- function(mel_data, zero_onsets = TRUE){
  
  if(!zero_onsets)
    return(mel_data)
  
  if(nrow(mel_data) == 0)
    return(mel_data)
  
  mel_data$onset <- mel_data$onset - min(mel_data$onset)
  
  mel_data
  
}


# ------------------------------------------------------------
# Melody validation
# ------------------------------------------------------------

#' Validate melody data
#' @export
validate_mel_data <- function(mel_data){
  
  is.data.frame(mel_data) &&
    "onset" %in% names(mel_data) &&
    "pitch" %in% names(mel_data)
  
}