
#' Transform registry
#' @export
mel_transforms <- c(
  "int",
  "fuzzy_int",
  "parsons",
  "pc",
  "ioi",
  "ioi_class",
  "duration_class",
  "int_X_ioi_class",
  "implicit_harmonies"
)

#' Apply transforms
#' @export
apply_transforms <- function(mel_data,
                             transforms = mel_transforms,
                             override = TRUE){
  
  transform_check <- function(name){
    (name %in% transforms && override) ||
      !(name %in% names(mel_data))
  }
  
  if(transform_check("int"))
    mel_data$int <- c(diff(mel_data$pitch), NA)
  
  if(transform_check("fuzzy_int"))
    mel_data$fuzzy_int <- fuzzyint_class(c(diff(mel_data$pitch), NA))
  
  if(transform_check("parsons"))
    mel_data$parsons <- sign(c(diff(mel_data$pitch), NA))
  
  if(transform_check("pc"))
    mel_data$pc <- mel_data$pitch %% 12
  
  if(transform_check("ioi"))
    mel_data$ioi <- c(diff(mel_data$onset), NA)
  
  if(transform_check("ioi_class"))
    mel_data$ioi_class <- classify_duration(c(diff(mel_data$onset), NA))
  
  if(transform_check("duration_class") && "duration" %in% names(mel_data))
    mel_data$duration_class <- classify_duration(mel_data$duration)
  
  if(transform_check("int_X_ioi_class")){
    
    ints <- c(diff(mel_data$pitch), NA)
    ioi_class <- classify_duration(c(diff(mel_data$onset), NA))
    
    combo <- sprintf("(%s|%s)", ints, ioi_class)
    combo[stringr::str_detect(combo,"NA")] <- NA
    
    mel_data$int_X_ioi_class <- combo
  }
  
  if(transform_check("implicit_harmonies")){
    
    tmp <- resolve_segmentation(mel_data)
    mel_data <- tmp$mel_data
    seg <- tmp$seg
    
    weights <- NULL
    if("ioi_class" %in% names(mel_data))
      weights <- 2^(mel_data$ioi_class - 1)
    
    mel_data <- compute_implicit_harmonies(
      mel_data,
      seg,
      weights = weights
    )
  }
  
  mel_data
}


#' Compute implicit harmonies
#' @export
compute_implicit_harmonies <- function(mel_data,
                                       segmentation,
                                       weights = NULL){
  
  ih <- get_implicit_harmonies(
    mel_data$pitch,
    segmentation = mel_data[[segmentation]],
    weights = weights,
    fast_algorithm = TRUE
  )
  
  ih_df <- ih |>
    dplyr::select(segment,key) |>
    dplyr::rename(implicit_harmonies = key)
  
  dplyr::left_join(
    mel_data,
    ih_df,
    by = setNames("segment", segmentation)
  )
  
}

#' Get harmonies via the Krumhansl-Schmuckler algorithm
#'
#' @param pitch_vec (integer) Pitch vector
#' @param segmentation (factor) Segmentation as grouping variable
#' @param only_winner (logical) Return only winning harmony
#' @param fast_algorithm (logical) Use, fast matrix-base algorithm
#'
#' @return
#' @export
#'
#' @examples
get_implicit_harmonies <- function(pitch_vec, segmentation = NULL, weights = NULL, only_winner = TRUE, fast_algorithm = TRUE) {
  
  # warning('Segmentation format must be as segment ID')
  # Krumhansl-Schmuckler algorithm
  ks_weights_major <- c(6.33, 2.23, 3.48, 2.33, 4.38, 4.09, 2.52, 5.19, 2.39, 3.66, 2.29, 2.88)
  ks_weights_minor <- c(6.35, 2.68, 3.52, 5.38, 2.60, 3.53, 2.54, 4.75, 3.98, 2.69, 3.34, 3.17)
  
  ks_weights_major_z <- scale(ks_weights_major) %>% as.numeric()
  ks_weights_minor_z <- scale(ks_weights_minor) %>% as.numeric()
  
  ks_weights_major_mat <- sapply(0:11, function(t) ks_weights_major_z[((0:11 - t) %% 12) + 1])
  ks_weights_minor_mat <- sapply(0:11, function(t) ks_weights_minor_z[((0:11 - t) %% 12) + 1])
  ks_mat <- cbind(ks_weights_major_mat, ks_weights_minor_mat)
  
  if(!is.null(segmentation)) {
    if(length(segmentation) != length(pitch_vec)) {
      stop("Segmentation must be of same length as pitch")
    }
    s <- unique(segmentation)
    if(fast_algorithm) {
      pitch_vec <- factor(pitch_vec %% 12, levels = 0:11)
      pitch_freq_vec <- sapply(s, function(x) table(pitch_vec[segmentation == x]) %>% scale() %>% as.numeric())
      ks_cor <- t(pitch_freq_vec) %*% ks_mat
      ret <-
        purrr::imap_dfr(s, function(seg, i) {
          if(only_winner) {
            
            winner <- ks_cor[i, ] %>% which.max()
            key_pc <- (winner - 1) %% 12
            type <- ifelse(winner <= 12, "major", "minor")
            key <- sprintf("%s-%s", pc_labels_flat[key_pc + 1], substr(type, 1, 3))
            
            match <- ks_cor[i, winner] %>% as.numeric()
            
            tibble::tibble(segment = seg,
                   key_pc = if(length(key_pc) == 0) NA_real_ else key_pc,
                   type = if(length(type) == 0) NA_character_ else type,
                   key = if(length(key) == 0) NA_character_ else key,
                   match = if(length(match) == 0 || is.nan(match)) NA_real_)
          } else{
            tibble::tibble(
              segment = seg,
              key_pc = rep(0:11, 2),
              type = rep(c("major", "minor"), each = 12),
              key = sprintf("%s-%s",
                            pc_labels_flat[key_pc + 1], substr(type, 1, 3)),
              match = ks_cor[i,] %>% as.numeric()) %>%
              dplyr::arrange(segment, desc(match))
          }
        })
      return(ret)
    }
    return(
      purrr::map_dfr(s, function(x) {
        pv <- pitch_vec[segmentation == x]
        tibble::tibble(segment = x) %>%
          get_implicit_harmonies(pv, NULL,
                                 only_winner = only_winner,
                                 fast_algorithm = fast_algorithm,
                                 weights = weights) %>% dplyr::bind_cols()
      })
    )
    
  }
  if(!is.null(weights)) {
    if(length(weights) != length(pitch_vec)) {
      logging::logerror("Weights must have same length as pitches")
      stop()
    }
    tab <- table(factor(pitch_vec %% 12, levels = 0:11), weights)
    pitch_freq <- tab  %*% as.numeric(colnames(tab))  %>% scale() %>% as.numeric()
  } else{
    pitch_freq <- table(factor(pitch_vec %% 12, levels = 0:11)) %>% scale() %>% as.numeric()
    
  }
  if(fast_algorithm) {
    ks_cor <- pitch_freq %*% ks_mat
    correlations <- tibble::tibble(key_pc = rep(0:11, 2),
                           type = rep(c("major", "minor"), each = 12),
                           key = sprintf("%s-%s",
                                         pc_labels_flat[key_pc + 1], substr(type, 1,3)),
                           match = ks_cor %>% as.numeric()) %>%
      dplyr::arrange(desc(match))
  }
  else {
    correlations <- purrr::map_dfr(0:11, function(t) {
      w_major <- stats::cor.test(pitch_freq,
                                 ks_weights_major_mat[, t + 1])$estimate
      w_minor <- stats::cor.test(pitch_freq,
                                 ks_weights_minor_mat[, t + 1])$estimate
      dplyr::bind_rows(tibble::tibble(key_pc = t,
                                     match = w_major,
                                     type = "major",
                                     key = sprintf("%s-maj", pc_labels_flat[t + 1])),
                       tibble::tibble(key_pc = t,
                                     match = w_minor,
                                     type = "minor",
                                     key = sprintf("%s-min", pc_labels_flat[t + 1])))
    }) %>%
      dplyr::arrange(desc(match))
  }
  if(only_winner) {
    return(correlations[1,])
  }
  correlations
}


#find a list of candidates for best transpositions for two pitch vectors, based on basic stats
get_transposition_hints <- function(pitch_vec1, pitch_vec2){
  ih1 <- get_implicit_harmonies(pitch_vec1, only_winner = TRUE)
  key1 <- ih1 %>% dplyr::pull(key)
  pc1 <- ih1 %>% dplyr::pull(key_pc)
  ih2 <- get_implicit_harmonies(pitch_vec2, only_winner = TRUE)
  pc2 <- ih2 %>% dplyr::pull(key_pc)
  key_diff <- (pc2 -  pc1) %% 12
  #logging::loginfo(sprintf("Best key 1 = %s, best key 2 = %s, key diff = %d", key1, ih2 %>% head(1) %>% dplyr::pull(key), key_diff ))
  modus1 <- top_n(pitch_vec1, 3)
  modus2 <- top_n(pitch_vec2, 3)
  ret <- c(expand.grid(modus1, modus2) %>%
             mutate(d = Var1 - Var2) %>% pull(d) %>% top_n(3),
           round(mean(pitch_vec1)) - round(mean(pitch_vec2)),
           round(stats::median(pitch_vec1)) - round(stats::median(pitch_vec2)))
  octave_offset <- modus(round(ret/12))
  #logging::loginfo(sprintf("Octave offset = %d", octave_offset))
  ret <- c(0, ret, octave_offset * 12 + key_diff, octave_offset * 12 + 12 - key_diff)
  unique(ret) %>% sort()
  
}
# Finds transposition that maximize raw edit distance of two pitch vectors
# Transposition in semitone of the *second* melody
find_best_transposition <- function(pitch_vec1, pitch_vec2){
  trans_hints <- get_transposition_hints(pitch_vec1, pitch_vec2)
  sims <- purrr::map_dfr(trans_hints, function(x) {
    tibble::tibble(transposition = x,
                  dist = edit_dist(intToUtf8(pitch_vec1), intToUtf8(pitch_vec2 + x)))
  })
  sims %>% dplyr::arrange(dist, abs(transposition)) %>% utils::head(1) %>% dplyr::pull(transposition)
}



bootstrap_implicit_harmonies <- function(pitch_vec, segmentation = NULL, sample_frac = .8, size = 10) {
  if(!is.null(segmentation)) {
    segments <- unique(segmentation)
    ret <-
      purrr::map_dfr(segments, function(seg) {
        bootstrap_implicit_harmonies(pitch_vec[segmentation == seg],
                                     NULL,
                                     sample_frac = sample_frac,
                                     size = size) %>%
          dplyr::mutate(segment = seg)
      })
    return(ret)
  }
  l <- length(pitch_vec)
  sample_size <- max(1, round(sample_frac * l))
  
  bs <-
    purrr::map_dfr(1:size, function(x) {
      pv <- sample(pitch_vec, replace = TRUE, sample_size)
      get_implicit_harmonies(pitch_vec = pv,  only_winner = TRUE)
    })
  best_key <- bs %>% dplyr::count(key) %>% dplyr::arrange(dplyr::desc(n)) %>% dplyr::pull(key)
  bs %>% dplyr::filter(key == best_key[1]) %>% head(1)
}