

#' Generate melodic variations
#'
#' @param mel Melody object (melobj)
#' @param serial Include serialist transformations
#' @param rotations Include circular permutations
#' @param subsets Include subsequences / phrase splits
#' @param permutations Include full permutations (guarded)
#'
#' @return list of Melody objects
#' @export
generate_perms <- function(mel,
                           serial = TRUE,
                           rotations = TRUE,
                           subsets = TRUE,
                           permutations = FALSE) {

  out <- list()

  if(serial)  {
    out$serial <- serial_set(mel)
  }

  if(rotations)  {
    out$rot <- all_rotations(mel)
  }

  if(subsets) {
    out$sub <- c(
      subsequences(mel),
      phrase_split(mel)
    )
  }

  if(permutations) {
    out$perm <- permute_all(mel)
  }
  
  out <- unlist(out, recursive = FALSE) %>% 
    create_melbank()
  
  return(out)
}



#' Set of serialist transformations. 
#'
#' @param mel 
#' @param axis 
#' @param transpositions Can be NULL, or an integer vector e.g., -12:12
#'
#' @returns
#' @export
#'
#' @examples
serial_set <- function(mel, axis = NULL, transpositions = NULL) {

  base <- list(
    original = mel,
    retro = retrograde(mel),
    inv = inversion(mel, axis),
    retro_inv = retrograde_inversion(mel, axis)
  )
  
  if(is.numeric(transpositions)) {
    
    res <- purrr::imap(base, function(m, name) {
      purrr::map(transpositions, function(t) {
        transpose(m, t)
      })
    })

    return(res |> unlist(recursive = FALSE))
    
  } else {
    return(base |> unlist(recursive = FALSE))
  }
  
}


#' All circular rotations
#' @export
all_rotations <- function(mel) {
  purrr::map(0:(length(mel$data$pitch)-1), ~rotate(mel, .x))
}


#' All subsequences (sliding window)
#' @export
subsequences <- function(mel, k = 4) {
  
  p <- mel$data$pitch
  n <- length(p)

  if(n <= k) return(list())

  purrr::map(1:(n-k+1), function(i) {
    modify_melody(
      mel,
      p[i:(i+k-1)],
      suffix = paste0("__sub_", i)
    )
  })
}


#' Phrase-based splits
#' @export
phrase_split <- function(mel) {

  if(!"phrase_segmentation" %in% names(mel$data))
    return(list())

  seg <- mel$data$phrase_segmentation

  split(seq_along(seg), seg) |>
    purrr::map(function(idx) {
      modify_melody(
        mel,
        mel$data$pitch[idx],
        suffix = paste0("__phrase_", unique(seg[idx]))
      )
    })
}


#' Full permutations (⚠️ factorial growth)
#' @export
permute_all <- function(mel, max_n = 8) {

  p <- mel$data$pitch

  if(length(p) > max_n)
    stop("Too many notes for full permutation")

  perms <- gtools::permutations(length(p), length(p), p)

  purrr::map(seq_len(nrow(perms)), function(i) {
    modify_melody(
      mel,
      perms[i,],
      suffix = paste0("__perm_", i)
    )
  })
}


# ============================================================
# SERIALIST TRANSFORMATIONS
# ============================================================

retrograde <- function(mel) {
  modify_melody(
    mel,
    pitch = rev(mel$data$pitch),
    onset = mel$data$onset,
    suffix = "__retro"
  )
}


inversion <- function(mel, axis = NULL) {

  p <- mel$data$pitch

  if(is.null(axis)) {
    axis <- axis <- p[1]
  }

  inv <- axis - (p - axis)

  modify_melody(mel, inv, suffix = "__inv")
}


retrograde_inversion <- function(mel, axis = NULL) {
  retrograde(inversion(mel, axis))
}


transpose <- function(mel, k = 0) {
  modify_melody(
    mel,
    mel$data$pitch + k,
    suffix = paste0("__trans_", k)
  )
}


# ============================================================
# ROTATIONS
# ============================================================

rotate <- function(mel, k = 1) {

  p <- mel$data$pitch
  n <- length(p)

  if (n == 0) return(mel)

  k <- k %% n

  if (k == 0) {
    new_p <- p
  } else {
    start <- p[(k + 1):n]
    end   <- p[1:k]
    new_p <- c(start, end)
  }

  modify_melody(mel, new_p, suffix = paste0("__rot_", k))
}


# ============================================================
# DATA-DRIVEN VARIANTS
# ============================================================

# Shuffle intervals
shuffle_intervals <- function(mel) {

  i <- mel$data$int
  i <- i[!is.na(i)]

  if(length(i) == 0) return(mel)

  i <- sample(i)

  p0 <- mel$data$pitch[1]

  new_p <- cumsum(c(p0, i))

  modify_melody(mel, new_p, suffix = "__shuffle_int")
}


# N-gram recombination
ngram_recombine <- function(mel, n = 3) {

  p <- mel$data$pitch

  if(length(p) < n) {
    return(mel)
  }

  grams <- embed(p, n)
  grams <- grams[sample(nrow(grams)),]

  new_p <- as.vector(t(grams))

  modify_melody(mel, new_p, suffix = "__ngram")
}

