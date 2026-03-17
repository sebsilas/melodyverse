

feature_names <- function() {
  names(feature_registry)
}

get_feature <- function(name) {
  feature_registry[[name]]
}


## Mathematical

entropy_norm <- function(x, max_n) {
  p <- table(x) / length(x)
  if(length(p) == 0) return(NA_real_)
  -(sum(p * log2(p))) / log2(max_n)
}

safe_sd <- function(x) {
  if(length(x) < 2) return(0)
  stats::sd(x, na.rm = TRUE)
}

mode_value <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}
  
# ============================================================
# TONAL HELPERS
# ============================================================


ks_profile <- function(pitch_vec) {
  
  get_implicit_harmonies(
    pitch_vec,
    only_winner = FALSE,
    fast_algorithm = TRUE
  ) |>
    dplyr::arrange(dplyr::desc(match))
  
}


extract_A_values <- function(ks) {
  
  A0 <- ks$match[1]
  
  A1 <- if(nrow(ks) >= 2) ks$match[2] else NA_real_
  
  list(A0 = A0, A1 = A1)
  
}
