

#' Basic melodic summary features
#' @export
basic_features <- function(melody){
  df <- melody$data
  tibble::tibble(
    pitch_mean = mean(df$pitch, na.rm = TRUE),
    pitch_sd   = sd(df$pitch, na.rm = TRUE),
    n_notes    = nrow(df)
  )
}
