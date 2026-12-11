

modify_melody <- function(mel, pitch, onset = NULL, suffix = "") {
  
  if(is.null(onset)) onset <- mel$data$onset
  
  melobj::Melody$new(
    mel_data = tibble::tibble(
      onset = onset,
      pitch = pitch
    ),
    meta = c(mel$meta, list(
      name = paste0(mel$meta$name, suffix)
    )),
    override = TRUE
  )
}
