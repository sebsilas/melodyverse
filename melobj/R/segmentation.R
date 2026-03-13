
#' Resolve segmentation
#' @export
resolve_segmentation <- function(mel_data){
  
  if("bar" %in% names(mel_data))
    return(list(mel_data = mel_data, seg = "bar"))
  
  if(!("phrase_segmentation" %in% names(mel_data))){
    
    seg_df <- mel_data |>
      segment_phrase(as_string_df = FALSE) |>
      dplyr::select(phrasbeg, phrasend) |>
      dplyr::mutate(
        phrase_segmentation = cumsum(phrasbeg)
      )
    
    mel_data <- dplyr::bind_cols(mel_data, seg_df)
    
  }
  
  list(mel_data = mel_data, seg = "phrase_segmentation")
}

#' Segment a note track by adding phrasend and phrasbeg columns with boolean markers.
#'
#' @param note_track a data frame with an "onset" column
#' @param phrase_segment_outlier_threshold A threshold for selecting outliers for durations in phrase segmentation.
#' @param ioi_threshold A threshold for selecting outliers for iois in phrase segmentation.
#' @param as_string_df Should the format of the DF be a string DF?
#'
#' @return
#' @export
#'
#' @examples
segment_phrase <- function(note_track,
                           phrase_segment_outlier_threshold = .65,
                           ioi_threshold = .96,
                           as_string_df = TRUE) {
  
  # (originally add_phrase_info from KF; see below)
  note_track <- note_track %>%
    dplyr::mutate(ioi = round(c(NA, diff(onset)), 2),
                  note_pos = dplyr::row_number())
  
  bp <- note_track %>% dplyr::pull(ioi) %>% boxplot(plot = FALSE)
  
  if(length(bp$out) > 0) {
    outliers <- bp$out
    outliers <- outliers[outliers > phrase_segment_outlier_threshold]
    note_track <- note_track %>%
      dplyr::mutate(phrasend = as.numeric(ioi > ioi_threshold | ioi %in% outliers),
                    phrasbeg = as.numeric(dplyr::coalesce(dplyr::lag(phrasend), 0) | note_pos == 1))
    
    note_track$phrasend[is.na(note_track$phrasend)] <- 0
    note_track$phrasend[length(note_track$phrasend)] <- 1
  } else {
    note_track <- note_track %>%
      dplyr::mutate(phrasend = c(rep(0, nrow(.)-1), 1),
                    phrasbeg = c(1, c(rep(0, nrow(.)-1))))
  }
  

  if(as_string_df) {
    
    phrase_db <- note_track %>%
      dplyr::mutate(phrasebeg_pos = dplyr::case_when(phrasbeg == 1 ~ note_pos, TRUE ~ NA),
                    phrasend_pos = dplyr::case_when(phrasend == 1 ~ note_pos, TRUE ~ NA))
    
    
    phrase_db <-  tibble::tibble(phrasebeg_pos = phrase_db$phrasebeg_pos[!is.na(phrase_db$phrasebeg_pos)],
                                 phrasend_pos = phrase_db$phrasend_pos[!is.na(phrase_db$phrasend_pos)])
    
    
    
    phrase_db <- purrr::pmap_dfr(phrase_db, function(phrasebeg_pos, phrasend_pos) {
      note_track %>%
        dplyr::filter(dplyr::between(note_pos, phrasebeg_pos, phrasend_pos)) %>%
        musicassessr::to_string_df() %>%
        dplyr::select(-c(note_pos, phrasend, phrasbeg))
    })
    
    return(phrase_db)
    
  } else {
    return(note_track)
  }
  
  
}


add_phrase_info <- function(note_track, end_track) {
  
  note_track <- note_track %>% dplyr::mutate(onset = time/1000)
  
  final_ioi <- diff(c(note_track$onset[length(note_track$onset)], end_track/1000))
  
  note_track <- note_track %>%
    dplyr::mutate(ioi = round(c(diff(onset), final_ioi), 2),
                  note_pos = 1:dplyr::n())
  
  outliers <- note_track %>% dplyr::pull(ioi) %>% boxplot(plot = FALSE) %>% `[[`("out")
  #outliers <- outliers[outliers > .65]
  note_track %>%
    dplyr::mutate(phrasend = as.numeric(ioi %in% outliers | note_pos == length(note_pos)),
                  phrasbeg = as.numeric(dplyr::lag(phrasend) | note_pos == 1))
}
