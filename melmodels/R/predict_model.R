

predict_model <- function(model_name, mel, ...) {
  
  model <- get_model(model_name)
  
  required_mel_features <- tibble::rownames_to_column(
    base::as.data.frame(base::unclass(somem::pca_melodic_features2$loadings)),
    var = "feature"
  ) %>% dplyr::pull(feature)
  
  browser()
  
  mel_feats_renamed_for_pca <- mel %>%
    dplyr::rename(N = len,
                  tonal.clarity = tonal_clarity, 
                  tonal.spike = tonal_spike,
                  step.cont.glob.var = step_cont_global_var,
                  step.cont.loc.var = step_cont_local_var,
                  i.entropy = i_entropy,
                  int_range = i_abs_range,
                  d.entropy = d_entropy, 
                  d.eq.trans = d_eq_trans, 
                  mean_int_size = i_abs_mean, 
                  int_range = i_abs_range, 
                  span = p_range) %>% 
    dplyr::select(dplyr::all_of(required_mel_features))
    
  total_duration`, `total_information_content`, and `mean_idf

  
  setdiff(mel_features, names(mel))
  
  
  pca_projection <- psych::predict.psych(
    model,
    old.data = somem::so_assets_features %>% dplyr::select(tidyselect::all_of(required_mel_features)),
    data = mel_feats_renamed_for_pca
  )
  
  melodic_pca <- tibble::as_tibble(pca_projection) %>%
    dplyr::rename(
      `Intervallic Complexity` = RC1,
      `Breadth of Material` = RC2,
      `Tonality` = RC3,
      `Durational Complexity` = RC4
    ) %>%
    dplyr::bind_cols(item_bank %>% dplyr::select(SonicLogoID))
  
  predict(
    model,
    newdata = mel
  )
  
}


# predict_model(
#   "appeal",
#   mel
# )