

## arrhythmic_singing_difficulty


load("~/SAA_Paper_2022/data/exp2/output_data/Berkowitz_arrhythmic_mixed_effects_model.rda")


summary(lm2.2)

saveRDS(lm2.2, file = "melmodels/inst/extdata/arrhythmic_singing_difficulty.rds")

rm(lm2.2)


## rhythmic_singing_difficulty 

load("~/SAA_Paper_2022/data/exp2/output_data/Berkowitz_rhythmic_mixed_effects_model.rda")


summary(lm3.2)


saveRDS(lm3.2, file = "melmodels/inst/extdata/rhythmic_singing_difficulty.rds")

rm(lm3.2)


## arrhythmic_playing_by_ear_difficulty

arrhythmic_playing_by_ear_difficulty <- readRDS("~/PhD_writeup/models/exp5/exp5_arrhythmic_model_final.bundled.rds")

saveRDS(arrhythmic_playing_by_ear_difficulty, file = "melmodels/inst/extdata/arrhythmic_playing_by_ear_difficulty.rds")

rm(arrhythmic_playing_by_ear_difficulty)


## rhythmic_playing_by_ear_difficulty

rhythmic_playing_by_ear_difficulty <- readRDS("~/PhD_writeup/models/exp5/exp5_rhythmic_model_final.bundled.rds")

saveRDS(rhythmic_playing_by_ear_difficulty, file = "melmodels/inst/extdata/rhythmic_playing_by_ear_difficulty.rds")

rm(rhythmic_playing_by_ear_difficulty)


## melodic_feature_components_silas_2026 <- somem::pca_melodic_features2

saveRDS(melodic_feature_components_silas_2026, file = "melmodels/inst/extdata/melodic_feature_components_silas_2026.rds")

rm(melodic_feature_components_silas_2026)



## recallability

recallability <- somem::recall_mod_agg

summary(recallability)

saveRDS(recallability, file = "melmodels/inst/extdata/recallability.rds")

rm(recallability)

## recognisability

recognisability <- somem::recognition_mod_agg

summary(recognisability)

saveRDS(recognisability, file = "melmodels/inst/extdata/recognisability.rds")

rm(recognisability)


## joint_recallability_recognisability

## No file needed (average of recall and recognisability)



timbral_feature_components <- readRDS("~/soniclogos/inst/extdata/models/aud_pca_model_bundled.rds")

summary(timbral_feature_components)

class(timbral_feature_components)

saveRDS(timbral_feature_components, file = "melmodels/inst/extdata/timbral_feature_components.rds")

rm(timbral_feature_components)


## appeal

appeal <- readRDS("~/soniclogos/inst/extdata/models/xgb_model_Appeal_bundled.rds")

summary(appeal)

class(appeal)

saveRDS(appeal, file = "melmodels/inst/extdata/appeal.rds")

rm(appeal)


## emotional_brand_attributes

emotional_brand_attributes <- readRDS("~/soniclogos/data-raw/data/models/fit_final_bundled.rds")

summary(emotional_brand_attributes)

class(emotional_brand_attributes)

saveRDS(emotional_brand_attributes, file = "melmodels/inst/extdata/emotional_brand_attributes.rds")

rm(emotional_brand_attributes)

