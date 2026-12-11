
devtools::load_all("melmodels")
# devtools::load_all(".")

model_registry <- list()

# ============================================================
# Singing Ability Assessment
# Silas, Müllensiefen & Kopiez (2023)
# ============================================================

register_model(
  name = "arrhythmic_singing_difficulty",
  loader = function() {},
  description = "IRT-based difficulty prediction for arrhythmic melodic singing items.",
  file = "extdata/models/arrhythmic_singing_difficulty.rds",
  outputs = "item_difficulty",
  model_type = "IRT",
  tags = c("singing", "difficulty", "arrhythmic", "SAA")
)

register_model(
  name = "rhythmic_singing_difficulty",
  loader = function() {},
  description = "IRT-based difficulty prediction for rhythmic melodic singing items.",
  file = "extdata/models/rhythmic_singing_difficulty.rds",
  outputs = "item_difficulty",
  model_type = "IRT",
  tags = c("singing", "difficulty", "rhythmic", "SAA")
)


# ============================================================
# Playing by Ear
# Silas (2026)
# ============================================================

register_model(
  name = "arrhythmic_playing_by_ear_difficulty",
  loader = function() {},
  description = "Difficulty prediction model for arrhythmic playing-by-ear melodies.",
  file = "extdata/models/arrhythmic_playing_by_ear_difficulty.rds",
  outputs = "item_difficulty",
  model_type = "mixed_effects",
  tags = c("playing_by_ear", "difficulty", "arrhythmic")
)

register_model(
  name = "rhythmic_playing_by_ear_difficulty",
  loader = function() {},
  description = "Difficulty prediction model for rhythmic playing-by-ear melodies.",
  file = "extdata/models/rhythmic_playing_by_ear_difficulty.rds",
  outputs = "item_difficulty",
  model_type = "mixed_effects",
  tags = c("playing_by_ear", "difficulty", "rhythmic")
)


# ============================================================
# Sonic Logo Recall & Recognition
# Silas et al. (2026)
# ============================================================


register_model(
  name = "melodic_feature_components_silas_2026",
  loader = function() {
    readRDS(system.file("extdata/melodic_feature_components_silas_2026.rds", package = "melmodels"))
  },
  description = paste(
    "Multi-output model predicting four melodic feature dimensions:",
    "Breadth of Material, Intervallic Complexity,",
    "Rhythmic Complexity, and Tonality."
  ),
  file = "extdata/models/melodic_feature_components_silas_2026.rds",
  outputs = c(
    "breadth_of_material",
    "intervallic_complexity",
    "rhythmic_complexity",
    "tonality"
  ),
  model_type = "multi_output_model",
  tags = c("sonic_logo", "melody", "features")
)


register_model(
  name = "initial_familiarity",
  loader = function() {},
  description = "Predicts perceived familiarity prior to repeated exposure.",
  file = "extdata/models/initial_familiarity.rds",
  outputs = "initial_familiarity",
  model_type = "xgboost",
  tags = c("sonic_logo", "familiarity")
)

register_model(
  name = "recallability",
  loader = function() {},
  description = "Predicts sung recall performance for sonic logos.",
  file = "extdata/models/recallability.rds",
  outputs = "recallability",
  model_type = "xgboost",
  tags = c("sonic_logo", "memory", "recall")
)

register_model(
  name = "recognisability",
  loader = function() {},
  description = "Predicts recognition performance for sonic logos.",
  file = "extdata/models/recognisability.rds",
  outputs = "recognisability",
  model_type = "xgboost",
  tags = c("sonic_logo", "memory", "recognition")
)

register_model(
  name = "joint_recallability_recognisability",
  loader = function() {},
  description = "Joint prediction of recallability and recognisability.",
  file = "extdata/models/joint_recallability_recognisability.rds",
  outputs = c(
    "recallability",
    "recognisability"
  ),
  model_type = "multi_output_model",
  tags = c("sonic_logo", "memory")
)


# ============================================================
# Sonic Branding Models
# ============================================================

register_model(
  name = "timbral_feature_components",
  loader = function() {},
  description = paste(
    "Multi-output model predicting four timbral feature dimensions:",
    "Fullness/Brightness, Texture/Movement,",
    "Character/Shape, and Length/Shape in Time."
  ),
  file = "extdata/models/timbral_feature_components.rds",
  outputs = c(
    "fullness_brightness",
    "texture_movement",
    "character_shape",
    "length_shape_in_time"
  ),
  model_type = "multi_output_model",
  tags = c("sonic_branding", "timbre", "features")
)

register_model(
  name = "appeal",
  loader = function() {},
  description = "Predicts overall appeal of a sonic logo.",
  file = "extdata/models/appeal.rds",
  outputs = "appeal",
  model_type = "xgboost",
  tags = c("sonic_branding", "appeal")
)

register_model(
  name = "emotional_brand_attributes",
  loader = function() {},
  description = paste(
    "Multi-output model predicting fourteen emotional",
    "brand attributes."
  ),
  file = "extdata/models/emotional_brand_attributes.rds",
  outputs = c(
    "bold",
    "confident",
    "defiant",
    "fun_loving",
    "intense",
    "joyful",
    "majestic",
    "peaceful",
    "pure",
    "simple",
    "sophisticated",
    "spontaneous",
    "technical",
    "warm"
  ),
  model_type = "multi_output_model",
  tags = c("sonic_branding", "emotion", "brand_attributes")
)



# Currently leaving the following out because not very open sourceable (i.e., highly integrated to on onbrandapi package)
# 
# register_model(
#   name = "emotional_brand_components_6D",
#   loader = function() {},
#   description = paste(
#     "Multi-output model predicting six emotional",
#     "brand dimensions."
#   ),
#   file = "extdata/models/emotional_brand_components_6d.rds",
#   outputs = c(
#     "warm_and_natural",
#     "authoritative_and_strong",
#     "joyful_and_playful",
#     "traditional_and_practical",
#     "scientific_knowledgeable_technical",
#     "different_and_imaginative"
#   ),
#   model_type = "multi_output_model",
#   tags = c("sonic_branding", "emotion", "brand_components")
# )
# 
# 
# 
# 
# 
# emotional_brand_attributes_6d <- data_for_6d %>% 
#   onbrandapi::to_6d(type = "logo", rename_components = FALSE, 
#                     return_only_percentile_scores = FALSE) %>% 
#   dplyr::select(RC1:RC6) %>% 
#   cbind(
#     data_for_6d %>% dplyr::select(SonicLogoID),
#     .
#   )


# setwd("melmodels")
# save(model_registry, file = "model_registry.rda")
# usethis::use_data(model_registry)

model_list <- list_models()

