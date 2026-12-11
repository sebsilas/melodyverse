
setwd("~/melodyverse")


# ============================================================
# Melodyverse Showcase
# ============================================================


# ============================================================
# 1. LOAD PACKAGES
# ============================================================

library(tidyverse)

devtools::load_all("melobj")
devtools::load_all("melfeatures")
devtools::load_all("melsim")
devtools::load_all("melperm")
devtools::load_all("melbank")
devtools::load_all("melmodels")



# ============================================================
# 2. CREATE MELODY OBJECTS (melobj)
# ============================================================

m1 <- Melody$new(
  data.frame(
    onset = c(0, 1, 2, 3),
    pitch = c(60, 62, 64, 65)
  ),
  name = "melody_1"
)

m2 <- Melody$new(
  data.frame(
    onset = c(0, 1, 2, 3),
    pitch = c(60, 61, 63, 64)
  ),
  name = "melody_2"
)

# Inspect transformed data
m1$data
m2$data


# ============================================================
# 3. SIMILARITY (melsim)
# ============================================================

sim_score <- compute_similarity(m1, m2)
sim_score


# ============================================================
# 4. FEATURE EXTRACTION (melfeatures)
# ============================================================

# Single feature
feat <- compute_feature(m1, "p_range")
feat

# Full feature vector
feats <- compute_mel_features(m1)
feats

# Feature matrix (multi-melody)
melodies<- list(m1 = m1, m2 = m2) 

feature_matrix <- compute_mel_feature_matrix(melodies)

feature_matrix

# Feature-based similarity
feature_similarity <- compute_mel_feature_similarity(feature_matrix)
feature_similarity

feature_similarity_num <- compute_mel_feature_similarity(feature_matrix, method = "euclidean")
feature_similarity_num


# ============================================================
# 5. MELODY BANK (melbank)
# ============================================================

mel_bank <- create_melbank(list(m1, m2))

mel_bank
mel_bank$n_items()
mel_bank$get_item_ids()


# ------------------------------------------------------------
# 5.1 Convert to tabular formats
# ------------------------------------------------------------

mel_bank_df <- mel_bank$to_df()
mel_bank_df

mel_bank_df_str <- mel_bank$to_string_df()
mel_bank_df_str


# ------------------------------------------------------------
# 5.2 Compute features (delegates to melfeatures)
# ------------------------------------------------------------

mel_bank_features <- mel_bank$compute_features()
mel_bank_features


# ------------------------------------------------------------
# 5.3 N-gram expansion
# ------------------------------------------------------------

mel_bank_ngram <- mel_bank$to_ngram_bank(n = 3)

mel_bank_ngram

mel_bank_ngram_df     <- mel_bank_ngram$to_df()
mel_bank_ngram_df_str <- mel_bank_ngram$to_string_df()

mel_bank_ngram_df
mel_bank_ngram_df_str


# ============================================================
# 6. MELODY PERMUTATIONS (melperm)
# ============================================================


# Basic perms

perms_m1_basic <- m1 %>% generate_perms(subsets = FALSE)


perms_m1_basic_str <- perms_m1_basic$to_string_df()

# Full set

perms_m1 <- m1 %>% generate_perms()
perms_m2 <- m2 %>% generate_perms()

# Permutation outputs
perms_m1_df  <- perms_m1$to_df()
perms_m1_df

perms_m1_df_str <- perms_m1$to_string_df()
perms_m1_df_str





# ============================================================
# 7. FULL PIPELINE EXAMPLE
# ============================================================

pipeline_result <- create_melbank(list(m1, m2))$
  to_ngram_bank(3)$
  compute_features()

pipeline_result



# Test melmodels

devtools::load_all("melmodels")

tt <- m1 %>%
  compute_mel_features() %>%
  predict_model(model_name = "melodic_feature_components_silas_2026")

 