
# setwd("~/melodyverse")


devtools::load_all("melobj")

m1 <- Melody$new(data.frame(onset=c(0,1,2,3), pitch=c(60,62,64,65)))

m1$data
  
m2 <- Melody$new(data.frame(onset=c(0,1,2,3), pitch=c(60,61,63, 64)))

m2$data



devtools::load_all("melsim")

m1$data
m2$data

compute_similarity(m1, m2)


devtools::load_all("melfeatures")

# setwd('melfeatures')

compute_feature(m1, "p_range")

mel_feats <- mel_features(m1)


melodies <- list(
  mel1 = m1,
  mel2 = m2
)

features <- mel_feature_matrix(melodies)

similarity <- mel_feature_similarity(features)
