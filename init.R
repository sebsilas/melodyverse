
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



melfeatures::basic_features(m1)
