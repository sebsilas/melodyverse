
# ============================================================
# Melodyverse Feature Registry
# ============================================================

feature_registry <- list()


# ============================================================
# Pitch Features
# ============================================================

feature_registry$mean_pitch <- list(
  transform = "pitch",
  fun = function(p) mean(p, na.rm = TRUE)
)

feature_registry$p_range <- list(
  transform = "pitch",
  fun = function(p) max(p) - min(p)
)

feature_registry$p_std <- list(
  transform = "pitch",
  fun = function(p) safe_sd(p)
)

feature_registry$p_entropy <- list(
  transform = "pc",
  fun = function(pc) entropy_norm(pc, 24)
)

# ============================================================
# Interval Features
# ============================================================

feature_registry$i_abs_range <- list(
  transform = "int",
  fun = function(i) max(abs(i), na.rm = TRUE) - min(abs(i), na.rm = TRUE)
)

feature_registry$i_abs_mean <- list(
  transform = "int",
  fun = function(i) mean(abs(i), na.rm = TRUE)
)

feature_registry$i_abs_std <- list(
  transform = "int",
  fun = function(i) safe_sd(abs(i))
)

feature_registry$i_mode <- list(
  transform = "int",
  fun = function(i) mode_value(i)
)

feature_registry$i_entropy <- list(
  transform = "int",
  fun = function(i) entropy_norm(i, 23)
)

feature_registry$dir_change <- list(
  transform = "int",
  fun = function(i) {
    i <- i[!is.na(i)]
    if(length(i) < 2) return(NA_real_)
    r <- rle(sign(i))
    length(r$values) - 1
  }
)

feature_registry$mean_dir_change <- list(
  transform = "int",
  fun = function(i) {
    i <- i[!is.na(i)]
    if(length(i) < 2) return(NA_real_)
    r <- rle(sign(i))
    (length(r$values) - 1) / (length(i) - 1)
  }
)

feature_registry$int_variety <- list(
  transform = "int",
  fun = function(i) {
    i <- i[!is.na(i)]
    if(length(i) == 0) return(NA_real_)
    dplyr::n_distinct(i) / length(i)
  }
)

feature_registry$pitch_variety <- list(
  transform = "int",
  fun = function(i) {
    i <- i[!is.na(i)]
    if(length(i) == 0) return(NA_real_)
    p <- c(0, cumsum(i))
    dplyr::n_distinct(p) / length(p)
  }
)

feature_registry$mean_run_length <- list(
  transform = "int",
  fun = function(i) {
    i <- i[!is.na(i)]
    if(length(i) < 2) return(NA_real_)
    r <- rle(sign(i))
    1 - mean(r$lengths) / length(i)
  }
)

feature_registry$mean_information_content <- list(
  transform = "int",
  fun = function(i) {
    
    if(!requireNamespace("ppm", quietly = TRUE))
      return(NA_real_)
    
    i <- i[!is.na(i)]
    
    if(length(i) < 2)
      return(NA_real_)
    
    seq <- factor(i)
    
    mod <- ppm::new_ppm_simple(alphabet_size = 108)
    
    res <- ppm::model_seq(mod, seq)
    
    mean(res$information_content, na.rm = TRUE)
  }
)



# ============================================================
# Rhythm Features
# ============================================================

feature_registry$d_range <- list(
  transform = "ioi",
  fun = function(d) max(d, na.rm = TRUE) - min(d, na.rm = TRUE)
)

feature_registry$d_median <- list(
  transform = "ioi",
  fun = function(d) stats::median(d, na.rm = TRUE)
)

feature_registry$d_mode <- list(
  transform = "ioi",
  fun = function(d) mode_value(d)
)

feature_registry$d_entropy <- list(
  transform = "ioi_class",
  fun = function(d) entropy_norm(d, 24)
)

feature_registry$d_eq_trans <- list(
  transform = "ioi",
  fun = function(d) {
    r <- d[-length(d)] / d[-1]
    mean(round(r,2) == 1, na.rm = TRUE)
  }
)

feature_registry$d_half_trans <- list(
  transform = "ioi",
  fun = function(d) {
    r <- d[-length(d)] / d[-1]
    mean(round(r,2) %in% c(2,0.5))
  }
)

feature_registry$d_dotted_trans <- list(
  transform = "ioi",
  fun = function(d) {
    r <- d[-length(d)] / d[-1]
    mean(round(r,2) %in% c(3,1/3))
  }
)

feature_registry$mean_duration <- list(
  transform = "ioi",
  fun = function(d) mean(d, na.rm = TRUE)
)

# ============================================================
# Global Features
# ============================================================

feature_registry$len <- list(
  transform = "pitch",
  fun = length
)

feature_registry$glob_duration <- list(
  transform = "onset",
  fun = function(t) max(t) - min(t)
)

feature_registry$note_density <- list(
  transform = c("onset","pitch"),
  fun = function(t,p) {
    dur <- max(t) - min(t)
    if(dur == 0) return(0)
    length(p)/dur
  }
)

# ============================================================
# Contour Features
# ============================================================

feature_registry$step_cont_global_var <- list(
  transform = "pitch",
  fun = function(p) safe_sd(p)
)

feature_registry$step_cont_local_var <- list(
  transform = "pitch",
  fun = function(p) mean(abs(diff(p)))
)

feature_registry$step_cont_global_dir <- list(
  transform = "pitch",
  fun = function(p) cor(seq_along(p), p)
)

# ============================================================
# Interpolation Contour
# ============================================================

feature_registry$int_cont_grad_mean <- list(
  transform = c("pitch","onset"),
  fun = function(p,t) {
    g <- diff(p)/diff(t)
    mean(abs(g))
  }
)

feature_registry$int_cont_grad_std <- list(
  transform = c("pitch","onset"),
  fun = function(p,t) {
    g <- diff(p)/diff(t)
    safe_sd(g)
  }
)

feature_registry$int_cont_dir_changes <- list(
  transform = c("pitch","onset"),
  fun = function(p,t) {
    g <- diff(p)/diff(t)
    mean(sign(g[-1]) != sign(g[-length(g)]))
  }
)

# ============================================================
# Polynomial Contour
# ============================================================

feature_registry$poly_coeff1 <- list(
  transform = c("pitch","onset"),
  fun = function(p,t) {
    fit <- stats::lm(p ~ poly(t,3))
    coef(fit)[[2]]
  }
)

feature_registry$poly_coeff2 <- list(
  transform = c("pitch","onset"),
  fun = function(p,t) {
    fit <- stats::lm(p ~ poly(t,3))
    coef(fit)[[3]]
  }
)

feature_registry$poly_coeff3 <- list(
  transform = c("pitch","onset"),
  fun = function(p,t) {
    fit <- stats::lm(p ~ poly(t,3))
    coef(fit)[[4]]
  }
)

# ============================================================
# Tonality Features
# ============================================================


feature_registry$tonalness <- list(
  transform = "pitch",
  fun = function(p) {
    
    ks <- ks_profile(p)
    
    extract_A_values(ks)$A0
    
  }
)


feature_registry$tonal_clarity <- list(
  transform = "pitch",
  fun = function(p) {
    
    ks <- ks_profile(p)
    
    A <- extract_A_values(ks)
    
    if(is.na(A$A1)) return(NA_real_)
    
    A$A0 / A$A1
    
  }
)


feature_registry$tonal_spike <- list(
  transform = "pitch",
  fun = function(p) {
    
    ks <- ks_profile(p)
    
    A <- extract_A_values(ks)
    
    pos <- ks$match[ks$match > 0]
    
    if(length(pos) == 0) return(NA_real_)
    
    A$A0 / sum(pos)
    
  }
)


feature_registry$tonal_entropy <- list(
  transform = "pitch",
  fun = function(p) {
    
    ks <- ks_profile(p)
    
    probs <- ks$match - min(ks$match)
    
    probs <- probs / sum(probs)
    
    entropy::entropy(probs, unit = "log2")
    
  }
)


feature_registry$key_stability <- list(
  transform = "pitch",
  fun = function(p) {
    
    ks <- ks_profile(p)
    
    A <- extract_A_values(ks)
    
    A$A0 - mean(ks$match)
    
  }
)


feature_registry$tonal_contrast <- list(
  transform = "pitch",
  fun = function(p) {
    
    ks <- ks_profile(p)
    
    max(ks$match) - min(ks$match)
    
  }
)


feature_registry$mode <- list(
  transform = "pitch",
  fun = function(p) {
    
    ks <- ks_profile(p)
    
    if(nrow(ks) == 0) return(NA_character_)
    
    mode <- factor(ks$type[1], levels = c("major", "minor") )
    
    return(mode)
  }
)

# ============================================================
# M-Type Distribution Features
# ============================================================

# feature_registry$mt_entropy <- list(
#   transform = "mtypes",
#   fun = function(m) {
#     p <- m/sum(m)
#     -sum(p*log2(p))
#   }
# )
# 
# feature_registry$mt_productivity <- list(
#   transform = "mtypes",
#   fun = function(m) {
#     sum(m==1)/sum(m)
#   }
# )
# 
# feature_registry$mt_yules_k <- list(
#   transform = "mtypes",
#   fun = function(m) {
#     N <- sum(m)
#     1000 * (sum(m^2) - N)/N^2
#   }
# )
# 
# feature_registry$mt_simpson_d <- list(
#   transform = "mtypes",
#   fun = function(m) {
#     N <- sum(m)
#     sum(m/N * (m-1)/(N-1))
#   }
# )
# 
# feature_registry$mt_sichel_s <- list(
#   transform = "mtypes",
#   fun = function(m) {
#     sum(m==2)/length(m)
#   }
# )
# 
# feature_registry$mt_honore_h <- list(
#   transform = "mtypes",
#   fun = function(m) {
#     N <- sum(m)
#     V <- length(m)
#     V1 <- sum(m==1)
#     100 * log(N)/(1 - V1/V)
#   }
# )


available_mel_feats <- names(feature_registry)
