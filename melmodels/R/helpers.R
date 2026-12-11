

# ============================================================
# HELPERS
# ============================================================

#' @export
as_lm <- function(x) {
  if (inherits(x, "workflow")) {
    workflows::extract_fit_parsnip(x)$fit
  } else if (inherits(x, "model_fit")) {
    x$fit
  } else if (inherits(x, "lm")) {
    x
  } else {
    stop("Unsupported model type")
  }
}

#' @export
model_glance <- function(x) {
  sm <- summary(as_lm(x))
  tibble::tibble(
    r2 = sm$r.squared,
    adj_r2 = sm$adj.r.squared,
    sigma = sm$sigma,
    n = length(sm$residuals)
  )
}
