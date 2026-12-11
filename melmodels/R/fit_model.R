
# ============================================================
# MAIN ENTRY POINT
# ============================================================

#' Fit model from melbank + DV
#' @export
fit_model_from_pipeline <- function(melbank,
                      dv_df,
                      outcome,
                      pipeline = "lm",
                      ...) {

  stopifnot("item_id" %in% names(dv_df))

  # --- features ---
  feats <- melbank$compute_features()

  # --- join DV ---
  dat <- feats %>%
    dplyr::inner_join(dv_df, by = "item_id")

  # --- dispatch ---
  model_fun <- get_model(pipeline)

  if (is.null(model_fun)) {
    stop("Pipeline not found: ", pipeline)
  }

  model_fun(dat, outcome = outcome, ...)
}
