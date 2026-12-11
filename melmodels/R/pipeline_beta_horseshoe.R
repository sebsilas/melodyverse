
# ============================================================
# BETA HORSESHOE (BRMS)
# ============================================================

fit_beta_horseshoe_pipeline <- function(df, outcome, ...) {

  form <- as.formula(paste(outcome, "~ . - item_id"))

  fit <- brms::brm(
    form,
    data = df,
    family = brms::Beta(),
    prior = brms::set_prior("horseshoe()", class = "b"),
    chains = 2,
    iter = 2000,
    refresh = 0
  )

  list(
    model = fit
  )
}

register_model("beta_hs", fit_beta_horseshoe_pipeline)
