

# ============================================================
# PLS PIPELINE
# ============================================================

fit_pls_pipeline <- function(df, outcome, ncomp = 5, ...) {

  rec <- recipes::recipe(
    as.formula(paste(outcome, "~ .")),
    data = df
  ) %>%
    recipes::update_role(item_id, new_role = "id") %>%
    recipes::step_normalize(recipes::all_numeric_predictors()) %>%
    recipes::step_pls(recipes::all_numeric_predictors(),
                      outcome = outcome,
                      num_comp = ncomp)

  wf <- workflows::workflow() %>%
    workflows::add_recipe(rec) %>%
    workflows::add_model(
      parsnip::linear_reg() %>% parsnip::set_engine("lm")
    )

  fit <- workflows::fit(wf, df)

  list(
    model = fit,
    glance = model_glance(fit)
  )
}

register_model("pls", fit_pls_pipeline)
