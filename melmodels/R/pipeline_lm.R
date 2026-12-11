
# ============================================================
# LM PIPELINE
# ============================================================

fit_lm_pipeline <- function(df, outcome, ...) {

  rec <- recipes::recipe(
    as.formula(paste(outcome, "~ .")),
    data = df
  ) %>%
    recipes::update_role(item_id, new_role = "id") %>%
    recipes::step_zv(recipes::all_predictors()) %>%
    recipes::step_normalize(recipes::all_numeric_predictors())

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

register_model("lm", fit_lm_pipeline)
