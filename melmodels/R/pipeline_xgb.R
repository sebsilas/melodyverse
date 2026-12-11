
# ============================================================
# XGBOOST
# ============================================================

fit_xgb_pipeline <- function(df, outcome, ...) {

  rec <- recipes::recipe(
    as.formula(paste(outcome, "~ .")),
    data = df
  ) %>%
    recipes::update_role(item_id, new_role = "id") %>%
    recipes::step_dummy(recipes::all_nominal_predictors()) %>%
    recipes::step_normalize(recipes::all_numeric_predictors())

  mod <- parsnip::boost_tree(
    trees = 500,
    learn_rate = 0.05
  ) %>%
    parsnip::set_engine("xgboost") %>%
    parsnip::set_mode("regression")

  wf <- workflows::workflow() %>%
    workflows::add_recipe(rec) %>%
    workflows::add_model(mod)

  fit <- workflows::fit(wf, df)

  list(
    model = fit
  )
}

register_model("xgb", fit_xgb_pipeline)
