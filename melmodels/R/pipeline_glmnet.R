

# ============================================================
# GLMNET (LASSO)
# ============================================================

fit_glmnet_pipeline <- function(df, outcome, ...) {

  x <- model.matrix(
    as.formula(paste(outcome, "~ . - item_id")),
    df
  )

  y <- df[[outcome]]

  cvfit <- glmnet::cv.glmnet(x, y, alpha = 1)

  list(
    glmnet = cvfit,
    lambda = cvfit$lambda.min,
    coefs = stats::coef(cvfit, s = "lambda.min")
  )
}

register_model("glmnet", fit_glmnet_pipeline)
