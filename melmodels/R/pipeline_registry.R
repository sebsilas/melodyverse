
# ============================================================
# PIPELINE REGISTRY
# ============================================================

pipeline_registry <- list()

#' @export
register_pipeline <- function(name, fun) {
  pipeline_registry[[name]] <<- fun
}

#' @export
get_pipeline <- function(name) {
  pipeline_registry[[name]]
}
