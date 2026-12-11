
#' The list of models
#' 
#' @format List.
"model_registry"



#' Register a model in the soniclogos model registry
#'
#' Adds a model and its associated metadata to the internal model registry.
#' Registered models can subsequently be inspected with
#' \code{\link{get_model_info}} and loaded with \code{\link{get_model}}.
#'
#' The registry stores metadata only; model objects are loaded lazily via
#' the supplied \code{loader} function.
#'
#' @param name Character scalar giving the unique model name.
#' @param loader Function that loads and returns the model object.
#' @param description Optional human-readable description of the model.
#' @param file Optional path to the model file relative to the package
#'   root (typically within \code{inst/extdata/models/}).
#' @param outputs Optional character vector giving the model outputs,
#'   predictions, or latent dimensions produced by the model.
#' @param model_type Optional character scalar describing the model type
#'   (e.g. \code{"xgboost"}, \code{"IRT"},
#'   \code{"mixed_effects"}, \code{"multi_output_model"}).
#' @param tags Optional character vector of tags used for grouping,
#'   filtering, or categorising models.
#'
#' @return Invisibly returns \code{name}.
#'
#' @seealso
#'   \code{\link{get_model}},
#'   \code{\link{get_model_info}},
#'   \code{\link{list_models}}
#'
#' @examples
#' register_model(
#'   name = "appeal",
#'   loader = function() readRDS("appeal.rds"),
#'   description = "Predicts sonic logo appeal.",
#'   outputs = "appeal",
#'   model_type = "xgboost",
#'   tags = c("sonic_branding", "appeal")
#' )
#'
#' @export
register_model <- function(name,
                           loader,
                           description = NULL,
                           file = NULL,
                           outputs = NULL,
                           model_type = NULL,
                           tags = NULL) {
  
  model_registry[[name]] <<- list(
    name = name,
    loader = loader,
    description = description,
    file = file,
    outputs = outputs,
    model_type = model_type,
    tags = tags
  )
  
  invisible(name)
}

#' Get model metadata
#'
#' @param name Model name.
#'
#' @export
get_model_info <- function(name) {
  
  if (!name %in% names(model_registry)) {
    stop("Unknown model: ", name, call. = FALSE)
  }
  
  model_registry[[name]]
}

#' Load model
#'
#' @param name Model name.
#'
#' @export
get_model <- function(name) {
  
  info <- get_model_info(name)
  
  info$loader()
}

#' List registered models
#'
#' @export
list_models <- function() {
  
  if (length(model_registry) == 0) {
    return(data.frame())
  }
  
  do.call(
    rbind,
    lapply(model_registry, function(x) {
      print(x)
      data.frame(
        name = x$name,
        outputs = x$outputs,
        model_type = x$model_type,
        description = x$description,
        file = x$file,
        stringsAsFactors = FALSE
      )
    })
  )
}


