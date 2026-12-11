
# TODO: Let's make item_id mandatory


#' Melody object
#' @export
Melody <- R6::R6Class(
  
  "Melody",
  
  private = list(
    .mel_data = tibble::tibble(onset = numeric(), pitch = numeric()),
    .mel_meta = list(name = "melody"),
    .mel_cache = list(),
    .version = utils::packageVersion("melobj")
  ),
  
  public = list(
    
    initialize = function(
    mel_data = tibble::tibble(onset = numeric(), pitch = numeric()),
    mel_meta = NULL,
    fname = "",
    override = FALSE,
    zero_onsets = TRUE,
    ...
    ) {
      
      mel_meta <- safe_append(mel_meta, list(...))
      mel_data <- align_onsets(mel_data, zero_onsets)
      
      if(nzchar(fname)) {
        tmp <- read_melody(fname)
        mel_data <- tmp$mel_data
        mel_meta <- safe_append(tmp$mel_meta, mel_meta)
      }
      
      stopifnot(self$validate_mel_data(mel_data))
      stopifnot(is.list(mel_meta))
      
      private$.mel_data <- mel_data
      private$.mel_meta <- mel_meta
      
      if(nrow(mel_data) > 0) {
        private$.mel_data <- apply_transforms(
          private$.mel_data,
          transforms = mel_transforms,
          override = override
        )
      }
      
    },
    
    validate_mel_data = function(mel_data) {
      
      is.data.frame(mel_data) &&
        "onset" %in% names(mel_data) &&
        "pitch" %in% names(mel_data)
      
    },
    
    print = function(...) {
      
      cat("Melody\n")
      cat(" notes:", nrow(private$.mel_data), "\n")
      
      if(length(private$.mel_meta)) {
        for(n in names(private$.mel_meta)) {
          
          val <- private$.mel_meta[[n]]
          
          if (is.atomic(val)) {
            cat("  ", n, ":", paste(val, collapse = ", "), "\n")
            
          } else {
            cat("  ", n, ": <", class(val)[1], ", length =", length(val), ">\n")
          }
        }
      }
      
      invisible(self)
      
    },
    
    add_meta = function(field, value) {
      
      private$.mel_meta[[field]] <- value
      invisible(self)
      
    },
    
    add_col = function(col_name, values, override = FALSE) {
      
      if(!override && col_name %in% names(private$.mel_data))
        stop("Column exists")
      
      private$.mel_data[[col_name]] <- values
      
      invisible(self)
      
    },
    
    add_transforms = function(transforms = mel_transforms, override = TRUE) {
      
      private$.mel_data <- apply_transforms(
        private$.mel_data,
        transforms,
        override
      )
      
      invisible(self)
      
    },
    
    add_ngrams = function(columns, N, override = TRUE) {
      
      private$.mel_data <- add_ngrams_transform(
        private$.mel_data,
        columns,
        N,
        override
      )
      
      invisible(self)
      
    },
    
    transpose = function(col = "pitch", value) {
      
      if(col %in% names(private$.mel_data)) {
        private$.mel_data[[col]] <- private$.mel_data[[col]] + value
      }
      
      invisible(self)
      
    },
    
    has = function(col_names) {
      
      all(!is.null(col_names) &
            col_names %in% names(private$.mel_data))
      
    },
    
    has_not = function(col_names) {
      
      all(!(col_names %in% names(private$.mel_data)))
      
    },
    
    remove_columns = function(col_names) {
      
      to_keep <- union(
        c("onset","pitch"),
        setdiff(names(private$.mel_data), col_names)
      )
      
      private$.mel_data <- private$.mel_data[, to_keep]
      
      invisible(self)
      
    },
    
    split_by = function(segmentation) {
      
      if(self$has_not(segmentation))
        return(invisible(self))
      
      segs <- unique(private$.mel_data[[segmentation]])
      
      purrr::map(segs, function(s) {
        
        Melody$new(
          mel_data = dplyr::filter(
            private$.mel_data,
            .data[[segmentation]] == s
          ),
          mel_meta = private$.mel_meta
        )
        
      })
      
    }
    
  ),
  
  active = list(
    
    data = function(value) {
      
      if(missing(value)) {
        private$.mel_data
      } else {
        stopifnot(self$validate_mel_data(value))
        private$.mel_data <- value
      }
      
    },
    
    meta = function(value) {
      
      if(missing(value)) {
        private$.mel_meta
      } else {
        if(is.list(value))
          private$.mel_meta <- value
      }
      
    },
    
    cache = function(value) {
      
      if(missing(value)) {
        private$.mel_cache
      } else {
        if(is.list(value))
          private$.mel_cache <- value
      }
      
    },
    
    length = function() {
      
      nrow(private$.mel_data)
      
    },
    
    pitch = function() {
      
      private$.mel_data$pitch
      
    },
    
    onset = function() {
      
      private$.mel_data$onset
      
    },
    
    version = function() {
      
      private$.version
      
    }
    
  )
  
)