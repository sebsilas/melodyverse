
# ============================================================
# CONSTRUCTOR WRAPPER
# ============================================================

#' @export
create_melbank <- function(items, name = "melbank") {
  MelItemBank$new(items = items, name = name)
}

# ============================================================
# MelItemBank CLASS
# ============================================================

MelItemBank <- R6::R6Class(

  "MelItemBank",

  private = list(
    .items = list(),
    .name = "melbank",
    .version = utils::packageVersion("melbank")
  ),

  public = list(

    # --------------------------------------------------------
    # INITIALISE
    # --------------------------------------------------------
    initialize = function(items, name = "melbank") {

      stopifnot(is.list(items))
      stopifnot(all(purrr::map_lgl(items, ~ inherits(.x, "Melody"))))

      # enforce item_id
      items <- purrr::imap(items, function(mel, i) {

        if(is.null(mel$meta$name)) {
          mel$add_meta("name", paste0("item_", i))
        }

        mel
      })

      private$.items <- items
      private$.name <- name

    },

    # --------------------------------------------------------
    # PRINT
    # --------------------------------------------------------
    print = function(...) {

      cat("MelItemBank\n")
      cat(" name:", private$.name, "\n")
      cat(" items:", length(private$.items), "\n")

      invisible(self)
    },

    # --------------------------------------------------------
    # ACCESSORS
    # --------------------------------------------------------
    get_items = function() {
      private$.items
    },

    n_items = function() {
      length(private$.items)
    },

    get_item_ids = function() {
      purrr::map_chr(private$.items, ~ .x$meta$name)
    },

    # --------------------------------------------------------
    # CONVERT TO DATAFRAME
    # --------------------------------------------------------
    to_df = function() {

      purrr::map_dfr(private$.items, function(mel) {

        mel$data %>%
          dplyr::mutate(item_id = mel$meta$name)

      }) %>%
        dplyr::relocate(item_id)

    },

    # --------------------------------------------------------
    # STRING COLLAPSE (ITEM LEVEL)
    # --------------------------------------------------------
    to_string_df = function(exclude_cols = character()) {

      df <- self$to_df()

      if(length(exclude_cols) > 0L) {

        df %>%
          dplyr::group_by(item_id) %>%
          dplyr::summarise(
            dplyr::across(
              -dplyr::any_of(c("item_id", exclude_cols)),
              ~ paste0(.x, collapse = ",")
            ),
            dplyr::across(
              dplyr::any_of(exclude_cols),
              dplyr::first
            ),
            .groups = "drop"
          )

      } else {

        df %>%
          dplyr::group_by(item_id) %>%
          dplyr::summarise(
            dplyr::across(dplyr::everything(),
              ~ paste0(.x, collapse = ",")
            ),
            .groups = "drop"
          )
      }
    },

    # --------------------------------------------------------
    # FEATURE COMPUTATION (delegates to melfeatures)
    # --------------------------------------------------------
    compute_features = function(features = NULL) {

      purrr::map_dfr(private$.items, function(mel) {

        if(is.null(features)) {
          feats <- melfeatures::compute_mel_features(mel)
        } else {
          vals <- purrr::map_dbl(features, ~ melfeatures::compute_compute_feature(mel, .x))
          feats <- as.data.frame(as.list(vals))
        }

        tibble::as_tibble(feats) %>%
          dplyr::mutate(item_id = mel$meta$name) %>%
          dplyr::relocate(item_id)

      })

    },

    # --------------------------------------------------------
    # FILTERING
    # --------------------------------------------------------
    filter = function(fun) {

      keep <- purrr::keep(private$.items, fun)

      MelItemBank$new(keep, private$.name)
    },

    # remove constant melodies
    remove_constant = function() {

      self$filter(function(mel) {
        length(unique(mel$data$pitch)) > 1
      })

    },

    # remove consecutive repeats
    remove_repeated_notes = function() {

      self$filter(function(mel) {
        any(diff(mel$data$pitch) != 0)
      })

    },

    # --------------------------------------------------------
    # DEDUPLICATION
    # --------------------------------------------------------
    deduplicate = function() {

      keys <- purrr::map_chr(private$.items, function(mel) {
        paste(mel$data$pitch, collapse = ",")
      })

      keep <- !duplicated(keys)

      MelItemBank$new(private$.items[keep], private$.name)
    },

    # --------------------------------------------------------
    # NGRAM GENERATION
    # --------------------------------------------------------
    to_ngram_bank = function(n = 3) {

      ngrams <- purrr::map(private$.items, function(mel) {

        p <- mel$data$pitch
        t <- mel$data$onset

        if(length(p) < n) return(NULL)

        idx <- seq_len(length(p) - n + 1)

        purrr::map(idx, function(i) {

          new_p <- p[i:(i+n-1)]
          new_t <- t[i:(i+n-1)]
          new_t <- new_t - min(new_t)

          melobj::Melody$new(
            mel_data = data.frame(
              onset = new_t,
              pitch = new_p
            ),
            mel_meta = list(
              name = paste0(mel$meta$name, "__ngram_", i)
            )
          )

        })

      }) %>%
        purrr::flatten() %>%
        purrr::compact()

      MelItemBank$new(ngrams, paste0(private$.name, "_ngram"))

    }

  ),

  active = list(

    name = function(value) {
      if(missing(value)) {
        private$.name
      } else {
        private$.name <- value
      }
    },

    items = function(value) {
      if(missing(value)) {
        private$.items
      } else {
        stop("Items should not be directly modified")
      }
    },

    version = function() {
      private$.version
    }

  )

)


