
compute_similarity <- function(melody1,
                               melody2 = NULL,
                               sim_measures = similarity_measures$opti3,
                               paired = FALSE,
                               verbose = TRUE,
                               with_progress = TRUE,
                               with_checks = TRUE,
                               name = "--") {
  
  if (is.character(sim_measures)) {
    sim_measures <- purrr::map(sim_measures, ~ similarity_measures[[.x]])
  }
  
  if (!is.list(sim_measures))
    sim_measures <- list(sim_measures)
  
  if (any(!sapply(sim_measures, is_sim_measure)))
    stop("Received non similarity measure")
  
  
  if (paired)
    assertthat::assert_that(!is.null(melody2))
  
  if (is.null(melody2)) {
    self_sim <- TRUE
    melody2 <- melody1
  } else {
    self_sim <- FALSE
  }
  
  if (with_checks) {
    tmp <- conduct_checks(melody1, melody2)
    melody1 <- tmp$melody1
    melody2 <- tmp$melody2
  }
  
  if (!is.list(melody1)) melody1 <- list(melody1)
  if (!is.list(melody2)) melody2 <- list(melody2)
  
  ret <- purrr::map_dfr(sim_measures, function(sim_algo) {
    
    handle_verbose(verbose, sim_algo)
    
    purrr::imap_dfr(unname(melody1), function(m1, i) {
      
      if (!("name" %in% names(m1$meta)))
        m1$meta$name <- sprintf("SET1MEL%04d", i)
      
      purrr::imap_dfr(unname(melody2), function(m2, j) {
        
        if (paired && i != j)
          return(NULL)
        
        if (!("name" %in% names(m2$meta)) && !self_sim)
          m2$meta$name <- sprintf("SET2MEL%04d", j)
        
        if (self_sim && j <= i)
          return(handle_self_sim(m1, m2, i, j, sim_algo))
        
        sim <- similarity(m1, m2, sim_algo)
        
        tibble::tibble(
          melody1 = m1$meta$name,
          melody2 = m2$meta$name
        ) |> dplyr::bind_cols(sim)
        
      })
    })
  })
  
  ret <-
    ret |>
    dplyr::select(melody1, melody2, algorithm, sim) |>
    tidyr::pivot_wider(
      names_from = algorithm,
      values_from = sim,
      values_fill = NA_real_
    )
  
  ret |>
    dplyr::arrange(melody1, melody2)
}

# ============================================================
# SIMILARITY DISPATCHER
# ============================================================

similarity <- function(m1, m2, sim_measures) {
  
  if (!is.list(sim_measures))
    sim_measures <- list(sim_measures)
  
  purrr::map_dfr(sim_measures, function(sm) {
    
    sm <- sim_measure_from_string(sm)
    
    # ---------------- SEQUENCE ----------------
    if(sm$type == "sequence_based") {
      
      if(sm$sim_measure %in% c("edit_sim_utf8","edit_sim","stringdot_utf8")) {
        
        if(sm$sim_measure == "stringdot_utf8")
          sim_measure <- make_stringdot_utf8(sm$parameters)
        else
          sim_measure <- edit_sim_utf8
        
        sim <- edit_sim_core(
          m1$data[[sm$transformation]],
          m2$data[[sm$transformation]],
          sim_measure
        )
        
      } else {
        
        sim <- proxy_pkg_handler(
          m1$data[[sm$transformation]],
          m2$data[[sm$transformation]],
          proxy_method = sm$sim_measure
        )
        
      }
      
      return(sim_result(sm,sim))
    }
    
    # ---------------- SET / DISTRIBUTION ----------------
    if(sm$type %in% c("set_based","distribution_based")) {
      
      if(sm$transformation == "ngrams") {
        
        sim <- ngram_similarity(
          m1,
          m2,
          N = sm$parameters$ngram_length,
          transform = sm$parameters$transform,
          method = sm$sim_measure,
          parameters = sm$parameters
        )
        
      } else {
        
        sim <- proxy_pkg_handler(
          m1$data[[sm$transformation]],
          m2$data[[sm$transformation]],
          proxy_method = sm$sim_measure
        )
        
      }
      
      return(sim_result(sm,sim))
    }
    
    # ---------------- VECTOR ----------------
    if(sm$type == "vector_based") {
      
      sim_measure <- function(x,y)
        proxy_pkg_handler(x,y, proxy_method = sm$sim_measure)
      
      sim <- optim_slide_shorter_melody(
        m1$data[[sm$transformation]],
        m2$data[[sm$transformation]],
        sim_measure
      )
      
      return(sim_result(sm,sim))
    }
    
    # ---------------- LINEAR COMBINATION ----------------
    if (sm$type == "linear_combination") {
      
      lin_comb <- parse_linear_combination(sm$sim_measure)
      
      if (is.null(lin_comb))
        return(NULL)
      
      # retrieve component similarity measures
      sms <- purrr::map(lin_comb$terms, ~ similarity_measures[[.x]])
      
      # compute component similarities
      single_sims <-
        similarity(m1, m2, sms) |>
        dplyr::left_join(
          lin_comb |> dplyr::rename(algorithm = terms),
          by = "algorithm"
        )
      
      keep <- safe_get(sm$parameters, "keep_singles")
      
      # optional logit transform
      apply_inv_logit_transform <-
        safe_get(sm$parameters$linear_combination,
                 "apply_inv_logit_transform")
      
      if (is.null(apply_inv_logit_transform))
        apply_inv_logit_transform <- FALSE
      
      if (apply_inv_logit_transform) {
        
        sim_res <- inv_logit(sum(single_sims$sim * single_sims$weights))
        
      } else {
        
        sim_res <- squeeze(
          sum(single_sims$sim * single_sims$weights),
          0, 1
        )
        
      }
      
      combi_sim <-
        tibble::tibble(
          algorithm = sm$name,
          full_name = sm$full_name,
          sim = sim_res
        )
      
      if (isTRUE(keep)) {
        
        ret <-
          single_sims |>
          dplyr::select(-weights) |>
          dplyr::bind_rows(combi_sim)
        
      } else {
        
        ret <- combi_sim
        
      }
      
      return(ret)
    }
    
    # ---------------- SPECIAL ----------------
    if(sm$type == "special") {
      
      sim <- switch(
        sm$sim_measure,
        const = 1,
        sim_dtw = sim_dtw(m1,m2,sm$transformation),
        sim_emd = sim_emd(m1$data,m2$data),
        pmi = pmi(m1$data[[sm$transformation]],
                  m2$data[[sm$transformation]])
      )
      
      return(sim_result(sm,sim))
    }
    
    stop(sprintf("Unknown similarity type: %s",sm$type))
    
  })
}

parse_linear_combination <- function(lin_comb) {
  
  lin_comb <- as.character(lin_comb)[2]
  
  elts <- stringr::str_split(lin_comb, "[+-]")[[1]]
  ops <- stringr::str_extract_all(lin_comb, "[+-]")[[1]]
  if(nzchar(elts[[1]])) {
    ops <- c("+", ops)
  } else{
    elts <- elts[2:length(elts)]
  }
  elts <- stringr::str_split_fixed(elts, "[*]", 2)
  if(any(!nzchar(elts)) || any(is.na(suppressWarnings(as.numeric(elts[, 1]))))) {
    to_fix <- which(apply(elts, 1, function(x) nzchar(x[[1]]) & !nzchar(x[[2]])))
    for(i in to_fix) {
      elts[i, 2] <- elts[i, 1]
      elts[i, 1] <- "1"
    }
    if(any(!nzchar(elts)) || any(is.na(suppressWarnings(as.numeric(elts[, 1]))))) {
      logging::logerror(sprintf("Invalid linear combination: %s", lin_comb))
      return(NULL)
    }
    #logging::logwarn(sprintf("Fixed terms with no coefficient (%s)", lin_comb))
    #return(NULL)
  }
  
  tibble::tibble(terms =  trimws(elts[, 2]),
         weights  = sprintf("%s%s", ops, trimws(elts[, 1])) %>% as.numeric())
}

# ============================================================
# NGRAM SIMILARITY
# ============================================================

ngram_similarity <- function(m1,
                             m2,
                             N=3,
                             transform="int",
                             method="ukkon",
                             parameters=NULL) {
  
  v1 <- create_ngrams(m1$data[[transform]],N)
  v2 <- create_ngrams(m2$data[[transform]],N)
  
  if(is.function(method))
    return(method(v1,v2))
  
  if(method=="count_distinct")
    return(count_distinct(v1,v2))
  
  if(method=="sum_common")
    return(sum_common(v1,v2))
  
  if(method=="ukkon")
    return(ukkon(v1,v2))
  
  if(method=="distr_sim")
    return(distr_sim(v1,v2))
  
  if(method=="Tversky")
    return(tversky_sim(v1,v2,
                       alpha=parameters$alpha,
                       beta=parameters$beta))
  
  proxy_pkg_handler(v1,v2,method)
  
}

# ============================================================
# SET/N-GRAM BASED SIMILARITY
# ============================================================


ukkon <- function(x,y,na.rm=TRUE) {
  
  if(na.rm) {
    x <- na.omit(x)
    y <- na.omit(y)
  }
  
  joint <- c(x,y) |> table()
  
  tx <- factor(x,levels=names(joint)) |> table()
  ty <- factor(y,levels=names(joint)) |> table()
  
  1 - sum(abs(tx-ty))/(length(x)+length(y))
  
}

distr_sim <- function(x,y) {
  
  if(length(x)==0 || length(y)==0)
    return(0)
  
  joint <- c(x,y) |> table()
  
  tx <- factor(x,levels=names(joint)) |> table()
  ty <- factor(y,levels=names(joint)) |> table()
  
  tx <- tx/sum(tx)
  ty <- ty/sum(ty)
  
  1 - .5 * sum(abs(tx-ty))
}

sum_common <- function(x,y) {
  
  x <- na.omit(x)
  y <- na.omit(y)
  
  length(intersect(x,y))/(length(x)+length(y))
  
}

count_distinct <- function(x,y) {
  
  length(intersect(x,y))/max(length(x),length(y))
  
}

tversky_sim <- function(x,y,alpha=.5,beta=.5) {
  
  X <- unique(x)
  Y <- unique(y)
  
  A <- length(intersect(X,Y))
  B <- length(setdiff(X,Y))
  C <- length(setdiff(Y,X))
  
  A/(A+alpha*B+beta*C)
  
}

# ============================================================
# NGRAM GENERATION
# ============================================================

create_ngrams <- function(vec,N) {
  
  vec <- stats::na.omit(vec)
  
  if(length(vec) < N)
    return(character())
  
  sapply(seq_len(length(vec)-N+1),
         function(i)
           paste(vec[i:(i+N-1)],collapse="_"))
  
}


# ============================================================
# EDIT SIMILARITY
# ============================================================

edit_sim_core <- function(v1,v2,sim_measure) {
  
  v1 <- na.omit(v1)
  v2 <- na.omit(v2)
  
  if(length(v1)==0 || length(v2)==0)
    return(NA)
  
  sim_measure(v1,v2)
  
}

edit_sim_utf8 <- function(x,y) {
  
  s <- paste(x,collapse="")
  t <- paste(y,collapse="")
  
  d <- utils::adist(s,t)
  
  1 - d/max(nchar(s),nchar(t))
  
}

make_stringdot_utf8 <- function(parameters=list()) {
  
  function(x,y) {
    
    s <- paste(x,collapse="")
    t <- paste(y,collapse="")
    
    d <- utils::adist(s,t)
    
    1 - d/max(nchar(s),nchar(t))
    
  }
  
}

# ============================================================
# OPTIMISERS
# ============================================================

optim_slide_shorter_melody <- function(query,target,sim_measure) {
  
  if(length(query)>length(target)) {
    
    tmp <- query
    query <- target
    target <- tmp
    
  }
  
  best <- -Inf
  
  for(i in seq_len(length(target)-length(query)+1)) {
    
    seg <- target[i:(i+length(query)-1)]
    
    s <- sim_measure(query,seg)
    
    if(!is.na(s))
      best <- max(best,s)
    
  }
  
  best
  
}

# ============================================================
# PROXY HANDLER
# ============================================================

proxy_pkg_handler <- function(x,y,proxy_method="Jaccard") {
  
  if(is.character(x) || is.character(y)) {
    
    x <- as.factor(x)
    y <- as.factor(y)
    
  }
  
  if(is.factor(x)) x <- as.integer(x)
  if(is.factor(y)) y <- as.integer(y)
  
  x <- na.omit(x)
  y <- na.omit(y)
  
  input <- rbind(x,y)
  
  proxy::simil(input,method=proxy_method) |> as.numeric()
  
}


# ============================================================
# UTILITY HELPERS
# ============================================================

sim_result <- function(sm, sim) {
  
  tibble::tibble(
    algorithm = sm$name,
    full_name = sm$full_name,
    sim = as.numeric(sim)
  )
  
}

squeeze <- function(x,min_val=0,max_val=1)
  pmax(pmin(x,max_val),min_val)

inv_logit <- function(x)
  1/(1+exp(-x))

safe_get <- function(obj,field) {
  
  if(field %in% names(obj))
    obj[[field]]
  else
    NULL
  
}

is_sim_measure <- function(sim_measures) {
  methods::is(sim_measures, "SimilarityMeasure")
}

sim_measure_from_string <- function(sm) {
  
  if(is.character(sm))
    sm <- similarity_measures[[sm]]
  
  sm
  
}

# ============================================================
# INPUT CHECKS
# ============================================================

conduct_checks <- function(melody1,melody2) {
  
  if(any(!methods::is(melody1,"Melody"))) {
    
    if(all(is.character(melody1))) {
      melody1 <- lapply(melody1,function(f)
        melobj::Melody$new(fname=f)$add_meta("name",f))
    } else{
      stop("melody1 must be Melody objects or filenames")
    }
    
  }
  
  if(any(!methods::is(melody2,"Melody"))) {
    
    if(all(is.character(melody2))) {
      melody2 <- lapply(melody2,function(f)
        melobj::Melody$new(fname=f))
    } else{
      stop("melody2 must be Melody objects or filenames")
    }
    
  }
  
  list(melody1=melody1,melody2=melody2)
  
}

handle_verbose <- function(verbose,sim_algo) {
  
  if(!verbose) return(NULL)
  
  logging::loginfo(sprintf(
    "Calculating: %s",
    ifelse(is_sim_measure(sim_algo),sim_algo$name,sim_algo)
  ))
  
}

handle_self_sim <- function(m1,m2,i,j,sim_algo) {
  
  if(i==j) {
    
    tibble::tibble(
      melody1 = m1$meta$name,
      melody2 = m2$meta$name,
      algorithm = sim_algo$name,
      full_name = sim_algo$full_name,
      sim = 1.0
    )
    
  } else if(j<i) {
    
    NULL
    
  }
  
}