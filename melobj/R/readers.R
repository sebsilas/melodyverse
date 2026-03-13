

#' Read melody file
#' @export
read_melody <- function(fname){
  
  ext <- tools::file_ext(fname)
  
  if(ext %in% c("csv","mcsv"))
    return(read_mcsv(fname))
  
  if(ext %in% c("xml","musicxml")){
    
    return(list(
      mel_data = read_musicxml(fname),
      mel_meta = list(
        file_name = fname,
        name = tools::file_path_sans_ext(basename(fname))
      )
    ))
    
  }
  
  stop("Unsupported file format")
  
}


#' Read MCSV
#' @export
read_mcsv <- function(fname){
  
  mel_data <- read.csv(
    fname,
    header = TRUE,
    sep = ";",
    stringsAsFactors = FALSE
  ) |>
    tibble::as_tibble()
  
  mel_meta <- list(
    file_name = fname,
    name = tools::file_path_sans_ext(basename(fname))
  )
  
  list(
    mel_data = mel_data,
    mel_meta = mel_meta
  )
  
}