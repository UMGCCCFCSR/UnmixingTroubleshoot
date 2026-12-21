
#' Returns the median signature of a particular autofluorescence
#' 
#' @param x The file.path
#' 
#' @importFrom flowWorkspace load_cytoset_from_fcs
#' @importFrom flowCore exprs
#' @importFrom stringr str_detect
#' @importFrom dplyr summarize_all mutate relocate
#' 
#' @return A data.frame row with the signature values
#' 
QuickAFSignature <- function(x, subset="root", inverse.transform=FALSE,
  name=NULL, Normalize=TRUE){
  
  TheCS <- flowWorkspace::load_cytoset_from_fcs(x, transformation=FALSE,
    truncate_max_range=FALSE)
  PositiveMatrix <- flowCore::exprs(TheCS[[1]]) 
  PositiveData <- data.frame(PositiveMatrix, check.names=FALSE)
  SFC_Parameters <- colnames(PositiveData)
  PositiveDataSignature <- PositiveData[!stringr::str_detect(colnames(PositiveData), "FSC|SSC|Time")]
  PositiveSignature <- PositiveDataSignature |> dplyr::summarize_all("median")

  if (Normalize == TRUE){
  IdentifiedPeakValue <- do.call(pmax,PositiveSignature)
  Normalized <- PositiveSignature/IdentifiedPeakValue
  Normalized <- round(Normalized, 1)
  PositiveSignature <- Normalized
  }

  if (is.null(name)){
    TheName <- basename(x)
    TheName <- gsub(".fcs", "", TheName)
  } else {TheName <- name}

  PositiveSignature <- PositiveSignature |> dplyr::mutate(Fluorophore=TheName, Antigen=TheName) |>
    dplyr::relocate(Fluorophore, Antigen, .before=1)

  return(PositiveSignature)
}
