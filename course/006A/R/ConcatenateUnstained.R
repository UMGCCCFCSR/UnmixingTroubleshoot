#' Concatenates together .fcs files present in the GatingSet on the
#'  basis of a given gate
#' 
#' @param gs A GatingSet object
#' @param subset The gate from which to retrieve cell counts from 
#' @param inverse.transform Whether to revert values back to their
#' original untransformed values before export as an .fcs file, default
#' is set to TRUE
#' @param DownsampleCount The desired number of cells to downsample from
#' each gated population. If value is less than 1, subsets out the 
#' equivalent proportion from that specimen
#' @param addon An additional character value to add before .fcs in the GUID
#' keyword to tell the downsampled file apart from the original. 
#' @param StorageLocation A file.path to the folder you want to store the new downsampled
#' fcs file to. Default NULL results in .fcs file being stored in current working directory
#' @param returnType Whether to return as a "fcs" file (default), or "flowFrame" or "data.frame"
#' @param desiredCols A vector containing the names of the columns from the pData metadata
#' that need to be added as keywords to the concatenated .fcs file. 
#' @param specimenIndex Which specimen in the GatingSet to use as the metadata
#' framework for the new fcs file. Default is set to 1. 
#' @param filename Desired name for the concatenated file, default is MyConcatenatedFCS
#' 
#' @importFrom flowCore pData parameters keyword exprs write.FCS
#' @importFrom flowWorkspace gs_pop_get_data
#' @importFrom dplyr select bind_rows
#' @importFrom tidyselect all_of
#' @importFrom purrr map map2 flatten
#' 
ConcatenateUnstained <- function(gs, subset, inverse.transform=TRUE, DownsampleCount,
  addon, StorageLocation=NULL, returnType="flowFrame", desiredCols,
  specimenIndex=1, filename="MyConcatenatedFCS"){

  #Metadata <- flowCore::pData(gs)
  #DesiredMetadata <- Metadata |> dplyr::select(tidyselect::all_of(desiredCols))

  dataFrameList <- purrr::map(.x=gs, subset=subset, .f=Downsampling,
   DownsampleCount=DownsampleCount, addon=addon, returnType="data.frame",
  inverse.transform=inverse.transform, StorageLocation=StorageLocation)

  #TheFileNames <- DesiredMetadata |> dplyr::pull(name)

  #ExpandedDataframes <- purrr::map2(.x=TheFileNames, .y=dataFrameList,
  # .f=KeywordAppend, metadata=DesiredMetadata)

  CombinedData <- dplyr::bind_rows(dataFrameList)

  #NewData <- CombinedData |> dplyr::select(tidyselect::all_of(desiredCols))
  #OldData <- CombinedData |> dplyr::select(!tidyselect::all_of(desiredCols))
  #Dictionaries <- purrr::map(.x=desiredCols, .f=ColumnToKeyword, data=NewData)

  EventsInTheGate <- flowWorkspace::gs_pop_get_data(gs[[specimenIndex]], subset,
   inverse.transform=inverse.transform)
  flowFrame <- EventsInTheGate[[1, returnType = "flowFrame"]]
  OriginalParameters <- flowCore::parameters(flowFrame)
  OriginalDescription <- flowCore::keyword(flowFrame)

  #NewKeywords <- purrr::flatten(Dictionaries)
  #NewDescriptions <- c(OriginalDescription, NewKeywords)
  #TranslatedNewData <- KeywordTranslate(data=NewData, DictionaryList=Dictionaries)
  #NewDataMatrix <- as.matrix(TranslatedNewData)
  
  DataMatrix <- as.matrix(CombinedData)

  UpdatedFCS <- new("flowFrame", exprs=DataMatrix, parameters=OriginalParameters, description=OriginalDescription)

  AssembledName <- paste0(filename, ".fcs")
  UpdatedFCS@description$GUID <- AssembledName
  UpdatedFCS@description$`$FIL` <- AssembledName 
  
  #UpdatedFCS@description$CREATOR <- "CytometryInR_2026"
  #UpdatedFCS@description$GROUPNAME <- filename
  #UpdatedFCS@description$TUBENAME <- filename
  #UpdatedFCS@description$USERSETTINGNAME <- filename
  #Date <- Sys.time()
  #Date <- as.Date(Date)
  #UpdatedFCS@description$`$DATE` <- Date

  if (is.null(StorageLocation)){StorageLocation <- getwd()}

  StoreFCSFileHere <- file.path(StorageLocation, AssembledName)
  
  if (returnType == "fcs"){
    flowCore::write.FCS(UpdatedFCS, filename = StoreFCSFileHere, delimiter="#") # Write out .fcs file
  } else if (returnType == "data.frame"){
    return(Downsampled_DataFrame) #Return data.frame without metadata
  } else {
    return(UpdatedFCS) #All other criterias return a flowFrame with metadata
    }
}
