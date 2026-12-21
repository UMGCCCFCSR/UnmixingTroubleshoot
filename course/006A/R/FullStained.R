FullStainedLocate <- function(x, OutPath, ThisOne){
  ZippedFolder <- x
  NewFolder <- gsub(".zip", "", basename(ZippedFolder))
  StoreHere <- file.path(OutPath, NewFolder)
  if(!dir.exists(StoreHere)){dir.create(StoreHere)}

  Original       <- unzip(x, list = TRUE)$Name
  ZipContents    <- gsub("\\\\", "/", Original) 

  IsFCS          <- grepl("\\.fcs$", ZipContents, ignore.case = TRUE)
  IsUnmixed      <- startsWith(ZipContents, "Unmixed/")
  IsNotReference <- !startsWith(ZipContents, "Unmixed/Reference Group/")
  UnmixedSamples <- Original[IsFCS & IsUnmixed & IsNotReference]  
  
  if (!is.null(ThisOne)){
    UnmixedSamples <- UnmixedSamples[grepl(ThisOne, UnmixedSamples, fixed = TRUE)]
  }

  purrr::walk(.x=UnmixedSamples[1], .f=RefFileCopy , ZippedFolder=ZippedFolder, OutPath=StoreHere)
}

FullStainedRawLocate <- function(x, OutPath, ThisOne){
  ZippedFolder <- x
  NewFolder <- gsub(".zip", "", basename(ZippedFolder))
  StoreHere <- file.path(OutPath, NewFolder)
  if(!dir.exists(StoreHere)){dir.create(StoreHere)}

  ZipContents <- unzip(x, list = TRUE)$Name
  IsFCS          <- grepl("\\.fcs$", ZipContents, ignore.case = TRUE)
  IsUnmixed      <- startsWith(ZipContents, "Raw/")
  IsNotReference <- !startsWith(ZipContents, "Raw/Reference Group/")
  UnmixedSamples <- ZipContents[IsFCS & IsUnmixed & IsNotReference]
  # UnmixedSamples
  
  if (!is.null(ThisOne)){
    UnmixedSamples <- UnmixedSamples[grepl(ThisOne, UnmixedSamples, fixed = TRUE)]
  }

  purrr::walk(.x=UnmixedSamples[1], .f=RefFileCopy , ZippedFolder=ZippedFolder, OutPath=StoreHere)
}