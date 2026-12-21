AllReferences <- function(InPath, OutPath, ThisOne=NULL){

Folder <- basename(InPath)
NewFolder <- file.path(OutPath, Folder)
if(!dir.exists(NewFolder)){dir.create(NewFolder)}
  
AllZipFiles <- list.files(path = InPath, pattern = "\\.zip$",
  full.names = TRUE, recursive=TRUE) 
message(Folder, " ", length(AllZipFiles), " Zipped Files Found")

#AllZipFiles <- AllZipFiles[!grepl("RECYCLE", AllZipFiles)]
  
# x <- AllZipFiles[2]
# OutPath <- NewFolder

purrr::walk(.x=AllZipFiles, .f=ReferencesLocate, OutPath=NewFolder, ThisOne)
}

ReferencesLocate <- function(x, OutPath, ThisOne){
  ZippedFolder <- x
  NewFolder <- gsub(".zip", "", basename(ZippedFolder))
  StoreHere <- file.path(OutPath, NewFolder)
  if(!dir.exists(StoreHere)){dir.create(StoreHere)}

  Original    <- unzip(x, list = TRUE)$Name
  ZipContents <- gsub("\\\\", "/", Original)  

  IsFCS <- grepl("\\.fcs$", ZipContents, ignore.case = TRUE)

  IsRefCells <- startsWith(ZipContents, "Raw/Reference Group/") &
                grepl("(Cells)", ZipContents, fixed = TRUE)

  IsUnstained <- startsWith(ZipContents, "Raw/") &
                 grepl("nstained", ZipContents, ignore.case = TRUE)

  RefFiles <- Original[IsFCS & (IsRefCells | IsUnstained)] 
  
  if (!is.null(ThisOne)){
    RefFiles <- RefFiles[grepl(ThisOne, RefFiles, fixed = TRUE)]
  }

  purrr::walk(.x=RefFiles, .f=RefFileCopy , ZippedFolder=ZippedFolder, OutPath=StoreHere)
}

RefFileCopy <- function(x, ZippedFolder, OutPath){
  Tempd <- tempfile()
  dir.create(Tempd)
  on.exit(unlink(Tempd, recursive = TRUE), add = TRUE)
  ExtractedPath <- unzip(ZippedFolder, files = x, exdir = Tempd)
  NewName <- basename(gsub("\\\\", "/", x))
  file.copy(ExtractedPath, file.path(OutPath, NewName), overwrite = TRUE)
}
