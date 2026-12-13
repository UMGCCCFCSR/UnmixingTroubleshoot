AllUsers <- function(x, OutPath){
purrr::walk(.x=x, .f=ExptFileLocate, OutPath=OutPath)
}

ExptFileLocate <- function(x, OutPath){
  ZippedFolder <- x
  ZipContents <- unzip(x, list = TRUE)$Name
  ExptFiles <- ZipContents[grepl("\\.Expt$", ZipContents)]

  purrr::walk(.x=ExptFiles, .f=ExpFileCopy, ZippedFolder=ZippedFolder, OutPath=OutPath)
}

ExpFileCopy <- function(x, ZippedFolder, OutPath){
  Tempd <- tempdir()
  unzip(ZippedFolder, files = x, exdir = Tempd)
  ExtractedPath <- file.path(Tempd, x)
  file.copy(ExtractedPath, OutPath, overwrite = TRUE)
}


UnstainedsLocate <- function(x, OutPath){
  ZippedFolder <- x
  ZipContents <- unzip(x, list = TRUE)$Name
  ExptFiles <- ZipContents[grepl("\\.Expt$", ZipContents)]

  purrr::walk(.x=ExptFiles, .f=UnstainedsFileCopy, ZippedFolder=ZippedFolder, OutPath=OutPath)
}

UnstainedsFileCopy <- function(x, ZippedFolder, OutPath){
  Tempd <- tempdir()
  unzip(ZippedFolder, files = x, exdir = Tempd)
  ExtractedPath <- file.path(Tempd, x)
  file.copy(ExtractedPath, OutPath, overwrite = TRUE)
}

