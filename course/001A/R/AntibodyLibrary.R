  
#' Parses the Spectro .Expt file for useful information
#' 
#' @param x The iterated in .Expt file path
#' 
#' @param xml2 read_xml xml_children xml_text xml_name xml_attr
#' @param lubridate ymd_hms
#' @param dplyr mutate relocate bind_rows
#' @param purrr map
#' 
AntibodyLibrary <- function(x){

    ########################
    # First Level - Parsed #
    ########################

    Parsed <- xml2::read_xml(x) 
    Parsed_children <- xml2::xml_children(Parsed)
    #Parsed_children

    Version <- xml2::xml_text(Parsed_children[xml2::xml_name(Parsed_children) == "Version"][[1]]) |> as.numeric()
    
    
    #TubeInfo <- Parsed_children[xml_name(Parsed_children) == "TubeInfoTubeDictionary"][[1]]
    #TubeInfo
    #TubeDF <- data.frame(
    #key_ref   = xml_attr(xml_find_all(TubeInfo,"./*/*[1]"), "Ref"),
    #value_ref = xml_attr(xml_find_all(TubeInfo, "./*/*[2]"), "Ref"))

    #############################
    # Second Level - Info_child #
    #############################

    Info <- Parsed_children[xml2::xml_name(Parsed_children) == "Info"][[1]]
    Info_child <- xml2::xml_children(Info)
    # Info_child 
    # Info_child[21:length(Info_child)]

    ExperimentName <- xml2::xml_text(Info_child[xml2::xml_name(Info_child) == "Name"][[1]])
    # ExperimentName

    User <- xml2::xml_text(Info_child[xml2::xml_name(Info_child) == "CreatedBy"][[1]])
    # User
  
    print(paste0(ExperimentName, " is ", Version))

    #CreationTime <- xml_text(Info_child[xml_name(Info_child) == "CreationTime"][[1]])
    #CreationTime <- lubridate::ymd_hms(CreationTime)
    # CreationTime  

    if (Version >3100){
    Conventional <- xml2::xml_text(Info_child[xml2::xml_name(Info_child) == "IsConventional"][[1]])
    if (Conventional == "false"){Conventional <- FALSE}
    Conventional
    }

    #Plates <- xml_text(Info_child[xml_name(Info_child) == "Plates"][[1]])
    #if (Plates == ""){Plates <- FALSE}
    #Plates

    #TheTubes <- xml_text(Info_child[xml_name(Info_child) == "Tubes"][[1]])
    #if (TheTubes == ""){TheTubes <- FALSE}
    #TheTubes

    ###################################
    # Third Level  A - ExperimentDesc #
    ###################################
  
    # ExperimentDesc[1:20]
    # ExperimentDesc[21:length(ExperimentDesc)]
  
    if (Version >= 20000){
        Specimens <- Info_child[xml2::xml_name(Info_child) == "Specimens"][[1]]  |> xml2::xml_children()
        TheLength  <- length(specimens)
        #if (TheLength == 0) {
        #      message("Skipping ", x)
        #      Specimens <- NULL
        #      return(Specimens)}
        # x <- TheLength[1] 
        #ReturnedDataset <- map(.x=TheLength, specimens=specimens, .f=GroupLevelHandler) |> bind_rows()
        message("Skipping ", ExperimentName, " which is ", Version)
        TheFluorLibrary <- NULL
        return(TheFluorLibrary)
    }

    if (Version > 2000){
    ExperimentDesc <- Info_child[xml2::xml_name(Info_child) == "ExperimentDesc"][[1]] |> xml2::xml_children()
    #TubeSpecificFluorochromes <- ExperimentDesc[xml_name(ExperimentDesc) == "EnableTubeSpecificFluorochromes"] |> xml_text()
    #if (TubeSpecificFluorochromes == "false"){TubeSpecificFluorochromes <- FALSE}
  
    #MixSpeed <- ExperimentDesc[xml_name(ExperimentDesc) == "MixSpeed"][[1]] |> xml_text() |> as.numeric()
    #if (MixSpeed <= -1.797693e+308){MixSpeed <- 0}

    #MixTime <- ExperimentDesc[xml_name(ExperimentDesc) == "MixTime"][[1]] |> xml_text() |> as.numeric()
    #if (MixTime <= -1.797693e+308){MixTime <- 0}
  
    #ShakeIntervalByTime <- ExperimentDesc[xml_name(ExperimentDesc) == "ShakeIntervalByTime"][[1]] |> xml_text() |> as.numeric()
    #if (ShakeIntervalByTime <= -1.797693e+308){ShakeIntervalByTime <- 0}
  
    #ShakeIntervalByWell <- ExperimentDesc[xml_name(ExperimentDesc) == "ShakeIntervalByWell"][[1]] |> xml_text() |> as.numeric()
    #if (ShakeIntervalByWell  <= -1.797693e+308){ShakeIntervalByWell  <- 0}
  
    #ShakeSpeed <- ExperimentDesc[xml_name(ExperimentDesc) == "ShakeSpeed"][[1]] |> xml_text() |> as.numeric()
  
    #ShakeTime <- ExperimentDesc[xml_name(ExperimentDesc) == "ShakeTime"][[1]] |> xml_text() |> as.numeric()
  
    #SkipDataTime <- ExperimentDesc[xml_name(ExperimentDesc) == "SkipDataTime"][[1]] |> xml_text() |> as.numeric()
  
    #LiveUnmix <- ExperimentDesc[xml_name(ExperimentDesc) == "_LiveUnmix"][[1]] |> xml_text()
    #if (LiveUnmix == "true"){LiveUnmix <- TRUE}
      
    # ExperimentDesc[21:length(ExperimentDesc)]
  
    RefSetUp <- ExperimentDesc[xml2::xml_name(ExperimentDesc) == "_RefSetupResult"][[1]]
    
      
    if (identical(xml2::xml_attr(RefSetUp, "nil"), "true")){
      Fluorochrome <- ExperimentDesc[xml2::xml_name(ExperimentDesc) == "_Fluorochromes"][[1]] |> xml2::xml_children()
      FluorNames <- vapply(Fluorochrome, function(node) {
        kids <- xml2::xml_children(node)
        nm   <- kids[xml2::xml_name(kids) == "Name"]
      if (length(nm) == 0) return(NA_character_)
      if (identical(xml2::xml_attr(nm[[1]], "nil"), "true")) return(NA_character_)
      xml2::xml_text(nm[[1]])
      }, character(1))
      Data2 <- data.frame(Fluorophore=FluorNames, Antigen="")
      User2 <- data.frame(User=User)
      ExperimentName <- data.frame(ExperimentName=ExperimentName)
      TheFluorLibrary <- dplyr::bind_cols(User2, Data2, ExperimentName)
      #TheFluorLibrary <- NULL
    } else {
      RefSetUp <- RefSetUp |> xml2::xml_children()
      SpillOverColumn <- RefSetUp[xml2::xml_name(RefSetUp) == "SpilloverColumnList"][[1]] |> xml2::xml_children()
      # x <- SpillOverColumn[1]  

      Data <- purrr::map(.x=SpillOverColumn, .f=NormalizedParser) |> dplyr::bind_rows()

      if (Conventional == FALSE){
      Data <- ColumnNaming(x=Data)
      } else {Data <- Data |> dplyr::rename("Antigen" = "Label")}
        
      User2 <- data.frame(User=User)
      ExperimentName <- data.frame(ExperimentName=ExperimentName)
      Data2 <- Data |> dplyr::select(Fluorophore, Antigen)
      TheFluorLibrary <- dplyr::bind_cols(User2, Data2, ExperimentName)
      }
    
    #UnstainedMFI <- RefSetUp[xml_name(RefSetUp) == "UnstainedMfiColumn"][[1]] |> xml_children()
    #UnstainedMFI[xml_name(UnstainedMFI) == "_RefControlDesc"][[1]]
    
    if (Version > 3100){
    UnmixingScheme <- ExperimentDesc[xml2::xml_name(ExperimentDesc) == "_UnmixingScheme"][[1]] |> xml2::xml_text()
    }
    #if (UnmixingScheme == "true"){UnmixingScheme <- TRUE}
    } else {
        Specimens <- Info_child[xml2::xml_name(Info_child) == "Specimens"][[1]]  |> xml2::xml_children()
        TheLength  <- length(Specimens)
        #if (TheLength == 0) {
        #      message("Skipping ", x)
        #      Specimens <- NULL
        #      return(Specimens)}
        # x <- TheLength[1] 
        #ReturnedDataset <- map(.x=TheLength, specimens=Specimens, .f=GroupLevelHandler) |> bind_rows()
        message(ExperimentName, " which is ", Version, " is being skipped for now")
        TheFluorLibrary <- NULL
        return(TheFluorLibrary)
      
    }


    ##############################
    # Third Level  B - Specimens #
    ##############################

    
    #Specimens <- Info_child[xml_name(Info_child) == "Specimens"][[1]] 
    #n_specimens <- as.integer(xml_attr(Specimens, "Size"))

    #if (is.na(n_specimens) || n_specimens == 0) {
    #    message("Skipping ", x)
    #    Specimens <- NULL
    #    return(Specimens)
    #}

    # xml_name(xml_children(xml_children(Specimens)[[2]]))
    #specimens <- xml_children(Specimens) # Multiple Entries here
    #TheLength <- 1:length(specimens)

    # x <- TheLength[1]

    #ReturnedDataset <- map(.x=TheLength, specimens=specimens, .f=GroupLevelHandler) |> bind_rows()
    #UniqueDataset <- ReturnedDataset |> unique()
    #TheFluorLibrary <- UniqueDataset |> mutate(TheUser=User) |> relocate(TheUser, .before=1)
    return(TheFluorLibrary)
}   


#' Parses the Spectro .Expt file for useful information
#' 
#' @param x The iterated in .Expt file path
#' 
#' @param xml2 read_xml xml_children xml_text xml_name xml_attr
#' @param lubridate ymd_hms
#' @param dplyr mutate relocate bind_rows
#' @param purrr map
#' 
DoYouHaveThis <- function(x){

    ########################
    # First Level - Parsed #
    ########################

    Parsed <- xml2::read_xml(x) 
    Parsed_children <- xml2::xml_children(Parsed)
    Parsed_children

    Version <- xml2::xml_text(Parsed_children[xml2::xml_name(Parsed_children) == "Version"][[1]]) |> as.numeric()
    Version
    
    #TubeInfo <- Parsed_children[xml_name(Parsed_children) == "TubeInfoTubeDictionary"][[1]]
    #TubeInfo
    #TubeDF <- data.frame(
    #key_ref   = xml_attr(xml_find_all(TubeInfo,"./*/*[1]"), "Ref"),
    #value_ref = xml_attr(xml_find_all(TubeInfo, "./*/*[2]"), "Ref"))

    #############################
    # Second Level - Info_child #
    #############################

    Info <- Parsed_children[xml2::xml_name(Parsed_children) == "Info"][[1]]
    Info_child <- xml2::xml_children(Info)
    # Info_child 

    ExperimentName <- xml2::xml_text(Info_child[xml_name(Info_child) == "Name"][[1]])
    # ExperimentName

    User <- xml2::xml_text(Info_child[xml_name(Info_child) == "CreatedBy"][[1]])
    # User

    CreationTime <- xml2::xml_text(Info_child[xml_name(Info_child) == "CreationTime"][[1]])
    CreationTime <- lubridate::ymd_hms(CreationTime)
    # CreationTime  

    if (version >=3000){
    Conventional <- xml2::xml_text(Info_child[xml2::xml_name(Info_child) == "IsConventional"][[1]])
    if (Conventional == "false"){Conventional <- FALSE}
    Conventional
    }

    Plates <- xml2::xml_text(Info_child[xml2::xml_name(Info_child) == "Plates"][[1]])
    if (Plates == ""){Plates <- FALSE}
    Plates

    TheTubes <- xml2::xml_text(Info_child[xml2::xml_name(Info_child) == "Tubes"][[1]])
    if (TheTubes == ""){TheTubes <- FALSE}
    TheTubes

    ###################################
    # Third Level  A - ExperimentDesc #
    ###################################
  
    # ExperimentDesc[1:20]
    # ExperimentDesc[21:length(ExperimentDesc)]

    if (Version >= 3000){
    ExperimentDesc <- Info_child[xml2::xml_name(Info_child) == "ExperimentDesc"][[1]] |> xml2::xml_children()
    TubeSpecificFluorochromes <- ExperimentDesc[xml2::xml_name(ExperimentDesc) == "EnableTubeSpecificFluorochromes"] |> xml2::xml_text()
    if (TubeSpecificFluorochromes == "false"){TubeSpecificFluorochromes <- FALSE}
  
    MixSpeed <- ExperimentDesc[xml2::xml_name(ExperimentDesc) == "MixSpeed"][[1]] |> xml2::xml_text() |> as.numeric()
    if (MixSpeed <= -1.797693e+308){MixSpeed <- 0}

    MixTime <- ExperimentDesc[xml2::xml_name(ExperimentDesc) == "MixTime"][[1]] |> xml2::xml_text() |> as.numeric()
    if (MixTime <= -1.797693e+308){MixTime <- 0}
  
    ShakeIntervalByTime <- ExperimentDesc[xml2::xml_name(ExperimentDesc) == "ShakeIntervalByTime"][[1]] |> xml2::xml_text() |> as.numeric()
    if (ShakeIntervalByTime <= -1.797693e+308){ShakeIntervalByTime <- 0}
  
    ShakeIntervalByWell <- ExperimentDesc[xml2::xml_name(ExperimentDesc) == "ShakeIntervalByWell"][[1]] |> xml2::xml_text() |> as.numeric()
    if (ShakeIntervalByWell  <= -1.797693e+308){ShakeIntervalByWell  <- 0}
  
    ShakeSpeed <- ExperimentDesc[xml2::xml_name(ExperimentDesc) == "ShakeSpeed"][[1]] |> xml2::xml_text() |> as.numeric()
  
    ShakeTime <- ExperimentDesc[xml2::xml_name(ExperimentDesc) == "ShakeTime"][[1]] |> xml2::xml_text() |> as.numeric()
  
    SkipDataTime <- ExperimentDesc[xml2::xml_name(ExperimentDesc) == "SkipDataTime"][[1]] |> xml2::xml_text() |> as.numeric()
  
    LiveUnmix <- ExperimentDesc[xml2::xml_name(ExperimentDesc) == "_LiveUnmix"][[1]] |> xml2::xml_text()
    if (LiveUnmix == "true"){LiveUnmix <- TRUE}
  
    RefSetUp <- ExperimentDesc[xml2::xml_name(ExperimentDesc) == "_RefSetupResult"][[1]] |> xml2::xml_children()
    SpillOverColumn <- RefSetUp[xml2::xml_name(RefSetUp) == "SpilloverColumnList"][[1]] |> xml2::xml_children()
    # x <- SpillOverColumn[1]  
    Data <- purrr::map(.x=SpillOverColumn, .f=NormalizedParser) |> dplyr::bind_rows()
    Data <- ColumnNaming(x=Data)
    
    UnstainedMFI <- RefSetUp[xml2::xml_name(RefSetUp) == "UnstainedMfiColumn"][[1]] |> xml2::xml_children()
    #UnstainedMFI[xml_name(UnstainedMFI) == "_RefControlDesc"][[1]]
  
    UnmixingScheme <- ExperimentDesc[xml2::xml_name(ExperimentDesc) == "_UnmixingScheme"][[1]] |> xml2::xml_text()
    if (UnmixingScheme == "true"){UnmixingScheme <- TRUE}
    }


    ##############################
    # Third Level  B - Specimens #
    ##############################

    
    Specimens <- Info_child[xml2::xml_name(Info_child) == "Specimens"][[1]] 
    n_specimens <- as.integer(xml2::xml_attr(Specimens, "Size"))

    if (is.na(n_specimens) || n_specimens == 0) {
        message("Skipping ", x)
        Specimens <- NULL
        return(Specimens)
    }

    # xml_name(xml_children(xml_children(Specimens)[[2]]))
    specimens <- xml2::xml_children(Specimens) # Multiple Entries here
    TheLength <- 1:length(specimens)

    # x <- TheLength[1]

    ReturnedDataset <- map(.x=TheLength, specimens=specimens, .f=GroupLevelHandler) |> dplyr::bind_rows()
    UniqueDataset <- ReturnedDataset |> unique()
    TheFluorLibrary <- UniqueDataset |> dplyr::mutate(TheUser=User) |> dplyr::relocate(TheUser, .before=1)
    return(TheFluorLibrary)
}  

#' Handles the group level parsing
#' 
#' @param x The iterated in group index
#' @param specimens The xml nodeset being iterated on
#' 
#' @param xml2 xml_children xml_name xml_text xml_length
#' @param purrr map
#' 
GroupLevelHandler <- function(x, specimens){
    
    kids <- xml2::xml_children(specimens[[x]])
    # kids[1:20]
    # kids[21:length(kids)]
  
    GroupName <- kids[xml2::xml_name(kids) == "Name"][[1]] |> xml2::xml_text()
    
    Version <- xml2::xml_text(kids[xml2::xml_name(kids) == "Version"][[1]])
    Version <- as.numeric(Version)
    
    Tubes <- kids[xml2::xml_name(kids) == "Tubes"]
    TubeLength <- xml2::xml_length(Tubes)
    tubes <- xml2::xml_children(Tubes)

    # x <- tubes[1]
    TubeDF <- purrr::map(.x=tubes, .f=SpecimenLevelHandler, version=Version) |> dplyr::bind_rows()
    #TubeDF |> View()

    return(TubeDF)
}

#' Handles the group level parsing
#' 
#' @param x The iterated in group index
#' @param specimens The xml nodeset being iterated on
#' 
#' @param xml2 xml_children xml_name xml_text xml_length
#' @param purrr map
#' 
GroupLevelHandler2000 <- function(x, specimens){
    
    kids <- xml2::xml_children(specimens[[x]])
    # kids[1:20]
    # kids[21:length(kids)]
  
    GroupName <- kids[xml2::xml_name(kids) == "Name"][[1]] |> xml2::xml_text()
    
    Version <- xml2::xml_text(kids[xml2::xml_name(kids) == "Version"][[1]])
    Version <- as.numeric(Version)
    
    Tubes <- kids[xml2::xml_name(kids) == "Tubes"]
    TubeLength <- xml2::xml_length(Tubes)
    tubes <- xml2::xml_children(Tubes)

    # x <- tubes[3]
    TubeDF <- purrr::map(.x=tubes, .f=SpecimenLevelHandler, version=Version) |> dplyr::bind_rows()
    #TubeDF |> View()

    return(TubeDF)
}

#' This function handles parsing of the individual tube or well
#' 
#' @param x The iterated in tube or well entry
#' @param version The numeric version of the SpectroFlo software
#' 
#' @importFrom xml2 xml_children xml_name xml_find_all xml_text
#' 
SpecimenLevelHandler <- function(x, version){
  kids <- xml2::xml_children(x)
  # kids[1:20]
  # kids[21:length(kids)]
  # as.list(setNames(xml_text(kids), xml_name(kids)))

  ###################
  # Raw and Unmixed #
  ###################

  fcs   <- kids[xml2::xml_name(kids) == "FcsFiles"][[1]]
  fcs_infos <- xml2::xml_find_all(fcs, "./*[local-name()='FcsInfo']")
  RawAndUnmixed <- lapply(fcs_infos, function(fi) {
    kids <- xml2::xml_children(fi)
    data.frame(name = xml_name(kids), value = substr(xml2::xml_text(kids), 1, 60))
  })
  # RawAndUnmixed

  StoredEvents <- kids[xml2::xml_name(kids) == "NumberOfStorageEvents"] |> xml2::xml_text() |> as.numeric()
  # kids[1:20]
  # kids[21:length(kids)]
  
  if (version >= 3000) {

    ################
    # Version 3000 #
    ################

    tdesc_nodes <- kids[xml2::xml_name(kids) == "TubeDesc"]
      
    #if (length(tdesc_nodes) == 0 && version > 3000) {
    #  message("No TubeDesc node, skipping")
    #  return(NULL)
    #}

    tdesc <- tdesc_nodes[[1]]
          
    #if (identical(xml_attr(tdesc, "nil"), "true")) {
    #  message("TubeDesc is nil, skipping")
    #  return(NULL)
    #}
          
    # xml_name(xml_children(tdesc))
    tdesc_children <- xml2::xml_children(tdesc)
    # tdesc_children[1:20]
    # tdesc_children[21:length(tdesc_children)]

    MixSpeed <- tdesc_children[xml2::xml_name(tdesc_children) == "MixSpeed"][[1]] |> xml2::xml_text() |> as.numeric()
    if (MixSpeed <= -1.797693e+308){MixSpeed <- 0}

    MixTime <- tdesc_children[xml2::xml_name(tdesc_children) == "MixTime"][[1]] |> xml2::xml_text() |> as.numeric()
    if (MixTime <= -1.797693e+308){MixTime <- 0}

    NameSeparateUnstained <- tdesc_children[xml2::xml_name(tdesc_children) == "NameOfSeparateUnstained"][[1]] |> xml2::xml_text()
    if (NameSeparateUnstained == ""){ NameSeparateUnstained <- "None"}

    SkipTime <- tdesc_children[xml2::xml_name(tdesc_children) == "SkipDataTime"][[1]] |> xml2::xml_text() |> as.numeric()
    if (SkipTime <= -1.797693e+308){SkipTime <- 0}

    UnmixingScheme <- tdesc_children[xml2::xml_name(tdesc_children) == "UnmixingScheme"][[1]] |> xml2::xml_text()

    UnmixingScheme <- tdesc_children[xml2::xml_name(tdesc_children) == "UnmixingScheme"][[1]] |> xml2::xml_text()

    Worksheet <- tdesc_children[xml2::xml_name(tdesc_children) == "_AssociatedWorksheetName"][[1]] |> xml2::xml_text()

    Gates <- tdesc_children[xml2::xml_name(tdesc_children) == "_ControlGateSettings"][[1]]
    if (xml2::xml_text(Gates) == ""){Gates <- FALSE
    } else {TheseNames <- xml2::xml_name(xml2::xml_children(Gates))} 
    # Gates

    Fluorochromes <- tdesc_children[xml2::xml_name(tdesc_children) == "_LabeledFluorochromes"][[1]]
    Data <- FluorAntigenHandler(x=Fluorochromes)

    SampleName <- tdesc_children[xml2::xml_name(tdesc_children) == "_Name"][[1]] |> xml2::xml_text()

    StopCriteria <- tdesc_children[xml2::xml_name(tdesc_children) == "_StoppingRulesDesc"][[1]] |> xml2::xml_children()
      CountAndVolumeUsed <- StopCriteria[xml2::xml_name(StopCriteria ) == "_CountAndVolume"] |> xml2::xml_text()
      if (CountAndVolumeUsed == "false"){CountAndVolumeUsed <- FALSE} else {CountAndVolumeUsed <- TRUE}
      GateStops <- StopCriteria[xml2::xml_name(StopCriteria ) == "_GateStoppingRuleDesc"]|> xml2::xml_children()
      GateStops2 <- GateStops[xml2::xml_name(GateStops) == "_GateDescAndCount"] |> xml2::xml_children()
      GateStopEvents <- GateStops2[xml2::xml_name(GateStops2) == "_minEventCount"] |> xml2::xml_text() |> as.numeric()
      GateStopName <- GateStops2[xml2::xml_name(GateStops2) == "_stoppingGate"] |> xml2::xml_children()
      TheStopGate <- GateStopName[xml2::xml_name(GateStopName) == "_Name"] |> xml2::xml_text()
      MaxAcqTime <- StopCriteria[xml2::xml_name(StopCriteria) == "_MaxAcqTime"] |> xml2::xml_text() |> as.numeric()
      MaxAcqVol <- StopCriteria[xml2::xml_name(StopCriteria) == "_MaxAcqVol"] |> xml2::xml_text() |> as.numeric()
      StorageGateUsed <- StopCriteria[xml2::xml_name(StopCriteria) == "_StorageGate"] |> xml2::xml_text()
      if (StorageGateUsed == ""){StorageGateUsed <- FALSE}
    
    UnmixingSpillover <- tdesc_children[xml2::xml_name(tdesc_children) == "_UnmixSpilloverDesc"][[1]] |> xml2::xml_children()
      UnmixingSpilloverValues <- UnmixingSpillover[xml2::xml_name(UnmixingSpillover) == "_Data"]
      txt <- xml2::xml_text(UnmixingSpilloverValues)
      vals <- as.numeric(strsplit(txt, ",")[[1]])
      n <- vals[1]
      dat <- vals[-1]
      allowed <- c(0, 1, 1e-06)
      not_allowed <- !(abs(dat - 0) < 1e-12 |
                  abs(dat - 1) < 1e-12 |
                  abs(dat - 1e-06) < 1e-12)
      if (any(not_allowed)) {
        #message("Found ", sum(not_allowed), " value(s) that are not 0, 1, or 1E-06")
      } else {
        #message("All values are 0, 1, or 1E-06")
      }
      CompensationMatrix <- matrix(dat, nrow = n, ncol = n, byrow = TRUE)
      TotalComps <- sum(not_allowed)  
      TheComps <- dat[not_allowed] |> abs() |> sort(decreasing = TRUE)
      GreatestComp <- TheComps |> head(1)

    UserSetting <- tdesc_children[xml2::xml_name(tdesc_children) == "_UserSettingReference"][[1]] |> xml2::xml_children()
    UserSettingName <- UserSetting[xml2::xml_name(UserSetting ) == "UserSettingName"] |> xml2::xml_text()

    TubeType <- tdesc_children[xml2::xml_name(tdesc_children) == "_type"] |> xml2::xml_text()

    return(Data)
  } else {

    ################
    # Version 2000 #
    ################

    kids

    tdesc_nodes <- kids[xml2::xml_name(kids) == "FcsFiles"] |> xml2::xml_child()
      
    #if (length(tdesc_nodes) == 0 && version > 3000) {
    #  message("No TubeDesc node, skipping")
    #  return(NULL)
    #}

    tdesc <- tdesc_nodes[[1]]
          
    #if (identical(xml_attr(tdesc, "nil"), "true")) {
    #  message("TubeDesc is nil, skipping")
    #  return(NULL)
    #}
          
    # xml_name(xml_children(tdesc))
    tdesc_children <- xml2::xml_children(tdesc)
    # tdesc_children[1:20]
    # tdesc_children[21:length(tdesc_children)]

    MixSpeed <- tdesc_children[xml2::xml_name(tdesc_children) == "MixSpeed"][[1]] |> xml2::xml_text() |> as.numeric()
    if (MixSpeed <= -1.797693e+308){MixSpeed <- 0}

    MixTime <- tdesc_children[xml2::xml_name(tdesc_children) == "MixTime"][[1]] |> xml2::xml_text() |> as.numeric()
    if (MixTime <= -1.797693e+308){MixTime <- 0}

    NameSeparateUnstained <- tdesc_children[xml2::xml_name(tdesc_children) == "NameOfSeparateUnstained"][[1]] |> xml2::xml_text()
    if (NameSeparateUnstained == ""){ NameSeparateUnstained <- "None"}

    SkipTime <- tdesc_children[xml2::xml_name(tdesc_children) == "SkipDataTime"][[1]] |> xml2::xml_text() |> as.numeric()
    if (SkipTime <= -1.797693e+308){SkipTime <- 0}

    UnmixingScheme <- tdesc_children[xml2::xml_name(tdesc_children) == "UnmixingScheme"][[1]] |> xml2::xml_text()

    UnmixingScheme <- tdesc_children[xml2::xml_name(tdesc_children) == "UnmixingScheme"][[1]] |> xml2::xml_text()

    Worksheet <- tdesc_children[xml2::xml_name(tdesc_children) == "_AssociatedWorksheetName"][[1]] |> xml2::xml_text()

    Gates <- tdesc_children[xml2::xml_name(tdesc_children) == "_ControlGateSettings"][[1]]
    if (xml2::xml_text(Gates) == ""){Gates <- FALSE
    } else {TheseNames <- xml2::xml_name(xml2::xml_children(Gates))} 
    # Gates

    Fluorochromes <- tdesc_children[xml2::xml_name(tdesc_children) == "_LabeledFluorochromes"][[1]]
    Data <- FluorAntigenHandler(x=Fluorochromes)

    SampleName <- tdesc_children[xml2::xml_name(tdesc_children) == "_Name"][[1]] |> xml2::xml_text()

    StopCriteria <- tdesc_children[xml2::xml_name(tdesc_children) == "_StoppingRulesDesc"][[1]] |> xml2::xml_children()
      CountAndVolumeUsed <- StopCriteria[xml2::xml_name(StopCriteria ) == "_CountAndVolume"] |> xml2::xml_text()
      if (CountAndVolumeUsed == "false"){CountAndVolumeUsed <- FALSE} else {CountAndVolumeUsed <- TRUE}
      GateStops <- StopCriteria[xml2::xml_name(StopCriteria ) == "_GateStoppingRuleDesc"]|> xml2::xml_children()
      GateStops2 <- GateStops[xml2::xml_name(GateStops) == "_GateDescAndCount"] |> xml2::xml_children()
      GateStopEvents <- GateStops2[xml2::xml_name(GateStops2) == "_minEventCount"] |> xml2::xml_text() |> as.numeric()
      GateStopName <- GateStops2[xml2::xml_name(GateStops2) == "_stoppingGate"] |> xml2::xml_children()
      TheStopGate <- GateStopName[xml2::xml_name(GateStopName) == "_Name"] |> xml2::xml_text()
      MaxAcqTime <- StopCriteria[xml2::xml_name(StopCriteria) == "_MaxAcqTime"] |> xml2::xml_text() |> as.numeric()
      MaxAcqVol <- StopCriteria[xml2::xml_name(StopCriteria) == "_MaxAcqVol"] |> xml2::xml_text() |> as.numeric()
      StorageGateUsed <- StopCriteria[xml2::xml_name(StopCriteria) == "_StorageGate"] |> xml2::xml_text()
      if (StorageGateUsed == ""){StorageGateUsed <- FALSE}
    
    UnmixingSpillover <- tdesc_children[xml2::xml_name(tdesc_children) == "_UnmixSpilloverDesc"][[1]] |> xml2::xml_children()
      UnmixingSpilloverValues <- UnmixingSpillover[xml2::xml_name(UnmixingSpillover) == "_Data"]
      txt <- xml2::xml_text(UnmixingSpilloverValues)
      vals <- as.numeric(strsplit(txt, ",")[[1]])
      n <- vals[1]
      dat <- vals[-1]
      allowed <- c(0, 1, 1e-06)
      not_allowed <- !(abs(dat - 0) < 1e-12 |
                  abs(dat - 1) < 1e-12 |
                  abs(dat - 1e-06) < 1e-12)
      if (any(not_allowed)) {
        #message("Found ", sum(not_allowed), " value(s) that are not 0, 1, or 1E-06")
      } else {
        #message("All values are 0, 1, or 1E-06")
      }
      CompensationMatrix <- matrix(dat, nrow = n, ncol = n, byrow = TRUE)
      TotalComps <- sum(not_allowed)  
      TheComps <- dat[not_allowed] |> abs() |> sort(decreasing = TRUE)
      GreatestComp <- TheComps |> head(1)

    UserSetting <- tdesc_children[xml2::xml_name(tdesc_children) == "_UserSettingReference"][[1]] |> xml2::xml_children()
    UserSettingName <- UserSetting[xml2::xml_name(UserSetting ) == "UserSettingName"] |> xml2::xml_text()

    TubeType <- tdesc_children[xml2::xml_name(tdesc_children) == "_type"] |> xml2::xml_text()

    return(Data)
  }  
}


#' This helper function parses the fluorophore antigen data.frame
#' 
#' @param x The iterated in
#' @importFrom xml2 xml_children xml_text xml_name
#' @importFrom dplyr select
#' @importFrom purrr map_dfr
#' @importFrom stats setNames
#' 
FluorAntigenHandler <- function(x){
        kids <- xml2::xml_children(x)
        #kids <- kids[xml_length(kids) == 0]
        library(xml2)

        df <- purrr::map_dfr(kids, function(k) {
          ch <- xml2::xml_children(k)
          setNames(as.list(xml2::xml_text(ch)), sub("^_", "", xml_name(ch)))
        })

        if (any(colnames(df) %in% "LotID")){
        df <- df |> dplyr::select(-LotID)
        }
      
        return(df)
    }
