NormalizedParser <- function(x){
  Parameters <- xml2::xml_children(x)
  RefControl <- Parameters[xml2::xml_name(Parameters) == "_RefControlDesc"]
  RefControl_child <- xml2::xml_children(RefControl)
  # RefControl_child[1:length(RefControl_child)]
  FluorophoreFloat <- RefControl_child[xml2::xml_name(RefControl_child) == "Fluorochrome"]
  Fluorophore <- xml2::xml_text(FluorophoreFloat)
  if (Fluorophore == ""){
    Fluorophore <- RefControl_child[xml_name(RefControl_child) == "_Url"] |>
      xml2::xml_text() |> gsub("\\\\", "/", x = _) |> basename() |> gsub(".fcs", "", x = _) |>
      gsub("(Cells)", "", x = _, fixed=TRUE) |> gsub("(Beads)", "", x = _, fixed = TRUE) |> trimws()
  }
  Fluorophore <- data.frame(Fluorophore)

  Label <- RefControl_child[xml2::xml_name(RefControl_child) == "Label"] |> xml2::xml_text()
  
  Param_child <- Parameters[xml2::xml_name(Parameters) == "_SpilloverVectorArea"]
  FloatingValues <- xml2::xml_find_all(Param_child, ".//d7p1:float", ns = xml2::xml_ns(Param_child))
  ValueVector <- as.numeric(xml2::xml_text(FloatingValues))
  Data <- data.frame(t(ValueVector))
  Data <- cbind(Fluorophore, Label, Data)
  return(Data)
  }
