#' Function create_speciesxml
#'
#' It writes the species xml file on your device.
#' @param outPathXml Char. A working directory into which your species xml should be written.
#' @param controlFileSpecies Tibble. A data frame containing all parameters for the species xml.
#' You should use the function 'make_speciesctrl' to produce it.
#' @param FCversion Char. Version of ForClim with default "4.0.1".
#' @param nameSpecFile Char. Name of the output file with default "Species_ForClim_v401.xml".
#' @return There is no return value. Function writes species xml on the device.
#' @import XML
#' @export
create_speciesxml <- function(outPathXml, controlFileSpecies, FCversion = "4.0.1", nameSpecFile = "Species_ForClim_v401.xml"){
  ## throw error message
  if(missing(controlFileSpecies)) stop("Argument 'controlFileSpecies' is missing with no default.")
  if(missing(outPathXml)) stop("Argument 'outPathXml' is missing with no default.")

  ## open new xml
  top <- XML::newXMLDoc()

  speciesData <- XML::newXMLNode("speciesData", doc = top) # open top node speciesData

  ### node 1
  XML::newXMLNode("version", FCversion, parent = speciesData)

  ### node 2
  # loop over lines of controlFile for one xml
  for (i in 1:length(controlFileSpecies$kID)) {
    species <- XML::newXMLNode("species", parent = speciesData)
    XML::newXMLNode("kID", controlFileSpecies$kID[[i]], parent = species)
    XML::newXMLNode("kName", controlFileSpecies$kName[[i]], parent = species)
    XML::newXMLNode("kSName", controlFileSpecies$kSName[[i]], parent = species)
    XML::newXMLNode("kType", controlFileSpecies$kType[[i]], parent = species)
    XML::newXMLNode("kHMax", controlFileSpecies$kHMax[[i]], parent = species)
    XML::newXMLNode("kAMax", controlFileSpecies$kAMax[[i]], parent = species)
    XML::newXMLNode("kDMax", controlFileSpecies$kDMax[[i]], parent = species)
    XML::newXMLNode("kG", controlFileSpecies$kG[[i]], parent = species)
    XML::newXMLNode("kDDMin", controlFileSpecies$kDDMin[[i]], parent = species)
    XML::newXMLNode("kWiTN", controlFileSpecies$kWiTN[[i]], parent = species)
    XML::newXMLNode("kWiTX", controlFileSpecies$kWiTX[[i]], parent = species)
    XML::newXMLNode("kDrTol", controlFileSpecies$kDrTol[[i]], parent = species)
    XML::newXMLNode("kNTol", controlFileSpecies$kNTol[[i]], parent = species)
    XML::newXMLNode("kBrow", controlFileSpecies$kBrow[[i]], parent = species)
    XML::newXMLNode("kLy", controlFileSpecies$kLy[[i]], parent = species)
    XML::newXMLNode("kLa", controlFileSpecies$kLa[[i]], parent = species)
    XML::newXMLNode("kLQ", controlFileSpecies$kLQ[[i]], parent = species)
    XML::newXMLNode("kImmT", controlFileSpecies$kImmT[[i]], parent = species)
    if(FCversion == "4.1") {
      XML::newXMLNode("kHmin", controlFileSpecies$kHmin[[i]], parent = species)
    } else {
      XML::newXMLNode("kRedMax", controlFileSpecies$kRedMax[[i]], parent = species)
    }
    XML::newXMLNode("kWD", controlFileSpecies$kWD[[i]], parent = species)
    species # close node species
  } # end-for loop species-specific parameters
  speciesData # close node speciesData

  ## save xml on device
  cat(XML::saveXML(top, file = paste0(outPathXml, nameSpecFile)))
  print("species.xml created successfully!")

} # end function create_SpeciesFile()

#'  Function make_speciesctrl
#'
#'  Builds the species control table that is passed to [create_speciesxml()].
#'  It can either (A) use a species parameter table that YOU provide - so ForClim
#'  can be run for any region with your own species names, list and parameters
#'  (e.g. Chilean species) - or (B) derive the table from a species xml template
#'  (the parameterized Swiss/European species shipped with the package, or your
#'  own xml).
#' @param pathSpecTemp Char. Path to the species xml's template. Default is NA.
#' If NA is set, the function uses data provided with the package in '/inst/extdata/SpeciesList_SpNaiS.txt'.
#' @param nameSpecTemp Char. Name of the species xml's template. Default is NA.
#' If NA is set, the function uses data provided with the package in '/inst/extdata/SpeciesList_SpNaiS.txt'.
#' @param FCversion Char. Version of ForClim with default "4.0.1".
#' @param speciesTable Optional. A user-supplied species parameter table, either as
#'   a `data.frame`/`tibble` or as a path to a delimited file (csv/tsv/txt). When
#'   supplied it takes precedence over the xml template arguments and lets the user
#'   fully customize the species set (names, list and parameters) for their region.
#'   It must contain one row per species and the parameter columns ForClim expects:
#'   the common columns `kID, kName, kSName, kType, kHMax, kAMax, kDMax, kG, kDDMin,
#'   kWiTN, kWiTX, kDrTol, kNTol, kBrow, kLy, kLa, kLQ, kImmT, kWD` plus `kHmin` for
#'   version 4.1 (or `kRedMax` for 4.0.1). A ready-to-edit template is shipped in
#'   `system.file("extdata", "Species_paramTable_template.csv", package = "forclimeth")`.
#'   Default NULL (use the xml template instead).
#' @return A data frame containing all species specific parameters which should be used as input to
#' the argument 'controlFileSpecies' of the function 'create_speciesxml'.
#' @import xml2 tibble data.table
#' @export
make_speciesctrl <- function(pathSpecTemp = NA,
                             nameSpecTemp = NA,
                             FCversion = "4.0.1",
                             speciesTable = NULL){

  ## ---- Option A: user-supplied species parameter table (fully customizable) ----
  if (!is.null(speciesTable)) {
    if (is.character(speciesTable) && length(speciesTable) == 1L) {
      if (!file.exists(speciesTable)) stop("File given in 'speciesTable' does not exist: ", speciesTable)
      # read every column as character so species ids keep their leading zeros
      # (e.g. "00","01") and numeric values keep their exact written form; these
      # values are written verbatim into the species xml by create_speciesxml().
      tab <- as.data.frame(data.table::fread(speciesTable, colClasses = "character"),
                           stringsAsFactors = FALSE)
    } else if (is.data.frame(speciesTable)) {
      tab <- as.data.frame(speciesTable, stringsAsFactors = FALSE)
    } else {
      stop("'speciesTable' must be a data.frame/tibble or a path to a delimited file (csv/tsv/txt).")
    }
    # required parameter columns depend on the ForClim version
    reqCommon <- c("kID","kName","kSName","kType","kHMax","kAMax","kDMax","kG",
                   "kDDMin","kWiTN","kWiTX","kDrTol","kNTol","kBrow","kLy","kLa",
                   "kLQ","kImmT","kWD")
    required <- c(reqCommon, if (FCversion == "4.1") "kHmin" else "kRedMax")
    missingCols <- setdiff(required, colnames(tab))
    if (length(missingCols) > 0) {
      stop("Your 'speciesTable' is missing required column(s) for ForClim ", FCversion, ": ",
           paste(missingCols, collapse = ", "),
           ".\nExpected columns: ", paste(required, collapse = ", "),
           ".\nSee the template: system.file('extdata', 'Species_paramTable_template.csv', package = 'forclimeth').")
    }
    if (nrow(tab) == 0) stop("'speciesTable' has no rows (no species provided).")
    # keep the columns ForClim needs, in canonical order, as character (matches the
    # xml-template path and is written verbatim into the species xml)
    tab <- tab[, required, drop = FALSE]
    tab[] <- lapply(tab, as.character)
    return(tibble::as_tibble(tab))
  }

  ## ---- Option B: derive the table from a species xml template ------------------
  if(is.na(pathSpecTemp) & is.na(nameSpecTemp)) {
    if(FCversion == "4.1") {
      # read in default species template for version 4.1
      speciesXml <- xml2::read_xml(system.file("extdata", "Species_template_4.1.xml", package = "forclimeth"))
    } else {
      # read in default species template for version 4.0.1
      speciesXml <- xml2::read_xml(system.file("extdata", "Species_template.xml", package = "forclimeth"))
    }
    # throw warning message
    warning("Arguments 'pathSpecTemp' and 'nameSpecTemp' are missing. You will use default species data
                coming along with this package
                (see '/inst/extdata/SpeciesList_SpNaiS.xml').
                If you want to use other data than this default,
                please enter the path and file name to your desired species xml file.")
  } else {
    ## read in individual species template
    speciesXml <- xml2::read_xml(paste0(pathSpecTemp, nameSpecTemp))
  }

  # extract values from nodes in xml automatically
  # counters for loop (cols and rows)
  speciesCount <- xml2::xml_name(xml2::xml_find_all(speciesXml, ".//species")) # counter for number species
  kNodes <- base::unique(xml2::xml_name(xml2::xml_children(xml2::xml_children(speciesXml)))) # gibt den Namen aller nodes distinct je species
  # create empty result data frame
  ctrlFl.Spec <- tibble::tibble(matrix(ncol = length(kNodes), nrow = length(speciesCount)))
  # For every species, take common parameters (cols) and fill in parameter values (rows)
  for (i in 1:length(kNodes)) {
    ctrlFl.Spec[i] <- xml2::xml_text(xml2::xml_find_all(speciesXml, paste0(".//", kNodes[i])))
  }
  # assign column headers
  colnames(ctrlFl.Spec) <- kNodes

  # output of function
  return(ctrlFl.Spec)

} # end make_speciesctrl
