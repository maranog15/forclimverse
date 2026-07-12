#' Function create_statesxml.ibm
#'
#' This function creates a state xml file containing only one tree per cohort.
#' @param outPathXml Char. Name of destination folder. No default.
#' @param outNameXml Char. Name of state xml. Default is 'States.xml'
#' @param controlFileStates Tibble. Provide a data frame containing the following columns:
#' 1. Species: Latin species name as charcter string. Please see package folder'/inst/extdata/SpeciesList_SpNaiS.txt' to see which species
#' are enabled by ForClim and for further details.
#' 2. speciesID: ForClim's species id as character string. Please see package folder'/inst/extdata/SpeciesList_SpNaiS.txt'to see which species
#' are enabled by ForClim and for further details.
#' 3. DBH: num. Diameter at breast height in cm.
#' 4. HeightObs: num. Observed tree height in m. Not obligatory for ForClim and if observations are not available please set column to 'NA'.
#' If HeightObs = NA, the model internal allometric relationships are applied.
#' 5. Height: num. Height of a tree in m with default 0.
#' 6. SlowGrowYrs: int. Counter of dry years with default count 0.
#' 7. patchNumber.init: int. Number of patches that should be initialized. Start with 0 and count up to
#' runNumber, which is a ForClim parameter in setup xml.
#' @param heightObs Boolean. If 'FALSE' tree height 'H' will be set to 0, and thus,
#' ForClim will use the internal DBH-H relationship per species. Default is 'FALSE'.
#' @param FCversion Char. Version of ForClim's binary. Default is version 4.0.1. Do not change it.
#' @param runId Int. Number of patches to be simulated. Value should be the same as in setup xml.
#' Default are 200 patches.
#' @return No variable will be returned. Function writes the states xml onto your device.
#' @import XML tibble readr dplyr
#' @importFrom magrittr %>%
#' @export
create_statesxml.ibm <- function(outPathXml,
                                 outNameXml = "States.xml",
                                 controlFileStates,
                                 heightObs = FALSE, FCversion = '4.0.1', runId = 200){
  ## throw error message
  if(missing(outPathXml)) stop("Argument 'outPathXml' is missing with no default value.")
  if(missing(controlFileStates)) stop("Argument 'controlFileStates' is missing with no default value.")
  #if(missing(FCversion)) stop("Argument 'FCversion' is missing with no default value.")
  # handling undefined global variables
  DBH <- Height <- HeightObs <- SlowGrowYrs <- Species <- patchNumber.init <- speciesID <- NULL
  # loop over lines of controlFileScc for one xml per scenario
  ## open new xml
  top <- XML::newXMLDoc()

  plantState <- XML::newXMLNode("plantState", doc = top) # open top node

  ### node 1
  XML::newXMLNode("version", FCversion, parent = plantState) #FCversion "4.0.1"
  ### node 2
  runNumber.patch <- 0:(runId - 1)
  for (k in runNumber.patch) {
    # select all trees assigned to the kth patch
    run.ID <- controlFileStates %>%
      dplyr::filter(patchNumber.init == k+1) %>%
      dplyr::select(patchNumber.init)

    modelRun <- XML::newXMLNode("modelRun", attrs = c(runID = (run.ID$patchNumber.init[1]-1)), parent = plantState)

    XML::newXMLNode("LAI", 0, parent = modelRun)

    # loop over species
    speciesNames <- controlFileStates %>%
      dplyr::filter(patchNumber.init == k+1) %>%
      dplyr::select(Species, speciesID) %>%
      dplyr::distinct()
    for (j in speciesNames$Species) {

      speciesId <- controlFileStates %>%
        dplyr::filter(Species == j) %>%
        dplyr::select(speciesID) %>%
        dplyr::distinct(speciesID)

      species <- XML::newXMLNode("species",
                                 attrs = c(speciesID = speciesId$speciesID[1],
                                           speciesName = j),
                                 parent = modelRun)
      # loop over trees
      fillCohortNode <- controlFileStates %>%
        dplyr::select(Species, DBH, patchNumber.init, HeightObs, Height, SlowGrowYrs) %>%
        dplyr::filter(Species == j
                      & patchNumber.init == run.ID$patchNumber.init[1])
      fillCohortNode$Count <- rep(1, times = length(fillCohortNode$DBH))

      for (i in 1:length(fillCohortNode$DBH)) {
        cohort <- XML::newXMLNode("cohort", parent=species)
        XML::newXMLNode("D",
                        fillCohortNode$DBH[i],
                        parent = cohort)
        if(heightObs==FALSE) {
          XML::newXMLNode("H",
                          fillCohortNode$Height[i],
                          parent = cohort)
        } else {
          fillCohortNode$HeightObs <- round(fillCohortNode$HeightObs, digits = 2)
          XML::newXMLNode("H",
                          fillCohortNode$HeightObs[i],
                          parent = cohort)
        }

        XML::newXMLNode("Trs",
                        fillCohortNode$Count[i],
                        parent = cohort)
        XML::newXMLNode("SGr",
                        fillCohortNode$SlowGrowYrs[i],
                        parent = cohort)
        cohort
      } #  end loop cohort
      species # close note
    } # end loop species
    modelRun # close node
    #print(paste0("Node for modelRun ", k, " succefully created. Only ", runNumber-k, " left." ))
  } # end loop modelRun
  plantState # close node plantState

  ## save xml on device
  cat(XML::saveXML(top, file = paste0(outPathXml,outNameXml)))
  print("States.xml created successfully!")

}



#' Create State Control File for ForClim Simulations
#'
#' Creates a data frame to be used as the state control file for ForClim simulations,
#' based on inventory data and specified simulation parameters.
#'
#' @param kForestArea Numeric value specifying the forest area in square meters. Required.
#' @param kSimArea Numeric value specifying the simulation area in hectares. Defaults to 10.
#' @param kPatchSize Numeric value specifying the patch size in square meters. Defaults to 500.
#' @param data Tibble containing the inventory data of a single site with columns
#' "species" (Latin name), "dbh" (stem diameter in cm), and "h" (height in m, optional. when h is not available set NA). Required.
#' @param seed Integer value specifying the seed to randomly assigning the patch number. Default to 1.
#' @param FCversion Character string specifying the version of ForClim. Default to "4.0.1". Set "4.1" otherwise.
#'
#' @return A tibble containing tree information for initialization in ForClim simulations,
#' including species ID, diameter at breast height (DBH in cm), observed height (HeightObs in m), and patch number (kRunId).
#'   * Species: Tree species.
#'   * speciesID: Species ID.
#'   * kSName: Scientific name of the species.
#'   * DBH: Numeric. DBH in cm.
#'   * HeightObs: Numberic. Measured tree height optionally in meter. Set to NA by default.
#'   * Height: Numeric. Initial height in meter. Set to 0 if not needed
#'   * SlowGrowYrs: Integer. Number of slow growth years. Set to 0 by default
#'   * patchNumber.init: Integer. Number of patch assigned to a tree. E.g., set to 1:200 when kRunId=200.

#' @importFrom magrittr %>%
#' @import tibble dplyr readr
#'
#' @examples
#' # Example usage:
#' # df_inv <- readr::read_csv(system.file("extdata", "df_inventory.csv", package = "forclimeth"))
#' # control_file <- make_statectrl.inv(kForestArea = 10000, data = df_inv, FCversion = '4.0.1')
#' @export
make_statectrl.inv <- function(kForestArea, kSimArea = 10, kPatchSize = 500, seed = 1, FCversion = '4.0.1', data) {

  # handling undefined global variables
  rowId <- kName <- `.` <- patchNumber.init <- speciesID <- Species <- kSName <- DBH <- HeightObs <- Height <- SlowGrowYrs <- NULL

  # Check for missing arguments
  if (missing(kForestArea)) stop("Argument 'kForestArea' is missing.")
  if (missing(data)) stop("Argument 'data' is missing.")
  if (missing(FCversion)) stop("Argument 'FCversion' is missing. Set one of '4.0.1' or '4.1'.")

  # Calculate number of runs and inventory splits
  kRunId <- round(kSimArea * 10000 / kPatchSize)
  noInvSplits <- round(kForestArea / kPatchSize, digits = 0)

  # Scale inventory and repeat based on simulation area
  noRep <- round(kRunId / noInvSplits, digits = 0)
  datatemp <- tibble::tibble()
  for (i in 1:noRep) {
    datatemp <- dplyr::bind_rows(datatemp, data)
  }
  # add row number as ID
  datatemp2 <- datatemp %>%
    dplyr::mutate(rowId = 1: nrow(datatemp))
  # specify sample size per patch (stand density)
  samplesize <- nrow(datatemp2) / kRunId
  # create output dataframe
  dataInit <- tibble::tibble()
  # set seed for reproduceability
  set.seed(seed)
  for(i in 1:kRunId) {
    # sample trees randomly from inventory and assign a runID
    sampleTrees <- datatemp2 %>%
      dplyr::sample_n(samplesize) %>%
      dplyr::mutate(patchNumber.init = i)
    # delete these trees from original tree list (mimic sampling without replacement)
    datatemp2 <- datatemp2 %>%
      dplyr::filter(!rowId %in% sampleTrees$rowId)
    # add trees to list with runIDs assigned
    dataInit <- dplyr::bind_rows(dataInit, sampleTrees)

  }
  # assign last trees that weren't sampled to a random plot
  if (nrow(datatemp2) > 0) {
    datatemp2$patchNumber.init <- sample.int(kRunId, length(datatemp2$dbh), replace = TRUE)
    dataInit <- dplyr::bind_rows(dataInit, datatemp2)
  }

  # Check minimum tree density
  if (length(dataInit$dbh) / kSimArea < 150) {
    warning("Less than 150 trees per hectare. Stand index estimation using Weibull may be unreliable.")
  }

  # Get actual species and link to ForClim IDs
  actualSpecies <- unique(dataInit$species)

  if(FCversion == "4.1") { # todo change this condition
    # read in default species template for version 4.1
    speciesXml <- xml2::read_xml(system.file("extdata", "Species_template_4.1.xml", package = "forclimeth"))
  } else {
    # read in default species template for version 4.0.1
    speciesXml <- xml2::read_xml(system.file("extdata", "Species_template.xml", package = "forclimeth"))
  }

  speciesFC <- tibble::tibble(kName = xml2::xml_text(xml2::xml_find_all(speciesXml, ".//kName")),
                              kSName = xml2::xml_text(xml2::xml_find_all(speciesXml, ".//kSName")),
                              kID = xml2::xml_text(xml2::xml_find_all(speciesXml, ".//kID")))
  speciesList <- speciesFC %>%
    dplyr::filter(kName %in% actualSpecies)
  # Warn if missing species in ForClim
  if (length(actualSpecies) != length(speciesList$kName)) {
    warning("Inventoried species not all simulated by ForClim.
            Check spelling and parameterized species: call make_speciesctrl().")
  }

  # Prepare data for state control file
  controlFileStates <- dataInit %>%
    dplyr::rename(kName = "species") %>%
    dplyr::left_join(., speciesList, by = "kName") %>%
    dplyr::rename(Species = "kName", speciesID = "kID", DBH = "dbh", HeightObs = "h") %>%
    dplyr::mutate(SlowGrowYrs = 0, Height = 0,
                  # correction of run id
                  patchNumber.init = patchNumber.init) %>%
    dplyr::select(Species, speciesID, kSName, DBH, HeightObs, Height, SlowGrowYrs, patchNumber.init)


  # Return the control file
  return(controlFileStates)
}

