#' Function create_setupxml
#'
#' It writes the setup xml file on your device. As a default scenario we provide a virtual forest site in Switzerland
#' called 'dry-submontane'. You will find this site name as default in several functions of the
#' 'make_namectrl'- family.
#' @param outPathXml Char. Working directory into which your setup xml should be located with no default.
#' @param controlFileSetup Tibble. Data frame containing all parameters for setup xml.
#' @param FCversion Char. ForClim version with default "4.0.1", please change it.
#' You should use 'make_setupctrl' to produce it.
#' @return No return because function writes the setup xml onto your device.
#' @import XML
#' @export
create_setupxml <- function(outPathXml, controlFileSetup, FCversion = "4.0.1"){

  # throw error message
  if(missing(controlFileSetup)) stop("Argument 'controlFileSetup' is missing with no default.")
  if(missing(outPathXml)) stop("Argument 'outPathXml' is missing with no default.")

  # loop over lines of controlFileSetup for one setup.xml per scenario
  for (i in 1:length(controlFileSetup$FCversion)) {
    ## open new xml
    top <- XML::newXMLDoc()

    configData <- XML::newXMLNode("configData", doc = top) # open top node configData

    ### node 1
    XML::newXMLNode("version", controlFileSetup$FCversion[[i]], parent = configData)
    ### node 2
    sitePar <- XML::newXMLNode("siteParam", parent = configData)
    XML::newXMLNode("name", controlFileSetup$nameSitePar[[i]], parent = sitePar)
    XML::newXMLNode("path", controlFileSetup$pathSitePar[[i]], parent = sitePar)
    sitePar
    ### node 3
    specPar <- XML::newXMLNode("speciesParam", parent = configData)
    XML::newXMLNode("name", controlFileSetup$nameSpecPar[[i]], parent = specPar)
    XML::newXMLNode("path", controlFileSetup$pathSpecPar[[i]], parent = specPar)
    specPar
    ### node 4
    climateParam <- XML::newXMLNode("climateParam", parent = configData)
    XML::newXMLNode("isCC", controlFileSetup$isCC[[i]], parent = climateParam)
    XML::newXMLNode("name", controlFileSetup$nameClimPar[[i]], parent = climateParam)
    XML::newXMLNode("path", controlFileSetup$pathClimPar[[i]], parent = climateParam)
    climateParam
    ### node 5
    snowParam <- XML::newXMLNode("snowParam", parent = configData)
    XML::newXMLNode("isSnowModule", controlFileSetup$isSnow[[i]], parent = snowParam)
    snowParam
    ### node 6
    modelStructure <- XML::newXMLNode("modelStructure", parent = configData)
    XML::newXMLNode("variant", controlFileSetup$modelVar[[i]], parent = modelStructure)
    modelStructure
    ### node 8
    weatherParam <- XML::newXMLNode("weatherParam", parent = configData)
    XML::newXMLNode("isWeatherInput", controlFileSetup$isWeather[[i]], parent = weatherParam)
    XML::newXMLNode("name", controlFileSetup$nameWeatherPar[[i]], parent = weatherParam)
    XML::newXMLNode("path", controlFileSetup$pathWeatherPar[[i]], parent = weatherParam)
    weatherParam
    ### node 9
    managementParam <- XML::newXMLNode("managementParam", parent = configData)
    XML::newXMLNode("isHarvest", controlFileSetup$isHarvest[[i]], parent = managementParam)
    XML::newXMLNode("name", controlFileSetup$nameHarPar[[i]], parent = managementParam)
    XML::newXMLNode("path", controlFileSetup$pathHarPar[[i]], parent = managementParam)
    managementParam
    ### node 10
    states <- XML::newXMLNode("states", parent = configData)
    XML::newXMLNode("name", controlFileSetup$nameStates[[i]], parent = states)
    XML::newXMLNode("nameOut", controlFileSetup$nameOutStates[[i]], parent = states)
    XML::newXMLNode("path", controlFileSetup$pathStates[[i]], parent = states)
    XML::newXMLNode("standDataIn", controlFileSetup$isStandDataIn[[i]], parent = states)
    XML::newXMLNode("stateIn", controlFileSetup$isStateIn[[i]], parent = states)
    XML::newXMLNode("stateOut", controlFileSetup$isStateOut[[i]], parent = states)
    XML::newXMLNode("yearStateOut", controlFileSetup$yearStateOut[[i]], parent = states)
    states
    ### node 11
    results <- XML::newXMLNode("results", parent = configData)
    XML::newXMLNode("name", controlFileSetup$nameResults[[i]], parent = results)
    XML::newXMLNode("path", controlFileSetup$pathResults[[i]], parent = results)
    XML::newXMLNode("cohortOut", controlFileSetup$cohortOut[[i]], parent = results)
    XML::newXMLNode("logDIncOut", controlFileSetup$logDIncOut[[i]], parent = results)
    XML::newXMLNode("limFactOut", controlFileSetup$limFactOut[[i]], parent = results)
    XML::newXMLNode("cohortsSQLiteOut", controlFileSetup$cohortsSQLiteOut[[i]], parent = results)
    results
    ### node 12
    simulation <- XML::newXMLNode("simulation", parent = configData)
    XML::newXMLNode("name", controlFileSetup$simName[[i]], parent = simulation)
    XML::newXMLNode("initTime", controlFileSetup$initTime[[i]], parent = simulation)
    XML::newXMLNode("endTime", controlFileSetup$endTime[[i]], parent = simulation)
    XML::newXMLNode("runNumber", controlFileSetup$runNumber[[i]], parent = simulation)
    XML::newXMLNode("viewStep", controlFileSetup$viewStep[[i]], parent = simulation)
    XML::newXMLNode("viewStepSQL", controlFileSetup$viewStepSql[[i]], parent = simulation)
    XML::newXMLNode("startOutput", controlFileSetup$startOutput[[i]], parent = simulation)
    XML::newXMLNode("seedValue", controlFileSetup$seedValue[[i]], parent = simulation)
    if(FCversion == "4.1") {
      XML::newXMLNode("RS", controlFileSetup$RS[[i]], parent = simulation)
    }
    simulation
    ### node 13
    output <- XML::newXMLNode("output", parent = configData)
    XML::newXMLNode("disable", controlFileSetup$modOutputConsole[[i]], parent = output)
    output
    ### node 14
    specList <- controlFileSetup$actualSpec$data[[i]][[1]]
    for (j in 1:length(specList)) {
      actualSpecies <- XML::newXMLNode("actualSpecies", parent = configData)
      XML::newXMLNode("kID", specList[j], parent = actualSpecies)
      actualSpecies
    }
    configData # close node configData

    ## save xml on device
    cat(XML::saveXML(top, file = paste0(outPathXml, "/ForClimSetup_" , controlFileSetup$simName[[i]],".xml")))
    print("setup xml created successfully!")
  }
} # end create_setupxml()


#' Function make_setupctrl
#'
#' The function creates a control file containing all parameters needed by
#' the function 'create_setupxml'. It therefore takes all parameters required by the setup xml used in ForClim v4.0.1 as arguments.
#' For a detailed parameter description see ForClim's Documentation and User's Guide.
#' @param FCversion Char. ForClim version with default "4.0.1", please change it.
#' @param nameSitePar Char. Name of site xml with default "Site_dry-submontane.xml".
#' @param pathSitePar Char. Path to site XML with default "../../Data/Sites/".
#' @param nameSpecPar Char. Name of species XML with default "Species_ForClim_v401.xml",
#' @param pathSpecPar Char. Path to species XML with default "../../Data/Species/".
#' @param isCC Char. Switch on/off climate change sub model with default "False".
#' @param nameClimPar Char. Name of file for a climate change scenario with default "nameHere.xml".
#' @param pathClimPar Char. Path to file for a climate change scenario with default "../../Data/Climate/".
#' @param isSnow Char. Switch on/off for snow-module with default "True".
#' @param modelVar Char. Model variant, default to "12".
#' @param isWeather Char. Switch on/off for simulation with time series of weather with default "False".
#' @param nameWeatherPar Char. Name of weather XML with default "nameHere.xml".
#' @param pathWeatherPar Char. Path to weather XML with default "../../Data/Weather/".
#' @param isHarvest Char. Switch on/off management module with default "False".
#' @param nameHarPar Char. Name management xml with default "Management_ktype08_dry-submontane_default.xml".
#' @param pathHarPar Char. Path to management XML with default "../../Data/Management/".
#' @param nameStates Char. Name of state XML to be read in with default "nameHere.xml".
#' @param nameOutStates Char. Name state XML to be written with default "nameOutHere.xml".
#' @param pathStates Char. Path to state XML with default "../../Data/States/".
#' @param isStandDataIn Char. Switch on/off to start simulation from a specific stand with default "False".
#' @param isStateIn Char. Switch on/off to read data specifying a forest structure via state xml. Default is "False".
#' @param isStateOut Char. Switch on/off write state at the end of the simulation run with default "False".
#' @param yearStateOut Int. User-specified simulation time step
#' of when state xml should be written but only if 'isStateOut == True'. A vector of years can be passed, too.
#' @param nameResults Char. Name of destination folder in 'yourForClimProject/Results'.
#' String should contain information with site name, which is by default "dry-submontane".
#' @param pathResults Char. Path to result files with default "Results/",
#' @param cohortOut Char. Writes text file with model output. With default "False".
#' @param logDIncOut Char. Writes text file with model output. With default "False".
#' @param limFactOut Char. Writes text file with model output. With default "True".
#' @param cohortsSQLiteOut Char. Switch on/off write Cohort.db with default "True".
#' @param simName Char. Name of folder in 'yourForClimProject/Results/simName' with default "dry-submontane_reference".
#' It should contain information about scenario your setting, e.g., "dry-submontane_kType08_intCyc30_targetDbh60_resBa50"
#' if you switched the management submodel to 'on' and applied plentering with an cycle length of 30 yr., a target diamter of 60 cm,
#' and a remaining basal area of 50 m2/ha. This will help when reading in the cohort database using the function 'read_forclimdb'.
#' @param initTime Int. Start time of the simulation with no default.
#' @param endTime Int. End time of the simulation with no default.
#' @param runNumber Int. Number of patches with default 200.
#' @param viewStep Int. Temporal resolution of model output with default 1.
#' @param viewStepSql Int. Temporal resolution of model output in cohort.db' with default 1.
#' @param startOutput Int. First year of model output with default 0.
#' @param seedValue Int. Seed for random generator with default 1.
#' @param modOutputConsole Char. Switch on/off to show model ouput on ForClim-console with default "True".
#' Note: It does not work for the R-console. This needs to be set via the function 'run_forclim'.
#' @param actualSpec Atomic vector of char. Options to 'actualSpecies'. By default 'all'.
#' E.g., set "all" to allow ForClim to simulate all species listed in species xml.
#' Else pass a vector containing desired species Id's, e.g., type c("00", "02")
#' to consider only Picea abies and Abies alba in your simulation.
#' Please, find all IDs in species xml.
#' @param RS Char. RS tag for ForClim version 4.1 which is connected to isWeather. It enables random sampling of the weather timeseries (see Weather.cs). In rforclim4.1dm this is always forced to "True".
#' @return It returns a data frame that should be assigned to the argument 'controlFileSetup'
#' of the function 'create_setupxml'.
#' @import tibble tidyr
#' @export
make_setupctrl <- function(FCversion = "4.0.1",
                           nameSitePar = "Site_dry-submontane.xml",
                           pathSitePar = "../../Data/Sites/",
                           nameSpecPar = "Species_ForClim_v401.xml",
                           pathSpecPar = "../../Data/Species/",
                           isCC = "False",
                           nameClimPar = "nameHere.xml",
                           pathClimPar = "../../Data/Climate/",
                           isSnow = "True",
                           modelVar = "12",
                           isWeather = "False",
                           nameWeatherPar = "nameHere.xml",
                           pathWeatherPar = "../../Data/Weather/",
                           isHarvest = "False",
                           nameHarPar = "Management_ktype08_dry-submontane_default.xml",
                           pathHarPar = "../../Data/Management/",
                           nameStates = "nameHere.xml",
                           nameOutStates = "nameOutHere.xml",
                           pathStates = "../../Data/States/",
                           isStandDataIn = "False",
                           isStateIn = "False",
                           isStateOut = "False",
                           yearStateOut = NA,
                           nameResults = "ref",
                           pathResults = "../../Results/",
                           cohortOut = "False",
                           logDIncOut = "False",
                           limFactOut = "True",
                           cohortsSQLiteOut = "True",
                           simName = "dry-submontane_reference",
                           initTime,
                           endTime,
                           runNumber = 200,
                           viewStep = 1,
                           viewStepSql = 1,
                           startOutput = 0,
                           seedValue = 1,
                           modOutputConsole = "False",
                           actualSpec = "all",
                           RS = "True"){

  # throw error message and warning
  if(missing(initTime)) stop("Argument 'initTime' is missing with no default.")
  if(missing(endTime)) stop("Argument 'endTime' is missing with no default value.")
  # RS must always be True in this build (random sampling of the weather
  # timeseries is required, see Weather.cs). Coerce any other value.
  if (!identical(RS, "True")) {
    message("Argument 'RS' is forced to 'True' in rforclim4.1dm (random weather sampling is always enabled).")
    RS <- "True"
  }
  warning("Beware: This function uses many default values. Please check them
    carefully before you write the 'setup.xml'. If parameter values are passed
    that do not belong to your simulation setting,
            you will get weird results!")
  if(isWeather=="True" && FCversion == "4.0.1") stop("You cannot simulate with version 4.0.1 with weather timeseries activated.

                                                     You need to switch to 4.1")

  warning("If you select version 4.1 please make sure to have at least 30 years of climate data prior to the iniTime of your simulations!
          If not, ForClim 4.1 will use the random resampling of the provided weather timeseries when create_weather() is being called")


  # handling for no visible binding for global variable

  # Which species should be simulated?
  # Create tibble containing data required for node <actualSpecies>
  # Use either "all" species
  if (actualSpec == "all"){
    actualSpecList <- tibble::tibble(actualSpecies = c("00", "01", "02", "03", "04", "05", "06", "07", "08", "09",
                                                       "10", "11", "12", "13", "14", "15", "16", "17", "18", "19",
                                                       "20", "21", "22", "23", "24", "25", "26", "27", "28", "29"))
    # ... or a specific species list
  } else {
    actualSpecList <- tibble::tibble(actualSpecies = actualSpec)
  }
  actualSpecList <- tidyr::nest(actualSpecList)

  # create tibble-like data frame
  controlFile.setup <- tibble::tibble(FCversion = FCversion,
                                      nameSitePar = nameSitePar,
                                      pathSitePar = pathSitePar,
                                      nameSpecPar = nameSpecPar,
                                      pathSpecPar = pathSpecPar,
                                      isCC = isCC,
                                      nameClimPar = nameClimPar,
                                      pathClimPar = pathClimPar,
                                      isSnow = isSnow,
                                      modelVar = modelVar,
                                      isWeather = isWeather,
                                      nameWeatherPar = nameWeatherPar,
                                      pathWeatherPar = pathWeatherPar,
                                      isHarvest = isHarvest,
                                      nameHarPar = nameHarPar,
                                      pathHarPar = pathHarPar,
                                      nameStates = nameStates,
                                      nameOutStates = nameOutStates,
                                      pathStates = pathStates,
                                      isStandDataIn = isStandDataIn,
                                      isStateIn = isStateIn,
                                      isStateOut = isStateOut,
                                      yearStateOut = yearStateOut,
                                      nameResults = nameResults,
                                      pathResults = pathResults,
                                      cohortOut = cohortOut,
                                      logDIncOut = logDIncOut,
                                      limFactOut = limFactOut,
                                      cohortsSQLiteOut = cohortsSQLiteOut,
                                      simName = simName,
                                      initTime = initTime,
                                      endTime = endTime,
                                      runNumber = runNumber,
                                      viewStep = viewStep,
                                      viewStepSql = viewStepSql,
                                      startOutput = startOutput,
                                      seedValue = seedValue,
                                      modOutputConsole = modOutputConsole,
                                      actualSpec = actualSpecList,
                                      RS = RS
  )


  # Add the conditional parameters
  if (FCversion == "4.1") {
    controlFile.setup <- controlFile.setup
  } else {
    controlFile.setup <- controlFile.setup %>% dplyr::select(-RS)
  }

  # output of the function
  return(controlFile.setup)

} # end make_setupctrl()
