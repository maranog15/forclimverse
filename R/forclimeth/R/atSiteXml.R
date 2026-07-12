#' Function create_sitexml
#'
#' This function writes the site xml file on your device.
#' @param outPathXml Char. Directory into which the site xml should be written with
#' default '/Data/Sites/'.
#' @param controlFileSite Tibble. A data frame containing all parameters for site xml.
#' @param FCversion = "4.0.1" or "4.1", ForClim version, please choose one
#' Use 'makeCtrlFl_setup' to produce it.
#' @return No variable will be returned since the function writes the site xml on device.
#' @import XML
#' @export
create_sitexml <- function(outPathXml, controlFileSite, FCversion="4.0.1"){
  ## throw error message
  if(missing(controlFileSite)) stop("Argument 'controlFileSite' is missing with no default value. Use 'makeCtrlFl_site' to create it!")
  if(missing(outPathXml)) stop("Argument 'outPathXml' is missing with no default value.")
  if(missing(FCversion)) stop("Argument 'FCversion' is missing, the package will be using the 4.0.1 as default version.")

  # loop over lines of controlFileSite for one xml per scenario
  for (i in 1:nrow(controlFileSite)) {
    ## open new xml
    top <- XML::newXMLDoc()

    siteData <- XML::newXMLNode("siteData", doc = top) # open top node siteData

    ### node 1
    XML::newXMLNode("version", FCversion, parent = siteData)
    ### node 2
    general <- XML::newXMLNode("general", parent = siteData)
    XML::newXMLNode("kPatchSize", controlFileSite$kPatchSize[[i]], parent = general)
    XML::newXMLNode("kDistP", controlFileSite$kDistP[[i]], parent = general)
    general # close node general
    ### node 3
    water <- XML::newXMLNode("water", parent = siteData)
    if(FCversion == "4.1") {
      XML::newXMLNode("kBSmin", controlFileSite$kBSmin[[i]], parent = water)
      XML::newXMLNode("kBSmean", controlFileSite$kBSmean[[i]], parent = water)
      XML::newXMLNode("kG", controlFileSite$kG[[i]], parent = water)
      XML::newXMLNode("kDrTh", controlFileSite$kDrTh[[i]], parent = water)
    } else {
      XML::newXMLNode("kBS", controlFileSite$kBS[[i]], parent = water)
    }
    XML::newXMLNode("kCw", controlFileSite$kCw[[i]], parent = water)
    XML::newXMLNode("kIcpt", controlFileSite$kIcpt[[i]], parent = water)
    XML::newXMLNode("kLat", controlFileSite$kLat[[i]], parent = water)
    XML::newXMLNode("kSlAsp", controlFileSite$kSlAsp[[i]], parent = water)
    water # close node water
    ### node 4
    plant <- XML::newXMLNode("plant", parent = siteData)
    XML::newXMLNode("kBrPr", controlFileSite$kBrPr[[i]], parent = plant)
    XML::newXMLNode("kEstP", controlFileSite$kEstP[[i]], parent = plant)
    XML::newXMLNode("kEstDens", controlFileSite$kEstDens[[i]], parent = plant)
    XML::newXMLNode("kTrMax", controlFileSite$kTrMax[[i]], parent = plant)
    XML::newXMLNode("kTreeCohort", controlFileSite$kTreeCohort[[i]], parent = plant)
    XML::newXMLNode("kInitDBH", controlFileSite$kInitDBH[[i]], parent = plant)
    XML::newXMLNode("kInitDBHSd", controlFileSite$kInitDBHSd[[i]], parent = plant)
    XML::newXMLNode("kInitDBHMin", controlFileSite$kInitDBHMin[[i]], parent = plant)
    XML::newXMLNode("kDBHDiffMax", controlFileSite$kDBHDiffMax[[i]], parent = plant)
    XML::newXMLNode("kLAtt", controlFileSite$kLAtt[[i]], parent = plant)
    XML::newXMLNode("kAlpha", controlFileSite$kAlpha[[i]], parent = plant)
    XML::newXMLNode("kDeathP", controlFileSite$kDeathP[[i]], parent = plant)
    XML::newXMLNode("kMinRelInc", controlFileSite$kMinRelInc[[i]], parent = plant)
    XML::newXMLNode("kMinAbsInc", controlFileSite$kMinAbsInc[[i]], parent = plant)
    XML::newXMLNode("kSGrT", controlFileSite$kSGrT[[i]], parent = plant)
    XML::newXMLNode("kSlowGrP", controlFileSite$kSlowGrP[[i]], parent = plant)
    XML::newXMLNode("kAshFree", controlFileSite$kAshFree[[i]], parent = plant)
    XML::newXMLNode("kRSR", controlFileSite$kRSR[[i]], parent = plant)
    XML::newXMLNode("kConv", controlFileSite$kConv[[i]], parent = plant)
    XML::newXMLNode("kDTT", controlFileSite$kDTT[[i]], parent = plant)
    if(FCversion == "4.1") {
      XML::newXMLNode("kIncitProb", controlFileSite$kIncitProb[[i]], parent = plant)
      XML::newXMLNode("kREWsp", controlFileSite$kREWsp[[i]], parent = plant)
      XML::newXMLNode("kREWfl", controlFileSite$kREWfl[[i]], parent = plant)
    }
    XML::newXMLNode("uWiT", controlFileSite$uWiT[[i]], parent = plant)
    XML::newXMLNode("uDrAn", controlFileSite$uDrAn[[i]], parent = plant)
    XML::newXMLNode("uDrSe", controlFileSite$uDrSe[[i]], parent = plant)
    XML::newXMLNode("uDDAn", controlFileSite$uDDAn[[i]], parent = plant)
    XML::newXMLNode("uDDSe", controlFileSite$uDDSe[[i]], parent = plant)
    plant # close node plant
    ### node 5
    soil <- XML::newXMLNode("soil", parent = siteData)
    XML::newXMLNode("kAvN", controlFileSite$kAvN[[i]], parent = soil)
    XML::newXMLNode("kLossW", controlFileSite$kLossW[[i]], parent = soil)
    XML::newXMLNode("kLossT", controlFileSite$kLossT[[i]], parent = soil)
    XML::newXMLNode("kNC", controlFileSite$kNC[[i]], parent = soil)
    soil # close node soil
    ### node 6
    for (j in 1:13) {
      weather <- XML::newXMLNode("weather", parent = siteData)
      XML::newXMLNode("ID", controlFileSite$weatherPar$data[[i]][[1]][[j]], parent = weather)
      XML::newXMLNode("name", controlFileSite$weatherPar$data[[i]][[2]][[j]], parent = weather)
      XML::newXMLNode("mT", controlFileSite$weatherPar$data[[i]][[3]][[j]], parent = weather)
      XML::newXMLNode("sdT", controlFileSite$weatherPar$data[[i]][[4]][[j]], parent = weather)
      XML::newXMLNode("mP", controlFileSite$weatherPar$data[[i]][[5]][[j]], parent = weather)
      XML::newXMLNode("sdP", controlFileSite$weatherPar$data[[i]][[6]][[j]], parent = weather)
      XML::newXMLNode("rTP", controlFileSite$weatherPar$data[[i]][[7]][[j]], parent = weather)
      weather
    }
    siteData # close node siteData

    ## save xml on device
    cat(XML::saveXML(top, file = paste0(outPathXml, controlFileSite$nameSitePar[[i]])))
    print("site.xml created successfully!")
  }
} # end create_sitexml()


#' Function make_sitectrl
#'
#' It creates a control file of all parameters needed in the function 'create_sitexml'.
#' It takes all parameters required by the site xml used in ForClim v.4.0.1 as arguments.
#' For a detailed parameter description see ForClim's Documentation and user's guide.
#' @param siteName Char. Site name with default "dry-submontane".
#' @param nameSitePar Char. Name of site XML "Site_dry-submontane.xml".
#' @param FCversion Char. ForClim version, please choose either "4.0.1" or "4.1".
#' @param kPatchSize Num. Size of a forest patch which can range between 400 m2 - 1000 m2.
#' Default is 500.
#' @param kDistP Num. Disturbance probability with default 0.0.
#' @param kBSmin Num. minimum  Bucket size in cm. Only used if FCversion is "4.1".
#' @param kBSmean Num. mean Bucket size in cm. Only used if FCversion is "4.1".
#' @param kBS Num. Bucket size in cm. Only used if FCversion is "4.0.1".
#' @param kG Num. Critical threshold of Evapotranspiration over Demand. Set to defaul to 0.9
#' @param kDrTh Num. Plant drought tolerance threshold. Set to default to 0.2
#' @param kCw Num. Maximum evaporation rate with default 12.
#' @param kIcpt Num. Fraction of intercepted water -precipitation and snow with default 0.3.
#' @param kLat Num. Geographical latitude with default 46.76, which is ca. the center of Switzerland.
#' @param kSlAsp Num. Slope and aspect correction factor with default 0.0.
#' Please, use function 'calc_kSlAsp' to derive it.
#' @param kBrPr Int. Percentage of browsing pressure with default 20%.
#' @param kEstP Num. Probability for establishment with default 0.1.
#' @param kEstDens Num. Maximum sapling establishment rate, which is only used in  model variants 1 to 4.
#' The default is 0.006.
#' @param kTrMax Num. Maximum tree number, which is only in model variants 11 to 14.
#' The default is 30000.0.
#' @param kTreeCohort Int. Maximum number of trees established in the same cohort with default 50.
#' @param kInitDBH Num. Initial  dbh of saplings with default of 1.27 cm.
#' @param kInitDBHMin Num. Absolute minimum kInitDBH in cm with default 0.5.
#' @param kInitDBHSd Num. Standard deviation of kInitDBH in cm with default 1.0.
#' @param kDBHDiffMax Num. Maximum difference in DBH to kInitDBH in cm with default 0.5.
#' @param kLAtt Num. Dimensionless light attenuation coefficient with default 0.25.
#' @param kAlpha Num. Exponent of gPSize with default 2.3.
#' @param kDeathP Num. Mortality probability coefficient - derivation see ForClim documentation.
#' The default is 4.605.
#' @param kMinRelInc Num. Minimum relative diameter growth increment with default 0.1.
#' @param kMinAbsInc Num. Minimum absolute diameter growth increment with default 0.03.
#' @param kSGrT Int. Number of years a tree can grow slowly without being subject to stress-induced mortality.
#' Default is 2.
#' @param kSlowGrP Num. Mortality probability for slow-growing tree with default 0.368.
#' @param kAshFree Num. Organic matter content of dry weight with default 0.929.
#' @param kRSR Num. Root:shoot ratio of litter production with default 4.0.
#' @param kConv Num. Conversion factor basal area-twig litter with default 0.0025.
#' @param kDTT Num. Threshold temperature for start of vegetation period in degree Celsius
#' with default 5.5.
#' @param kIncitProb Num. Threshold inciting probability for carbon starvation with default at 0.5 (50%). Only used if FCversion is "4.1".
#' @param uWiT Num. Minimum winter temperature in degree Celsius with default -2.17.
#' @param uDrAn Num. Annual drought index with default 0.023.
#' @param uDrSe Num. Seasonal drought index with default 0.023.
#' @param uDDAn Num. Annual sum of degree-days with default 1933.4.
#' @param uDDSe Num. Seasonal sum of degree-days with default 1933.4.
#' @param kREWsp Num. Critical Relative Extractable Water threshold in spring months
#' @param kREWfl Num. Critical Relative Extractable Water threshold in fall months
#' @param kAvN Int. Available nitrogen in kg/ha with default 80.
#' @param kLossW Num. with default 0.03. This value should be kept fixed.
#' @param kLossT Num. with default 0.2. This value should be kept fixed.
#' @param kNC Num. with default 0.005. This value should be kept fixed.
#' @param weatherPar Char. Switch to select type input data to weather parameters with default "default".
#' Options to weatherPar:
#' "default" uses a default data frame,
#' "myweather" uses your specific data frame. If "myWeather" is set you must provide
#' a data frame to the argument 'df'.
#' @param df If "myweather" is set you have to provide a dataframe to 'df'. Else let it undefined.
#' 'df' can be produced by using function 'calc_siteweather.daymet'.
#' @return It returns a data frame that should be assigned to the argument 'controlFileSite'
#' of function 'create_sitexml'.
#' @import tibble tidyr
#' @export
make_sitectrl <- function(siteName = "dry-submontane",
                          nameSitePar = "Site_dry-submontane.xml",
                          FCversion = "4.0.1",
                          kPatchSize = 500,
                          kDistP = 0.0,
                          kBSmin = 10,
                          kBSmean = 15,
                          kBS = 15,
                          kG = 0.9,
                          kDrTh = 0.2,
                          kCw = 12,
                          kIcpt = 0.3,
                          kLat = 46.76,
                          kSlAsp = 0.0,
                          kBrPr = 20,
                          kEstP = 0.1,
                          kEstDens = 0.006,
                          kTrMax = 30000.0,
                          kTreeCohort = 50,
                          kInitDBH = 1.27,
                          kInitDBHMin = 0.5,
                          kInitDBHSd = 1.0,
                          kDBHDiffMax = 0.5,
                          kLAtt = 0.25,
                          kAlpha = 2.3,
                          kDeathP = 4.605,
                          kMinRelInc = 0.1,
                          kMinAbsInc = 0.03,
                          kSGrT = 2,
                          kSlowGrP = 0.368,
                          kAshFree = 0.929,
                          kRSR = 4.0,
                          kConv = 0.0025,
                          kDTT = 5.5,
                          kIncitProb = 0.5,
                          uWiT = -2.17,
                          uDrAn = 0.023,
                          uDrSe = 0.023,
                          uDDAn = 1933.4,
                          uDDSe = 1933.4,
                          kREWsp =  0.9,
                          kREWfl = 0.5,
                          kAvN = 80,
                          kLossW = 0.03,
                          kLossT = 0.2,
                          kNC = 0.005,
                          weatherPar = "default",
                          df = NULL){

  ## throw error message and warning
  warning("Beware: Check default values of FC-parameters that are passed to 'make_sitectrl' carefully!
            If it contains default values you do not need, this will lead to unreliable simulation results.")

  warning("Beware: If v.4.1 is chosen, please make sure to provide kBSmean and kBSmin in Site.xml file and set isWeather to True in Setup.xml file")


  if(weatherPar == "default") {
    # default weather of testbed site 'Sion_site_v401'
    weatherList <- tibble::tibble(ID = c("00", "01", "02", "03", "04", "05", "06", "07", "08", "09", "10", "11", "12"),
                                  name = c("dec", "jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec"),
                                  mT = c(-0.8, -1.37, 0.99, 5.24, 9.48, 13.9, 17.06, 18.69, 17.7, 14.27, 8.79, 3.22, -0.8),
                                  sdT = c(2.12, 2.2, 2.28, 1.89, 1.53, 1.61, 1.39, 1.55, 1.47, 1.72, 1.61, 1.49, 2.12),
                                  mP = c(1.68, 1.52, 1.42, 1.4, 1.34, 1.46, 1.63, 1.76, 1.86, 2.63, 1.61, 1.65, 1.68),
                                  sdP = c(0.73, 0.67, 0.82, 0.67, 0.58, 0.51, 0.44, 0.43, 0.43, 0.52, 0.66, 0.64, 0.73),
                                  rTP = c(0.28, 0.25, 0.32, -0.14, -0.25, -0.33, -0.23, -0.41, -0.42, -0.22, -0.19, -0.12, 0.28))


  } else if(weatherPar == "myweather") {
    # throw error message or warning
    warning("Note: Check if your table has the correct format.
                E.g., are the column names of the same order as the tag names of the weather nodes in the site xml of FC?")
    if(missing(df)) stop("Argument 'df' is missing with no default.")

    weatherList <- df

  } else {
    warning("Error: Monthly weather parameters are missing. ENTER your parameters in for weather generator, or set argument weatherPar to 'default'.")
    weatherList <- tibble::tibble(ID = c("00", "01", "02", "03", "04", "05", "06", "07", "08", "09", "10", "11", "12"),
                                  name = c("dec", "jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec"),
                                  mT = NA,
                                  sdT = NA,
                                  mP = NA,
                                  sdP = NA,
                                  rTP = NA)
  }

  weatherList <- tidyr::nest(weatherList)

  ## create tibble for control file
  controlFile.site <- tibble::tibble(siteName = siteName,
                                     nameSitePar = nameSitePar,
                                     version = FCversion,
                                     kPatchSize = kPatchSize,
                                     kDistP = kDistP,
                                     kCw = kCw,
                                     kBS=kBS,
                                     kBSmin = kBSmin,
                                     kBSmean = kBSmean,
                                     kG = kG,
                                     kDrTh = kDrTh,
                                     kIcpt = kIcpt,
                                     kLat = kLat,
                                     kSlAsp = kSlAsp,
                                     kBrPr = kBrPr,
                                     kEstP = kEstP,
                                     kEstDens = kEstDens,
                                     kTrMax = kTrMax,
                                     kTreeCohort = kTreeCohort,
                                     kInitDBH = kInitDBH,
                                     kInitDBHSd = kInitDBHSd,
                                     kInitDBHMin = kInitDBHMin,
                                     kDBHDiffMax = kDBHDiffMax,
                                     kLAtt = kLAtt,
                                     kAlpha = kAlpha,
                                     kDeathP = kDeathP,
                                     kMinRelInc = kMinRelInc,
                                     kMinAbsInc = kMinAbsInc,
                                     kSGrT = kSGrT,
                                     kSlowGrP = kSlowGrP,
                                     kAshFree = kAshFree,
                                     kRSR = kRSR,
                                     kConv = kConv,
                                     kDTT = kDTT,
                                     uWiT = uWiT,
                                     uDrAn = uDrAn,
                                     uDrSe = uDrSe,
                                     uDDAn = uDDAn,
                                     uDDSe = uDDSe,
                                     kREWsp = kREWsp,
                                     kREWfl = kREWfl,
                                     kAvN = kAvN,
                                     kLossW = kLossW,
                                     kLossT = kLossT,
                                     kIncitProb = kIncitProb,
                                     kNC = kNC,
                                     weatherPar = weatherList
  )

  # Add the conditional parameters
  if (FCversion == "4.1") {
    controlFile.site <- controlFile.site %>% dplyr::select(-kBS)
  } else {
    controlFile.site <- controlFile.site %>% dplyr::select(-kBSmean, -kBSmin, -kIncitProb, -kG, -kDrTh, -kREWsp, -kREWfl)
  }

  ## output of the function
  return(controlFile.site)

} # end make_sitectrl()
