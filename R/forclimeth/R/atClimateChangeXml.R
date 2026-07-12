#' Function create_ccxml
#'
#' It writes the climate change xml file on your device.
#' For a detailed parameter descriptions see ForClim Documentation or User's Guide.
#' @param outPathXml Char. A working directory into which your climate change XML should be written.
#' This is usually 'YourForClimProjectFolder/Data/Climate'.
#' @param controlFileCc Tibble. A data frame containing all parameters for the climateChange XML.
#' You should use function'make_ccctrl' to produce it.
#' @return No return value, but function writes an XML on your device.
#' @import XML
#' @export
create_ccxml <- function(outPathXml,
                         controlFileCc){
    ## throw error message
    if(missing(controlFileCc)) stop("Argument 'controlFileCc' is missing with no default value.")
    if(missing(outPathXml)) stop("Argument 'outPathXml' is missing with no default value.")

    ## open new xml
    top <- XML::newXMLDoc()

    climateData <- XML::newXMLNode("climateData", doc = top) # open top node climateData

    ### node 1
    XML::newXMLNode("version", controlFileCc$version[[1]], parent = climateData)
    ### node 2
    # loop over lines of controlFileCc for one sub-phase per total phase
    for (i in 1:length(controlFileCc$phase)) {

        climate <- XML::newXMLNode("climate", parent = climateData)
        XML::newXMLNode("CC_start", controlFileCc$CC_start[[i]], parent = climate)
        XML::newXMLNode("CC_end", controlFileCc$CC_end[[i]], parent = climate)
        XML::newXMLNode("CC_mTsp", controlFileCc$CC_mTsp[[i]], parent = climate)
        XML::newXMLNode("CC_mTs", controlFileCc$CC_mTs[[i]], parent = climate)
        XML::newXMLNode("CC_mTf", controlFileCc$CC_mTf[[i]], parent = climate)
        XML::newXMLNode("CC_mTw", controlFileCc$CC_mTw[[i]], parent = climate)
        XML::newXMLNode("CC_mPsp", controlFileCc$CC_mPsp[[i]], parent = climate)
        XML::newXMLNode("CC_mPs", controlFileCc$CC_mPs[[i]], parent = climate)
        XML::newXMLNode("CC_mPf", controlFileCc$CC_mPf[[i]], parent = climate)
        XML::newXMLNode("CC_mPw", controlFileCc$CC_mPw[[i]], parent = climate)
        XML::newXMLNode("CC_sdTsp", controlFileCc$CC_sdTsp[[i]], parent = climate)
        XML::newXMLNode("CC_sdTs", controlFileCc$CC_sdTs[[i]], parent = climate)
        XML::newXMLNode("CC_sdTf", controlFileCc$CC_sdTf[[i]], parent = climate)
        XML::newXMLNode("CC_sdTw", controlFileCc$CC_sdTw[[i]], parent = climate)
        XML::newXMLNode("CC_sdPsp", controlFileCc$CC_sdPsp[[i]], parent = climate)
        XML::newXMLNode("CC_sdPs", controlFileCc$CC_sdPs[[i]], parent = climate)
        XML::newXMLNode("CC_sdPf", controlFileCc$CC_sdPf[[i]], parent = climate)
        XML::newXMLNode("CC_sdPw", controlFileCc$CC_sdPw[[i]], parent = climate)
        XML::newXMLNode("CC_rTPsp", controlFileCc$CC_rTPsp[[i]], parent = climate)
        XML::newXMLNode("CC_rTPs", controlFileCc$CC_rTPs[[i]], parent = climate)
        XML::newXMLNode("CC_rTPf", controlFileCc$CC_rTPf[[i]], parent = climate)
        XML::newXMLNode("CC_rTPw", controlFileCc$CC_rTPw[[i]], parent = climate)
        climate # close node climate
    } # end loop over sub-phases

    climateData # close node climateData

    ## save xml on device
    cat(saveXML(top, file = paste0(outPathXml, controlFileCc$nameClimPar[1])))
    print("climateChange.xml created successfully!")

}


#' Function make_ccctrl
#'
#' It creates a control file for the climate change parameters required by the function 'create_ccxml'.
#' If you provide only one value per argument, you will get one phase of climate change.
#' The phase of climate change is limited by 'CC_start' and 'CC_end'.
#' If you want several sub-phases to be simulated during the phase of climate change,
#' enter multiple variables per argument as a vector.
#' If you simulate longer than 2100, the climatic conditions after the climate change phase
#' will remain at the average level of 2100.
#' If you need different climate change scenarios please apply this function once per scenario.
#' For a parameter descriptions see ForClim's documentation or User's Guide.
#' @param SiteName Char. Site name, default "dry-submontane".
#' @param nameClimPar Char. Name of climate XML - do not forget to specify extension in file name. Default "Scenario_current.xml".
#' @param phase Int. Number of sub-phases during the climate change phase - no subdivision is indicated by 1. Default is 1.
#' @param version Char. ForClim version. Default "4.0.1" - do not change it.
#' @param CC_start Int. Year in which climate change phase should begin. Default is 0.
#' @param CC_end Int. Year in which climate change phase should end. Default is 0.
#' @param CC_mTsp Num. Delta of mean monthly spring temperature -compared to 'mT' in site xml, no change is indicated by 0. Default is 0.0.
#' @param CC_mTs Num. Delta T of mean summer temperature in degree C. Default is 0.0.
#' @param CC_mTf Num. Delta T of mean fall temperature. Default is 0.0.
#' @param CC_mTw Num. Delta T of mean winter temperature. Default is 0.0.
#' @param CC_mPsp Num. Delta P of mean monthly spring precipitation sums -no change is indicated by 1. Default is 1.0.
#' @param CC_mPs Num. Delta P of mean monthly summer precipitation sums. Default is 1.0.
#' @param CC_mPf Num. Delta P of mean monthly fall precipitation sums. Default is 1.0.
#' @param CC_mPw Num. Delta P of mean monthly winter precipitation sums. Default is 1.0.
#' @param CC_sdTsp Num. Delta of corresponding standard deviations. Default is 0.0. No change is indicated by 0.
#' @param CC_sdTs Num. etc.
#' @param CC_sdTf Num. Default is 0.0. No change is indicated by 0.
#' @param CC_sdTw Num. Default is 0.0. No change is indicated by 0.
#' @param CC_sdPsp Num. Default is 1.0. No change is indicated by 1.0.
#' @param CC_sdPs Num. Default is 1.0. No change is indicated by 1.0.
#' @param CC_sdPf Num. Default is 1.0. No change is indicated by 1.0.
#' @param CC_sdPw Num. Default is 1.0. No change is indicated by 1.0.
#' @param CC_rTPsp Num. Delta of Pearson's correlation coefficient in spring. Default is 0.0. No change is indicated by 0.
#' @param CC_rTPs Num. Delta of Pearson's correlation coefficient in summer Default is 0.0. No change is indicated by 0.
#' @param CC_rTPf Num. Delta of Pearson's correlation coefficient in fall Default is 0.0. No change is indicated by 0.
#' @param CC_rTPw Num. Delta of Pearson's correlation coefficient in winter Default is 0.0. No change is indicated by 0.
#' @return A data frame to be used by the function 'create_ccxml'
#' @import XML tibble
#' @export
make_ccctrl <- function(SiteName = "dry-submontane",
                        nameClimPar = "Scenario_current.xml",
                        version = "4.0.1",
                        phase = 1,
                        CC_start = 0,
                        CC_end = 0,
                        CC_mTsp = 0.0,
                        CC_mTs = 0.0,
                        CC_mTf = 0.0,
                        CC_mTw = 0.0,
                        CC_mPsp = 1.0,
                        CC_mPs = 1.0,
                        CC_mPf = 1.0,
                        CC_mPw = 1.0,
                        CC_sdTsp = 0.0,
                        CC_sdTs = 0.0,
                        CC_sdTf = 0.0,
                        CC_sdTw = 0.0,
                        CC_sdPsp = 1.0,
                        CC_sdPs = 1.0,
                        CC_sdPf = 1.0,
                        CC_sdPw = 1.0,
                        CC_rTPsp = 0.0,
                        CC_rTPs = 0.0,
                        CC_rTPf = 0.0,
                        CC_rTPw = 0.0){

    ## throw error message and warning
    warning("Beware: This function works with many default values.
            Please check them carefully before you write your 'climateChange.xml'.
            If default parameter values are contained that do not fit your simulation setting,
            you will get unreasonable model output.")

    ## create tibble for control file
    controlFile.cc <- tibble::tibble(SiteName = SiteName,
                                     nameClimPar = nameClimPar,
                                     phase = 1:phase,
                                     version = version,
                                     CC_start = CC_start,
                                     CC_end = CC_end,
                                     CC_mTsp = CC_mTsp,
                                     CC_mTs = CC_mTs,
                                     CC_mTf = CC_mTf,
                                     CC_mTw = CC_mTw,
                                     CC_mPsp = CC_mPsp,
                                     CC_mPs = CC_mPs,
                                     CC_mPf = CC_mPf,
                                     CC_mPw = CC_mPw,
                                     CC_sdTsp = CC_sdTsp,
                                     CC_sdTs = CC_sdTs,
                                     CC_sdTf = CC_sdTf,
                                     CC_sdTw = CC_sdTw,
                                     CC_sdPsp = CC_sdPsp,
                                     CC_sdPs = CC_sdPs,
                                     CC_sdPf = CC_sdPf,
                                     CC_sdPw = CC_sdPw,
                                     CC_rTPsp = CC_rTPsp,
                                     CC_rTPs = CC_rTPs,
                                     CC_rTPf = CC_rTPf,
                                     CC_rTPw = CC_rTPw
    )
    ## output of the function
    return(controlFile.cc)

}
