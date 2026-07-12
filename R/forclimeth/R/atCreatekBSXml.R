#' Function create_kbsxml
#'
#' It writes the species xml on your device.
#' @param df tibble: dataframe with kBSmax, kBsmin, kBSmean, kBSsd
#' @param filepath chr: path where the output file should be stored, e.g. Data/Soil/
#' @param filename chr: The name of the output file, e.g. "SoilBucket_site.xml"
#' @return There is no return value. Function writes species xml on the device
#' @import XML
#' @export
create_kbsxml <- function(df, filepath,filename){

    ## load packages & functions
    source(paste0(getwd(), "/myForClimFunsr/packages_needed.R"))
    # loop checks for missing packages and ...
    # ... loads/installs them automatically.
    packagesUsed <- c("XML", "tidyverse")
    for(i in packagesUsed){
        # require() returns TRUE invisibly if it was able to load package
        if(!require( i , character.only = TRUE) ){
            #  If package was not able to be loaded then install
            install.packages(i, dependencies = TRUE)
            #  Load package after installing.
            library(i, character.only = TRUE )  # library() will throw an exception...
            # ... if the install wasn't successful
        }
    } # end for-loop

    site <- newXMLDoc() ## open new xml

    ### NODE 1 ###
    siteData <- newXMLNode("SoilBucket", doc = site)

    ### NODE 2 : VERSION ###
    newXMLNode("version", "4.0.1" , parent = siteData)

    ### NODE 3 : model RUN ###

    runNumber.patch <- unique(df$patch)
    for (i in runNumber.patch) {

        runId <- df$patch
        modelRun <- newXMLNode("modelRun", attrs = c(runID = df$patch[i]-1), parent = siteData)
        newXMLNode("kBSmax", df$kBSmean[[i]], parent = modelRun)
        newXMLNode("kBSmin", df$kBSmean[[i]], parent = modelRun)
        newXMLNode("kBSmean", df$kBSmean[[i]], parent = modelRun)
        newXMLNode("kBSsd", df$kBSsd[[i]], parent = modelRun)

        modelRun # close node
    } # end loop modelRun
    siteData # close node

    #save XML in file
    kBSfile <-  paste0(filepath,filename)
    cat(saveXML(site, file=file.path(kBSfile)))

} # end function
