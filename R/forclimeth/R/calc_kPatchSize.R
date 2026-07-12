#' Function calc_kPatchSize 
#'
#' This function calculates the ForClim parameter 'kPatchSize' in m2. The user provides the extent of the forest site in ha and function returns 
#' a data frame with a patch size value which can be arbitrarily chosen by the user, from 400 m2 to 1000 m2.
#' @param runId Int. ForClim parameter 'runNumber' in setup xml with default 200.
#' @param siteSize Num. Size of your study site in hectare. No default.
#' @return tibble, size of your patches in m2.
#' @import dplyr
#' @importFrom magrittr %>%
#' @keywords kPatchSize
#' @examples
#' calc_kPatchSize(siteSize = 1, runId = 200)
#' # Input of site size in ha but output will be in m2.
#' # Tipp: One can also enter a tibble to 'siteSize' to get multiple value at once.
#' @export
calc_kPatchSize <- function(siteSize, runId = 200){

    # no initialisation of patches < 400m^2 (Shugart & West (1979);
    # AND no initialisation of patches > 1000m^2 (Rasche (2009, internal report))
    # because of reliability of simulation results in FC
    # throw error message
    if(siteSize < 0.04) stop("Parameter 'kPatchSize' < 400 m2, which is too small
                             (see Shugart & West, 1979; For. Sci.): 400m2 <= kPatchSize <= 1000m2'.")

    # Handling of warnings during package check() for
    # "no visible binding for global variables"
    nOPatches <- noRep <- NULL
    ## repeat assignment of patch numbers (noPatches) to trees until number of run (runID) is reached
    ## testDf contains possible combinations for noPatches
    #length(testDf$nOPatches)
    testDf <- tibble::tibble(nOPatches = seq(from = siteSize * 10000 / 1000,
                                             to = siteSize * 10000 / 400,
                                             by = 0.1),
                             noRep = runId / nOPatches)
    sliceDf <- round(length(testDf$nOPatches)/2)
    testDf <- testDf %>%
        dplyr::filter(nOPatches >= 1) %>%
        dplyr::mutate(noRep = round(noRep)) %>%
        dplyr::slice(sliceDf) # slice 1 row
    # calculate new noRep after rounding nOPatches
    testDf$nOPatches <- runId / testDf$noRep
    testDf$kPatchSize <- (siteSize * 10000) / testDf$nOPatches[[1]]
    print(testDf$kPatchSize)
    # remove info that is not needed
    testDf$nOPatches <- NULL

    # throw error message
    if(testDf$kPatchSize > 1000.0) stop("Parameter 'kPatchSize' > 1000 m2, which is too large (see Shugart & West, 1979; For.Sci.).
                                      Target: 400m2 <= kPatchSize <= 1000m2' by increasing the 'runId' argument (default runId = 200).
                                      Correspondingly, adapt the ForClim parameter 'runNumber' in the setup.xml!")

    # function output
    return(testDf)
} # end calc_kPatchSize()
