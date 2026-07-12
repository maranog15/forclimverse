#' Function prepare_db.basnpatch
#'
#' It can be used to prepare simulation data saved in the cohort.db. It calculates
#' some variables per tree species for each patch, i.e. parameter 'runId' in setup xml.
#' The output variables include: aboveground biomass, basal area, stem number.
#' @param sd Tibble. data frame containing the simulation data from the cohort database.
#' Use 'read_forclimdb' to prduce it.
#' @param kPatchSize Num. Enter the size of a single patch in m2.
#' Use the same parameter value as it is given in the site xml.
#' @param calipTh Num. Enter the minimum dbh of the trees that should be considered in your results. This is kind of a filter,
#' e.g., enter 'kInitDbh' from site xml.' with default 1.27cm.
#' @return A data frame which contains total stem number in n/ha and total basal area in m^2/h and other forest attributes
#' per patch and per species.
#' @import dplyr
#' @importFrom magrittr %>%
#' @export
prepare_db.basnpatch <- function(sd, kPatchSize, calipTh = 1.27){

    ## throw error message
    if(missing(kPatchSize)) stop("Argument 'kPatchSize' is missing with no default value. See corresponding ForClim-Sites.xml: Parameter 'kPatchSize'")
    if(missing(sd)) stop("Argument 'sd' is missing with no default value. Provide data in form of cohort.db. It can be imported using 'read_forclim_db'")
    # Handling of warnings during package check() for
    # "no visible binding for global variables"
    diameter <- trees <- brbiomass <- folbiomass <- stembiomass <- height <- scenario <- species <- ba_chrt.m2 <- agb_chrt.kg <- NULL
    LAI <- dinc <- sn_sum <- ba_sum.m2 <- agb_sum.t <- dbh_mn.m <- LAI_mn <- dinc_mn.m <- run <- NULL
    height_max.m <- height_min.m <- height_mn.m <- year <- NULL

    ## manipulate simulation data
    # BA and SN over time
    subSim.ha <- sd %>% # cohort DB: every cohort (here tree) per patch (200)
        dplyr::filter(diameter >= calipTh) %>% # remove trees with dbh < threshold
        # ba & sn je cohorte, unit transformation cm > m
        dplyr::mutate(ba_chrt.m2 = (0.5*diameter/100)^2*pi*trees,
                      agb_chrt.kg = (brbiomass + folbiomass + stembiomass)) %>%
        # calculate averages per patch (= run)
        dplyr::group_by(scenario, year, species, run) %>%
        # calculate state variables on simulation area level per species and year (z.B. je 400m2 * 200 patches)
        dplyr::summarise(dbh_mn.m = mean(diameter/100, na.rm = T), # mean dbh per species; unit transformatin cm -> m
                         ba_sum.m2 = sum(ba_chrt.m2, na.rm = T), # (z.B. je 400m2 * 200 patches)
                         sn_sum = sum(trees, na.rm = T), # (z.B. je 400m2 * 200 patches)
                         agb_sum.t = sum(agb_chrt.kg/1000, na.rm = T), # kg -> t
                         LAI_mn = mean(LAI, na.rm = T),
                         dinc_mn.m = mean(dinc/100*sn_sum, na.rm = T), # cm > m
                         height_mn.m = mean(height / 100, na.rm = T), # cm > m
                         height_max.m = max(height /  100, na.rm = T),
                         height_min.m = min(height / 100, na.rm = T)) %>%
        dplyr::ungroup() %>%
        # calculate state variables per ha
        dplyr::mutate(StemNumber.ha = sn_sum / (kPatchSize) * 10000, # m2 > ha
                      BasalArea.m2.ha = ba_sum.m2  / (kPatchSize) * 10000,
                      AbovegroundBiomass.t.ha = agb_sum.t / (kPatchSize) * 10000,
                      DbhMean.m = dbh_mn.m / (kPatchSize) * 10000,
                      LAIMean = LAI_mn,
                      HeightMean.m = height_mn.m,
                      HeightMin.m = height_min.m,
                      HeightMax.m = height_max.m,
                      DiameterIncMean.m = dinc_mn.m / (kPatchSize) * 10000,
        ) %>%
        dplyr::select(-c(dbh_mn.m,
                         ba_sum.m2, sn_sum,
                         agb_sum.t,
                         LAI_mn,
                         dinc_mn.m,
                         ba_sum.m2,
                         height_mn.m,
                         height_min.m,height_max.m))
    # return output
    return(subSim.ha)
}

#' Function prepare_db.szdistpatch
#'
#' It can be used to prepare simulation data saved in the cohort.db. It calculates
#' total stem number in n/ha and total basal area in m^2/h per tree species
#' for each patch, i.e. runId.
#' @param sd tibble: data frame containing the simulation data from the cohort database.
#' Use 'read_forclim_db' to prduce it.
#' @param kPatchSize num: Enter the size of a single patch in m^2. Use the same parameter value as it is given in
#' the site xml.
#' @param dbhClass num: Width of dbh classes in which you would want to devide your tree size distributions into - Default = 4.0 cm.
#' @param calipTh num: Enter the minimum dbh of the trees that are considered in your results,
#' e.g., enter 'kInitDbh' from site xml.'. Default = 1.27cm.
#' @return A data set frame which contains total stem number in n/ha and total basal area in m^2/h and other forest attributes
#' per patch and per species. Default = 1.27 cm.
#' @import dplyr
#' @importFrom magrittr %>%
#' @export
prepare_db.szdistpatch <- function(sd, kPatchSize, dbhClass = 4.0, calipTh = 1.27){

    ## throw error message
    if(missing(kPatchSize)) stop("Argument 'kPatchSize' is missing with no default value. See corresponding ForClim-Sites.xml: Parameter 'kPatchSize'")
    if(missing(sd)) stop("Argument 'sd' is missing with no default value. Provide data in form of cohort.db. It can be imported using 'read_forclim_db'")
    # Handling of warnings during package check() for
    # "no visible binding for global variables"
    diameter <- trees <- brbiomass <- folbiomass <- stembiomass <- height <- scenario <- species <- ba_chrt.m2 <- agb_chrt.kg <- NULL
    LAI <- dinc <- sn_sum <- ba_sum.m2 <- agb_sum.t <- dbh_mn.m <- LAI_mn <- dinc_mn.m <- NULL
    height_max.m <- height_min.m <- height_mn.m <- DbhClass.cm <- DbhClass.m <- run <- year <- NULL

    ## manipulate simulation data
    # BA and SN over time
    subSim.ha <- sd %>% # cohort DB: every cohort (here tree) per patch (200)
        dplyr::filter(diameter >= calipTh) %>% # remove trees with dbh < threshold
        # ba & sn je cohorte, unit transformation cm > m
        # ba & sn je cohorte, unit transformation cm > m
        dplyr::mutate(ba_chrt.m2 = (0.5 * diameter/100)^2 * pi * trees,
                      agb_chrt.kg = trees * (brbiomass + folbiomass + stembiomass),
                      DbhClass.cm = cut(diameter, breaks = seq(from = 0, to = 224, by = dbhClass),
                                        labels = seq(from = dbhClass/2,
                                                     to = 224 - (dbhClass/2), by = dbhClass)),
                      DbhClass.cm = as.integer(as.character(DbhClass.cm)),
                      DbhClass.m = DbhClass.cm/100) %>%
        dplyr::group_by(scenario, year, species, run, DbhClass.cm, DbhClass.m) %>%
        # calculate averages per patch (= run) and dbh class
        # calculate state variables on simulation area level per species and year (z.B. je 400m2 * 200 patches)
        dplyr::summarise(dbh_mn.m = mean(diameter/100, na.rm = T), # mean dbh per species; unit transformatin cm -> m
                         ba_sum.m2 = sum(ba_chrt.m2, na.rm = T), # (z.B. je 400m2 * 200 patches)
                         sn_sum = sum(trees, na.rm = T), # (z.B. je 400m2 * 200 patches)
                         agb_sum.t = sum(agb_chrt.kg/1000, na.rm = T), # kg -> t
                         LAI_mn = mean(LAI, na.rm = T),
                         dinc_mn.m = mean(dinc/100*sn_sum, na.rm = T), # cm > m
                         height_mn.m = mean(height / 100, na.rm = T), # cm > m
                         height_max.m = max(height /  100, na.rm = T),
                         height_min.m = min(height / 100, na.rm = T)
        ) %>%
        dplyr::ungroup() %>%
        # calculate state variables per ha
        dplyr::mutate(StemNumber.ha = sn_sum / (kPatchSize) * 10000, # m2 > ha
                      BasalArea.m2.ha = ba_sum.m2  / (kPatchSize) * 10000,
                      AbovegroundBiomass.t.ha = agb_sum.t / (kPatchSize) * 10000,
                      DbhMean.m = dbh_mn.m / (kPatchSize) * 10000,
                      LAIMean = LAI_mn,
                      HeightMean.m = height_mn.m,
                      HeightMin.m = height_min.m,
                      HeightMax.m = height_max.m,
                      DiameterIncMean.m = dinc_mn.m / (kPatchSize) * 10000,
        ) %>%
        dplyr::select(-c(dbh_mn.m,
                         ba_sum.m2, sn_sum,
                         agb_sum.t,
                         LAI_mn,
                         dinc_mn.m,
                         ba_sum.m2,
                         height_mn.m,
                         height_min.m,height_max.m))
    # return output
    return(subSim.ha)
}


#' Function prepare_db
#'
#' It can be used to prepare simulation data saved in the cohort.db. It calculates
#' total stem number in n/ha and basal area in m^2/h per tree species averaged over all patches.
#'
#' @param sd Tibble. Data frame containing the simulation data from the cohort database.
#' Use \code{read_forclimdb} to produce it.
#' @param kPatchSize Num. Enter the size of a single patch in m^2. Use the same parameter value as it is given in
#' the site xml.
#' @param calipTh Num. Enter the minimum dbh of the trees that are considered in your results,
#' e.g., enter \code{kInitDbh} from site xml. Default is 1.27cm.
#' @param runN Int. Number of patches, i.e. enter same number as parameter 'runID' in setup xml, with no default.
#' @return A data frame which contains total stem number in n/ha and total basal area in m^2/h and other forest attributes
#' - averaged over all patches per species. If you need the variance across patches, please use function \code{prepare_db.var}.
#' @import dplyr
#' @importFrom magrittr %>%
#' @export
prepare_db <- function (sd, kPatchSize, runN, calipTh = 1.27)
{
    if (missing(runN))
        stop("Argument 'runN' is missing with no default value.")
    if (missing(kPatchSize))
        stop("Argument 'kPatchSize' is missing with no default value. See corresponding ForClim-Sites.xml: Parameter 'kPatchSize'")
    if (missing(sd))
        stop("Argument 'sd' is missing with no default value. Provide data in form of cohort.db. It can be imported using 'read_forclim_db'")
    # Handling of warnings during package check() for
    # "no visible binding for global variables"
    diameter <- trees <- brbiomass <- folbiomass <- stembiomass <- biomass_corr <- height <- scenario <- species <- ba_chrt.m2 <- agb_chrt.kg_forclim <- agb_chrt.kg_sollins.tree <- year <- NULL
    height_max.m <- height_min.m <- height_mn.m <- LAI <- dinc <- sn_sum <- ba_sum.m2 <- agb_sum_forclim.t <- agb_sum.t.sollins.tree <- dbh_mn.m <- LAI_mn <- dinc_mn.m <- NULL
    ## manipulate simulation data
    # BA and SN over time
    subSim.ha <- sd %>% # cohort DB: every cohort (here tree) per patch (200)
        dplyr::filter(diameter >= calipTh) %>% # remove trees with dbh < threshold
        # ba & sn je cohorte, unit transformation cm > m
        dplyr::mutate(ba_chrt.m2 = (0.5*diameter/100)^2*pi*trees,
                      agb_chrt.kg_forclim = (biomass_corr),
                      agb_chrt.kg_sollins.tree = 1.35 * trees * 0.12 * (diameter)^2.4 # factor 1.35 expands stem biomass for branches and leaves
                      ) %>% ## it is already per cohort in the db!!!
        # calculate averages per species and year
        dplyr::group_by(scenario, year, species) %>%
        # calculate state variables on simulation area level per species and year (z.B. je 400m2 * 200 patches)
        dplyr::summarise(dbh_mn.m = mean(diameter/100, na.rm = T), # mean dbh per species; unit transformatin cm -> m
                         ba_sum.m2 = sum(ba_chrt.m2, na.rm = T), # (z.B. je 400m2 * 200 patches)
                         sn_sum = sum(trees, na.rm = T), # (z.B. je 400m2 * 200 patches)
                         agb_sum_forclim.t = sum(agb_chrt.kg_forclim/1000, na.rm = T), # kg -> t
                         agb_sum.t.sollins.tree = sum(agb_chrt.kg_sollins.tree/1000, na.rm = T), # kg -> t
                         LAI_mn = mean(LAI, na.rm = T),
                         dinc_mn.m = mean(dinc/100*sn_sum, na.rm = T), # cm > m
                         height_mn.m = mean(height / 100, na.rm = T), # cm > m
                         height_max.m = max(height /  100, na.rm = T),
                         height_min.m = min(height / 100, na.rm = T)) %>%
        # calculate state variables per ha
        dplyr::mutate(StemNumber.ha = sn_sum / (kPatchSize*runN) * 10000, # m2 > ha
                      BasalArea.m2.ha = ba_sum.m2 / (kPatchSize*runN) * 10000,
                      AbovegroundBiomass.t.ha.forclim = agb_sum_forclim.t / (kPatchSize*runN) * 10000,
                      AbovegroundBiomass.t.ha.sollins = agb_sum.t.sollins.tree / (kPatchSize*runN) * 10000,
                      LAIMean = LAI_mn / runN,
                      DincMean.m = dinc_mn.m / (kPatchSize*runN) * 10000,
                      HeightMean.m = height_mn.m ,
                      HeightMin.m = height_min.m ,
                      HeightMax.m = height_max.m ) %>%
        dplyr::select(!contains(c("_")))
    return(subSim.ha)
}


#' Function prepare_db.szdist
#'
#' It can be used to prepare simulation data saved in the cohort.db. It calculates
#' stem number in n/ha and basal area in m^2/h across dbh classes per tree species
#' averaged over all patches.
#' @param sd Tibble. Data frame containing the simulation data from the cohort database.
#' Use \code{read_forclimdb} to produce it.
#' @param kPatchSize Num. Enter the size of a single patch in m^2. Use the same parameter value as it is given in
#' the site xml.
#' @param calipTh Num. Enter the minimum dbh of the trees that are considered in your results,
#' e.g., enter \code{kInitDbh} from site xml.'. Default = 1.27cm.
#' @param runN Int. Number of patches, i.e. enter same number as parameter 'runID' in setup xml, with no default.
#' @param dbhClass Num. Width of dbh classes in which you would want to divide your tree size distributions into - Default = 4.0 cm.
#' @return A data frame which contains mean stem number in n/ha and mean basal area in m^2/h
#' averaged over all patches per species. If you need the variance across patches, please use function \code{prepare_db.var}.
#' @import dplyr
#' @importFrom magrittr %>%
#' @export
prepare_db.szdist <- function(sd, kPatchSize, runN, calipTh = 1.27, dbhClass = 4.0){
    # throw error message
    if (missing(kPatchSize)) stop("Argument 'kPatchSize' is missing with no default value. See corresponding ForClim-Sites.xml: Parameter 'kPatchSize'")
    if(missing(sd)) stop("Argument 'sd' is missing with no default value. Provide data in form of cohort.db. It can be imported using 'read_forclim_db'")
    if (missing(runN))
        stop("Argument 'runN' is missing with no default value.")
    # Handling of warnings during package check() for
    # "no visible binding for global variables"
    diameter <- trees <- brbiomass <- folbiomass <- stembiomass <- height <- scenario <- species <- ba_chrt.m2 <- agb_chrt.kg <- year <- NULL
    height_max.m <- height_min.m <- height_mn.m <- LAI <- dinc <- sn_sum <- ba_sum.m2 <- agb_sum.t <- dbh_mn.m <- LAI_mn <- dinc_mn.m <- DbhClass.cm <- DbhClass.m <- NULL

    subSim.ha <- sd %>% # cohort DB: every cohort (here tree) per patch (200)
        dplyr::filter(diameter >= calipTh) %>% # remove trees with dbh < threshold
        # ba & sn je cohorte, unit transformation cm > m
        dplyr::mutate(ba_chrt.m2 = (0.5 * diameter/100)^2 * pi * trees,
                      agb_chrt.kg = (brbiomass + folbiomass + stembiomass),
                      DbhClass.cm = cut(diameter, breaks = seq(from = 0, to = 224, by = dbhClass),
                                        labels = seq(from = dbhClass/2,
                                                     to = 224 - (dbhClass/2), by = dbhClass)),
                      DbhClass.cm = as.integer(as.character(DbhClass.cm)),
                      DbhClass.m = DbhClass.cm/100) %>%
        # calculate averages per species and dbh class
        dplyr::group_by(scenario, year, species, DbhClass.cm, DbhClass.m) %>%
        # calculate state variables on simulation area level per species and year (z.B. je 400m2 * 200 patches)
        dplyr::summarise(dbh_mn.m = mean(diameter/100, na.rm = T), # mean dbh per species; unit transformatin cm -> m
                         ba_sum.m2 = sum(ba_chrt.m2, na.rm = T), # (z.B. je 400m2 * 200 patches)
                         sn_sum = sum(trees, na.rm = T), # (z.B. je 400m2 * 200 patches)
                         agb_sum.t = sum(agb_chrt.kg/1000, na.rm = T), # kg -> t
                         LAI_mn = mean(LAI, na.rm = T),
                         dinc_mn.m = mean(dinc/100*sn_sum, na.rm = T), # cm > m
                         height_mn.m = mean(height / 100, na.rm = T), # cm > m
                         height_max.m = max(height /  100, na.rm = T),
                         height_min.m = min(height / 100, na.rm = T)) %>%
        # calculate state variables per ha
        dplyr::mutate(StemNumber.ha = sn_sum / (kPatchSize*runN) * 10000, # m2 > ha
                      BasalArea.m2.ha = ba_sum.m2 / (kPatchSize*runN) * 10000,
                      AbovegroundBiomass.t.ha = agb_sum.t / (kPatchSize*runN) * 10000,
                      LAIMean = LAI_mn / runN,
                      DincMean.m = dinc_mn.m / (kPatchSize*runN) * 10000,
                      HeightMean.m = height_mn.m ,
                      HeightMin.m = height_min.m ,
                      HeightMax.m = height_max.m ) %>%
        dplyr::select(!contains(c("_")))
    # function output
    return(subSim.ha)
}



#' Function prepare_db.var
#'
#' It can be used to prepare simulation data saved in the cohort.db. It calculates
#' mean stem number in n/ha and mean basal area in m^2/h per tree species
#' averaged over all patches. It also calculates the variances across patches of the various forest attributes.
#' @param sd Tibble. Data frame containing the simulation data from the cohort database.
#' Use function 'read_forclimdb' to produce it.
#' @param kPatchSize Num. Enter the size of a single patch in m^2. Use the same parameter value as it is given in
#' the site xml.
#' @param calipTh Num. Enter the minimum dbh of the trees that are considered in your results,
#' e.g., enter 'kInitDbh' from site xml.'. Default = 1.27cm.
#' @param runN Int. Number of patches, i.e. enter same number as parameter 'runID' in setup xml, with no default.
#' @return A data set frame which contains mean stem number in n/ha and mean basal area in m^2/h and other forest attributes
#' averaged over all patches or runIds - per species. Default = 1.27 cm.
#' @import dplyr
#' @importFrom magrittr %>%
#' @importFrom stats sd var
#' @export
prepare_db.var <- function (sd, kPatchSize, runN, calipTh = 1.27)
{
    if (missing(runN))
        stop("Argument 'runN' is missing with no default value.")
    if (missing(kPatchSize))
        stop("Argument 'kPatchSize' is missing with no default value. See corresponding ForClim-Sites.xml: Parameter 'kPatchSize'")
    if (missing(sd))
        stop("Argument 'sd' is missing with no default value. Provide data in form of cohort.db. It can be imported using 'read_forclim_db'")
    # Handling of warnings during package check() for
    # "no visible binding for global variables"
    scenario <- species <- DbhClass.cm <- DbhClass.m <- NULL
    LAI <- LAI_mn_patchsm <- LAI_mn_patchvar <- agb_chrt.kg <- agb_sum.t_patchsm <- NULL
    agb_sum.t_patchvar <- ba_chrt.m2 <- ba_sum.m2_patchsm <- ba_sum.m2_patchvar<- NULL
    brbiomass <- diameter <- dinc <- folbiomass <- height <- height_max.m_patchsm<- NULL
    height_max.m_patchvar <- height_min.m_patchsm <- height_min.m_patchvar<- NULL
    height_mn.m_patchsm <- height_mn.m_patchvar <- run <- runN <- sn_sum<- year <- NULL
    sn_sum_patchsm <- sn_sum_patchvar <- stembiomass <- subSimSzDist.ha <- trees<- NULL
    ## manipulate simulation data
    # BA and SN over time
    subSim.ha <- sd %>% # cohort DB: every cohort (here tree) per patch (200)
        dplyr::filter(diameter >= calipTh) %>% # remove trees with dbh < threshold
        # ba & sn je cohorte, unit transformation cm > m
        dplyr::mutate(ba_chrt.m2 = (0.5*diameter/100)^2*pi*trees,
                      agb_chrt.kg = (brbiomass + folbiomass + stembiomass)) %>%
        # calculate averages per patch (= run)
        dplyr::group_by(scenario, year, species, run) %>%
        # calculate state variables on simulation area level per species and year (z.B. je 400m2 * 200 patches)
        dplyr::summarise(dbh_mn.m = mean(diameter/100, na.rm = T), # mean dbh per species; unit transformatin cm -> m
                         ba_sum.m2 = sum(ba_chrt.m2, na.rm = T), # (z.B. je 400m2 * 200 patches)
                         sn_sum = sum(trees, na.rm = T), # (z.B. je 400m2 * 200 patches)
                         agb_sum.t = sum(agb_chrt.kg/1000, na.rm = T), # kg -> t
                         LAI_mn = mean(LAI, na.rm = T),
                         dinc_mn.m = mean(dinc/100*sn_sum, na.rm = T), # cm > m
                         height_mn.m = mean(height / 100, na.rm = T), # cm > m
                         height_max.m = max(height /  100, na.rm = T),
                         height_min.m = min(height / 100, na.rm = T)) %>%
        dplyr::group_by(scenario, year, species) %>%
        dplyr::summarise_at(.vars = c("ba_sum.m2",
                                      "sn_sum", "agb_sum.t", "LAI_mn",
                                      "height_mn.m", "height_min.m", "height_max.m"),
                            .funs = list(patchsm = sum, patchvar = var), na.rm = F) %>%
        dplyr::ungroup()

    subSim.ha2 <- subSim.ha %>%
        # calculate state variables per ha
        dplyr::mutate(StemNumber.ha = (sn_sum_patchsm / (kPatchSize*runN) * 10000), # m2 > ha
                      BasalArea.m2.ha = (ba_sum.m2_patchsm  / (kPatchSize*runN) * 10000),
                      AbovegroundBiomass.t.ha = agb_sum.t_patchsm / (kPatchSize*runN) * 10000,
                      LAIMean = LAI_mn_patchsm / runN,
                      HeightMean.m = height_mn.m_patchsm / runN,
                      HeightMin.m = height_min.m_patchsm / runN,
                      HeightMax.m = height_max.m_patchsm / runN,
                      StemNumber.ha_var = sn_sum_patchvar,
                      BasalArea.m2.ha_var = ba_sum.m2_patchvar,
                      AbovegroundBiomass.t.ha_var = agb_sum.t_patchvar,
                      LAIMean_var = LAI_mn_patchvar,
                      HeightMean.m_var = height_mn.m_patchvar,
                      HeightMin.m_var = height_min.m_patchvar,
                      HeightMax.m_var = height_max.m_patchvar) %>%
        dplyr::select(!contains(c("_patchsm", "_patchvar")))
    return(subSim.ha2)
}


#' Function prepare_db.szdistvar
#'
#' It can be used to prepare simulation data saved in the cohort.db. It calculates
#' total stem number in n/ha and total basal area in m^2/h across dbh classes per tree species
#' averaged over all patches. It also calculates the variances across patches of the various forest attributes.
#' @param sd tibble: data frame containing the simulation data from the cohort database.
#' Use function 'read_forclimdb' to produce it.
#' @param kPatchSize Num. Enter the size of a single patch in m^2. Use the same parameter value as it is given in
#' the site xml.
#' @param calipTh Num: Enter the minimum dbh of the trees that are considered in your results,
#' e.g., enter 'kInitDbh' from site xml.'. Default = 1.27cm.
#' @param runN Num: Number of patches, i.e. enter same number as parameter 'runID' in setup xml, with no default.
#' @param dbhClass Num: Width of dbh classes in which you would want to divide your tree size distributions into - Default = 4.0 cm.
#' @return A data set frame which contains mean stem number in n/ha and mean basal area in m^2/h
#' averaged over all patches or runIds - per species. Default = 1.27 cm.
#' @import dplyr
#' @importFrom magrittr %>%
#' @importFrom stats sd var
prepare_db.szdistvar <- function(sd, kPatchSize, runN, calipTh = 1.27, dbhClass = 4.0){
    # throw error message
    if (missing(kPatchSize)) stop("Argument 'kPatchSize' is missing with no default value. See corresponding ForClim-Sites.xml: Parameter 'kPatchSize'")
    if(missing(sd)) stop("Argument 'sd' is missing with no default value. Provide data in form of cohort.db. It can be imported using 'read_forclim_db'")
    if (missing(runN))
        stop("Argument 'runN' is missing with no default value.")
    # Handling of warnings during package check() for
    # "no visible binding for global variables"
    scenario <- species <- DbhClass.cm <- DbhClass.m <- NULL
    LAI <- LAI_mn_patchsm <- LAI_mn_patchvar <- agb_chrt.kg <- agb_sum.t_patchsm <- NULL
    agb_sum.t_patchvar <- ba_chrt.m2 <- ba_sum.m2_patchsm <- ba_sum.m2_patchvar<- NULL
    brbiomass <- diameter <- dinc <- folbiomass <- height <- height_max.m_patchsm<- NULL
    height_max.m_patchvar <- height_min.m_patchsm <- height_min.m_patchvar<- NULL
    height_mn.m_patchsm <- height_mn.m_patchvar <- run <- runN <- sn_sum<- NULL
    sn_sum_patchsm <- sn_sum_patchvar <- stembiomass <- subSimSzDist.ha <- trees<- year<- NULL

    subSim.ha <- sd %>% # cohort DB: every cohort (here tree) per patch (200)
        dplyr::filter(diameter >= calipTh) %>% # remove trees with dbh < threshold
        # ba & sn je cohorte, unit transformation cm > m
        dplyr::mutate(ba_chrt.m2 = (0.5 * diameter/100)^2 * pi * trees,
                      agb_chrt.kg = (brbiomass + folbiomass + stembiomass),
                      DbhClass.cm = cut(diameter, breaks = seq(from = 0, to = 224, by = dbhClass),
                                        labels = seq(from = dbhClass/2,
                                                     to = 224 - (dbhClass/2), by = dbhClass)),
                      DbhClass.cm = as.integer(as.character(DbhClass.cm)),
                      DbhClass.m = DbhClass.cm/100) %>%
        # calculate averages per patch (= run)
        dplyr::group_by(scenario, year, species, DbhClass.cm, DbhClass.m, run) %>%
        # calculate state variables on simulation area level per species and year (z.B. je 400m2 * 200 patches)
        dplyr::summarise(dbh_mn.m = mean(diameter/100, na.rm = T), # mean dbh per species; unit transformatin cm -> m
                         ba_sum.m2 = sum(ba_chrt.m2, na.rm = T), # (z.B. je 400m2 * 200 patches)
                         sn_sum = sum(trees, na.rm = T), # (z.B. je 400m2 * 200 patches)
                         agb_sum.t = sum(agb_chrt.kg/1000, na.rm = T), # kg -> t
                         LAI_mn = mean(LAI, na.rm = T),
                         dinc_mn.m = mean(dinc/100*sn_sum, na.rm = T), # cm > m
                         height_mn.m = mean(height / 100, na.rm = T), # cm > m
                         height_max.m = max(height /  100, na.rm = T),
                         height_min.m = min(height / 100, na.rm = T)) %>%
        dplyr::group_by(scenario, year, species, DbhClass.cm, DbhClass.m) %>%
        dplyr::summarise_at(.vars = c("ba_sum.m2",
                                      "sn_sum", "agb_sum.t", "LAI_mn",
                                      "height_mn.m", "height_min.m", "height_max.m"),
                            .funs = list(patchsm = sum, patchvar = var), na.rm = T) %>%
        dplyr::ungroup()

    subSim.ha2 <- subSim.ha %>%
        # calculate state variables per ha
        dplyr::mutate(StemNumber.ha = sn_sum_patchsm / (kPatchSize*runN) * 10000, # m2 > ha
                      BasalArea.m2.ha = ba_sum.m2_patchsm  / (kPatchSize*runN) * 10000,
                      AbovegroundBiomass.t.ha = agb_sum.t_patchsm / (kPatchSize*runN) * 10000,
                      LAIMean = LAI_mn_patchsm / runN,
                      HeightMean.m = height_mn.m_patchsm ,
                      HeightMin.m = height_min.m_patchsm ,
                      HeightMax.m = height_max.m_patchsm ,
                      StemNumber.ha_var = sn_sum_patchvar,
                      BasalArea.m2.ha_var = ba_sum.m2_patchvar,
                      AbovegroundBiomass.t.ha_var = agb_sum.t_patchvar,
                      LAIMean_var = LAI_mn_patchvar,
                      HeightMean.m_var = height_mn.m_patchvar,
                      HeightMin.m_var = height_min.m_patchvar,
                      HeightMax.m_var = height_max.m_patchvar) %>%
        dplyr::select(!contains(c("_patchsm", "_patchvar")))

    # function output
    return(subSim.ha2)
}

