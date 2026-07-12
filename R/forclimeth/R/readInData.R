#' Function read_forclimdb
#'
#' It imports selected simulation results from ForClim's 'cohorts.db' using a SQLite query.
#' @param pathDB Char. Path to 'yourForClimProject/Results' root folder with no default.
#' @param sqlQueryCohort Char. SQLite query to extract the desired results with no default.
#' E.g., use "SELECT * FROM cohorts WHERE year BETWEEN 0 AND 100".
#' This will import all columns from db_cohorts.db of the simulation time steps 0-100.
#' @param scNameNeeded List of char strings: Specify a set of all scenarios to be read in with no default.
#' @param fast Boolean. If TRUE (default), read the databases and bind them with
#'   `data.table` (`dbGetQuery` + `rbindlist`), which is markedly faster than the
#'   previous tibble/`bind_rows` loop and returns a `data.table`. Set FALSE to keep
#'   the old behaviour and return a `tibble`.
#' @return A data frame (data.table if `fast = TRUE`) with the simulation results,
#'   one `scenario` column prepended.
#' @import XML RSQLite tibble dplyr data.table
#' @export
read_forclimdb <- function(pathDB, sqlQueryCohort, scNameNeeded, fast = TRUE){

    ## throw error message
    if(missing(pathDB)) stop("Argument 'pathDB' is missing with no default. Enter path to ForClim's ./Result' folder.")
    if(missing(sqlQueryCohort)) stop("Argument 'sqlQueryCohort' is missing with no default. Enter SQLite query for ForClim results.")
    if(missing(scNameNeeded)) stop("Argument 'scNameNeeded' is missing with no default.")

    # load interface description of DBMS
    driver <- RSQLite::dbDriver("SQLite")

    ## create list holding all paths to required db files for analyses
    allDB <- paste0(pathDB, list.files(pathDB, pattern = "\\.db$", recursive = TRUE))
    # keep file names with scenarios needed
    subDB <- allDB[grep(paste0(scNameNeeded, collapse = "|"), allDB)]
    if (length(subDB) == 0) stop("No '.db' files under 'pathDB' match 'scNameNeeded'.")

    ## read each database once and label it with its scenario
    read_one <- function(i) {
        connectDB <- RSQLite::dbConnect(driver, dbname = subDB[i])
        on.exit(RSQLite::dbDisconnect(connectDB), add = TRUE)
        tempCohort <- RSQLite::dbGetQuery(connectDB, sqlQueryCohort)
        # prepend the scenario label (scenario -> first column)
        cbind(scenario = scNameNeeded[i], tempCohort, stringsAsFactors = FALSE)
    }
    parts <- lapply(seq_along(subDB), read_one)

    ## bind into one result-data set
    if (isTRUE(fast)) {
        dataSim <- data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
    } else {
        dataSim <- dplyr::bind_rows(lapply(parts, tibble::as_tibble))
    }

    ## return data set holding all desired simulation results
    return(dataSim)

} # end read_forclim_db()




#' @title Prepares simulation data for a specific study site

#' @description
# This function prepares simulation data from aliveCohort and deadCohort databases for a specific study site.
# It calculates basal area (m2/ha), living trees (/ha), basal area dead trees (m2/ha), stem number dead trees (/ha),
# tree mortality (%/yr), and basal area increment (m2/ha).

#' @param sd.alive (tibble): Simulation data from alive trees, imported by function 'read_forclim_db'.
#' @param sd.dead (tibble): Simulation data from dead trees, imported by function 'read_forclim_db'.
#' @param kPatchSize (numeric): Size of a single FC-patch (see site.xml tag <kPatchSize>).
#' @param runN (integer): Number of FC-patches (see setup.xml > tag <runNumber>).
#' @param calipTh (numeric): Calippering threshold to filter simData according to a minimum DBH (cm). Defaults to 1.27.

#' @return A tibble containing prepared simulation data for the specified site.
#' @import dplyr
#' @importFrom magrittr %>%
#' @export
prep_sd <- function(sd.alive, sd.dead,  kPatchSize, runN, calipTh = 1.27){

  ## throw error message
  if(missing(kPatchSize)) stop("Argument 'kPatchSize' is missing with no default value. See corresponding ForClim-Sites.xml: Parameter 'kPatchSize'")
  if(missing(runN)) stop("Argument 'runN' is missing with no default value. See corresponding ForClim-Setup.xml: Parameter 'runNumber'")


  ## manipulate simulation data of deadCohort.db

  # BA and SN over time
  subSimDead.ha <- sd.dead %>% # cohort DB: every cohort (here tree) per patch (200)
    dplyr::filter(diameter >= calipTh) %>% # remove trees with dbh < threshold
    dplyr::mutate(ba_chrt.m2 = (0.5 * diameter/100)^2 * pi * dtrees,
                  agb_chrt.kg_sollins.tree = 1.35 * dtrees * 0.12 * (diameter)^2.4) %>%
    dplyr::group_by(scenario, year, species, speciesid, type) %>%
    dplyr::reframe(ba_sum.m2 = sum(ba_chrt.m2, na.rm = T) /(kPatchSize*runN) * 10000 ,
                   sn_sum = sum(dtrees, na.rm = T)/(kPatchSize*runN) * 10000 , # per hectare
    ) %>% # sum of trees per hectare
    dplyr::group_by(scenario, year, type) %>%
    dplyr::mutate(type = if_else(type == 1, "died naturally", "harvested") # for definition see: FC src species.cs line 650 and managementphase.cs line 245
    )  %>%
    dplyr::ungroup() %>%
    dplyr::rename(Year = "year", Species = "species", BasalAreaDead.m2.ha = "ba_sum.m2",
                  StemNumberDead.ha = "sn_sum") %>%
    dplyr::distinct()


  # BA and SN over time
  subSimAlive.ha <- sd.alive %>% # cohort DB: every cohort (here tree) per patch (200)
    dplyr::filter(diameter >= calipTh) %>% # remove trees with dbh < threshold
    dplyr::mutate(ba_chrt.m2 = (0.5 * diameter/100)^2 * pi * trees,
                  dinc_chrt.m = dinc/100 * trees
                  #bai = ba_actualyear - ba_previousyear
                  #bai_chrt.m2 = ((0.5 * diameter/100)^2 * pi * trees) - ((0.5*(diameter-dinc)/100)^2 * pi * trees),
                  #agb_chrt.kg_sollins.tree = 1.35 * trees * 0.12 * (diameter)^2.4
    ) %>%
    dplyr::group_by(scenario, year, species) %>%
    dplyr::reframe(ba_sum.m2 = sum(ba_chrt.m2, na.rm = T) / (kPatchSize*runN) * 10000 ,
                   sn_sum = sum(trees, na.rm = T)/ (kPatchSize*runN) * 10000 , # per hectare
                   #agb_sum.t.sollins.tree = sum(agb_chrt.kg_sollins.tree/1000, na.rm = T)/(kPatchSize*runN)* 10000 ,
                   dinc_sum.m = sum(dinc_chrt.m, na.rm = T)/(kPatchSize*runN)* 10000 ,
                   #bai_sum.m2 = sum(bai_chrt.m2)/(kPatchSize*runN)* 10000
    ) %>%
    dplyr::mutate(type = "alive")  %>%
    dplyr::ungroup() %>%
    dplyr::rename(Year = "year", Species = "species", BasalArea.m2.ha = "ba_sum.m2",
                  LivingTrees.ha = "sn_sum" ) %>% #BAI.m2.ha = 'bai_sum.m2'
    dplyr::distinct()

  subSim.ha <- left_join(subSimAlive.ha, subSimDead.ha, by = join_by(scenario, Year, Species)) %>%
    dplyr::mutate(TreeMort.percent = StemNumberDead.ha / LivingTrees.ha * 100,
                  BasalAreaIncrement.ha =  BasalArea.m2.ha - lag(BasalArea.m2.ha, default = first(BasalArea.m2.ha))) %>%
    dplyr::select(-contains('type'), -c(dinc_sum.m, speciesid))

  # return output
  return(subSim.ha)
}




#' Function read_weather
#'
#' It imports selected simulation results from ForClim's 'weatherpatch' using a SQLite query.
#' @param pathDB Char. Path to 'yourForClimProject/Results' root folder with no default.
#' @param sqlQueryWeather Char. SQLite query to extract the desired results with no default.
#' E.g., use "SELECT * FROM weatherpatch WHERE year BETWEEN 0 AND 100".
#' This will import all columns from db_cohorts.db of the simulation time steps 0-100.
#' @param scNameNeeded List of char strings: Specify a set of all scenarios to be read in with no default.
#' @param FCversion Char. This function works only with ForClim 4.1.
#' @return A data frame containing the weather and water outputs contained in the Weather table of the cohort database.
#' @import XML RSQLite tibble dplyr
#' @export
read_weather <- function(pathDB, sqlQueryWeather, scNameNeeded, FCversion = "4.1"){

    ## throw error message
    if(missing(pathDB)) stop("Argument 'pathDB' is missing with no default. Enter path to ForClim's ./Result' folder.")
    if(missing(sqlQueryWeather)) stop("Argument 'sqlQueryWeather' is missing with no default. Enter SQLite query for ForClim results.")
    if(missing(scNameNeeded)) stop("Argument 'scNameNeeded' is missing with no default.")
    if(missing(FCversion)) stop("Argument 'FCversion' is missing with no default.")
    if(FCversion == "4.0.1") stop("This output will be provided only under version 4.1")

  # Handling of warnings during package check() for
    # "no visible binding for global variables"
    key <- NULL

    # load interface description of DBMS
    driver <- RSQLite::dbDriver("SQLite")

    ## create list holding all paths to required db files for analyses
    allDB <- paste0(pathDB, list.files(pathDB, pattern = "\\.db$", recursive = TRUE))
    # keep file names with scenarios needed
    #filterScenario <- scNameNeeded#paste0("_" , scNameNeeded, "_Results")
    subDB <- allDB[grep(paste0(scNameNeeded, collapse = "|"), allDB)]

    ## import data into one result-data set
    dataSim.weather <- tibble::tibble()
    for (i in 1:length(subDB)){
        #i=1
        ## open tunnel to db
        connectDB <- RSQLite::dbConnect(driver, dbname = subDB[i])
        ## SQL query 1
        queryMeta <- RSQLite::dbSendQuery(connectDB, "SELECT * FROM metadata")
        tempMeta <- RSQLite::dbFetch(queryMeta)
        ## SQL query 2
        queryCohort <- RSQLite::dbSendQuery(connectDB, sqlQueryWeather)
        tempCohort <- RSQLite::dbFetch(queryCohort)
        ## close connetion to database
        RSQLite::dbDisconnect(connectDB)
        ## add info about simulation scenario to tempCohort
        # transform db to tibble like data set
        tempCohort <- as.tibble(tempCohort)
        # extract info about simulation scenario
        Run_ID <- tibble::tibble(scenario = scNameNeeded[i])
        tempCohort <- dplyr::bind_cols(Run_ID, tempCohort)
        ## write tempCohort into dataSim
        dataSim.weather <- dplyr::bind_rows(dataSim.weather, tempCohort)

    } # end for-loop

    ## close tunnel to db
    RSQLite::dbDisconnect(connectDB)

    ## return data set holding all desired simulation results
    return(dataSim.weather)

}
