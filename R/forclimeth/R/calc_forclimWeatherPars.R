#' Function calc_siteweather
#'
#' Function takes monthly weather data of the format described under parameter
#' 'datamonthly' to derive the climate parameters used in ForClim's site xml.
#'
#' @param datamonthly Tibble. A data frame that contains monthly weather data, e.g. in the same format as produced by
#' the function 'tidy_daymetmonthly'.
#' The columns siteId, lon, lat, var, month and monthlyVal must be present.
#' siteId: Char or Num. ID of study site
#' lon, lat: Num. longitude and latitude of the study site,
#' var: Char. specification of variable. Note: "prcp" in mm and "tavg" in ?C must be included in the column var.
#' month: Date of format yyyy-mm-dd with one value per month
#' monthlyVal: Num. Monthly value of weather variable in long data format, meaning 'var' should
#' specify the type of variable and 'monthlyVal' its value. Long format means all
#' variables are listed underneath each others.#'
#' @param var Char vector. Vector naming the weather variables in 'datamonthly.'
#' Defalut "prcp" and "tavg".
#' @return A data frame containing ID of month, name of month, mT, sdT, mP, sdP, rTP. For further information
#' on the parameters see ForClim's documentation.
#' @import dplyr tidyr stringr broom
#' @importFrom lubridate month
#' @importFrom stats cor.test sd var
#' @export
calc_siteWeather <- function(datamonthly, var = c("prcp", "tavg")) {

    ## throw error message
    if(missing(datamonthly)) stop("Argument 'datamonthly' is missing with no default value.
                                  E.g., use 'read_daymet()' to import daymet data,
                                  and then, use 'tidy_daymetmonthly()' to create it!")
    # Handling of warnings during package check() for
    # "no visible binding for global variables"
    name <- prcp <- ID <- tave <- model <- mT <- sdT <- mP<- sdP <- estimate <- year <- NULL

    # prepare data
    subdatamonthly <- datamonthly %>%
        # spread climatic variables from long to wide file format
        tidyr::pivot_wider(names_from = var, values_from = c("monthlyVal"), names_sep = ".") %>%
        # extract month
        dplyr::mutate(ID = lubridate::month(month),
                      name = as.character(lubridate::month(month, label = T, abbr = T,
                                                           # in English
                                                           locale = Sys.setlocale("LC_COLLATE", "C"))),
                      name = stringr::str_to_lower(name),
                      prcp_log = log((prcp/10)+1) ) %>% # log naturalis transformation and unit transformation mm->cm
        # in cm not mm!! in FC: ln(mP+1); natural log is default of log()

        # compute FC-parameter values for weather in site.xml
        dplyr::group_by(ID, name) %>%
        dplyr::summarise_at(vars("prcp_log", "tave"), list(mean = mean, sd = sd), na.rm= T) %>% # calculate long-term means and sds of monthly mean Temp. and monthly Prcp. sums
        dplyr::ungroup()

    # add 13th month to tibble: dec of previous year = dec of current year
    t3 <- subdatamonthly %>%
        dplyr::filter(ID == 12) %>%
        dplyr::mutate(ID = 0)
    t4 <- dplyr::bind_rows(t3, subdatamonthly) %>%
        dplyr::mutate(ID = dplyr::if_else(ID < 10, paste0("0", as.character(ID)), as.character(ID)))

    # calculate rTP
    rTPprep <- datamonthly %>% #left_join(t1, datamonthly, by = c("lon", "lat")) %>%
        # spread climatic variables from long to wide file format
        tidyr::pivot_wider(names_from = var, values_from = c("monthlyVal"), names_sep = ".") %>%
        # extract month
        dplyr::mutate(year = lubridate::year(month),
                      name = as.character(lubridate::month(month, label = T, abbr = T,
                                                           # in English
                                                           locale = Sys.setlocale("LC_COLLATE", "C"))),
                      name = stringr::str_to_lower(name),
                      prcp = log((prcp/10)+1)) %>% # in cm not mm! n FC: ln(mP+1); natural log is default of log()
        dplyr::select(name, year, prcp, tave)
    # nest data
    rTPnest <- rTPprep %>%
        dplyr::group_by(name) %>%
        tidyr::nest()

    # create correlation function
    # the function 'crosscorr_rTP()' defines the cross correlation test
    # !!! in FC documentation V4.0, Tab. 2, rTP is defined as "long-term monthly cross-correlation of T and P". But one should use the Pearson's correlation coefficient for samples and not the cross-correlation. These are two completely different methods and it is documented incorrectly!!!
    # crosscorr_rTP <- function(df){
    #   stats::ccf(df$prcp, df$tave) %>% broom::tidy()
    # }
    # the function 'crosscorr_rTP()' defines the cross correlation test
    prearsoncorr_rTP <- function(df){
        stats::cor.test(df$prcp, df$tave) %>% broom::tidy()
    }
    # apply correlation
    rTPnest <- rTPnest %>%
        dplyr::mutate(model = purrr::map(data, prearsoncorr_rTP))
    # unnest data
    rTP <- rTPnest %>%
        dplyr::select(-data) %>%
        tidyr::unnest(cols = c(model)) %>%
        dplyr::mutate(rTP = estimate) %>%
        dplyr::select(name, rTP)
    # merge data
    weatherFC <- left_join(t4, rTP, by = "name") %>%
        round_df(digits = 4) %>%
        dplyr::rename(mT = "tave_mean", sdT = "tave_sd", mP = "prcp_log_mean", sdP = "prcp_log_sd") %>%
        ### Beware! ORDER MUST BE: ID, name, mT, sdT, mP, sdP, rTP. The col's order of climate parameters matters!!!
        dplyr::select(ID, name, mT, sdT, mP, sdP, rTP)

    #function output
    return(weatherFC)
} # end calc_siteWeather.daymet()

