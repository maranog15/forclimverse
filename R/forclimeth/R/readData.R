#' Artificial weather timeseries data

#' Artificial monthly weather data are provided. They represent monthly values of mean temperature and precipitation.
#' These data should used when running the atWeatherXml() or forclim_WB() functions.
#'
#' @docType data
#'
#' @usage read_delim(system.file("extdata", "df_wts.csv", package = "forclimeth"), delim = ",")
#'
#' @format An object of class \code{"cross"}; see \code{\link[qtl]{read.cross}}.
#'
#' @keywords data sets
#'



#' Example soil data

#' These data represent artificially generated soil data for a random site. They should be feed in the calc_kBS() function
#' in order to be able to calculate the site-specific available water capacity.
#'
#' @docType data
#'
#' @usage read_delim(system.file("extdata", "df_soil.csv", package = "forclimeth"), delim = ";")
#'
#' @format An object of class \code{"cross"}; see \code{\link[qtl]{read.cross}}.
#'
#' @keywords data sets
#'
#' @source Please see examples to explore how the data were created.


#' Example inventory data

#' These data represent artificially inventory data over a 10 hectare surface covered by a spruce (Picea abies) monoculture.
#' The data are required for the both make_ and create_ state.ibm() functions.
#'
#' @docType data
#'
#' @usage read_delim(system.file("extdata", "df_inventory.csv", package = "forclimeth"), delim = ",")
#'
#' @format An object of class \code{"cross"}; see \code{\link[qtl]{read.cross}}.
#'
#' @keywords data sets
#'
#' @source Please see examples to explore how the data were created.

