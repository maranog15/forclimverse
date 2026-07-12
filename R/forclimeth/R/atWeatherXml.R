#' Function create_weatherxml
#'
#' Function 'create_weatherxml' prepares and saves on device the weather xml file. This file is needed when isWeather=T in the Setup.xml file. This will allow the user to run simulations with weather timeseries.
#' @param filename (char): assign a name to the weather.xml file
#' @param outPathXml (char): working directory into which your setup xml should be located.
#' @param df (tibble): Dataframe containing all parameters required for weather.xml The df should contain 4 columns: Year column (num), Month column (num), monthly prcp (cm) and monthly temperature (deg Celsius.)
#' @param year.ini (vector): starting year of weather timeseries
#' @param year.last (vector): ending year of weather timeseries
#' @param ny (int): number of years over which mT will be calculated. We advise to use ny=30 #TODO: yes add warning message AND state that multiple xml cannot be created with one function call
#' @param FCversion (char): Version of ForClim with default "4.0.1". or the new "4.1."
#' @param initTime Int. Start time of the simulation with no default. Same as in Setup.xml
#' @param RS (Char): Randomly re-sample first 30 years of climate data to retrieve the 30 years pre-climate conditions. Default set to False.
#' @return No variable will be returned. Function writes the setup xml onto your device.
#' @import XML stats
#' @export

# Main function to create weather XML with optional resampling
create_weatherxml <- function(df, year.ini, year.last, ny, outPathXml, filename, FCversion = "4.1", initTime, RS = "False") {

  if(missing(initTime)) stop("Argument 'initTime' is missing with no default.")

  Year<-NULL

  # Perform resampling if RS is True
  if (RS == "True") {
    # Function to resample weather data
    resample_weather_data <- function(df, year.ini, ny = 30) {
      # Extract the first n_years of data for resampling
      initial_data <- df %>% filter(Year >= year.ini & Year < (year.ini + ny))

      # Create an empty dataframe to store the resampled data
      resampled_data <- data.frame()

      # Loop through each month to maintain monthly consistency
      for (Month in 1:12) {
        # Filter the data for the current month
        month_data <- initial_data %>% filter(Month == Month)

        # Randomly sample rows with replacement
        sampled_month_data <- month_data %>% sample_n(ny, replace = TRUE)

        # Assign new years to the sampled data
        sampled_month_data$Year <- (year.ini - ny):(year.ini - 1)

        # Combine the resampled data
        resampled_data <- bind_rows(resampled_data, sampled_month_data)
      }

      # Combine the resampled data with the original dataframe
      df <- bind_rows(resampled_data, df)

      return(df)
    }
  }

  statein.FC <- xmlOutputDOM("weatherData")
  statein.FC$addTag("version", FCversion)

  mT <- list(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)
  for(m in 1:12) {
    mT[[m]] <- 0
    year_count <- 0
    for (y in year.ini:year.last) {
      year_slice <- df[df$Year == y,]
      if (nrow(year_slice) == 12) {
        year_count <- year_count + 1
        month_slice <- year_slice[year_slice$Month == m,]
        ind <- seq(from = year.ini, to = year.last, by = ny)
        df$thirty <- findInterval(df$Year, ind)
        df.mT <- stats::aggregate(temp ~ thirty + Month, data = df, FUN = mean)
        names(df.mT)[names(df.mT) == 'temp'] <- 'mT'

        mT[[m]] <- mT[[m]] + month_slice$temp
      }
    }
    if (year_count != 0) {
      mT[[m]] <- mT[[m]] / year_count
      mT[[m]] <- round(as.numeric(as.character(mT[[m]])), 2)
    }
  }

  for (y in year.ini:year.last) {
    year_slice <- df[df$Year == y,]
    if (nrow(year_slice) == 12) {
      statein.FC$addTag("year", attrs = c("id" = y), close = FALSE)

      # month id = 0 is the PREVIOUS year's December (Dec of y-1), so within a
      # given year month 0 (last year's Dec) and month 12 (this year's Dec) are
      # NOT identical. Only for the very first year (no prior December available)
      # do we fall back to this year's December.
      prevDec_slice <- df[df$Year == (y - 1) & df$Month == 12, ]
      if (nrow(prevDec_slice) == 1) {
        dec0_slice <- prevDec_slice
      } else {
        dec0_slice <- year_slice[year_slice$Month == 12, ]
      }

      mTcur <- df.mT[df.mT$thirty == dec0_slice$thirty,]
      mTcur <- round((mTcur[mTcur$Month == 12,])$mT, 2)

      statein.FC$addTag(paste("month id=", 0, " temp=",
                              dec0_slice$temp, " prec=",
                              dec0_slice$prcp, " mT=",
                              mTcur, "", sep = "\""))

      for(m in 1:12) {
        month_slice <- year_slice[year_slice$Month == m,]

        mTcur <- df.mT[df.mT$thirty == month_slice$thirty,]
        mTcur <- round((mTcur[mTcur$Month == m,])$mT, 2)

        statein.FC$addTag(paste("month id=", m, " temp=",
                                month_slice$temp, " prec=",
                                month_slice$prcp, " mT=",
                                mTcur, "", sep = "\""))
      }

      statein.FC$closeTag("year")
    }
  }

  weatherfile <- paste0(outPathXml, filename)
  cat(saveXML(statein.FC$value(), file = file.path(weatherfile)))

  if(year.ini == initTime) stop("You need to provide 30 years climatic data prior to your first simulation year(check iniTime). Please set argument RS to TRUE to automatically resample the first 30 years of your weather timeseries. Alternatively, you can set the argument RS to False BUT then you need to provide a 30 years weather timeseries prior to iniTime.")
}
