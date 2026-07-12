#' Function mT
#'
#' This function returns the long-term year averaged monthly temperature data required in the forclim_WB() and in the create_weatherxml() functions.
#'
#' @param year.ini Num. Initial year of timeseries
#' @param year.last Num. ending year of timeseries
#' @param n Num. Number of years in which mT should ne calculated. Default should be 30 years.
#' @param df.temp Tibble. A dataframe containing monthly temperature (column,deg C) per year (column). The user can retrieve a sample df by loading the ForDrought R package and checking the ForDrought::df.temp file.
#' @return df: df.temp.30y
#' @import dplyr
#' @importFrom magrittr %>%
#' @export
#'
mT<-function(year.ini, year.last, n, df.temp)

{

  Year <- Month <- NULL

  mT <- list(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)
  for(m in 1:12) {
    mT[[m]] <- 0
    year_count <- 0
    for (y in year.ini:year.last) {
      year_slice <- df.temp[df.temp$Year == y,]
      if (count(year_slice) == 12) {
        year_count <- year_count + 1
        month_slice <- year_slice[year_slice$Month == m,]
        #
        ind <- seq(from = year.ini, to = year.last, by = n)
        df.temp$thirty <- findInterval(df.temp$Year, ind)
        df.temp.mT <- stats::aggregate(temp ~ thirty + Month, data = df.temp, FUN = mean)
        names(df.temp.mT)[names(df.temp.mT) == 'temp'] <- 'mT'

        mT[[m]] <- mT[[m]] + month_slice$temp
      }
    }
    if (year_count != 0) {
      mT[[m]] <- mT[[m]] / year_count
      mT[[m]]<-round(as.numeric(as.character(mT[[m]])),2) # round x 2
    }

  }

  df.temp2<-dplyr::inner_join(df.temp, df.temp.mT)
  df.30y<- df.temp2 %>% dplyr::select(Year,Month,mT)

  df.temp.30y <- tidyr::pivot_wider(df.30y, names_from = Month, values_from = mT)

names(df.temp.30y)[names(df.temp.30y) == "1"] <- "Jan"
names(df.temp.30y)[names(df.temp.30y) == "2"] <- "Feb"
names(df.temp.30y)[names(df.temp.30y) == "3"] <- "Mar"
names(df.temp.30y)[names(df.temp.30y) == "4"] <- "Apr"
names(df.temp.30y)[names(df.temp.30y) == "5"] <- "May"
names(df.temp.30y)[names(df.temp.30y) == "6"] <- "Jun"
names(df.temp.30y)[names(df.temp.30y) == "7"] <- "Jul"
names(df.temp.30y)[names(df.temp.30y) == "8"] <- "Aug"
names(df.temp.30y)[names(df.temp.30y) == "9"] <- "Sep"
names(df.temp.30y)[names(df.temp.30y) == "10"] <- "Oct"
names(df.temp.30y)[names(df.temp.30y) == "11"] <- "Nov"
names(df.temp.30y)[names(df.temp.30y) == "12"] <- "Dec"

  df.temp.30y<-df.temp.30y %>% tibble::remove_rownames() %>% tibble::column_to_rownames(var="Year")
}
