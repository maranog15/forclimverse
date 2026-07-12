#' Function mT
#'
#' This function returns the 30 year average of monthly temperature data
#'
#' @param year.ini vec: initial year of timeseries
#' @param year.last vec: ending year of timeseries
#' @param df.temp df: dataframe with monthly temperature (column,deg C) per year (column). Check the ForDrought::df.temp as an example.
#' @return df: df.temp.30y
#' @import dplyr
#' @importFrom magrittr %>%
#' @export
#'
mT<-function(year.ini, year.last,df.temp)

{
  # Handling of warnings during package check() for
  # "no visible binding for global variables"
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
        ind <- seq(from = 1931, to = 2019, by = 30)
        df.temp$thirty <- findInterval(df.temp$Year, ind)
        df.temp.mT <- stats::aggregate(tave ~ thirty + Month, data = df.temp, FUN = mean)
        names(df.temp.mT)[names(df.temp.mT) == 'tave'] <- 'mT'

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

#' Function forclim_WB
#'
#' This function returns the ForClim drought index, soil moisture, potential and actual evapotranspiration at different temporal resolution (monthly, annual/seasonal)
#'
#' @param syear vec: initial year of timeseries
#' @param eyear vec: ending year of timeseries
#' @param mT df: monthly temperature (deg C) averaged over 30 years (climatic normal). Can be calculated using the mT() function. The returned df should be named "df.temp.30y"
#' @param prcp df: monthly precipitation (cm)
#' @param kBS vec: available water content (bucket size, cm). Can be calculated by using the calc_kBS() function.
#' @param kLat vec: latitude (deg, wgs 84 reference system)
#' @param kSlAsp vec: aspect (N,S) default set to 0. Can be calculated by using the calc_kSlAsp() function.
#' @param mode char: choose among "Monthly", "Seasonal", "Annual", "PET", "AET" and "SM". "Monthly" returns monthly values of the drought index, "Seasonal" returns values of the drought index along the growing season,"Annual" returns annual values of the drought index, "PET" returns monthly values of the potential evapotranspiration, AET returns monthly values of the actual evapotranspiration, "SM" returns returns monthly values of the soil moisture.
#' @import dplyr
#' @importFrom magrittr %>%
#' @export
#'

forclim_WB <- function(syear,eyear,mT,prcp,kBS,kLat,kSlAsp,mode)
{

  kCw = 12      # Maximum evaporation rate
  kIcpt = 0.3   # Interception rate of the rainfall
  kDTT <- 5.5   # Development threshold temperature
  kDays <- 30.5

  iyear = c(syear:eyear)
  nyrs = length(iyear)

  # Storage for bioclimatic output variables (size [12 x Nyears]):
  M <- data.frame(NA,nyrs,12)
  uDr <- data.frame(NA,nyrs,12)
  SM<-data.frame(NA, nyrs,12)
  potEv <- data.frame(NA,nyrs,12)
  Dr<-data.frame(NA,nyrs,12)
  uDrSeAllYears<-matrix(NA,nyrs,12)
  uDrSeAnYears<-matrix(NA,nyrs,12)

  kA=kB=kLatPtr=gPET=gPi=gS=gD=gE=SM=NULL

  #Parameters for the calculation of the heat index (empirical function; see Bugmann and Cramer 1998)
  kPM = 1.6; k1 = 0.2; k2 = 1.514; k3 = 6.75E-7; k4 = -7.71E-5; k5 = 0.01792; k6 = 0.49239;
  kA[1] = 1.1226; kA[2]=0.9859; kA[3]=1.0454; kA[4]=0.9708; kA[5]=0.9605; kA[6]=0.9185; kA[7]=0.9669; kA[8]=0.9892; kA[9]=0.9900;
  kA[10]=1.0600; kA[11]=1.0815; kA[12]=1.1444; kB[1]=-7.3094E-3; kB[2]=-3.8701E-3; kB[3]=-4.9231E-4; kB[4]=3.5179E-3; kB[5]=7.1453E-3;
  kB[6] = 8.4718E-3; kB[7]=7.6410E-3; kB[8]=4.9436E-3; kB[9]=1.2000E-3; kB[10]=-2.6256E-3; kB[11] = -6.3692E-3; kB[12] = -8.6598E-3

  # Adjustment of PET based on the slope and aspect
  # Slope and aspect parameter [0=flat; -2=north >30°; +2=south >30°; -1=north <30°; +1=south <30°]
  # For the calculation of the slope and aspect parameter see Schumacher (2004) Ph.D. Thesis, ETH Zurich
  #   http://dx.doi.org/10.3929/ethz-a-004818825
  kSlAsp = 0
  if (kSlAsp > 0) {kPMod = 1 + kSlAsp * 0.125} else {kPMod = 1 + kSlAsp * 0.063}
  uDrSeAllYears <- list()
  uDrAnAllYears <- list()

  #Calculation of Soil Moisture (SM) for each month of each year
  for (cyear in c(1:length(iyear)))
  {
    kHi = 0; for (t in 1:12) {kHi = kHi + (max(c(0, k1 * mT[cyear,t])))^k2}
    kC = ((k3 * kHi + k4) * kHi + k5) * kHi + k6
    for (t in 1:12) {kLatPtr[t] = kA[t] + kB[t] * kLat}
    for (t in 1:12) {SM[t] = kBS}   # Initial values for state variables
    gPs = 0                         # Infiltrated precipitation

    uAET=NULL; uSM=NULL;
    for (t in 1:12)
    {
      gPET[t] = kPM * kPMod * kLatPtr[t] * (10 / kHi * max(c(mT[cyear,t],0)))^kC
      gPi[t] = min(c(kIcpt * prcp[cyear,t], gPET[t])) #intercepted precipitation (Pi)
      gPs = prcp[cyear,t] - gPi[t] #infiltrated precipitation (Ps)
      gS[t] = min(c(kBS, kCw)) * SM[t] / kBS; #supply function (SM)

      gD[t] = gPET[t] - gPi[t] #demand function (DM)

      gE[t] = min(c(gS[t], gD[t])) #evapotranspiration from the soil (EM)

      ## Error catching for avoiding negative soil moisture values
      if (t <= 11) {SM[t + 1] = max(c(min(c(SM[t] + (gPs - gE[t]), kBS)), 0))}
      if(gD[t] != 0) {Dr[t] <- 1.0- gE[t]/gD[t]} else {Dr[t] <- 0.0}

      ## Actual and potential evapotranspiration, soil moisture and drought index at monthly resolution:
      uAET[t] = gE[t] + gPi[t];
      potEv[cyear,t] = gPET[t]
      M[cyear,t] = SM[t]
      uDr[cyear,t]=Dr[t]
    }

    # Annual drought index
    uDrAn <- 0.0
    uDrAnCount <- 0
    for(m in 1:12){
      if(mT[1,m]>=kDTT) {
        uDrAnCount <- uDrAnCount + 1
        if (gD[m] != 0) {
          uDrAn <- uDrAn + (gE[m]/gD[m])
        } else {
          uDrAn <- uDrAn + 1
        }
      }
    }

    if(uDrAnCount != 0) {
      uDrAn <- 1 - (uDrAn/uDrAnCount)
    }
    uDrAnAllYears <- append(uDrAnAllYears, uDrAn)

    # Seasonal drought index
    uDrSe <- 0.0
    uDrSeCount <- 0

    #Obs here done for Northern Hemisphere (TODO: correct for south)
    for(m in 4:10){
      if(mT[1,m]>=kDTT){
        uDrSeCount <- uDrSeCount + 1
        if (gD[m] != 0) {
          uDrSe <-  uDrSe + (gE[m]/gD[m])
        } else {
          uDrSe <- uDrSe + 1
        }
      }
    }

    if (uDrSeCount != 0) {
      uDrSe <- 1 - (uDrSe/uDrSeCount)
    }

    uDrSeAllYears <- append(uDrSeAllYears, uDrSe)

  }   # end loop for year

  if(mode=="Monthly"){
    return(data.frame(uDr))
  }
  if (mode == "Annual") {
    return (as.data.frame(matrix(unlist(uDrAnAllYears),nrow=length(uDrAnAllYears),byrow=TRUE)))
  } else if (mode == "Seasonal") {
    return (as.data.frame(matrix(unlist(uDrSeAllYears),nrow=length(uDrSeAllYears),byrow=TRUE)))
  }
  if(mode=="PET"){
    return(data.frame(potEv))
  } else if (mode=="SM"){
    return(data.frame(SM))
  } else if (mode=="AET"){
    return(data.frame(uAET))
  }

}
