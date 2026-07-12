#' FORCLIM water balance module: single bucket monolayer
#'
#' This function calculates selected monthly, seasonal and annual water variables (PET, AET, soil moisture and drought index) of the ForClim water balance submodel
#'
#'
#' @param syear Num. Starting year
#' @param eyear Num. ending year
#' @param kBS Num. bucket size (cm) also known as Available Water Content (AWC)
#' @param kLat Num. Latitude (deg)
#' @param Temp Tibble. Long-term mean monthly temperature (deg), in ForClim this corresponds to mT (long-term averaged temperature using at least using 30 years time period)
#' @param Precip Tibble. Monthly precipitation (cm)
#' @param mode Char. The user selects the output: "AnnualDrought", "SeasonalDrought", and "MonthlyDrought" return the annual, seasonal and monthly drought index,  "SoilMoisture", "AET" or "PET" will return the monthly soil moisture, the monthly actual and potential evapotranspiration
#'
#' @return mode
#' @export
#' @examples
#' ## Estimate monthly drought index for given weather data
#' ## uDr<-forclim_WB(syear=1865, eyear=2020,Precip=df.prcp, Temp=df.temp, kBS=15,
#' ## kLat=46.3, mode="Monthly")
#' ## uDrSe<-forclim_WB(syear=1865, eyear=2020,Precip=df.prcp, Temp=df.temp,
#' ## kBS=15, kLat=46.3, mode="Seasonal")


forclim_WB <- function(syear,eyear,Temp,Precip,kBS,kLat,mode){

  kCw = 12      # Maximum evapotranspiration rate (cm)
  kIcpt = 0.3   # Interception rate of the rainfall (in %)
  kDTT <- 5.5   # Threshold temperature (deg)
  kDays <- 30.5

  iyear = c(syear:eyear)
  nyrs = length(iyear)

  # Storage for growth response output variables (size [12 x Nyears]):
  M <- data.frame(NA,nyrs,12)
  uDr <- data.frame(NA,nyrs,12)
  SM<-data.frame(NA, nyrs,12)
  potEv <- data.frame(NA,nyrs,12)
  Dr<-data.frame(NA,nyrs,12)
  uDrSeAllYears<-matrix(NA,nyrs,12)
  uDrSeAnYears<-matrix(NA,nyrs,12)

  kA=kB=kLatPtr=gPET=gPi=gS=gD=gE=SM=NULL #required for R package
  uDrSeAllYears <- list()
  uDrAnAllYears <- list()

  #Parameters for the calculation of the heat index (empirical function; see Bugmann and Cramer 1998; T&MWB)
  kPM = 1.6; k1 = 0.2; k2 = 1.514; k3 = 6.75E-7; k4 = -7.71E-5; k5 = 0.01792; k6 = 0.49239;
  kA[1] = 1.1226; kA[2]=0.9859; kA[3]=1.0454; kA[4]=0.9708; kA[5]=0.9605; kA[6]=0.9185; kA[7]=0.9669; kA[8]=0.9892; kA[9]=0.9900;
  kA[10]=1.0600; kA[11]=1.0815; kA[12]=1.1444; kB[1]=-7.3094E-3; kB[2]=-3.8701E-3; kB[3]=-4.9231E-4; kB[4]=3.5179E-3; kB[5]=7.1453E-3;
  kB[6] = 8.4718E-3; kB[7]=7.6410E-3; kB[8]=4.9436E-3; kB[9]=1.2000E-3; kB[10]=-2.6256E-3; kB[11] = -6.3692E-3; kB[12] = -8.6598E-3

  kSlAsp = 0
  if (kSlAsp > 0) {kPMod = 1 + kSlAsp * 0.125} else {kPMod = 1 + kSlAsp * 0.063}


  #Calculation of Soil Moisture (SM) for each month and each year
  for (cyear in c(1:length(iyear)))
  {
    kHi = 0; for (t in 1:12) {kHi = kHi + (max(c(0, k1 * Temp[cyear,t])))^k2}
    kC = ((k3 * kHi + k4) * kHi + k5) * kHi + k6
    for (t in 1:12) {kLatPtr[t] = kA[t] + kB[t] * kLat}
    for (t in 1:12) {SM[t] = kBS}   # Initial values for state variables
    gPs = 0                         # Infiltrated precipitation

    uAET=NULL; uSM=NULL;
    for (t in 1:12)
    {
      gPET[t] = kPM * kPMod * kLatPtr[t] * (10 / kHi * max(c(Temp[cyear,t],0)))^kC
      gPi[t] = min(c(kIcpt * Precip[cyear,t], gPET[t])) #intercepted precipitation
      gPs = Precip[cyear,t] - gPi[t] #infiltrated precipitation
      gS[t] = min(c(kBS, kCw)) * SM[t] / kBS #supply function (SM)

      gD[t] = gPET[t] - gPi[t] #demand function (DM)

      gE[t] = min(c(gS[t], gD[t])) #evapotranspiration from the soil

      ## Avoid negative soil moisture values
      if (t <= 11) {SM[t + 1] = max(c(min(c(SM[t] + (gPs - gE[t]), kBS)), 0))}
      if(gD[t] != 0) {Dr[t] <- 1.0- gE[t]/gD[t]} else {Dr[t] <- 0.0} #check with Hussain

      ## Actual, potential evapotranspiration, soil moisture and drought index at monthly resolution:
      uAET[t] = gE[t] + gPi[t];
      potEv[cyear,t] = gPET[t]
      M[cyear,t] = SM[t]
      uDr[cyear,t]=Dr[t]

    }

    # Annual drought index
    uDrAn <- 0.0
    uDrAnCount <- 0
    for(m in 1:12){
      if(Temp[1,m]>=kDTT) {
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

    #OBS HERE done for NORTHERN HEMISPHERE
    for(m in 4:10){
      if(Temp[1,m]>=kDTT){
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

    #}  # end loop for month
  }   # end loop for year

  if (mode == "AnnualDrought") {
    return (as.data.frame(matrix(unlist(uDrAnAllYears),nrow=length(uDrAnAllYears),byrow=TRUE)))
  } else if (mode == "SeasonalDrought") {
    return (as.data.frame(matrix(unlist(uDrSeAllYears),nrow=length(uDrSeAllYears),byrow=TRUE)))
  }
  if(mode=="MonthlyDrought"){
    return(data.frame(uDr))
  } else if (mode=="SoilMoisture"){
    return(data.frame(M))
  }
  if(mode=="AET"){
    return(data.frame(uAET))
  } else if (mode=="PET"){
    return(data.frame(potEv))
  }
}
