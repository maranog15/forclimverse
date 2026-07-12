#' Function calc_kBS
#'
#' Calculate available water content in cm, known in ForClim as Bucket Size (kBS)
#'
#' @param df.soil Tibble. The user provides soil textural properties as sand, silt, clay, (upper and lower boundary), thickness, gravel content per genetic horizon
#' @param mode Char. The user selects a pedotransfer function. Default set to mode == 1 which selects the ROSETTA model, else mode==2 will select the Wessoleck (2009) pedotransfer function, else mode==3 will select the Puhlmann H, von Wilpert K (2011).
#' @param soildepth int (mm) Define soil depth in mm. Default value is 1000 mm
#' @param FCversion Char. Version of ForClim with default "4.0.1". Else choose "4.1" if distributed soil properties are need (if you want to run simulations using weather timeseries)
#' @import soilDB
#' @import LWFBrook90R
#' @import data.table
#' @export
#' @references
#'
#' Python ROSETTA model: \url{http://www.u.arizona.edu/~ygzhang/download.html}.
#'
#' Yonggen Zhang, Marcel G. Schaap (2017)
#' Weighted recalibration of the Rosetta pedotransfer model with improved estimates of hydraulic parameter distributions and summary statistics (Rosetta3).
#' \emph{Journal of Hydrology}. 547: 39-53. \doi{10.1016/j.jhydrol.2017.01.004}.
#'
#' Puhlmann H, von Wilpert K (2011)
#' Testing and development of pedotransfer functions for water retention and
#' hydraulic conductivity of forest soils.
#' \emph{Waldökologie, Landschaftsforschung und Naturschutz} 12, pp. 61-71
#'
#' Wessolek G, Kaupenjohann M and Renger H (2009)
#' Bodenphysikalische Kennwerte und Berechnungsverfahren für die Praxis.
#' \emph{Bodenökologie und Bodengenese} 40, Berlin, Germany
#'
#'

calc_kBS<-function(df.soil, mode=1, FCversion="4.0.1", soildepth=1000){

  lower<-upper<-gravel<-x<-y<-progressive_sum<-variable<-specie<-Time<-Year<-awc_mm<- alpha<- as.data.frame<- awc_vol<- fc_vol<- npar<- pwp_vol<- thick<- thr<- ths<-":="<-"."<-NULL

  if(mode =="1"){

    #ROSETTA model
    r <- soilDB::ROSETTA(df.soil, vars = c('sand', 'silt', 'clay'), v="3")

    # generate VG model curve
    res <- lapply(1:nrow(r), function(i) {

      # model bounds provided in kPA of suction
      vg <- soilDB::KSSL_VG_model(VG_params = r[i, ], phi_min = 10^-3, phi_max=10^6)

      # extract curve and add texture ID
      m <- vg$VG_curve
      m$texture <- r$tex[i]

      return(m)
    })

    # flatten to data.frame
    res <- do.call('rbind', res)

    # estimate available water capacity
    awc <- lapply(1:nrow(r), function(i) {

      # model bounds are given in kPA of suction
      vg <- soilDB::KSSL_VG_model(VG_params = r[i, ], phi_min = 10^-3, phi_max=10^6)

      # extract VWC at specific matric potentials
      d <- data.frame(
        texture = r$tex[i],
        sat = vg$VG_function(0),
        fc = vg$VG_function(33),
        pwp = vg$VG_function(1500)
      )

      # determination of AWC using 33 kPa -> 1500 kPa interval
      d$awc <- with(d, fc - pwp)

      # save model version and texture class
      d$.rosetta.version <- r$.rosetta.version[i]
      d$tex <- r$tex[i]

      return(d)
    })

    awc <- do.call('rbind', awc)

    # bind the two df
    soil_hydraulics<-cbind(df.soil,awc)

    # calculate awc according to Schmidt-Waltert et al. 2019 and sum up over horizons
    soil_hydraulics$thick<-(soil_hydraulics$lower-soil_hydraulics$upper)*10
    soil_hydraulics$awc_mm<-soil_hydraulics$awc* (1-(soil_hydraulics$gravel/100))*soil_hydraulics$thick
    soil_hydraulics$texture<-NULL
    soil_hydraulics<-soil_hydraulics %>% filter(thick %in% soildepth)
    soil_hydraulics$awc_cm<-sum(soil_hydraulics$awc_mm)
    soil_hydraulics$awc_cm<-soil_hydraulics$awc_cm/10

    #return(awc<-round(soil_hydraulics3$awc_cm[1],2))
    if(FCversion == "4.1") {
      kBS<- soil_hydraulics %>% summarise(kBSmean=mean(kBS), kBSmin=min(kBS))
    }
    else {kBS<- soil_hydraulics %>% summarise(kBS=mean(kBS))}

    return(kBS)


  }

  if (mode =="2"){
      soil_hydraulics1 <- cbind(df.soil, LWFBrook90R::hydpar_wessolek_tab(texture = df.soil$texture))
      soil_hydraulics2 <- as.data.table(soil_hydraulics1)

      setDT(soil_hydraulics1) # Convert to data table
      # Define van Genuchten function as in Schmidt-Walterth et al. 2019
      MvG.swc <- function(psi, alpha, n, ThS, ThR, m = 1 - 1 / n) {
        wetness <- 1 / ((1 + (alpha * psi)^n))^(m)
        theta <- wetness * (ThS - ThR) + ThR
        return(theta)
      }

      # Calculate field capacity, wilting point, and available water contents
      soil_hydraulics1[, fc_vol := MvG.swc(63, alpha = alpha / 100, n = npar, ThS = ths, ThR = thr)]
      soil_hydraulics1[, pwp_vol := MvG.swc(15848, alpha = alpha / 100, n = npar, ThS = ths, ThR = thr)]
      soil_hydraulics1[, awc_vol := fc_vol - pwp_vol]

      # Convert volumetric AWC to gravimetric (cm)
      soil_hydraulics1[, thick := -1 * (lower - upper) * 10]
      soil_hydraulics1[, thick := thick * -1]
      soil_hydraulics1[, awc_mm := awc_vol * (1 - (gravel / 100)) * thick]

      # Order by thickness within each group of x and y
      setorder(soil_hydraulics1, x, y, thick)

      # Calculate the cumulative sum of thickness within each group of x and y
      soil_hydraulics1[, progressive_sum := cumsum(thick), by = .(x, y)]

      # Filter by soil depth and calculate kBS
      soil_hydraulics2 <- soil_hydraulics1[progressive_sum <= soildepth]
      soil_hydraulics2 <- soil_hydraulics2[, .(kBS = sum(awc_mm) / 10), by = .(x, y)]

      if(FCversion == "4.1") {
        kBS<- soil_hydraulics2 %>% summarise(kBSmean=mean(kBS), kBSmin=min(kBS))
      }
      else {kBS<- soil_hydraulics2 %>% summarise(kBS=mean(kBS))}
      #return(awc<-round(soil_hydraulics3$awc_cm[1],2))
      return(kBS)


      # #Define van Genuchten function as in Schmidt-Walterth et al. 2019
      # MvG.swc <- function(
      #   psi, #pressure head in hPa
      #   alpha, #MvG alpha
      #   n, # MvG n
      #   ThS,
      #   ThR,
      #   m = 1-1/n){
      #   wetness <- 1/((1 + (alpha * psi)^n))^(m)
      #   theta <- wetness * (ThS-ThR) + ThR
      #   return(theta)
      # }
      # # calculate field capacity, wilting point and available water contents
      # # soil_hydraulics2<-as.data.frame(soil_hydraulics2)
      # soil_hydraulics2[,fc_vol := MvG.swc(63, alpha = alpha/100, n = npar, ThS = ths, ThR = thr)]
      # soil_hydraulics2[,pwp_vol := MvG.swc(15848, alpha = alpha/100, n = npar, ThS = ths, ThR = thr)]
      # soil_hydraulics2[,awc_vol := fc_vol-pwp_vol]
      #
      # # # convert volumetric awc to gravimetric (cm)
      # soil_hydraulics2$thick<- -1*(soil_hydraulics2$lower-soil_hydraulics2$upper)*10
      # soil_hydraulics3<-soil_hydraulics2
      # soil_hydraulics3<-soil_hydraulics3 %>% mutate(thick=thick*-1) #%>% mutate(awc_mm = awc_vol * (1-(gravel/100))*thick)
      # soil_hydraulics3[, awc_mm := awc_vol * (1 - (gravel / 100)) * thick]
      #
      # # # Order by thickness within each group of x and y
      # setorder(soil_hydraulics3, x, y, thick)
      # #
      # # # Calculate the cumulative sum of thickness within each group of x and y
      # soil_hydraulics3[, progressive_sum := cumsum(thick), by = .(x, y)]
      # soil_hydraulics4<-soil_hydraulics3 %>% dplyr::filter(progressive_sum <= soildepth)
      # soil_hydraulics4<-soil_hydraulics4 %>% group_by(x,y) %>% mutate(kBS=sum(awc_mm)/10) %>% ungroup()

#
#       if(FCversion == "4.1") {
#         kBS<- soil_hydraulics4 %>% summarise(kBSmean=mean(kBS), kBSmin=min(kBS))
#       }
#       else {kBS<- soil_hydraulics4 %>% summarise(kBS=mean(kBS))}
      #return(awc<-round(soil_hydraulics3$awc_cm[1],2))
      #return(kBS)
  }


  if (mode =="3"){
      soil_hydraulics1 <- LWFBrook90R::hydpar_puh2(df.soil$clay, df.soil$silt, df.soil$sand, df.soil$density, oc.pct = 0.5) #be careful about the oc pct content. Here it is kept fixed!!
      soil_hydraulics2 <- cbind(df.soil,soil_hydraulics1)
      #Define van Genuchten function as in Puhlmann et al. 2011
      MvG.swc <- function(
        psi, #pressure head in hPa
        alpha, #MvG alpha
        n, # MvG n
        ThS,
        ThR,
        m = 1-1/n){
        wetness <- 1/((1 + (alpha * psi)^n))^(m)
        theta <- wetness * (ThS-ThR) + ThR
        return(theta)
      }
      # calculate field capacity, wilting point and available water contents
      soil_hydraulics2<-as.data.frame(soil_hydraulics2)
      soil_hydraulics2[,fc_vol := MvG.swc(63, alpha = alpha/100, n = npar, ThS = ths, ThR = thr)]
      soil_hydraulics2[,pwp_vol := MvG.swc(15848, alpha = alpha/100, n = npar, ThS = ths, ThR = thr)]
      soil_hydraulics2[,awc_vol := fc_vol-pwp_vol]

      # Convert volumetric AWC to gravimetric (cm)
      soil_hydraulics1[, thick := -1 * (lower - upper) * 10]
      soil_hydraulics1[, thick := thick * -1]
      soil_hydraulics1[, awc_mm := awc_vol * (1 - (gravel / 100)) * thick]

      # Order by thickness within each group of x and y
      setorder(soil_hydraulics1, x, y, thick)

      # Calculate the cumulative sum of thickness within each group of x and y
      soil_hydraulics1[, progressive_sum := cumsum(thick), by = .(x, y)]

      # Filter by soil depth and calculate kBS
      soil_hydraulics2 <- soil_hydraulics1[progressive_sum <= soildepth]
      soil_hydraulics2 <- soil_hydraulics2[, .(kBS = sum(awc_mm) / 10), by = .(x, y)]

      if(FCversion == "4.1") {
        kBS<- soil_hydraulics2 %>% summarise(kBSmean=mean(kBS), kBSmin=min(kBS))
      }
      else {kBS<- soil_hydraulics2 %>% summarise(kBS=mean(kBS))}
      #return(awc<-round(soil_hydraulics3$awc_cm[1],2))
      return(kBS)

  #     soil_hydraulics2$thick<- -1*(soil_hydraulics2$lower-soil_hydraulics2$upper)*10
  #     soil_hydraulics3<-soil_hydraulics2
  #     soil_hydraulics3<-soil_hydraulics3 %>% mutate(thick=thick*-1) %>% mutate(awc_mm = awc_vol * (1-(gravel/100))*thick)
  #     # Order by thickness within each group of x and y
  #     setorder(soil_hydraulics3, x, y, thick)
  #
  #     # Calculate the cumulative sum of thickness within each group of x and y
  #     soil_hydraulics3[, progressive_sum := cumsum(thick), by = .(x, y)]
  #     soil_hydraulics4<-soil_hydraulics3 %>% dplyr::filter(progressive_sum <= soildepth)
  #     soil_hydraulics4<-soil_hydraulics4 %>% group_by(x,y) %>% mutate(kBS=sum(awc_mm)/10) %>% ungroup()
  #
  #     if(FCversion == "4.1") {
  #       kBS<- soil_hydraulics4 %>% summarise(kBSmean=mean(kBS), kBSmin=min(kBS))
  #     }
  #     else {kBS<- soil_hydraulics4 %>% summarise(kBS=mean(kBS))}
  #     return(kBS)
   }
}
