#' Function calc_kSlAsp
#'
#' The function 'calc_kSlAsp' calculates the ForClim parameter 'kSlAsp' from two numeric vectors containing the slope angle
#' and the aspect, which is the orientation of slope, e.g. N, E, S, W.
#'
#' @param slope_deg Num vector. Slope in degree with no default. Range between 0 - 45 degree.
#' @param aspect_deg Num vector. Aspect in degree with no default. Range between 0 - 360 degree.
#' @param digits Int. Number of digits to parameter 'kSlAsp' with default = 2.
#' @return numeric, parameter value of 'kSlAsp'.
#' @import dplyr
#' @importFrom magrittr %>%
#' @examples
#' calc_kSlAsp(slope_deg=45, aspect_deg=360, digits = 2)
#' @export
calc_kSlAsp <- function(slope_deg, aspect_deg, digits = 2){
    # throw error message
    if(slope_deg > 45.) {
        stop("Parameter 'slope_deg' out of range. Enter number between 0 to 45 degree.")
    } else if (slope_deg < 0.) {
        stop("Parameter 'slope_deg' out of range. Enter number between 0 to 45 degree.")
    } else {
        # create matrix over all possible combinations
        slopeaspect <- data.frame(slope_deg = slope_deg, aspect_deg = aspect_deg) %>%
            # unit transformation:
            dplyr::mutate(slope_rad = slope_deg * pi / 180,
                          aspect_rad = aspect_deg * pi / 180)
        # define the model
        calc_slopeaspect <- function(df){
            # equation by Bennie et al., (2008, Ecol. Mod.) was further developed by Ulli
            kSlAsp =  round(-2.83 * cos(df$aspect_rad) * sin(df$slope_rad), digits = digits)

        }
        # apply the model
        kSlAsp <- calc_slopeaspect(df = slopeaspect)

        # function output
        return(kSlAsp)
    } # end if
} # end calc_kSlAsp()
