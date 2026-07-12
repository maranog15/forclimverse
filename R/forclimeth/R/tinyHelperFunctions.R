#' Function create_outpath
#'
#' Function provides a destination folder, for instance a sub directory that you want to create under your main directory.
#' If this directory does not exist it will be created automatically.
#'
#' @param filePath char: path to subdirectory with no default
#' @export
create_outpath <- function(filePath){

    newPath <- file.path(filePath)

    if (!dir.exists(newPath)){
        # recursive = TRUE so a whole tree (e.g. ForClim/Data/Weather) is created
        # even when the parent folders do not exist yet
        dir.create(newPath, recursive = TRUE)
    } else {
        print("Dir already exists!")
    }
} # end create_outpath()

#' Function packages_needed
#'
#' The function checks for missing packages and loads or installs them automatically.
#' @param x Char. A vector holding the package names needed with no default.
#' @import utils
#' @export
packages_needed <- function(x){
    for(i in x){
        # require() returns TRUE invisibly if it was able to load package
        if(!require( i , character.only = TRUE) ){
            #  If package was not able to be loaded then install
            utils::install.packages(i, dependencies = TRUE)
            #  Load package after installing.
            library(i, character.only = TRUE )  # library() will throw an exception...
            # ... if the install wasn't successful
        }
    }
}

#' Function round_df
#'
#' Function rounds all columns with numerics in a data frame.
#' @param df data frame or tibble with no default.
#' @param digits Int. Number of digits to be rounded to
#' @return data frame.
#' @export
round_df <- function(df, digits){
    # check for numerical variables logically (boolean)
    nums <- vapply(df, is.numeric, FUN.VALUE = logical(1))
    # round each colum in data frame to given number of digits and assign variable
    df[ ,nums] <- round(df[ , nums], digits = digits)
    # Function gives back data frame
    return(df)
}

#' Function removes NaN row-wise.
#' @param df It takes a dataframe as argument.
#' @return dataframe.
#' @examples
#' df <- data.frame(a = c(1, 2, NaN, NA, 5, 6))
#' remove_nan(df)
#' @export
remove_nan <- function(df) {

    dfOut <- df[!apply(df, 1, function(x) any(is.nan(x))), ]
    return(dfOut)

}

#' Function read_aggregated
#'
#' This function reads in multiple files of format tsv into a single data frame.
#' @param listFileName list of char. List of file names.
#' Can be produced using the function 'list.files'. No default.
#' @param filePath Char. Path to files that should be imported with no default.
#' @param skipRows Int. Number of rows from above that are not to be read in. Default is 0.
#' @param colNames Boolean. State if column names are to be set or not. Default is TRUE.
#' @param del Char. Single character used to separate fields within a record. see readr::read_delim.
#' E.g., ";", ",", "|", etc.
#' @return A data set with the read-in data and an additional column with the respective file name.
#' In the context of simulations, the file name can be used, for example,
#' to provide R with information about the simulation setting.
#' This information can be extracted using 'regex' and appended to the data set in additional columns.
#' @import tibble readr dplyr tidyr
#' @importFrom purrr map
#' @importFrom magrittr %>%
#' @export
read_aggregated <- function(listFileName, filePath, skipRows = 0, colNames = TRUE, del) {
    # throw error messages
    if(missing(listFileName)) stop("Argument 'listFileName' is missing with no default.")
    if(missing(filePath)) stop("Argument 'filePath' is missing with no default.")
    if(missing(del)) stop("Argument 'del' is missing with no default.")
    # Handling of warnings during package check() for
    # "no visible binding for global variables"
    file_contents <- filename <- NULL

    # create a data frame holding the file names, then...
    df <- tibble::tibble(filename = listFileName) %>%
        # read nested files into a new data column
        dplyr::mutate(file_contents = purrr::map(filename,
                                                 ~ readr::read_delim(file.path(filePath, .),
                                                                     delim = del,
                                                                     show_col_types = TRUE,
                                                                     col_names = colNames,
                                                                     skip = skipRows)))
    # turn these data into one useful dataframe for downstream analysis
    df <-  tidyr::unnest(df, cols = c(file_contents))
    # function output
    return(df)
}


#' Function my_cols_pie
#'
#' Creates a color palette of different base colors with varying saturation levels.
#' Returns a vector of colors based on user specifications and, optionally, a pie chart.
#' The colors
#'
#' @param colscales Character. Vector containing the base colors. Default colors are
#'   "red", "pink", "purple", "indigo", "light.blue", "teal", "light.green", "yellow",
#'   "deep.orange", "brown", and "grey". Delete colors to exclude them from the selection.
#' @param n Integer. Number of saturation levels of 'colscales' (shades). Default is 6, but can be from 1 to 10
#' @param colslice Integer vector. Selects the saturation levels by index per color scale.
#'   Default is NA to include all possible saturation levels.
#' @param pie Logical. Switch on/off to produce a pie chart. Default is TRUE.
#'
#' @import magrittr ggsci tibble dplyr tidyselect
#' @return A vector containing the hex values of the color palette and, if requested, a pie chart.
#'
#' @examples
#' # create a color palette with a pie chart
#' mycols <- my_cols_pie(colscales = c("red", "pink", "purple", "indigo",
#'                                     "light.blue", "teal", "light.green",
#'                                     "yellow", "deep.orange", "brown", "grey"),
#'                       n = 10, colslice = c(2, 3, 4, 6, 7, 9, 10), pie = TRUE)
#'
#' # E.g., select colors for 32 species of forclim
#' colsConifers <- c(mycols[57], mycols[59], mycols[61], mycols[63],
#'                   mycols[65], mycols[67], mycols[69], mycols[70])
#' # Assign names to colors
#' names(colsConifers) <- levels(
#' factor(c('AAlb', 'LDec', 'PAbi', 'PCem', 'PMon', 'PSyl', 'PMen', 'TBac')))
#'
#' colsDeciduous <- c(mycols[2], mycols[4], mycols[7], mycols[8], mycols[11],
#'                    mycols[14], mycols[16], mycols[18], mycols[21], mycols[22],
#'                    mycols[25], mycols[28], mycols[30], mycols[33], mycols[35],
#'                    mycols[36], mycols[40], mycols[42], mycols[44], mycols[46],
#'                    mycols[48], mycols[50], mycols[53])
#' # Assign names to colors
#' names(colsDeciduous) <- levels(factor(c('ACam', 'APla', 'APse', 'AGlu', 'AInc',
#'                                         'AVir', 'BPen', 'CBet', 'CSat', 'CAve',
#'                                         'FSyl', 'FExe', 'PNig', 'PTre', 'QPet',
#'                                         'QPub', 'QRob', 'SAlb', 'SAri', 'SAuc',
#'                                         'TCor', 'TPla', 'UGla')))
#'
#' # combine both
#' colsTrees <- c(colsConifers, colsDeciduous)
#' colsTrees
#' # See the tree species' colors in a pie chart
#' pie(x = rep(x = 360/31, times = 31),
#'     labels = names(colsTrees),
#'     col = colsTrees, main = "Colors for species in ForClim",
#'     init.angle = 90,
#'     radius = 1)
#'
#' my_cols_pie(colslice = c(1, 3, 5), pie = FALSE)  # Example without pie chart
#'
#' @export
my_cols_pie <- function(n = 6,
                        colscales = c("red", "pink", "purple", "indigo",
                                      "light.blue", "teal", "light.green",
                                      "yellow", "deep.orange", "brown", "grey"),
                        colslice = NA,
                        pie = TRUE) {
  # create color palette with n shades of each
  mycols1 <- ggsci::pal_material("red")(n)
  mycols2 <- ggsci::pal_material("purple")(n)
  mycols3 <- ggsci::pal_material("indigo")(n)
  mycols4 <- ggsci::pal_material("light-blue")(n)
  mycols5 <- ggsci::pal_material("teal")(n)
  mycols6 <- ggsci::pal_material("light-green")(n)
  mycols7 <- ggsci::pal_material("yellow")(n)
  mycols8 <- ggsci::pal_material("deep-orange")(n)
  mycols9 <- ggsci::pal_material("brown")(n)
  mycols10 <- ggsci::pal_material("grey")(n)
  mycols11 <- ggsci::pal_material("pink")(n)
  # create data frame
  mycols <- tibble::tibble(pink = mycols11,
                           red = mycols1,
                           purple = mycols2,
                           indigo = mycols3,
                           light.blue = mycols4,
                           teal = mycols5,
                           light.green = mycols6,
                           yellow = mycols7,
                           deep.orange = mycols8,
                           brown = mycols9,
                           grey = mycols10)
  # subset by selecting color scales
  mysubcols <- mycols %>%
    dplyr::select(tidyselect::all_of(colscales))
  # if user wants it, filter colors per scale according to index
  ifelse(is.na(colslice), '', mysubcols <- mysubcols %>% dplyr::slice(colslice))

  # create back to vector to plot it with pie
  mycolselection <- vector()
  for (i in 1:length(mysubcols)) {
    temp <- c(mysubcols[[i]])
    mycolselection <- c(mycolselection, temp)
  }
  # if user wants it, plot color palette
  if(pie==TRUE) {
    angle = 360/length(mycolselection)
    pie(x = rep(x = angle, times = length(mycolselection)),
        labels = mycolselection,
        col = mycolselection,
        init.angle = 90,
        radius = 1.)
  }
  # function output
  return(mycolselection)
}


#' Function waldres_cols_pie
#'
#' This function reads in a color template CSV file for ForClim species and generates a
#' pie chart and a named vector of colors. The pie chart displays the distribution of colors
#' for each species, and the named vector associates each species with its corresponding color.
#'
#' @param pie Logical. Switch on/off to produce a pie chart. Default is TRUE.
#' @return A named vector of colors and, if requested, a pie chart.
#'
#' @import dplyr readr
#' @examples
#' # Generate pie chart and color vector with default settings
#' waldres_cols_pie()
#'
#' # Generate color vector without pie chart
#' waldres_cols_pie(pie = FALSE)
#'
#' @export
waldres_cols_pie <- function(pie = TRUE) {
  # Handling of warnings during package check() for
  # "no visible binding for global variables"
  kName <- kSName <- colorcode <- NULL

  # read in color template
  dataColors <- readr::read_csv(system.file("extdata", "forclim_speciescol.csv", package = "forclimeth"))
  #dataColors <- read.csv(file = paste0(getwd(), "/inst/extdata/forclim_speciescol.csv"), header = T, sep = ",")

  # keep columns needed
  mycolselection <- dplyr::select(dataColors, kName, kSName, colorcode)

  # prepare named vector
  mycols <- as.vector(mycolselection$colorcode)
  names(mycols) <- factor(mycolselection$kSName)

  # create chart
  if (pie == TRUE) {
    angle <- 360 / length(dataColors$colorcode)
    pie(x = rep(x = angle, times = length(dataColors$colorcode)),
        labels = dataColors$kSName,
        col = dataColors$colorcode,
        init.angle = 90,
        radius = 1.)
  }

  # function output
  return(mycols)
}


#' Function get_species_results
#'
#' This function reads in results at the species level from the Results/Species/ folder
#'
#' @param pathDB Char. Path to 'yourForClimProject/Results' root folder with no default.
#' @param site Char name of the simulated site.
#' @param scNeeded Char name of the chosen scenario.
#' @return A dataframe containing the following columns: Time (simulation year), specie (abbreviation),  variable_name (),  statistic (m = mean, sd = standard deviation), value (corresponding value of the variable of interest)
#'
#' @import dplyr readr data.table tidyr stringr
#'
#' @export

get_species_results <- function(pathDB, site, scNeeded) {

  Time<-variable<-specie<-variable_name<-statistic<-value<-Year<-NULL

  species_dir <- paste0(pathDB, "/Results/", site, "/", scNeeded, "/Species_Results/")
  file_dirs <- list.files(species_dir, full.names = TRUE)

  species_results_list <- list()

  for (i_file in file_dirs) {
    dat_import <- data.table::fread(i_file)
    header <- readr::read_lines(i_file, n_max = 1, skip = 4)
    header <- stringr::str_extract_all(header, stringr::boundary("word"))[[1]]
    names(dat_import) <- header

    # Extract species name from file name (assuming file name structure contains species name)
    species_name <- gsub(".DAT", "", basename(i_file))

    # Rename columns to include species name to avoid duplication
    setnames(dat_import, old = names(dat_import)[-1], new = paste0(names(dat_import)[-1], "_", species_name))

    species_results_list <- c(species_results_list, list(dat_import))
  }

  # Combine the list of data tables into a single data frame
  combined_df <- Reduce(function(x, y) merge(x, y, by = "Time", all = TRUE), species_results_list)

  # Reshape the data frame
  combined_long <- combined_df %>%
    pivot_longer(cols = -Time, names_to = "variable", values_to = "value") %>%
    mutate(
      statistic = ifelse(str_starts(variable, "sd"), "sd", substr(variable, 1, 1)),
      specie = ifelse(str_starts(variable, "sd"),
                      str_extract(variable, "(?<=sd).*?(?=_)"),
                      str_extract(variable, "(?<=.).*?(?=_)")),
      variable_name = str_remove(str_extract(variable, "(?<=_).*"), "_(?i)(mean|stddev)")
    ) %>%
    select(Time, specie, variable_name, statistic, value)

  return(combined_long)
}


#' Function get_standclimate_results
#'
#' This function reads in climate variables at the stand level from the Results/Stand/ folder
#'
#' @param pathDB Char. Path to 'yourForClimProject/Results' root folder with no default.
#' @param site Char name of the simulated site.
#' @param scNeeded Char name of the chosen scenario.
#' @param FCversion Char choose forclim version. Default set to "4.0.1". Note that if Version 4.1 is being chosen, the file name will change from Snow.DAT to WeatherWater.DAT
#' @return A dataframe containing climatic variables at the monthly time step for the simulation years.
#'
#' @import dplyr readr data.table tidyr stringr
#'
#' @export

get_standclimate_results <- function(pathDB, site, scNeeded, FCversion = "4.1") {


  Time<- Year<- specie <-statistic <-value<- variable <-variable_name <-NULL

stand_dir <- paste0(pathDB, "/Results/", site, "/", scNeeded, "/Stand_Results")
file_dirs <- list.files(stand_dir, full.names = TRUE)
file_dirs

file_paths <- file.path(stand_dir, "WeatherWater.DAT")
#file_paths

existing_files <- file_paths[file.exists(file_paths)]
#existing_files


  if(FCversion == "4.1") {


    if (length(existing_files) > 0) {
      # Read the contents of the file
      file_contents <- readLines(existing_files[1])

      # Remove unnecessary lines from the top and bottom of the file
      file_contents <- file_contents[-c(1:3, length(file_contents))]

      # Extract the data rows from the file
      data_rows <- file_contents[-1]

      # Create a temporary file with modified contents
      temp_file <- tempfile()
      writeLines(data_rows, temp_file)

      # Specify the column names manually
      col_names <- c(
         "","Year", "mDDAn", "mDDSe", "mDrAn", "mDrSe", "Snow_jan", "Snow_feb", "Snow_mar", "Snow_apr", "Snow_may",
        "Snow_jun", "Snow_jul", "Snow_aug", "Snow_sep", "Snow_oct", "Snow_nov", "Snow_dec", "SMelt_jan",
        "SMelt_feb", "SMelt_mar", "SMelt_apr", "SMelt_may", "SMelt_jun", "SMelt_jul", "SMelt_aug", "SMelt_sep",
        "SMelt_oct", "SMelt_nov", "SMelt_dec", "SFall_jan", "SFall_feb", "SFall_mar", "SFall_apr", "SFall_may",
        "SFall_jun", "SFall_jul", "SFall_aug", "SFall_sep", "SFall_oct", "SFall_nov", "SFall_dec", "uT_jan",
        "uT_feb", "uT_mar", "uT_apr", "uT_may", "uT_jun", "uT_jul", "uT_aug", "uT_sep", "uT_oct", "uT_nov",
        "uT_dec", "uP_jan", "uP_feb", "uP_mar", "uP_apr", "uP_may", "uP_jun", "uP_jul", "uP_aug", "uP_sep",
        "uP_oct", "uP_nov", "uP_dec", "SMoist_jan", "SMoist_feb", "SMoist_mar", "SMoist_apr", "SMoist_may",
        "SMoist_jun", "SMoist_jul", "SMoist_aug", "SMoist_sep", "SMoist_oct", "SMoist_nov", "SMoist_dec", "uDr_jan",
        "uDr_feb", "uDr_mar", "uDr_apr", "uDr_may", "uDr_jun", "uDr_jul", "uDr_aug", "uDr_sep", "uDr_oct", "uDr_nov",
        "uDr_dec", "AET_jan", "AET_feb", "AET_mar", "AET_apr", "AET_may", "AET_jun", "AET_jul", "AET_aug", "AET_sep",
        "AET_oct", "AET_nov", "AET_dec", "PET_jan", "PET_feb", "PET_mar", "PET_apr", "PET_may", "PET_jun", "PET_jul",
        "PET_aug", "PET_sep", "PET_oct", "PET_nov", "PET_dec", "Wsupply_jan", "Wsupply_feb", "Wsupply_mar", "Wsupply_apr",
        "Wsupply_may", "Wsupply_jun", "Wsupply_jul", "Wsupply_aug", "Wsupply_sep", "Wsupply_oct", "Wsupply_nov",
        "Wsupply_dec", "Wdemand_jan", "Wdemand_feb", "Wdemand_mar", "Wdemand_apr", "Wdemand_may", "Wdemand_jun",
        "Wdemand_jul", "Wdemand_aug", "Wdemand_sep", "Wdemand_oct", "Wdemand_nov", "Wdemand_dec", "evapotrans_jan",
        "evapotrans_feb", "evapotrans_mar", "evapotrans_apr", "evapotrans_may", "evapotrans_jun", "evapotrans_jul",
        "evapotrans_aug", "evapotrans_sep", "evapotrans_oct", "evapotrans_nov", "evapotrans_dec")

      # Read the modified file using fread() and provide the manually specified column names
      dat_import <- data.table::fread(temp_file, col.names = col_names)

      # Clean up temporary file
      unlink(temp_file)

      # # Print the resulting data.table
      # dat_import

      #tidy up all variables
      # Ensure the column names follow the `variable_month` pattern
      dat_import_clean <- dat_import %>%
        select(Year, matches("^[a-zA-Z]+_[a-zA-Z]+$"))

      # Pivot the dataframe
      df_climate <- dat_import_clean %>%
        pivot_longer(
          cols = -Year,
          names_to = c(".value", "month"),
          names_sep = "_",
          values_drop_na = TRUE
        ) %>%
        mutate(month = match(month, tolower(month.abb))) %>%
        arrange(Year, month)

      # Display the resulting dataframe
      print(df_climate)

    }
  } else {


    if (length(existing_files) > 0) {
      # Read the contents of the file
      file_contents <- readLines(existing_files[1])

      # Remove unnecessary lines from the top and bottom of the file
      file_contents <- file_contents[-c(1:3, length(file_contents))]

      # Extract the data rows from the file
      data_rows <- file_contents[-1]

      # Create a temporary file with modified contents
      temp_file <- tempfile()
      writeLines(data_rows, temp_file)

      # Specify the column names manually
      col_names <- c(
        "","Year", "mDDAn", "mDDSe", "mDrAn", "mDrSe", "Snow_jan", "Snow_feb", "Snow_mar", "Snow_apr", "Snow_may",
        "Snow_jun", "Snow_jul", "Snow_aug", "Snow_sep", "Snow_oct", "Snow_nov", "Snow_dec", "SMelt_jan",
        "SMelt_feb", "SMelt_mar", "SMelt_apr", "SMelt_may", "SMelt_jun", "SMelt_jul", "SMelt_aug", "SMelt_sep",
        "SMelt_oct", "SMelt_nov", "SMelt_dec", "SFall_jan", "SFall_feb", "SFall_mar", "SFall_apr", "SFall_may",
        "SFall_jun", "SFall_jul", "SFall_aug", "SFall_sep", "SFall_oct", "SFall_nov", "SFall_dec", "uT_jan",
        "uT_feb", "uT_mar", "uT_apr", "uT_may", "uT_jun", "uT_jul", "uT_aug", "uT_sep", "uT_oct", "uT_nov",
        "uT_dec", "uP_jan", "uP_feb", "uP_mar", "uP_apr", "uP_may", "uP_jun", "uP_jul", "uP_aug", "uP_sep",
        "uP_oct", "uP_nov", "uP_dec", "SMoist_jan", "SMoist_feb", "SMoist_mar", "SMoist_apr", "SMoist_may",
        "SMoist_jun", "SMoist_jul", "SMoist_aug", "SMoist_sep", "SMoist_oct", "SMoist_nov", "SMoist_dec", "uDr_jan",
        "uDr_feb", "uDr_mar", "uDr_apr", "uDr_may", "uDr_jun", "uDr_jul", "uDr_aug", "uDr_sep", "uDr_oct", "uDr_nov",
        "uDr_dec")

      # Read the modified file using fread() and provide the manually specified column names
      dat_import <- data.table::fread(temp_file, col.names = col_names)

      # Clean up temporary file
      unlink(temp_file)

      # # Print the resulting data.table
      # dat_import

      #tidy up all variables
      # Ensure the column names follow the `variable_month` pattern
      dat_import_clean <- dat_import %>%
        select(Year, matches("^[a-zA-Z]+_[a-zA-Z]+$"))

      # Pivot the dataframe
      df_climate <- dat_import_clean %>%
        pivot_longer(
          cols = -Year,
          names_to = c(".value", "month"),
          names_sep = "_",
          values_drop_na = TRUE
        ) %>%
        mutate(month = match(month, tolower(month.abb))) %>%
        arrange(Year, month)

      # Display the resulting dataframe
      print(df_climate)

    }
  }
}
