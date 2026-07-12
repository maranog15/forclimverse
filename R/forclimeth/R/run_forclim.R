#' Function run_forclim.
#'
#' This function executes the simulation using ForClim's binary. It automatically checks which operation system
#' you use and detects the location of the binary in 'yourForClimProject/' folder, accordingly.
#' @param fcExe Char. Name of ForClim's executable with "ForClim" as default -no file extension!
#' @param rootFolder Char. Relative path to the root folder of your project starting from R working directory,
#' e.g., '../ForClim'. No default.
#' @param fcSetup Char. Starting from your root folder of your project, enter the unique path to
#' and name of your setup xml that should be run. No default.
#' @param fcConsoleOut Boolean. Do not hide ForClim's console output in R console, i.e. show console output.
#' Default is FALSE, but set to TRUE to switch them off.
#' @param takeRunTime Boolean. Indicate if simulation time should be printed on console. Default FALSE.
#' Set TRUE to switch on.
#' @param ignoreErr Boolean. On linux and macos only: ‘stdout’ or ‘stderr’ should be ignored; please see
#' function documentation of 'system'.
#' @import stringr dplyr tibble
#' @importFrom magrittr %>%
#' @export
run_forclim <- function (rootFolder, fcExe = "ForClim", fcSetup,
                         fcConsoleOut = FALSE, ignoreErr = TRUE, takeRunTime = FALSE)
{

  if (missing(fcSetup))
    stop("Argument 'fcSetup' is missing with no default value.")
  if (missing(rootFolder))
    stop("Argument 'rootFolder' is missing with no default value.")
  if (missing(fcExe))
    stop("Argument 'fcExe' is missing with no default value.")
  # Handling of warnings during package check() for
  # "no visible binding for global variables"
  check <- FC <- NULL

  # start counting run time of a simulation
  startTime <- Sys.time()
  # Automatically detect setup xml in sub folders of your root folder
  # according to file name of setup xml
  ForClimSetup <- fcSetup
  # Check for user's operating system
  os <- tolower(Sys.info()["sysname"])
  if (os == "windows"){
    # Automatically detect ForClim's binary
    ForClimBinary <- list.files(path = rootFolder,
                                pattern = paste0(fcExe, ".exe"),
                                full.names = F, recursive = T)
  } else if (os == "linux") {
    # Automatically detect ForClim's binary
    ForClimBinary <- list.files(path = rootFolder,
                                pattern = paste0("^", fcExe, "$"),
                                full.names = F, recursive = T)
    # Make sure that 'ForClimBinary' contains only file path to linux related binary
    ForClimBinary <- tibble::tibble(FC = ForClimBinary,
                                    check = stringr::str_detect(ForClimBinary, "linux")) %>%
      # remove incorrect one
      dplyr::filter(check == TRUE) %>%
      # keep column needed
      dplyr::select(FC) %>%
      # save as vector (not as data frame)
      as.character()
  } else if (os == "darwin") {
    # Automatically detect ForClim's binary
    ForClimBinary <- list.files(path = rootFolder,
                                pattern = paste0("^", fcExe, "$"),
                                full.names = F, recursive = T)
    # Make sure that 'ForClimBinary' contains only file path to darwin related binary
    ForClimBinary <- tibble::tibble(FC = ForClimBinary,
                                    check = stringr::str_detect(ForClimBinary, "macos")) %>%
      # remove incorrect one
      dplyr::filter(check == TRUE) %>%
      # keep column needed
      dplyr::select(FC) %>%
      # save as vector (not as dataframe)
      as.character()
  } else {
    stop("Sorry, unknown operating system... ForClim runs on Windows, Linux, or Darwin.")
  }
  # Reshape information needed for shell/system2 commands
  temp1 <- stringr::str_split(ForClimBinary, pattern = "/") # splits list e.g. into 'publish', 'win', 'ForClim.exe'
  temp2 <- unlist(temp1)[-length(unlist(temp1))] # create vector out of list
  temp3 <- strrep("../", length(temp2)) # how many levels back starting from exe
  # craft path to forclim binary
  pathExe <- paste0(paste(temp2, collapse = "/"),"/")
  # get name of binary
  nameExe <- unlist(temp1)[length(unlist(temp1))]
  # run ForClim via command line
  if (os == "windows") {
    err <- -1
    err <- shell(paste0("cd", " ", rootFolder, "/", pathExe,
                        " && .\\", nameExe, " ", temp3, ForClimSetup),
                 # invert meaning of logical (i.e. switch equal to system())
                 intern = fcConsoleOut)
    # # error handling
    # if(err == 1) {
    #   stop("Something is either wrong with argument(s) to function 'run_forclim()' or ForClim's parameter file set. Please check carefully!")
    # }
  } else if (os == "linux") {
    err <- -1
    err <- system(paste0("cd", " ", rootFolder, "/", pathExe,
                         " && ./", nameExe, " ", temp3, ForClimSetup),
                  ignore.stdout = fcConsoleOut, ignore.stderr = ignoreErr)
    # error handling: system() returns the exit code (length-1 integer), so a
    # non-zero value means ForClim actually failed. (The old check length(err)==1
    # was always TRUE and thus threw even on successful runs.)
    if(err != 0) {
      stop("Do you run ForClim for the first time and ForClim exited with an error?\n
                  Then, run the following command on your terminal to remove any permission restrictions on the binary:\n
                  1. Open terminal\n
                  2. Execute the command: chmod u+x <path_to_forclim_binary>\n
                     e.g., chmod u+x ~/ForClim/publish/macos/ForClim \n

                  If ForClim still exited with an error: Something is either wrong with argument(s) to function 'run_forclim()' or ForClim's parameter file set.\n
                 Please check carefully!\n")
    }
  } else if (os == "darwin") {
    err <- -1
    err <- system(paste0("cd", " ", rootFolder, "/", pathExe,
                         " && ./", nameExe, " ", temp3, ForClimSetup),
                  ignore.stdout = fcConsoleOut, ignore.stderr = ignoreErr)
    # error handling: system() returns the exit code (length-1 integer), so a
    # non-zero value means ForClim actually failed. (The old check length(err)==1
    # was always TRUE and thus threw even on successful runs.)
    if(err != 0) {
      stop("Do you run ForClim for the first time and ForClim exited with an error?\n
                  Then, run the following command on your terminal to remove any permission restrictions on the binary:\n
                  1. Open terminal\n
                  2. Execute the command: chmod u+x <path_to_forclim_binary>\n
                     e.g., chmod u+x ~/ForClim/publish/macos/ForClim \n

                  If ForClim still exited with an error: Something is either wrong with argument(s) to function 'run_forclim()' or ForClim's parameter file set.\n
                 Please check carefully!\n")

    }
  } else {print("ForClim runs on linux, windows, and darwin operating systems.")}
  # calculate time taken for simulation run
  endTime <- Sys.time()
  timeTaken <- difftime(endTime, startTime, units = "secs")
  # print info to console
  if (takeRunTime == TRUE) print(paste0("Simulation time of ", round(timeTaken, digits = 4), " seconds"))

}
