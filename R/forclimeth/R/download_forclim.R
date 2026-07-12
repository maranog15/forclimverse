#' Function download_forclim
#'
#' It downloads the latest ForClim binaries (version 4.0.1 and version 4.1) on your device.
#' @param forclim_version Char This argument requires the user to specify the latest ForClim version. Default set to 4.0.1.
#' @param download_dir Char This argument requires the user to specify the downloading directory (option: "git") with default set to "git" (GitHub)
#' @param destfile Char This argument requires the user to specify in which folder the binaries should be saved. Default is within the rforclim folder.
#' @return No return value, but function downloads and unzips ForClim binaries on your device.
#' @import usethis
#' @export
download_forclim <- function(forclim_version = c("4.0.1", "4.1"), # TODO: update github link before ForClim workshop
                             download_dir = c("git", "ethoa"),
                             destfile = getwd()) {

  ## throw error message
  if (missing(forclim_version)) warning("Argument 'forclim_version' is missing. The binaries from ForClim 4.0.1 version will be downloaded.")
  if (missing(download_dir)) stop("Argument 'download_dir' is missing with no default value.")

  # select the ForClim version
  if (!forclim_version == "4.0.1") {
    warning("You selected a version different than the 4.0.1. The binaries you've just downloaded are the latest stable ForClim version which is the 4.0.1")
  }

  # repositories for downloading ForClim binary from github
  if (download_dir == "git") {
    if (forclim_version == "4.1") {
      url_linux <- "https://github.com/uhiltner/rforclim/raw/master/4.1/linux/ForClim.zip"
      url_win <- "https://github.com/uhiltner/rforclim/raw/master/4.1/win/ForClim.zip"
      url_osx <- "https://github.com/uhiltner/rforclim/raw/master/4.1/osx/ForClim.zip"
    } else {
      url_linux <- "https://github.com/uhiltner/rforclim/raw/master/linux/ForClim.zip"
      url_win <- "https://github.com/uhiltner/rforclim/raw/master/win/ForClim.zip"
      url_osx <- "https://github.com/uhiltner/rforclim/raw/master/osx/ForClim.zip"
    }

    # automatically detect machine's OS to download the correct ForClim binary
    os <- tolower(Sys.info()["sysname"])
    if (os == "windows") {
      usethis::use_zip(url = url_win, destdir = destfile, cleanup = TRUE)
    } else if (os == "linux") {
      usethis::use_zip(url = url_linux, destdir = destfile, cleanup = TRUE)
    } else if (os == "darwin") {
      usethis::use_zip(url = url_osx, destdir = destfile, cleanup = TRUE)
    } else {
      print("ForClim runs only on Linux, Windows, and Darwin operating systems.")
    }
  }

  # warning message with steps
  message("You downloaded the ForClim binary successfully! \n
          Place the ForClim/ folder in your working directory along with your R project \n
          In the folder you will find the ForClim's documentation and user's guide (see Documentation/) \n
          an exemplary of a typical folder structure with subfolders containing exemplary \n
          parameter file set in .xml format. In addition in the publish folder you will find the \n
          model binary files and official license.")
}
