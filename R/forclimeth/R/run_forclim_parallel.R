#' Function run_forclim_parallel
#'
#' Runs several ForClim simulations concurrently, one per worker, across a
#' user-defined number of CPU cores. This is a thin, customizable wrapper around
#' [run_forclim()]: it distributes a batch of setups over a PSOCK cluster, so a
#' batch of N independent simulations finishes roughly `ncores` times faster than
#' running them one after another. A single simulation is run directly, without
#' cluster overhead.
#'
#' `rootFolder` and `fcSetup` may be vectors. If one is length 1 and the other is
#' longer, the shorter is recycled - e.g. many setups sharing one root folder, or
#' one setup replicated across several root folders.
#'
#' @param rootFolder Char (vector). Relative path(s) to the root folder(s) of your
#'   project, e.g. '../ForClim'. No default.
#' @param fcSetup Char (vector). Path to (and name of) the setup xml(s) to run,
#'   starting from `rootFolder`. No default.
#' @param fcExe Char. Name of ForClim's executable, default "ForClim" (no extension).
#' @param ncores Int. Number of CPU cores (parallel workers) to use. Default is
#'   `parallel::detectCores() - 1`. Capped at the number of simulations.
#' @param fcConsoleOut Boolean. Show ForClim's console output. Default FALSE.
#' @param ignoreErr Boolean. On linux/macos: ignore 'stderr'; see [run_forclim()].
#' @param takeRunTime Boolean. Print simulation run time per job. Default FALSE.
#' @return Invisibly, a list with one element per simulation (the return value of
#'   [run_forclim()], which runs ForClim for its side effect of writing results).
#' @seealso [run_forclim()]
#' @import parallel
#' @export
run_forclim_parallel <- function(rootFolder, fcSetup, fcExe = "ForClim",
                                  ncores = parallel::detectCores() - 1,
                                  fcConsoleOut = FALSE, ignoreErr = TRUE,
                                  takeRunTime = FALSE) {

  if (missing(rootFolder)) stop("Argument 'rootFolder' is missing with no default value.")
  if (missing(fcSetup))    stop("Argument 'fcSetup' is missing with no default value.")

  # recycle to a common length so root folders and setups line up 1:1
  n <- max(length(rootFolder), length(fcSetup))
  rootFolder <- rep_len(rootFolder, n)
  fcSetup    <- rep_len(fcSetup, n)

  ncores <- as.integer(ncores)
  if (is.na(ncores) || ncores < 1L) ncores <- 1L
  ncores <- min(ncores, n)

  # one job = one (rootFolder, setup) pair
  jobs <- Map(function(rf, st) list(rootFolder = rf, fcSetup = st), rootFolder, fcSetup)

  # Use a copy of run_forclim detached from the package namespace so it can be
  # shipped to workers cleanly (works both when the package is installed and when
  # it is loaded via devtools::load_all). Its internal pkg::fun calls resolve via
  # the installed namespaces; the %>% it uses needs magrittr attached on workers.
  fcRun <- run_forclim
  environment(fcRun) <- globalenv()

  run_one <- function(job) {
    fcRun(rootFolder = job$rootFolder, fcExe = fcExe, fcSetup = job$fcSetup,
          fcConsoleOut = fcConsoleOut, ignoreErr = ignoreErr, takeRunTime = takeRunTime)
  }

  # serial fast-path: nothing to gain from a cluster for a single job
  if (ncores <= 1L || n == 1L) {
    return(invisible(lapply(jobs, run_one)))
  }

  # parallel path: PSOCK cluster works on Windows, linux and macos
  cl <- parallel::makeCluster(ncores)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterExport(cl,
                          varlist = c("fcRun", "fcExe", "fcConsoleOut",
                                      "ignoreErr", "takeRunTime"),
                          envir = environment())
  parallel::clusterEvalQ(cl, suppressMessages(library(magrittr)))

  invisible(parallel::parLapply(cl, jobs, run_one))
}
