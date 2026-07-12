# Plotting helpers for ForClim simulation results, using the official ForClim
# species colour scheme and Latin species names.

utils::globalVariables(c("Time", "value", "kName", "kSName", "code",
                         "dbhclass", "trees_ha", "species", "colorcode"))

#' ForClim species colour / name lookup
#'
#' Reads the packaged ForClim species colour scheme
#' (`inst/extdata/forclim_speciescol.csv`) and returns the mapping between the
#' ForClim species code (`kSName`, e.g. "PAbi"), the Latin species name (`kName`,
#' e.g. "Picea abies") and the ForClim colour (`colorcode`, hex).
#' @return A data.frame with columns `kSName`, `kName`, `colorcode`.
#' @import data.table
#' @export
forclim_speciescol_lookup <- function() {
  f <- system.file("extdata", "forclim_speciescol.csv", package = "forclimeth")
  if (!nzchar(f)) stop("Could not find forclim_speciescol.csv in package 'forclimeth'.")
  cc <- as.data.frame(data.table::fread(f), stringsAsFactors = FALSE)
  cc <- cc[, c("kSName", "kName", "colorcode")]
  cc[!is.na(cc$kSName) & nzchar(cc$kSName), , drop = FALSE]
}

#' ForClim species colour palette (named vector)
#'
#' A named character vector of hex colours suitable for
#' `ggplot2::scale_fill_manual()` / `scale_colour_manual()`, with the Latin
#' species names as names.
#' @param names_as Char. Name the palette by Latin name ("kName", default) or by
#'   ForClim species code ("kSName").
#' @return Named character vector of hex colour codes.
#' @export
forclim_species_palette <- function(names_as = c("kName", "kSName")) {
  names_as <- match.arg(names_as)
  cc <- forclim_speciescol_lookup()
  stats::setNames(cc$colorcode, cc[[names_as]])
}

# internal: attach Latin name + colour to a table that has a `kSName` column
.attach_species_meta <- function(df) {
  cc <- forclim_speciescol_lookup()
  out <- merge(df, cc, by = "kSName", all.x = TRUE, sort = FALSE)
  # species not in the lookup keep their code as label and get a grey colour
  miss <- is.na(out$kName)
  out$kName[miss]     <- out$kSName[miss]
  out$colorcode[miss] <- "grey70"
  out
}

# internal: build a fill palette covering exactly the Latin names present
.palette_for <- function(kNames) {
  cc <- forclim_speciescol_lookup()
  pal <- stats::setNames(cc$colorcode, cc$kName)
  extra <- setdiff(unique(kNames), names(pal))
  if (length(extra) > 0) pal <- c(pal, stats::setNames(rep("grey70", length(extra)), extra))
  pal[unique(kNames)]
}

#' Stacked-area plot of species composition over time
#'
#' Reads a ForClim species-level `.DAT` output (one column per species) and draws
#' a stacked `geom_area` of the chosen metric over the simulation years, using the
#' ForClim species colours and Latin species names.
#' @param resultsDir Char. Path to a ForClim results folder (the `..._Results`
#'   directory); the relevant species `.DAT` is found recursively. Alternatively a
#'   direct path to a species `*_Mean.DAT` file.
#' @param var Char. Which species metric to stack: one of "BA" (basal area, default),
#'   "Biom" (biomass), "Trs" (tree number), "Vol" (volume), "Prod" (productivity).
#' @param title Char. Optional plot title.
#' @return A `ggplot` object.
#' @import ggplot2 data.table
#' @importFrom tidyr pivot_longer
#' @export
plot_species_area <- function(resultsDir, var = c("BA", "Biom", "Trs", "Vol", "Prod"),
                              title = NULL) {
  var <- match.arg(var)
  ylabs <- c(BA = "Basal area [m2/ha]", Biom = "Biomass [t/ha]",
             Trs = "Tree number [#/ha]", Vol = "Volume [m3/ha]",
             Prod = "Productivity [m3/ha/yr]")
  if (!dir.exists(resultsDir) && file.exists(resultsDir)) {
    file <- resultsDir
  } else {
    file <- list.files(resultsDir, pattern = paste0("^", var, "_Mean\\.DAT$"),
                       recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    if (length(file) == 0) stop("No ", var, "_Mean.DAT found under: ", resultsDir)
    file <- file[1]
  }
  d <- as.data.frame(read_forclimdat(file))
  spCols <- setdiff(names(d), "Time")
  long <- tidyr::pivot_longer(d, dplyr::all_of(spCols), names_to = "code", values_to = "value")
  long$kSName <- sub("^m", "", long$code)
  long <- .attach_species_meta(long)
  pal <- .palette_for(long$kName)

  ggplot2::ggplot(long, ggplot2::aes(x = Time, y = value, fill = kName)) +
    ggplot2::geom_area(colour = "white", linewidth = 0.1) +
    ggplot2::scale_fill_manual(values = pal, name = "Species") +
    ggplot2::labs(title = title %||% "ForClim species composition over time",
                  x = "Year", y = ylabs[[var]]) +
    ggplot2::theme_bw(base_size = 12)
}

# small null-coalescing helper (avoids importing rlang)
`%||%` <- function(a, b) if (is.null(a)) b else a

#' Tree number over DBH classes (default: end of simulation)
#'
#' Draws the classic size-class distribution - number of trees per DBH class -
#' from the ForClim cohort database, stacked by species with the ForClim colours
#' and Latin names. By default it uses the last simulation year, but any year can
#' be requested via `year`.
#' @param x Either a cohorts `data.frame` (with columns `year`, `run`, `species`,
#'   `diameter`, `trees`), or a path to a ForClim `.db` file, or a path to a
#'   results folder containing one.
#' @param year Int. Simulation year to plot. Default NULL = last year available.
#' @param binwidth Numeric. Width of the DBH classes in cm. Default 10.
#' @param patchAreaHa Numeric. Area of one ForClim patch in ha, used to scale tree
#'   counts to trees per hectare. Default 1/12 (ForClim's default patch size).
#' @param bySpecies Boolean. Colour/stack the bars by species. Default TRUE.
#' @param title Char. Optional plot title.
#' @return A `ggplot` object.
#' @import ggplot2 RSQLite
#' @export
plot_dbh_distribution <- function(x, year = NULL, binwidth = 10,
                                  patchAreaHa = 1/12, bySpecies = TRUE, title = NULL) {
  cohorts <- .load_cohorts(x)
  needed <- c("year", "run", "species", "diameter", "trees")
  if (!all(needed %in% names(cohorts)))
    stop("cohorts must contain columns: ", paste(needed, collapse = ", "))

  if (is.null(year)) year <- max(cohorts$year, na.rm = TRUE)
  nRuns <- length(unique(cohorts$run))
  d <- cohorts[cohorts$year == year & cohorts$trees > 0 & !is.na(cohorts$diameter), ]
  if (nrow(d) == 0) stop("No living cohorts found in year ", year, ".")

  # assign each cohort to a DBH class and scale trees to #/ha
  d$dbhclass <- floor(d$diameter / binwidth) * binwidth
  grpcols <- if (bySpecies) c("dbhclass", "species") else "dbhclass"
  agg <- stats::aggregate(stats::reformulate(grpcols, "trees"), data = d, FUN = sum)
  agg$trees_ha <- agg$trees / nRuns / patchAreaHa

  ttl <- title %||% paste0("Tree size distribution - year ", year)
  base <- ggplot2::ggplot(agg, ggplot2::aes(x = dbhclass + binwidth / 2, y = trees_ha))

  if (bySpecies) {
    names(agg)[names(agg) == "species"] <- "kSName"
    agg <- .attach_species_meta(agg)
    pal <- .palette_for(agg$kName)
    p <- ggplot2::ggplot(agg, ggplot2::aes(x = dbhclass + binwidth / 2, y = trees_ha,
                                           fill = kName)) +
      ggplot2::geom_col(width = binwidth * 0.9, colour = "white", linewidth = 0.1) +
      ggplot2::scale_fill_manual(values = pal, name = "Species")
  } else {
    p <- base + ggplot2::geom_col(width = binwidth * 0.9, fill = "#1b7837")
  }

  p +
    ggplot2::labs(title = ttl, x = "DBH class [cm]", y = "Trees [n/ha]") +
    ggplot2::theme_bw(base_size = 12)
}

# internal: obtain a cohorts data.frame from a data.frame / .db / results folder
.load_cohorts <- function(x) {
  if (is.data.frame(x)) return(x)
  if (is.character(x) && length(x) == 1L) {
    db <- if (dir.exists(x)) {
      f <- list.files(x, pattern = "\\.db$", recursive = TRUE, full.names = TRUE)
      if (length(f) == 0) stop("No '.db' file found under: ", x)
      f[1]
    } else x
    if (!file.exists(db)) stop("Database file does not exist: ", db)
    con <- RSQLite::dbConnect(RSQLite::SQLite(), db)
    on.exit(RSQLite::dbDisconnect(con), add = TRUE)
    return(RSQLite::dbGetQuery(con, "SELECT year, run, species, diameter, trees FROM cohorts"))
  }
  stop("'x' must be a cohorts data.frame or a path to a '.db' file / results folder.")
}
