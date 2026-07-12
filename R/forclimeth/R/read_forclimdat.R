#' Function read_forclimdat
#'
#' Reads ForClim's plain-text `.DAT` output files into R, as an alternative to
#' reading only from the cohort SQLite database (`db_cohorts.db`) with
#' [read_forclimdb()]. ForClim writes a number of `.DAT` files per simulation,
#' e.g. stand-level `Mean.DAT` / `StdDev.DAT`, and species-level `BA_Mean.DAT`,
#' `Biom_Mean.DAT`, `Trs_Mean.DAT`, `Vol_Mean.DAT`, `Prod_Mean.DAT`,
#' `HMax_mean.DAT`, plus `LimFact.DAT`, `Water.DAT`, `WeatherWater.DAT`,
#' `Run_<n>.DAT` (cohorts) and `LogDInc_<n>.DAT` when those outputs are switched on.
#'
#' Each `.DAT` file has a `====` header block, a row of column names, an optional
#' units row (e.g. `[t/ha]`) and then whitespace-delimited numeric data; this
#' function skips the header/units and returns the numeric table with proper
#' column names.
#'
#' @param path Char. Either a single `.DAT` file, or a directory that is searched
#'   for `.DAT` files (e.g. a simulation's `..._Results` folder). No default.
#' @param pattern Char. Regular expression used to select files when `path` is a
#'   directory. Default `"\\.DAT$"` (case-insensitive).
#' @param recursive Boolean. Search sub-folders when `path` is a directory.
#'   Default TRUE (ForClim nests outputs in `Stand_Results/`, `Species_Results/`, ...).
#' @param fast Boolean. If TRUE (default) parse with `data.table::fread` and return
#'   `data.table`s (fast). If FALSE, return `tibble`s.
#' @return If `path` is a single file, one table. If `path` is a directory, a named
#'   list of tables (one per `.DAT`, named by file; by relative path if names clash).
#' @seealso [read_forclimdb()]
#' @import data.table tibble
#' @export
read_forclimdat <- function(path, pattern = "\\.DAT$", recursive = TRUE, fast = TRUE) {

  if (missing(path)) stop("Argument 'path' is missing with no default value.")

  # ---- parse a single .DAT file -------------------------------------------
  parse_one <- function(file) {
    lines <- readLines(file, warn = FALSE)
    if (length(lines) == 0) return(NULL)

    # drop everything up to and including the last '====' separator line
    is_sep <- grepl("^=+[[:space:]]*$", lines)
    if (any(is_sep)) lines <- lines[(max(which(is_sep)) + 1L):length(lines)]

    # drop leading blank lines
    keep <- cumsum(nzchar(trimws(lines))) > 0
    lines <- lines[keep]
    if (length(lines) == 0) return(NULL)

    header <- strsplit(trimws(lines[1]), "[[:space:]]+")[[1]]
    body <- lines[-1]

    # drop a units row (all tokens look like '[...]') if present
    is_units <- function(l) {
      toks <- strsplit(trimws(l), "[[:space:]]+")[[1]]
      length(toks) > 0 && all(grepl("^\\[.*\\]$", toks))
    }
    if (length(body) >= 1 && nzchar(trimws(body[1])) && is_units(body[1])) body <- body[-1]

    # keep only data rows (first character of trimmed line is a number/sign)
    body <- body[grepl("^[[:space:]]*[-+0-9]", body)]
    if (length(body) == 0) return(NULL)

    dt <- data.table::fread(text = paste(body, collapse = "\n"), header = FALSE)
    if (ncol(dt) == length(header)) data.table::setnames(dt, header)
    if (fast) dt else tibble::as_tibble(dt)
  }

  # ---- single file ---------------------------------------------------------
  if (!dir.exists(path) && file.exists(path)) {
    return(parse_one(path))
  }

  # ---- directory of .DAT files --------------------------------------------
  if (dir.exists(path)) {
    files <- list.files(path, pattern = pattern, recursive = recursive,
                        full.names = TRUE, ignore.case = TRUE)
    if (length(files) == 0) stop("No files matching '", pattern, "' found under: ", path)
    out <- lapply(files, parse_one)
    nms <- tools::file_path_sans_ext(basename(files))
    if (anyDuplicated(nms)) {
      # fall back to relative paths to keep names unique
      nms <- tools::file_path_sans_ext(sub(paste0("^", gsub("([\\W])", "\\\\\\1", path), "[/\\\\]?"), "", files))
    }
    names(out) <- nms
    return(out)
  }

  stop("Path does not exist: ", path)
}
