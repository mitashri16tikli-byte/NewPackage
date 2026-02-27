#' Accident Filename Generator
#'
#' This is a simple function that takes a year and returns the corresponding accident data file name in compressed CSV format.
#'
#' @param year A numeric value for the year of interest
#'
#' @return This function returns a file name in the format: "accident_<year>.csv.bz2"
#'
#' @examples
#' make_filename(2013)
#'
#' @export

make_filename <- function(year) {
  year <- as.integer(year)
  sprintf("accident_%d.csv.bz2", year)
}

#' Read Accident File
#'
#' This is a simple function that verifies the file exists, reads the CSV without printing messages, and returns the data as a tibble.
#'
#' @details If the file is not found, it stops execution and throws an error: "file '<filename>' does not exist".
#'
#' @param filename A character string giving the name of the file to read
#'
#' @return This function returns the data in tibble format
#'
#' @importFrom readr read_csv
#' @importFrom dplyr tbl_df
#'
#' @examples
#' fars_read("accident_2013.csv.bz2")
#'
#' @export

fars_read <- function(filename) {
  if(!file.exists(filename))
    stop("file '", filename, "' does not exist")
  data <- suppressMessages({
    readr::read_csv(filename, progress = FALSE)
  })
  dplyr::tbl_df(data)
}

#' Load Yearly Data
#'
#' This function iterates over the given years, reads each corresponding FARS file if available, extracts just MONTH and year, and returns a list of those per-year tibbles, warning and inserting NULL for any invalid years.
#'
#' @details If the input year is missing then a warning is thrown as warning: "invalid year: <year>" and returns NULL for that year
#'
#' @param years An input vector specifying the years of interest
#'
#' @return This function returns a list where each element corresponds to a year’s result (either a tibble with MONTH and year, or NULL if failed).
#'
#' @importFrom dplyr mutate select
#'
#' @examples
#' fars_read_years(2015)
#' fars_read_years(c(2013, 2014, 2015))
#'
#' @export

fars_read_years <- function(years) {
  lapply(years, function(year) {
    file <- make_filename(year)
    tryCatch({
      dat <- fars_read(file)
      dplyr::mutate(dat, year = year) %>%
        dplyr::select(MONTH, year)
    }, error = function(e) {
      warning("invalid year: ", year)
      return(NULL)
    })
  })
}

#' Yearly Monthly Aggregation
#'
#' This function aggregates data to produce a month-by-year summary table of accident counts, with months as rows and years as columns.
#'
#' @details If the input year is missing then a warning is thrown as warning: "invalid year: <year>" and the result will include only the available year
#'
#' @param years An input vector specifying the years of interest
#'
#' @return This function returns a wide-format tibble that summarizes the number of accidents per month for each requested year.
#'
#' @importFrom dplyr bind_rows group_by summarize n
#' @importFrom tidyr spread
#'
#' @examples
#' fars_summarize_years(2015)
#' fars_summarize_years(c(2013, 2014, 2015))
#'
#' @export

fars_summarize_years <- function(years) {
  dat_list <- fars_read_years(years)
  dplyr::bind_rows(dat_list) %>%
    dplyr::group_by(year, MONTH) %>%
    dplyr::summarize(n = n()) %>%
    tidyr::spread(year, n)
}

#' Plot Accidents by State
#'
#' This function validates inputs, cleans coordinates, and plots accident locations for a given state and year on a state map.
#'
#' @details If the input state number is missing then function is stopped and a warning is thrown as warning: invalid STATE number: <state.num>
#'
#' @param year A numeric value for the year of interest
#' @param state.num A integer value for the State number of interest
#'
#' @return This function returns a plot of US state map with accident locations for a given year
#'
#' @importFrom dplyr filter
#' @importFrom maps map
#' @importFrom graphics points
#'
#' @examples
#' fars_map_state(1, 2013)
#'
#' @export

fars_map_state <- function(state.num, year) {
  filename <- make_filename(year)
  data <- fars_read(filename)
  state.num <- as.integer(state.num)

  if(!(state.num %in% unique(data$STATE)))
    stop("invalid STATE number: ", state.num)
  data.sub <- dplyr::filter(data, STATE == state.num)
  if(nrow(data.sub) == 0L) {
    message("no accidents to plot")
    return(invisible(NULL))
  }
  is.na(data.sub$LONGITUD) <- data.sub$LONGITUD > 900
  is.na(data.sub$LATITUDE) <- data.sub$LATITUDE > 90
  with(data.sub, {
    maps::map("state", ylim = range(LATITUDE, na.rm = TRUE),
              xlim = range(LONGITUD, na.rm = TRUE))
    graphics::points(LONGITUD, LATITUDE, pch = 46)
  })
}
