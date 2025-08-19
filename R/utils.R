# Copyright 2022 Robert Carnell

#' Convert Enphase Time to Human Time
#'
#' @param x numeric for seconds since 1 Jan 1970
#'
#' @return POSIXct object
#' @export
#'
#' @examples
#' convert_enphase_time(40*365*24*60*60)
convert_enphase_time <- function(x) {
  as.POSIXct(x, origin = "1970-01-01")
}


#' Numeric Enphase Time
#'
#' @param x A character for the Date Time
#'
#' @return numeric seconds
#' @export
#'
#' @examples
#' numeric_enphase_time("2022-01-01 08:00")
numeric_enphase_time <- function(x) {
  as.numeric(as.POSIXct(x))
}


