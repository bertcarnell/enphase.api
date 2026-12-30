# Copyright 2022-2024 Robert Carnell

#' Enphase API methods
#'
#' @name enphaseapi
#'
#' @param html_path Not user visible
#' @param api_key key for the application
#' @param oauth_token oauth token from \code{get_oauth_token} or \code{refresh_oauth_token}
#' @param param_list Not user visible
#' @param verbose should the API call be printed?
#'
#' @return list or data.frame containing api returned information
NULL

#' Internal API GET helper
#' @noRd
.get_generic_api_call <- function(html_path, api_key, oauth_token, param_list=NULL, verbose=FALSE)
{
  api_call_url <- httr::parse_url("https://api.enphaseenergy.com")
  api_call_url$path <- html_path
  api_call_url$query <- c(list(key = api_key), param_list)

  my_httpheader <- c("Authorization" = paste("Bearer", oauth_token$access_token))
  if (verbose)
  {
    cat("\n GET", httr::build_url(api_call_url))
    cat("\n", my_httpheader)
  }
  values <- RCurl::httpGET(httr::build_url(api_call_url),
                           httpheader = my_httpheader)
  return(jsonlite::fromJSON(values))
}

#' Internal API POST helper
#' @noRd
.post_generic_api_call <- function(html_path, api_key, oauth_token, body_list=NULL, param_list=NULL, verbose=FALSE)
{
  api_call_url <- httr::parse_url("https://api.enphaseenergy.com")
  api_call_url$path <- html_path
  api_call_url$query <- c(list(key = api_key), param_list)

  if (verbose)
  {
    cat("\n POST", httr::build_url(api_call_url))
  }
  body_json <- if (!is.null(body_list)) jsonlite::toJSON(body_list, auto_unbox = TRUE) else "{}"
  response <- httr::POST(
    url = httr::build_url(api_call_url),
    httr::add_headers(
      "Authorization" = paste("Bearer", oauth_token$access_token),
      "Content-Type" = "application/json"
    ),
    body = body_json,
    encode = "raw"
  )
  return(jsonlite::fromJSON(httr::content(response, as = "text", encoding = "UTF-8")))
}

#' Internal time range validation
#' @noRd
.validate_time_range <- function(start_at, end_at, max_days = 7) {
  if (!is.null(start_at) && as.numeric(Sys.time()) - start_at > 2 * 365 * 24 * 60 * 60)
    warning("More than 2 years of history requested")
  if (!is.null(start_at) && !is.null(end_at) && end_at - start_at > max_days * 24 * 60 * 60)
    warning(paste("More than", max_days, "days of data requested"))
  if (!is.null(start_at) && !is.null(end_at) && end_at < start_at)
    stop("End time before start time")
}

#' Get information on systems associated with the API key
#'
#' @rdname enphaseapi
#'
#' @param page integer The page to be returned. Default=1, Min=1. For example, if page is set to 2, 2nd page is returned
#' @param size integer Maximum number of records shown per page. Default=10, Min=1, Max=100. For example, if max is set to 5, 5 records are shown per page
#' @param sort_by string Returns list of systems sorted by <sort_by> field. To get ASC order sorted list, user sort_by = . To get DESC order sorted list, use sort_by = (-). Current sort keys supported are id, name, and last_report_date. By default the list is sorted by decreasing system ID. Available values : id, name, last_report_date, -id, -name, -last_report_date
#'
#' @export
get_systems <- function(oauth_token, api_key, page=NULL, size=NULL, sort_by=NULL, verbose=FALSE)
{
  temp <- .get_generic_api_call("api/v4/systems", api_key, oauth_token,
                                param_list=c(page=page, size=size, sort_by=sort_by),
                                verbose = verbose)
  temp$systems$last_report_at <- convert_enphase_time(temp$systems$last_report_at)
  temp$systems$last_energy_at <- convert_enphase_time(temp$systems$last_energy_at)
  temp$systems$operational_at <- convert_enphase_time(temp$systems$operational_at)
  return(temp)
}

#' Search and filter systems
#'
#' Returns a filtered and paginated list of systems. Supports filtering by
#' system IDs, name, reference, and operational status. Maximum page size
#' is 1000 records.
#'
#' @rdname enphaseapi
#'
#' @param system_ids integer vector of system IDs to include in results
#' @param name character system name to filter by
#' @param reference character system reference string to filter by
#' @param other_reference character other reference string to filter by
#' @param statuses character vector of operational statuses to filter by
#'
#' @export
search_systems <- function(oauth_token, api_key, page=NULL, size=NULL, sort_by=NULL,
                           system_ids=NULL, name=NULL, reference=NULL,
                           other_reference=NULL, statuses=NULL, verbose=FALSE)
{
  body <- list()
  if (!is.null(sort_by)) body$sort_by <- sort_by
  system_filters <- list()
  if (!is.null(system_ids)) system_filters$ids <- as.list(as.integer(system_ids))
  if (!is.null(name)) system_filters$name <- name
  if (!is.null(reference)) system_filters$reference <- reference
  if (!is.null(other_reference)) system_filters$other_reference <- other_reference
  if (!is.null(statuses)) system_filters$statuses <- as.list(statuses)
  if (length(system_filters) > 0) body$system <- system_filters

  temp <- .post_generic_api_call("api/v4/systems/search", api_key, oauth_token,
                                 body_list = if (length(body) > 0) body else NULL,
                                 param_list = c(page=page, size=size),
                                 verbose = verbose)
  if (!is.null(temp$systems)) {
    temp$systems$last_report_at <- convert_enphase_time(temp$systems$last_report_at)
    temp$systems$last_energy_at <- convert_enphase_time(temp$systems$last_energy_at)
    temp$systems$operational_at <- convert_enphase_time(temp$systems$operational_at)
  }
  return(temp)
}

#' Get system information
#'
#' @param id The unique numeric ID of the system. If an empty value is passed in the ID, this endpoint behaves as Fetch systems endpoint.
#' @rdname enphaseapi
#'
#' @export
get_system <- function(oauth_token, api_key, id)
{
  temp <- .get_generic_api_call(paste0("api/v4/systems/", id), api_key, oauth_token)
  temp$last_report_at <- convert_enphase_time(temp$last_report_at)
  temp$last_energy_at <- convert_enphase_time(temp$last_energy_at)
  temp$operational_at <- convert_enphase_time(temp$operational_at)
  return(temp)
}

#' Get system summary information
#'
#' @rdname enphaseapi
#' @export
get_summary <- function(oauth_token, api_key, id)
{
  temp <- .get_generic_api_call(paste0("api/v4/systems/", id, "/summary"), api_key, oauth_token)
  temp$last_interval_end_at <- convert_enphase_time(temp$last_interval_end_at)
  temp$last_report_at <- convert_enphase_time(temp$last_report_at)
  temp$operational_at <- convert_enphase_time(temp$operational_at)
  return(temp)
}

#' Get devices
#'
#' @rdname enphaseapi
#' @export
get_devices <- function(oauth_token, api_key, id)
{
  temp <- .get_generic_api_call(paste0("api/v4/systems/", id, "/devices"), api_key, oauth_token)
  if (!is.null(temp$devices$micros$last_report_at))
    temp$devices$micros$last_report_at <- convert_enphase_time(temp$devices$micros$last_report_at)
  if (!is.null(temp$devices$meters$last_report_at))
    temp$devices$meters$last_report_at <- convert_enphase_time(temp$devices$meters$last_report_at)
  if (!is.null(temp$devices$gateways$last_report_at))
    temp$devices$gateways$last_report_at <- convert_enphase_time(temp$devices$gateways$last_report_at)
  if (!is.null(temp$devices$enpowers$last_report_at))
    temp$devices$enpowers$last_report_at <- convert_enphase_time(temp$devices$enpowers$last_report_at)
  if (!is.null(temp$devices$encharges$last_report_at))
    temp$devices$encharges$last_report_at <- convert_enphase_time(temp$devices$encharges$last_report_at)
  return(temp)
}

#' Retrieve system ID from envoy serial number
#'
#' @rdname enphaseapi
#' @param serial_num Envoy Serial Number
#'
#' @export
get_system_id <- function(oauth_token, api_key, serial_num, verbose=FALSE)
{
  .get_generic_api_call("api/v4/systems/retrieve_system_id", api_key, oauth_token,
                        param_list = list(serial_num = serial_num),
                        verbose=verbose)
}

#' Returns the microinverters summary based on the specified active envoy serial number or system.
#'
#' @rdname enphaseapi
#' @param site_id Site id. The response will contain only those microinverters reporting to one of the active envoys of the given site.
#' @param envoy_serial_number Active envoy Serial Number. Only microinverters reporting to the given active envoy will be present in the response.
#'
#' @export
get_inverters_summary <- function(oauth_token, api_key, site_id=NULL, envoy_serial_number=NULL, verbose=FALSE)
{
  .get_generic_api_call("api/v4/systems/inverters_summary_by_envoy_or_site", api_key, oauth_token,
                        param_list = list(site_id = site_id,
                                          envoy_serial_number = envoy_serial_number),
                        verbose=verbose)
}

#' Production meter readings
#'
#' Returns the last known reading of each production meter on the system as of
#' the requested time, regardless of whether the meter is currently in service or retired.
#' Read_at is the time at which the reading was taken, and is always less than
#' or equal to the requested end_at. Commonly, the reading will be within
#' 30 minutes of the requested end_at. However, larger deltas can occur and do
#' not necessarily mean there is a problem with the meter or the system. Systems
#' that are configured to report infrequently can show large deltas on all
#' meters, especially when end_at is close to the current time. Meters that have
#' been retired from a system will show an end_at that doesn't change, and that
#' eventually is far away from the current time.
#'
#' @rdname enphaseapi
#' @param end_at End of reporting period in Unix epoch time. If no end is specified, defaults to the time of the request. If the end is later than the last reported interval the response data ends with the last reported interval
#'
#' @export
get_production_meter_readings <- function(oauth_token, api_key, system_id, end_at=NULL, verbose=FALSE)
{
  temp <- .get_generic_api_call(paste0("api/v4/systems/", system_id, "/production_meter_readings"),
                                api_key, oauth_token,
                                param_list = list(end_at = end_at),
                                verbose=verbose)
  temp$meta$last_report_at <- convert_enphase_time(temp$meta$last_report_at)
  temp$meta$last_energy_at <- convert_enphase_time(temp$meta$last_energy_at)
  temp$meta$operational_at <- convert_enphase_time(temp$meta$operational_at)
  temp$meter_readings$read_at <- convert_enphase_time(temp$meter_readings$read_at)
  return(temp)
}

#' Get RGM stats
#'
#' Returns performance statistics as measured by the revenue-grade meters
#' installed on the specified system. If the total duration requested is more
#' than one week, returns one week of intervals. Intervals are 15 minutes in
#' length and start at the top of the hour.
#' Requests for times that do not fall on the 15-minute marks are rounded down.
#' For example, a request for 08:01, 08:08, 08:11, or 08:14 (in epoch format)
#' is treated as a request for 08:00 (in epoch format). Intervals are listed by
#' their end times in epoch format.
#' The requested date range in one API hit cannot be more than 7 days and the
#' requested start at must be within 2 years from current time. If the start_at
#' specified is earlier than the system's first reported date, then midnight of
#' the system's first reported date is considered as start_at.
#'
#' @rdname enphaseapi
#' @param start_at Start of reporting period in Unix epoch time
#'
#' @export
get_rgm_stats <- function(oauth_token, api_key, system_id, start_at=NULL, end_at=NULL, verbose=FALSE)
{
  .validate_time_range(start_at, end_at)
  rgm <- .get_generic_api_call(paste0("api/v4/systems/", system_id, "/rgm_stats"),
                               api_key, oauth_token,
                               param_list = list(start_at = start_at,
                                                 end_at = end_at),
                               verbose=verbose)
  if (!is.null(start_at) && start_at < rgm$meta$operational_at)
    warning("Requested start_at is before the operational date")
  rgm$intervals$end_at <- convert_enphase_time(rgm$intervals$end_at)
  rgm$meta$last_report_at <- convert_enphase_time(rgm$meta$last_report_at)
  rgm$meta$last_energy_at <- convert_enphase_time(rgm$meta$last_energy_at)
  rgm$meta$operational_at <- convert_enphase_time(rgm$meta$operational_at)
  rgm$meter_intervals$intervals[[1]]$end_at <- convert_enphase_time(rgm$meter_intervals$intervals[[1]]$end_at)
  return(rgm)
}

#' Get production meter telemetry
#'
#' Returns site-level energy produced in 15-minute intervals as measured by
#' the production meter. The maximum query duration is 7 days and the start
#' date must be within 2 years from the current time. Interval timestamps are
#' listed by their end time in Unix epoch format.
#'
#' @rdname enphaseapi
#'
#' @export
get_production_meter_telemetry <- function(oauth_token, api_key, system_id, start_at=NULL, end_at=NULL, verbose=FALSE)
{
  .validate_time_range(start_at, end_at)
  temp <- .get_generic_api_call(paste0("api/v4/systems/", system_id, "/telemetry/production_meter"),
                                api_key, oauth_token,
                                param_list = list(start_at = start_at, end_at = end_at),
                                verbose = verbose)
  if (!is.null(temp$intervals$end_at))
    temp$intervals$end_at <- convert_enphase_time(temp$intervals$end_at)
  if (!is.null(temp$meta$last_report_at))
    temp$meta$last_report_at <- convert_enphase_time(temp$meta$last_report_at)
  if (!is.null(temp$meta$last_energy_at))
    temp$meta$last_energy_at <- convert_enphase_time(temp$meta$last_energy_at)
  if (!is.null(temp$meta$operational_at))
    temp$meta$operational_at <- convert_enphase_time(temp$meta$operational_at)
  return(temp)
}

#' Get consumption meter telemetry
#'
#' Returns site-level energy consumed in 15-minute intervals as measured by
#' the consumption meter. The maximum query duration is 7 days and the start
#' date must be within 2 years from the current time. Interval timestamps are
#' listed by their end time in Unix epoch format.
#'
#' @rdname enphaseapi
#'
#' @export
get_consumption_meter_telemetry <- function(oauth_token, api_key, system_id, start_at=NULL, end_at=NULL, verbose=FALSE)
{
  .validate_time_range(start_at, end_at)
  temp <- .get_generic_api_call(paste0("api/v4/systems/", system_id, "/telemetry/consumption_meter"),
                                api_key, oauth_token,
                                param_list = list(start_at = start_at, end_at = end_at),
                                verbose = verbose)
  if (!is.null(temp$intervals$end_at))
    temp$intervals$end_at <- convert_enphase_time(temp$intervals$end_at)
  if (!is.null(temp$meta$last_report_at))
    temp$meta$last_report_at <- convert_enphase_time(temp$meta$last_report_at)
  if (!is.null(temp$meta$last_energy_at))
    temp$meta$last_energy_at <- convert_enphase_time(temp$meta$last_energy_at)
  if (!is.null(temp$meta$operational_at))
    temp$meta$operational_at <- convert_enphase_time(temp$meta$operational_at)
  return(temp)
}

#' Get battery telemetry
#'
#' Returns site-level battery energy charged and discharged in 15-minute intervals.
#' Includes the latest aggregate state of charge (SOC) for all batteries on the site.
#' The maximum query duration is 7 days and the start date must be within 2 years
#' from the current time.
#'
#' @rdname enphaseapi
#'
#' @export
get_battery_telemetry <- function(oauth_token, api_key, system_id, start_at=NULL, end_at=NULL, verbose=FALSE)
{
  .validate_time_range(start_at, end_at)
  temp <- .get_generic_api_call(paste0("api/v4/systems/", system_id, "/telemetry/battery"),
                                api_key, oauth_token,
                                param_list = list(start_at = start_at, end_at = end_at),
                                verbose = verbose)
  if (!is.null(temp$intervals$end_at))
    temp$intervals$end_at <- convert_enphase_time(temp$intervals$end_at)
  if (!is.null(temp$meta$last_report_at))
    temp$meta$last_report_at <- convert_enphase_time(temp$meta$last_report_at)
  if (!is.null(temp$meta$last_energy_at))
    temp$meta$last_energy_at <- convert_enphase_time(temp$meta$last_energy_at)
  if (!is.null(temp$meta$operational_at))
    temp$meta$operational_at <- convert_enphase_time(temp$meta$operational_at)
  return(temp)
}

#' Get battery lifetime data
#'
#' Returns site-level battery energy data in daily intervals. No restriction on
#' date range.
#'
#' @rdname enphaseapi
#' @param start_date character Start date in YYYY-MM-DD format
#' @param end_date character End date in YYYY-MM-DD format
#'
#' @export
get_battery_lifetime <- function(oauth_token, api_key, system_id, start_date=NULL, end_date=NULL, verbose=FALSE)
{
  .get_generic_api_call(paste0("api/v4/systems/", system_id, "/battery_lifetime"),
                        api_key, oauth_token,
                        param_list = list(start_date = start_date, end_date = end_date),
                        verbose = verbose)
}

#' Get consumption lifetime data
#'
#' Returns site-level energy consumption in daily intervals. No restriction on
#' date range.
#'
#' @rdname enphaseapi
#'
#' @export
get_consumption_lifetime <- function(oauth_token, api_key, system_id, start_date=NULL, end_date=NULL, verbose=FALSE)
{
  .get_generic_api_call(paste0("api/v4/systems/", system_id, "/consumption_lifetime"),
                        api_key, oauth_token,
                        param_list = list(start_date = start_date, end_date = end_date),
                        verbose = verbose)
}

#' Get production micro data
#'
#' Returns site-level energy produced in 5-minute intervals as measured by
#' the production microinverters. The maximum query duration is 7 days and the
#' start date must be within 2 years from the current time.
#'
#' @rdname enphaseapi
#'
#' @export
get_production_micro <- function(oauth_token, api_key, system_id, start_at=NULL, end_at=NULL, verbose=FALSE)
{
  .validate_time_range(start_at, end_at)
  temp <- .get_generic_api_call(paste0("api/v4/systems/", system_id, "/production_micro"),
                                api_key, oauth_token,
                                param_list = list(start_at = start_at, end_at = end_at),
                                verbose = verbose)
  if (!is.null(temp$intervals$end_at))
    temp$intervals$end_at <- convert_enphase_time(temp$intervals$end_at)
  if (!is.null(temp$meta$last_report_at))
    temp$meta$last_report_at <- convert_enphase_time(temp$meta$last_report_at)
  if (!is.null(temp$meta$last_energy_at))
    temp$meta$last_energy_at <- convert_enphase_time(temp$meta$last_energy_at)
  if (!is.null(temp$meta$operational_at))
    temp$meta$operational_at <- convert_enphase_time(temp$meta$operational_at)
  return(temp)
}

#' Get latest telemetry
#'
#' Returns a system's most recently reported PV Power, Consumption Power, and
#' Battery Power in Watts.
#'
#' @rdname enphaseapi
#'
#' @export
get_latest_telemetry <- function(oauth_token, api_key, system_id, verbose=FALSE)
{
  temp <- .get_generic_api_call(paste0("api/v4/systems/", system_id, "/latest_telemetry"),
                                api_key, oauth_token,
                                verbose = verbose)
  if (!is.null(temp$last_interval_end_at))
    temp$last_interval_end_at <- convert_enphase_time(temp$last_interval_end_at)
  return(temp)
}

#' Get system events
#'
#' Returns the list of events for a site within the specified time window.
#' The maximum query duration is 1 week and event history is retained for
#' 9 months.
#'
#' @rdname enphaseapi
#' @param start_time integer Start of event data window in Unix epoch time (required)
#' @param end_time integer End of event data window in Unix epoch time
#'
#' @export
get_events <- function(oauth_token, api_key, system_id, start_time, end_time=NULL, verbose=FALSE)
{
  .get_generic_api_call(paste0("api/v4/systems/", system_id, "/events"), api_key, oauth_token,
                        param_list = list(start_time = start_time, end_time = end_time),
                        verbose = verbose)
}

#' Get system alarms
#'
#' Returns the list of alarms for a site. Alarms are linked to events and
#' include severity levels (1=FATAL, 2=ERROR, 3=WARNING, 4=INFO, 5=DEBUG,
#' 6=NONE).
#'
#' @rdname enphaseapi
#' @param cleared logical Filter by alarm status: TRUE returns only cleared
#'   alarms, FALSE returns only active alarms, NULL (default) returns all alarms
#'
#' @export
get_alarms <- function(oauth_token, api_key, system_id, start_time, end_time=NULL, cleared=NULL, verbose=FALSE)
{
  .get_generic_api_call(paste0("api/v4/systems/", system_id, "/alarms"), api_key, oauth_token,
                        param_list = list(start_time = start_time, end_time = end_time,
                                          cleared = cleared),
                        verbose = verbose)
}

#' Get event type definitions
#'
#' Returns the list of event type IDs along with event descriptions and
#' recommended corrective actions.
#'
#' @rdname enphaseapi
#' @param event_type_id integer Optional specific event type ID to retrieve
#'
#' @export
get_event_types <- function(oauth_token, api_key, event_type_id=NULL, verbose=FALSE)
{
  .get_generic_api_call("api/v4/systems/event_types", api_key, oauth_token,
                        param_list = list(event_type_id = event_type_id),
                        verbose = verbose)
}
