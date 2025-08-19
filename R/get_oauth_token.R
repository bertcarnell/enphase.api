
#' Get OAuth2 token
#'
#' @name oauth
#'
#' @param client_id OAuth2 client_id for the application
#' @param client_secret OAuth2 client_secret for the application
#' @param user_token OAuth2 user token from their authorization
#'
#' @return OAuth2 token object
#' @export
#'
#' @importFrom httr parse_url build_url
#' @importFrom RCurl httpPOST base64Encode
#' @importFrom jsonlite fromJSON
get_oauth_token <- function(client_id, client_secret, user_token)
{
  # client_id <- secrets$client_id
  # client_secret <- secrets$client_secret
  # user_token <- secrets$user_token
  oauth_url <- httr::parse_url("https://api.enphaseenergy.com/oauth/token")
  oauth_url$query <- list(
      grant_type = "authorization_code"
      #redirect_uri = "https://api.enphaseenergy.com/oauth/redirect_uri", # doesn't work?
      #code = user_token
  )
  oauth_url <- paste0(httr::build_url(oauth_url),
                      "&redirect_uri=https://api.enphaseenergy.com/oauth/redirect_uri&code=",
                      user_token)
  base64_payload <- RCurl::base64Encode(paste0(client_id, ":", client_secret))
  token <- RCurl::httpPOST(oauth_url, httpheader = c("Authorization" = paste("Basic", base64_payload)))
  return(jsonlite::fromJSON(token))
}

#' Refresh OAuth2 token
#'
#' @rdname oauth
#'
#' @export
refresh_oauth_token <- function(client_id, client_secret, oauth_token)
{
  oauth_url <- httr::parse_url("https://api.enphaseenergy.com/oauth/token")
  oauth_url$query <- list(
    grant_type = "refresh_token",
    refresh_token = oauth_token$refresh_token
  )
  oauth_url <- httr::build_url(oauth_url)
  base64_payload <- RCurl::base64Encode(paste0(client_id, ":", client_secret))
  token <- RCurl::httpPOST(oauth_url, httpheader = c("Authorization" = paste("Basic", base64_payload)))
  return(jsonlite::fromJSON(token))
}
