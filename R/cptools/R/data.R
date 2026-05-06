#' Boundaries example #1
#'
#' Follow-up start / end day for examples 1-3 - one row per subject.
#'
#' @format A data frame with 2 rows and 3 variables:
#' \describe{
#'   \item{subjid}{unique subject identifier}
#'   \item{startdate}{start of follow-up}
#'   \item{enddate}{end of follow-up}
#' }
"bounds_1"

#' Boundaries example #2
#'
#' Follow-up start / end date for example 4 - one row per subject.
#'
#' @format A data frame with 1 row and 3 variables:
#' \describe{
#'   \item{subjid}{unique subject identifier}
#'   \item{startdate}{start of follow-up}
#'   \item{enddate}{end of follow-up}
#' }
"bounds_2"

#' Events example #1
#'
#' Basic events input for example 1 - one row per event.
#'
#' @format A data frame with 9 rows and 4 variables:
#' \describe{
#'   \item{subjid}{unique subject identifier}
#'   \item{event}{name of event}
#'   \item{edate}{date of event start}
#'   \item{days}{number of days event persists}
#' }
"events_simple"

#' Events example #2
#'
#' Events input for example 2 containing an outcome causing right truncation
#' of subject 102 follow-up period - one row per event. For details, see
#' associated vignette.
#'
#' @format A data frame with 9 rows and 4 variables:
#' \describe{
#'   \item{subjid}{unique subject identifier}
#'   \item{event}{name of event}
#'   \item{edate}{date of event start}
#'   \item{days}{number of days event persists}
#' }
"events_with_outcome"

#' Events example #3
#'
#' Events input for example 3 containing lab values (event types 'C' and 'D')
#' - one row per event. For details, see associated vignette.
#'
#' @format A data frame with 9 rows and 5 variables:
#' \describe{
#'   \item{subjid}{unique subject identifier}
#'   \item{event}{name of event}
#'   \item{edate}{date of event start}
#'   \item{days}{number of days event persists}
#'   \item{labval}{value associated with laboratory or similar data}
#' }
"events_with_labs"

#' Events example #4
#'
#' Events input for example 4 containing dates instead of relative day numbers, 
#' descriptive event names (including automatic renaming), artificial time
#' windows, and lab values overwritten by subsequent values - one row per 
#' event. Note, for simplicty, this example contains data only on a single 
#' subject. For details, see associated vignette.
#'
#' @format A data frame with 9 rows and 5 variables:
#' \describe{
#'   \item{subjid}{unique subject identifier}
#'   \item{event}{name of event}
#'   \item{edate}{date of event start}
#'   \item{days}{number of days event persists}
#'   \item{labval}{value associated with laboratory or similar data}
#' }
"events_with_dates_descrip_names"

