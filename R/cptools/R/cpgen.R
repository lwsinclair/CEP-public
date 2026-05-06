#' `cpgen()`: A Counting Process Generator
#'
#' Build a counting process data frame given longitudinal input
#'
#' This tool builds a counting process structured data frame from input
#' consisting of longitudinal event data. The input data should contain an id
#' variable which ties multiple observations together, with each observation
#' consisting of an event name, a date or day number on which the event occurs,
#' and the number of days the event persists. Optionally, start and end dates or
#' day numbers can be included to serve as boundaries at the id level.  The
#' output data frame returned by the function contains, for each id, one row for
#' each window of time during which exposure remains static and binary 0/1
#' indicators for each event type. This counting process structure can be used
#' for summarizing or modeling the effect of co-exposure on an outcome, e.g., in
#' the setting of polypharmacy.
#'
#' @param `cpevents` Data frame (`<ptid>`, `event`, `edate`, `days`).
#' @param `cpbounds` Optional data frame containing `<ptid>`, `startdate`,
#'     `enddate` - if not provided, created from `cpevents`; if `cpevents` does
#'     not contain `startdate` and `enddate`, the function will estimate these
#'     from the event `edate` and `days` variables.
#' @param `ptid` Person ID variable used in `cpevents` / `cpbounds` - default:
#'     "ptid".
#' @param `overlapaction` Handling of `days` value in the case of overlapping
#'     windows of same event type. Global or event type-specific. Default: "max"
#' @param `dupeventaction` Handling of `days` value in the case of same `event`,
#'     same `edate` - default: "max".
#' @param `keep_invalid` In output, retain subjects with invalid start/end dates
#'     - default: FALSE (message only).
#' @param `cleanup` Convert all "cabinet" values in output to 0/1 - default:
#'     TRUE.
#' @param `mkfactor` Convert all 0/1 cabinet values to factors - default: FALSE.
#' @return A `data.frame` object in counting process format.
#' @examples
#' # load data for example #1
#' data("bounds_1", package = "cptools")
#' data("events_simple", package = "cptools")
#'
#' # call `cpgen()`
#' out <- cpgen(events_simple, bounds_1, ptid = "subjid")
#'
#' # display the output - example 1
#' head(out, 50)
#'
#' # load data for example #2
#' data("bounds_1", package = "cptools")
#' data("events_with_outcome", package = "cptools")
#'
#' # call `cpgen()`
#' out <- cpgen(events_with_outcome, bounds_1, ptid = "subjid")
#'
#' # display the output - example 2
#' head(out, 50)
#'
#' # load data for example #3
#' data("bounds_1", package = "cptools")
#' data("events_with_labs", package = "cptools")
#'
#' # call `cpgen()`
#' out <- cpgen(events_with_labs, bounds_1, ptid = "subjid")
#'
#' # display the output - example 3
#' head(out, 50)
#'
#'#' # load data for example #4
#' data("bounds_2", package = "cptools")
#' data("events_with_dates_descrip_names", package = "cptools")
#'
#' # call `cpgen()`
#' out <- cpgen(events_with_dates_descrip_names, bounds_1, ptid = "subjid")
#'
#' # display the output - example 4
#' head(out, 50)
#' @export
cpgen <- function(
    cpevents,
    cpbounds,
    ptid = "ptid",
    overlapaction = "max",
    dupeventaction = "max",
    keep_invalid = FALSE,
    cleanup = TRUE,
    mkfactor = FALSE
) {

  if (missing(cpevents)) stop("You must supply a dataframe for argument cpevents")
  stopifnot(nrow(cpevents) > 0)

  cpevents <- as.data.frame(cpevents)

  if (!missing(cpbounds)) {
    cpbounds <- as.data.frame(cpbounds)
  } else {
    message("NOTE: cpbounds will be created from cpevents")
    cpbounds <- cpevents
  }

  cpeventvars <- names(cpevents)
  cpeventvars_req <- c(ptid, "event", "edate", "days")

  anylabs <- FALSE
  if ("labval" %in% cpeventvars) {
    labevents <- unique(cpevents[!is.na(cpevents$labval), "event"])
    if (length(labevents)) {
      anylabs <- TRUE
      cpeventvars_req[5] <- "labval"
      # check for NA values for event types designated as labs
      if (any(cpevents$event %in% labevents & is.na(cpevents$labval))) {
        message("NOTE: at least one NA result value present for events designated as labs")
        # temporarily replace these NAs with the string '(missing)'
        cpevents[cpevents$event %in% labevents & is.na(cpevents$labval), "labval"] <- "(missing)"
      }
    }
  }

  if (!all(cpeventvars_req %in% cpeventvars)) {
    stop(c("The cpevents df must contain: ", paste(cpeventvars_req, collapse = ", ")))
  }

  cpevents <- cpevents[cpeventvars_req]
  # variables 'event' and (if present) 'labval' cannot be of class 'factor'
  cpevents$event <- as.character(cpevents$event)
  # if labval is NOT numeric / integer, force to character
  if (anylabs && !(class(cpevents$labval) %in% c("numeric", "integer"))) {
    cpevents$labval <- as.character(cpevents$labval)
  }

  cpboundvars_req <- c(ptid, "startdate", "enddate")
  if (!all(cpboundvars_req %in% names(cpbounds))) {
    message("...subject-level startdate and enddate were estimated from event data")
    stdt <- as.data.frame.table(tapply(cpevents$edate, cpevents[[ptid]], min), responseName = "startdate")
    endt <- as.data.frame.table(tapply(cpevents$edate + cpevents$days, cpevents[[ptid]], max), responseName = "enddate")
    cpbounds <- merge(stdt, endt, by = "Var1")
    names(cpbounds)[1] <- ptid
  } else {
    cpbounds <- cpbounds[order(cpbounds[[ptid]], cpbounds$startdate), ]
    cpbounds <- cpbounds[!duplicated(cpbounds[cpboundvars_req]), ]

    if (nrow(cpbounds) != length(unique(cpbounds[[ptid]]))) {
      stop("The cpbounds df must have one row/person with each person having a single start and end date")
    }
    cpbounds <- cpbounds[cpboundvars_req]
  }

  # in cpevents and cpbounds confirm the following:
  ## startdate, enddate, edate are of the same class (ignoring distinction between integer and numeric)
  ## class is one of the following: numeric, integer, Date, POSIXct
  ## if class is POSIXct, issue a message that 'days' will be treated as seconds
  ## days is integer or numeric (note that numeric will still be rounded to whole numbers)
  # NOTE: if input date fields are integer / numeric, output variable names will be changed as appropriate
  reclass <- c(numeric="numint", integer="numint", Date="Date", POSIXct="POSIXct") # ignore numeric vs. integer
  startdate.class <- reclass[class(cpbounds$startdate)[1]]
  enddate.class <- reclass[class(cpbounds$enddate)[1]]
  edate.class <- reclass[class(cpevents$edate)[1]]
  days.class <- class(cpevents$days)[1]

  stopifnot(startdate.class %in% c("Date", "POSIXct", "numint"))
  stopifnot(startdate.class == enddate.class && enddate.class == edate.class)
  stopifnot(days.class %in% c("numeric", "integer"))

  if (startdate.class == "POSIXct") {
    message("NOTE: input dates are of class POSIXct; therefore 'days' will be treated as seconds")
  }

  use_dates <- TRUE
  if (startdate.class == "numint") { use_dates <- FALSE }

  badbounds <- (cpbounds$enddate <= cpbounds$startdate) | (any(is.na(c(cpbounds$startdate, cpbounds$enddate))))

  nbadbounds <- sum(badbounds)
  if (nbadbounds) {
    message(sprintf("NOTE: %s subjects have an invalid start or end date", nbadbounds))
    invalid_bounds <- cpbounds[badbounds, cpboundvars_req] # these people will be added back at the end
  }

  cpbounds <- cpbounds[!badbounds, ]
  cpbounds <- cpbounds[stats::complete.cases(cpbounds[cpboundvars_req]), ]

  npts <- nrow(cpbounds)
  eventvec <- sort(unique(cpevents$event))
  if (!all(eventvec == make.names(eventvec))) {
    # some event names do not make valid variable names - re-map here.
    evmap <- make.names(eventvec)
    names(evmap) <- eventvec
    message("Event name -> event variable mapping:\n",
            paste0(names(evmap), " -> ", evmap, collapse = "\n"))
    # confirm that all events translated to a unique re-mapped name
    if (length(eventvec) != length(unique(evmap))) {
      stop("Name collisions found when re-mapping event names to valid variable names")
    }
    cpevents$orig.event <- cpevents$event
    cpevents$event <- evmap[cpevents$orig.event]
    eventvec <- sort(evmap)
    names(eventvec) <- NULL
    if (anylabs) { labevents <- make.names(labevents) }
  }

  # standardize the user input for 'overlapaction'
  if (is.null(overlapaction)) {
    overlapaction <- "max"
    message("NOTE: overlapaction was not specified and defaulted to 'max'")
  }

  if (is.null(names(overlapaction)) && length(overlapaction) == 1) {
    overlapaction <- c(default = overlapaction)
  }

  # do not allow duplicate entries
  stopifnot(length(names(overlapaction)) == length(unique(names(overlapaction))))

  if (is.null(names(overlapaction))) {
    # due to condition above, this must be an un-named vector of length 2+, which is not allowed
    stop("event-specific 'overlapaction' with more than one value must be a NAMED vector")
  }

  # check whether user has specified functions other than max or sum - these are allowed, but not typical
  if (any(!(overlapaction %in% c("max", "sum")))) {
    message("NOTE: custom or other non-standard functions will be used for overlap")
  }

  # translate names used in overlapaction to proper variable names as with eventvec above
  names(overlapaction) <- make.names(names(overlapaction))

  # separate event names from "default", if any
  oldflt <- "max"
  if ("default" %in% names(overlapaction)) { oldflt <- overlapaction[["default"]] }
  overlapaction <- overlapaction[names(overlapaction) != "default"]

  dfltevents <- character(0)
  if (length(overlapaction) > 0) {
    # make sure that all names in overlapaction are part of eventvec
    stopifnot(all(names(overlapaction) %in% eventvec))
  }
  # determine which event names were not specified in overlapaction - these will get default action
  dfltevents <- eventvec[!(eventvec %in% names(overlapaction))]

  # if there were any default action event types, assign the default action to each, then combine
  # with the specific events specified in overlapaction
  if (length(dfltevents) > 0) {
    dfltevents <- setNames(rep(oldflt, length(dfltevents)), dfltevents)
    overlapaction <- c(overlapaction, dfltevents)
  }
  # finally, add the 'dummy' cpstop event type to overlapaction - the action taken here is not
  # consequential in the output, so just use "max"
  overlapaction <- c(overlapaction, c(cpstop = "max"))

  # check for any inconsistent use of case in event names, and write a message if found
  if (length(eventvec) != length(unique(tolower(eventvec)))) {
    vtbl <- table(tolower(eventvec))
    case_mismatch <- eventvec[tolower(eventvec) == names(which(vtbl > 1))]
    message("NOTE: inconsistent use of case in event types - separate variables will be created")
    message("...event case mismatches: %s", paste(case_mismatch, collapse = ", "))
  }
  eventvec[length(eventvec) + 1] <- "cpstop"

  # list for holding all output
  allcp <- list()
  n_outcome_on_enddate <- 0

  # loop through subjects
  for (ptnum in 1:npts) {

    pti <- cpbounds[ptnum, ptid]
    stdti <- cpbounds[ptnum, "startdate"]
    endti <- cpbounds[ptnum, "enddate"]

    # extract events for this person
    pti_events <- cpevents[cpevents[[ptid]] == pti, 2:ncol(cpevents)]

    # check for 'outcome*' type events and truncate observation period if necessary
    # note that outcomes occurring before startdate are ignored
    ocrecs <- which(grepl("^outcome", pti_events$event) & pti_events$edate >= stdti)
    ocrecs_all <- which(grepl("^outcome", pti_events$event))
    if (length(ocrecs)) {
      minocdate <- min(pti_events[ocrecs, "edate"])
      if (minocdate == endti) { n_outcome_on_enddate <- n_outcome_on_enddate + 1 }
      endti <- min(endti, minocdate + 1)
    }
    # outcomes must have a 1-day persistence - force that here
    if (length(ocrecs_all)) { pti_events[ocrecs_all, "days"] <- 1 }

    # absorbing state events, if any, last through the end of the observation period
    abrecs <- which(grepl("^absorb_", pti_events$event))
    pti_events[abrecs, "days"] <- endti - pti_events[abrecs, "edate"]

    # create empty event and lab 'cabinets' in which to store events
    cabinet <- rep(0, length(eventvec))
    names(cabinet) <- eventvec

    if (anylabs) {
      labs_cabinet <-rep(NA, length(eventvec))
      names(labs_cabinet) <- paste(eventvec, "value", sep = ".")
    }

    # drop any records that have NA values (ignoring lab values)
    pti_events <- pti_events[stats::complete.cases(pti_events[c("event", "edate", "days")]), ]

    # round decimal days to whole numbers
    pti_events$days <- round(pti_events$days)

    # left truncate events that occur prior to subject start date
    pti_events$days <- pmax(0, pti_events$days - pmax(0, stdti - pti_events$edate))

    # reset date of left-truncated events to subject start date
    pti_events$edate <- pmax(pti_events$edate, stdti)

    # right truncate exposures that persist beyond subject end date
    pti_events$days <- pmin(pti_events$days, endti - pti_events$edate)

    # keep only resulting records where persistence (days) is > 0 and event date is <= subject end date
    pti_events <- pti_events[pti_events$days > 0 & pti_events$edate <= endti, ]

    pti_events <- pti_events[order(pti_events$edate, pti_events$event), ]
    sumdays <- sum(pti_events$days)

    dummyrow <- list("cpstop", endti + sumdays * 2, 1)
    if (anylabs) { dummyrow[[4]] <- NA }
    pti_events[nrow(pti_events)+1, ] <- dummyrow

    # prepare to loop through unique event dates for this subject
    pti_edates <- sort(unique(pti_events$edate))
    prior_edate <- stdti
    ptcp <- list()
    ptcprow <- 0

    n_edates <- length(pti_edates)

    if (n_edates == 0) {
      # subject had no events within start/end boundaries -
      # ...output a single record showing no exposure
      outrow <- list(
        person=pti,
        startdate=stdti,
        enddate=endti,
        winstart=stdti,
        winend=endti,
        len = as.integer(endti - stdti)
      )
      outrow <- c(outrow, as.list(cabinet))

      if (anylabs) { outrow <- c(outrow, as.list(labs_cabinet)) }
      ptcp[[1]] <- data.frame(outrow, stringsAsFactors = FALSE)
    } else {
      for (edtnum in 1:n_edates) {

        edt <- pti_edates[[edtnum]]

        # record any (ON->OFF) state changes that have occurred since prior_edate and before edt
        while (any(cabinet > 0 & cabinet < (edt - prior_edate))) {
          ptcprow <- ptcprow + 1

          # earliest ON->OFF
          minval <- as.integer(min(cabinet[cabinet > 0 & cabinet < (edt - prior_edate)]))

          ws <- prior_edate
          prior_edate <- pmin(endti, ws + minval)

          outrow <- list(
            person=pti,
            startdate=stdti,
            enddate=endti,
            winstart=ws,
            winend=prior_edate,
            len = as.integer(prior_edate - ws)
          )
          outrow <- c(outrow, as.list(cabinet))

          if (anylabs) {
            minlocs <- which(cabinet == minval)
            outrow <- c(outrow, as.list(labs_cabinet))
            labs_cabinet[minlocs] <- NA
          }

          ptcp[[ptcprow]] <- data.frame(outrow, stringsAsFactors = FALSE)

          if (prior_edate == endti) { break }
          cabinet <- cabinet - minval

        }

        if (edtnum == n_edates && prior_edate == endti) { break }

        # collect events that occur at this timepoint (edt)
        pti_edate_events <- pti_events[pti_events$edate == edt, c("event", "days")]
        pti_edate_events <- setNames(pti_edate_events$days, pti_edate_events$event)
        pti_edate_events <- tapply(pti_edate_events, names(pti_edate_events), dupeventaction)

        # create an empty 'basket', then load it with the current events
        basket <- rep(0, length(eventvec))
        names(basket) <- eventvec
        basket[names(pti_edate_events)] <- pti_edate_events

        # classify events in the basket based on current contents of cabinet
        offons <- which(cabinet <= 0 & basket > 0)
        onons <- which(cabinet > 0 & basket > 0)

        # deal with current labs
        if (anylabs) {
          pti_edate_labs <- pti_events[pti_events$edate == edt, c("event", "labval")]
          pti_edate_labs <- setNames(pti_edate_labs$labval, paste(pti_edate_labs$event, "value", sep = "."))
          pti_edate_labs <- tapply(pti_edate_labs, names(pti_edate_labs), max)

          labs_basket <- rep(NA, length(eventvec))
          names(labs_basket) <- names(labs_cabinet)
          labs_basket[names(pti_edate_labs)] <- pti_edate_labs

          if (any(!is.na(pti_edate_labs))) {
            # for the members of labs_basket that are not NA, identify all corresponding values of
            # labs_cabinet that are not the same (either NA or unequal value) -- these will be the
            # off->ons for the labs
            compCB <- (labs_basket[!is.na(labs_basket)] != labs_cabinet[!is.na(labs_basket)]
                       | is.na(labs_cabinet[!is.na(labs_basket)]))

            ovrwrite <- setNames(rep(FALSE, length(labs_basket)), names(labs_basket))
            ovrwrite[names(compCB)] <- compCB

            # re-create the off->on vector, now incorporating the information in ovrwrite
            offons <- which((cabinet <= 0 & basket > 0) | ovrwrite)
          }
        }

        wend <- pmin(endti, edt)
        gap <- as.integer(wend - prior_edate)

        if (length(offons) && edt > prior_edate) {
          # output the latent record and prepare for new exposure
          ptcprow <- ptcprow + 1
          outrow <- list(
            person = pti,
            startdate = stdti,
            enddate = endti,
            winstart = prior_edate,
            winend = wend,
            len = gap
          )
          outrow <- c(outrow, as.list(cabinet))

          if (anylabs) {
            outrow <- c(outrow, as.list(labs_cabinet))
          }

          ptcp[[ptcprow]] <- data.frame(outrow, stringsAsFactors = FALSE)

          if (edtnum == n_edates) { break }

          prior_edate <- edt
          cabinet <- cabinet - gap
        }

        # unload basket into cabinet
        for (n in 1:length(cabinet)) {
          stopifnot(names(cabinet)[n] == eventvec[n] & names(basket)[n] == eventvec[n])  # remove from final!
          if (n %in% offons) {
            cabinet[n] <- pmax(cabinet[n], basket[n])
          } else if (n %in% onons) {
            cabinet[n] <- do.call(overlapaction[[eventvec[n]]], list(cabinet[[n]], basket[[n]]))
          }
        }

        if (anylabs) {
          labs_cabinet[!is.na(labs_basket)] <- labs_basket[!is.na(labs_basket)]
        }

      }  # end edate loop

    }  # end else block

    # stack all rows for this subject
    allcp[[ptnum]] <- do.call(rbind, ptcp)

  }  # end subject loop

  # stack all subjects
  outcp <- do.call(rbind, allcp)

  # clean up
  outcp$cpstop <- NULL
  names(outcp)[1] <- ptid
  if (anylabs) {
    valnames <- names(outcp[grepl("\\.value$", names(outcp))])
    labevents <- paste(labevents, "value", sep = ".")
    valnames <- valnames[!(valnames %in% labevents)]
    outcp[valnames] <- NULL
  }

  # remove the 'dummy' (rightmost) event
  eventvec <- eventvec[-length(eventvec)]

  if (keep_invalid) {
    # add back people with invalid start/end dates in input data
    outcp <- merge(outcp, invalid_bounds, by = c(ptid, "startdate", "enddate"), all = TRUE)
  }

  if (!use_dates) {
    # input data did not have dates, so remove references to "date" in output
    names(outcp)[2] <- "start"
    names(outcp)[3] <- "end"
  }

  if (cleanup || mkfactor) {
    # convert all cabinet values to 0/1
    outcp[eventvec] <- as.integer((outcp[eventvec] > 0) * 1)
    if (mkfactor) { outcp[eventvec] <- lapply(outcp[eventvec], as.factor) }
  }

  if (n_outcome_on_enddate > 0) {
    warning(sprintf(
      "...%s subjects had earliest outcome* event on same day as 'enddate' - these events are not retained",
      n_outcome_on_enddate
    ))
  }

  return(outcp)

}
