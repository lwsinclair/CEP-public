#' `cpinsim()`: Simulated Input for Counting Process Generator
#'
#' Build simulated longitudinal input for `cpgen()`
#'
#' This convenience tool is a companion for the `cpgen()` function in this
#' package and is designed to build basic, simulated input for the purpose of
#' testing `cpgen()`. The user can specify number of subjects, event types with
#' corresponding duration and probabilities, and two types of lab values. The
#' output is a data frame which can be used directly as input for the main
#' function. Note that depending on settings and randomness introduced in the
#' data simulation process, the total number of unique subjects in output data
#' may be less than that specified by `npts`. Use the `seed` parameter if you
#' require repeatable output for a given set of arguments.
#'
#' @param `npts` Number of subjects to simulate - min: `1`, max: `1000`
#' @param `evec` Named vector with event types as names and values as base
#'      multiples for persistence, e.g., a value of `7` will generate event
#'      persistence in multiples of `7`. NOTE: a value of `0` will generate one-
#'      day events; values < `0` will create absorbing state events. If `NULL`,
#'      defaults to: `c(A=7, B=15, C=7, D=30, E=10)`.
#' @param `labvec` Optional named vector with names identical to or a subset of
#'      `names(evec)` and values either "num" (numeric), "hml" (HIGH / MED /
#'      LOW) or "pn" (POS / NEG) - default: `NULL`.
#' @param `probs` Optional vector of probabilities [0->1) with length equal to
#'      `evec` length and used to globally influence the frequency of the
#'      corresponding event in `evec`. If present, multiplied by subject-
#'      specific event probabilities - default: `NULL`.
#' @param `seed` Optional integer value for `random.seed()` - default: `NULL`.
#' @param `glstart` Optional value for global start of observation period for
#'      all subjects. Must be integer or date, e.g., `as.Date("2026-04-02")` -
#'      default: `NULL`.
#' @param `glend` Optional value for global end of observation period for
#'      all subjects unless "outcome*"-type event occurs. Must be integer or
#'      date, e.g., `as.Date("2026-10-14")`. `NULL` is allowed even if `glstart`
#'      is non-NULL; however, if only `glend` is set, this parameter is ignored
#'      - default: NULL.
#' @param `fumult` Optional multiplier influencing length of observation period.
#'      If `NULL`, non-numeric, or not in range [0.1->25], defaults to `1`.
#' @return A `data.frame` object in format required for `cpgen()` input.
#' @examples
#' # simplest usage - generate data for 5 subjects with default events
#' cpin <- cpinsim(npts = 5)
#'
#' # display the output (first 15 rows)
#' head(cpin, 15)
#'
#' # example #2 - specify global start and end of observation period -
#' # see parameter definitions for details
#' cpin <- cpinsim(npts = 5, glstart = as.Date("2026-04-02"),
#'       glend = as.date("2026-10-14"))
#'
#' # example #3 - specify events and multiples
#' cpin <- cpinsim(npts = 5, evec = c(drugA = 7, drugB = 30, hosp = 2))
#'
#' # display the output (first 15 rows)
#' head(cpin, 15)
#'
#' # example #4 - also define labs
#' cpin <- cpinsim(npts = 3, evec = c(drugA = 7, flutest = 5, hba1c = 7),
#'      labvec = c(flutest = "pn", hba1c = "num"))
#'
#' # display the output (first 15 rows)
#' head(cpin, 15)
#' @export
cpinsim <- function(
    npts = 20,
    evec = c(A=7, B=15, C=7, D=30, E=10),
    labvec = NULL,
    probs = NULL,
    seed = NULL,
    glstart = NULL,
    glend = NULL,
    fumult = 1
  ) {
  set.seed(seed)
  npts <- min(1000, max(npts, 1))
  if (is.null(evec)) { evec <- c(A=7, B=15, C=7, D=30, E=10) }
  if (is.null(fumult) || !(class(fumult) %in% c("integer", "numeric"))) { fumult <- 1 }
  fumult <- max(0.1, min(fumult, 25))
  anylabs <- FALSE
  if (!is.null(labvec) && all(names(labvec) %in% names(evec))) {
    anylabs <- TRUE
    labvec <- tolower(labvec)
    labvec[!(labvec %in% c("pn", "hml", "num"))] <- "num"
  } else {
    labvec <- c(XX="none")
  }
  allin <- list()
  allin_rec <- 0
  id <- 1000
  for (ptn in 1:npts) {
    id <- id + 1
    ptrand <- runif(1)
    etypes <- runif(length(evec)) < ptrand
    if (!any(etypes)) { next }
    ptevec <- evec[which(etypes)]
    ptprobs <- runif(length(ptevec), min = 0.25, max = 0.75)
    names(ptprobs) <- names(ptevec)
    if (!is.null(probs) & length(probs) == length(evec)) {
      ptprobs <- ptprobs * probs[which(etypes)]
    }
    usedates <- FALSE
    ptfu <- as.integer(runif(1) * 150 * max(0.1, fumult)) + 100
    if (!is.null(glstart)) {
      stopifnot(class(glstart) %in% c("Date", "integer", "numeric"))
      ptstart <- glstart
      if (!is.null(glend)) {
        ptend <- glend
        stopifnot(class(glstart) == class(glend))
        ptend <- glend
        ptfu <- as.integer(ptend - ptstart)
      } else {
        ptend <- ptstart + ptfu
      }
      ptstart <- as.integer(ptstart)
      ptend <- as.integer(ptend)
      if (class(glstart) == "Date") { usedates <- TRUE }
    } else {
      ptstart <- as.integer(runif(1) * 200) + 100
      ptend <- ptstart + ptfu
    }
    efirst <- max(1, ptstart + as.integer(rnorm(1) * 20))
    elast <- max(ptstart, ptend + as.integer(rnorm(1) * 30))
    ptedates <- as.integer(runif(as.integer(sqrt(ptfu) * 1.5 * sum(ptprobs) + 1))
        * ptfu * 1.25 + ptstart + rnorm(1) * 25)
    ptedates <- sort(ptedates)
    ptin <- list()
    ptin_rec <- 0
    ptsup <- rep(0, length(ptevec))
    names(ptsup) <- names(ptevec)
    ptlast <- rep((ptedates[1] - 50 + as.integer(rnorm(1) * 15)), length(ptevec))
    names(ptlast) <- names(ptevec)
    for (edt in ptedates) {
      nev <- 1 + (runif(1) < ptprobs[as.integer(runif(1) * length(ptprobs) + 1)]) * 1
      nev <- min(nev, length(ptevec))
      rvec <- sample(ptevec, size = length(ptevec))
      if (length(ptevec) == 1) { rvec <- ptevec }
      eout <- 0
      for (i in 1:length(ptevec)) {
        if (eout == nev) { break }
        etype <- names(rvec[i])
        gap <- (edt - ptlast[[etype]])
        erem <- ptsup[[etype]] - gap
        if (erem > 0.25 * gap && runif(1) < 0.9) { next }
        if (runif(1) > ptprobs[[etype]]) { next }
        mult <- sample(4, size = 1)
        dys <- ptevec[[etype]] * mult
        if (dys == 0) { # special value for creating 1-day events
          dys <- 1
        } else if (dys < 0) {  # special value for creating absorbing state events
          dys <- ptend - edt
        } else {  # regular event - multiply input value by a random integer between 1 and 4
          dys <- dys * mult
        }
        lv <- NA
        if (etype %in% names(labvec)) {
          if (labvec[[etype]] == "pn") {
            lv = c("POS", "NEG")[sample(2, size = 1)]
          } else if (labvec[[etype]] == "hml") {
            lv = c("HIGH", "MED", "LOW")[sample(3, size = 1)]
          } else {
            lv = round(runif(1) * 10, 2)
          }
        }
        ptin_rec <- ptin_rec + 1
        ptin[[ptin_rec]] <- data.frame(
          ptid = id,
          startdate = ptstart,
          enddate = ptend,
          event = etype,
          edate = edt,
          days = dys,
          labval = lv
        )
        ptlast[[etype]] <- edt
        ptsup[[etype]] <- dys + max(0, erem)
        eout <- eout + 1
      }
    }
    if (ptin_rec > 0) {
      allin_rec <- allin_rec + 1
      allin[[allin_rec]] <- do.call(rbind, ptin)
    }
  }
  incp <- do.call(rbind, allin)
  if (!anylabs) { incp$labval <- NULL }
  if (usedates) {
    incp$startdate <- as.Date(incp$startdate)
    incp$enddate <- as.Date(incp$enddate)
    incp$edate <- as.Date(incp$edate)
  }
  return(incp)
}

