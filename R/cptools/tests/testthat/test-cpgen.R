

#########################################################
# tests for cpgen()
#########################################################

# library(cptools)

# EXAMPLE CALL (note that here, cpevents and cpbounds variables are included
# in a single input data frame):
indata <- data.frame(
  subjid=c(101, 101, 101, 101, 101, 102, 102, 102, 102),
  startdate=c(50, 50, 50, 50, 50, 300, 300, 300, 300),
  enddate=c(160, 160, 160, 160, 160, 450, 450, 450, 450),
  event=c("A", "C", "A", "A", "C", "D", "C", "outcome_fail", "C"),
  edate=c(58, 70, 78, 92, 150, 328, 334, 340, 390),
  days=c(30, 15, 15, 45, 15, 28, 15, 1, 15),
  labval=c(NA, 22.9, NA, NA, 24.5, "POS", 42.2, NA, 40.7)
)

source("C:/Users/jjeer/Desktop/Rstuff/cptools/R/cpgen.R")
cpdata <- cpgen(
  indata, # R dataframe (<ptid> startdate enddate event edate days)
  ptid = "ptid" , # patient identifier
  dupeventaction = "max", # handling days var for same event, same edate
  keep_invalid = TRUE
)

# test 1: within person, start of current window is same as end of last window
test1 <- (
  stopifnot(
    # TEST #1: within person, winstart[i] != winend[i-1]
    all(
      cpdata$winstart[-1] == cpdata$winend[-nrow(cpdata)] # winstart[i] == winend[i-1]
      | # or...
      cpdata$ptid[-1] != cpdata$ptid[-nrow(cpdata)] # first row this person
    )
  )
)

# test2: within person, startdate == min(winstart), enddate == max(winend)
minstart <- aggregate(winstart ~ ptid, data = cpdata, FUN = min)
maxend <- aggregate(winend ~ ptid, data = cpdata, FUN = max)
minmax <- merge(minstart, maxend, by = "ptid")

startstop <- cpdata[!duplicated(cpdata$ptid), c("ptid", "startdate", "enddate")]

stopifnot(
  # TEST #2: windows do not align with start/end of follow-up
  all.equal(minmax, startstop, check.attributes = FALSE)
)

# test3: within person, sum(len) == (enddate-startdate)
sumlen <- aggregate(len ~ ptid, data = cpdata, FUN = sum)

startstop <- cpdata[!duplicated(cpdata$ptid), c("ptid", "startdate", "enddate"), ]
startstop <- merge(startstop, sumlen, by = "ptid")

compare <- startstop$len == (startstop$enddate - startstop$startdate)

stopifnot(
  # TEST #3: sum of window lengths not equal to length of follow-up
  all(compare)
)

# test4: within person, no two consecutive event vectors are collectively identical
# NOTE: in cp output format, column 1 is the patient ID, and column 7 is the first event column
shift1 <- cpdata[-1, c(1, 7:ncol(cpdata))]  # rows 2:N
shift0 <- cpdata[-nrow(cpdata), c(1, 7:ncol(cpdata))]  # rows 1:(N-1)

test4 <- (shift1 == shift0) | (is.na(shift1) & is.na(shift0))  # values are the same or both are NA
test4[is.na(test4)] <- FALSE # one value is NA (test4 is a matrix)

stopifnot(
  # TEST #4: two consecutive identical rows
  all(rowSums(test4) < length(c(1, 7:ncol(cpdata))))
)



### still needed:
# - deal with mismatched case in event names
# - warn if any events identified as labs have NA results and check what happens
# - be sure dupeventaction happens after removing NAs
# - be sure function works with only one event type (inadvertent conversion of df to vector)
# - be sure function works with multiple lab types
# - be sure function works with character lab values
# - determine whether function needs to convert ptid of class "factor" on input data
# - check if class "factor" is OK for event on input data
# - check if class "factor" is OK for labval on input data
# - verify that all variable classes on input data are acceptable
# - ideally, if user passes startdate, enddate, edate as numeric / integer, rename startdate, enddate to start, end in output
# - add check that forces startdate, enddate, edate to be of same type (all ~date-like or all ~numeric-like)
# - allow POSIXct dates (datetimes) and issue message that "days" will be treated as seconds
# - verify this works as expected with datetime (POSIXct) input
# - what happens when input data have exact duplicates?
# - add variable labels (attr(var, 'label')) to output dataframe for clarity

### for vignette:
# - startdate, enddate, edate, days will all be rounded
# - case-consistency of event names
# - labs are always labs
# - NA values are only allowed for labs
# - all other forces
# - describe what happens when input data are: dates? datetimes? numeric/integer?
# - describe all truncation
# - describe dupeventaction
# - describe what causes ppl to be dropped
# - describe what happens with exact duplicate events




