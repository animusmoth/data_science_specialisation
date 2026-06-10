## R Programming Assignment #3
## JSOUSA 2026/06

## This is the function collecting the data frame from the .csv file
data <- function() {
  df <- read.csv("outcome-of-care-measures.csv", colClasses = "character") ## reads the file
  df <- df[c(2,7,11,17,23)] ## collects relevant columns
  names(df) <- c("hospital", "state", "heart attack", "heart failure", "pneumonia") ## normalises column naming
  df[,3:5] <- sapply(df[,3:5], function(x) {ifelse(x == "Not Available", NA, x)}) ## cleans the data
  df[,3:5] <- sapply(df[,3:5], as.numeric) ## coerces to numeric
  df ## returns a clean succint data frame
}

fixrank <- function(rank) {
  aux_rank = rank  ## prepare an aux variable
  if (rank == "best") aux_rank = 1  ## change it if the rank is a string 
  if (rank == "worst") aux_rank = 0 ## change it if the rank is a different string
  if (!is.numeric(aux_rank)) {
    return("Error: Rank should be either numeric or 'best'/'worst'") ## otherwise return a error
  } else {
    return(aux_rank)
  }
}

## This function checks the attributes for requirements
checkRequirement <- function(df, state = NULL, outcome) { 
  possible_outcomes <- names(df[,c(3,4,5)]) ## collects all possible outcomes
  possible_states <- unique(df[[2]])  ## collects all possible states
  ## checks outcomes
  if(!(outcome %in% possible_outcomes)) return("invalid outcome") ## returns if invalid
  ## checks states
  if(!is.null(state))
      if (!(state %in% possible_states)) return("invalid state") ## returns if invalid
  return("OK") ## returns the default OK
}

## This function just ranks stuff by state and outcome
rank <- function(df, state, outcome, rank = 0) {
  ## first check for validity of attributes
  checkAttr <- checkRequirement(df, state, outcome) ## it validates the value of the attributes
  if (checkAttr!="OK") return(checkAttr) ## returns the result of the validation
  ## filter the state
  filtered <- df[df[[2]]==state & !is.na(df[[outcome]]),] ## filters for state and cleans NA
  ## sort by rank
  sorted <- filtered[order(filtered[[outcome]], filtered[["hospital"]]), ] ## orders the filtered
  if (rank == 0) rank = nrow(sorted) ## if rank = 0 then we want the worst (last) hospital
  return(sorted[rank,1]) ## return the cell value
 }

## A function to return the hospital at a given rank within a State
rankhospital <- function(state, outcome, rank) {
  df <- data() ## start by reading the data
  aux_rank <-fixrank(rank) ## also fix the rank
  if (is.numeric(aux_rank)) { ## still checks if there is an acceptable numeric rank
    return(rank(df, state, outcome, aux_rank)) ## if so returns the rank
  } 
}

## A function to return the Best for a given State
best <- function(state, outcome) {
  rankhospital(state, outcome,"best") ## use rankhospital with a fixed value for rank
}

## A function to rank them all 
## it will reuse most of the work done to this point
## this function reuses the previous exercises but in a way that only reads data once and reuses
rankall <- function(outcome, num = "best") {
  df <- data() ## start by reading the data
  aux_rank <-fixrank(num) ## also fix the rank
  ## first check for validity of attributes
  checkAttr <- checkRequirement(df, NULL, outcome) ## it validates the value of the attributes
  if (checkAttr!="OK") return(checkAttr) ## returns the result of the validation
  res <- data.frame("hospital" = NA, "state" = sort(unique(df[["state"]]))) ## prepare a container
  res[["hospital"]] <- sapply(res[["state"]], rank, df = df, outcome = outcome, rank = aux_rank) ## feed with the results
  res
}

