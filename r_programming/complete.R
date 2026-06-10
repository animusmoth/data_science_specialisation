## A function to fix the name of the file
fixname <- function(id) {
  x = as.character(id)
  while (nchar(x)<3) {
    x = paste("0",x,sep="")
  }
  paste(x,".csv",sep="")
}

## A function to get the desired file and calculate the -clean- number of obs
nobs <- function(directory="specdata", id) {
  cnames <- c("Date", "sulfate", "nitrate", "ID") # names for columns
  file <- paste(directory,"/",fixname(id), sep="") #build full name for the file
  dt <- read.csv2(file, header = TRUE, sep = ",") # read the file from the directory
  names(dt) <- cnames # assign names to the resulting data.frame
  dt <- dt[!is.na(dt$sulfate) & !is.na(dt$nitrate),] # get only complete results
  nrow(dt) # calculate nrow() and return
}

## The function to return the desired table of results
complete <- function(directory="specdata", id = 1:332) {
  cnames <- c("id", "nobs") # names for columns
  dt <- as.data.frame(matrix(nrow=0, ncol=length(cnames))) # creates empty bucket
  names(dt) <- cnames  # names columns 
  for (i in id) {  # for each i in the list of desired id's
    ndt <- data.frame(id=i, nobs=nobs(directory, i)) # creates a 1 row data.frame to merge to the other one
    dt <- rbind(dt,ndt) # merges the result with the bucket
  }
  dt # returns result
}