## Fix Data Types
fix_col_types <- function(dt) {  #the resulting data.table to be further processed
  dt$Date <- as.Date(dt$Date)   # coerce the Date column
  dt$sulfate <- as.double(dt$sulfate) # coerce the sulfate values
  dt$nitrate <- as.double(dt$nitrate) # coerce the nitrate values
  dt #return the resulting data.frame
}

## simplified version -collects number of observations from given file
obs <- function(file, tr=0) {
  cnames <- c("Date", "sulfate", "nitrate", "ID") # names for the columns
  dt <- read.csv2(file, header = TRUE, sep = ",", col.names = cnames) # reads the file 
  compl <- dt[!is.na(dt$sulfate) & !is.na(dt$nitrate),] # collects clean complete observations
  compl <- fix_col_types(compl) # coerces col data types
  if (nrow(compl) >= tr) { # if the number of observations is above threshold
    out <- cor(compl["sulfate"], compl["nitrate"]) # return the correlation
  }
}

## Correlation function
corr <- function(directory="specdata", threshold = 0) {
  out <- c() # create a bucket
  for (f in list.files(directory)) { # for each file in the directory
    file = paste(directory,"/",f, sep="") # fix the file path
    out <- append(out, obs(file, threshold)) # gets the result, if exists
  }
  out #returns the value
}