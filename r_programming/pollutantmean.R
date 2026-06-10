## Calculate pollutant mean 

## A function to fix the name of the file
fixname <- function(id) {
  x = as.character(id)
  while (nchar(x)<3) {
    x = paste("0",x,sep="")
  }
  paste(x,".csv",sep="")
}

## Fix Data Types
fix_col_types <- function(dt) {  #the resulting data.table to be further processed
  dt$Date <- as.Date(dt$Date)   # coerce the Date column
  dt$sulfate <- as.double(dt$sulfate) # coerce the sulfate values
  dt$nitrate <- as.double(dt$nitrate) # coerce the nitrate values
  dt #return the resulting data.frame
}

## A function to collect the data, fix values, and append the bulk of it to a data table 
getdata <- function(directory="specdata", ids) {
    cnames <- c("Date", "sulfate", "nitrate", "ID")  # names for comumns
    dt <- as.data.frame(matrix(nrow=0, ncol=length(cnames)))  # create an tempty bucket
    names(dt) <- cnames  #assign it names
    for (id in ids) {  #cicle the desired sample
      fullname = paste(directory,"/",fixname(id), sep="") #build full name for the file
      aux <- read.csv2(fullname, header = TRUE, sep = ",") #, col.names = cnames)  #read it
      dt <- rbind(dt,aux) #add it to the result
    }
    fix_col_types(dt)  #fix and return
}

## Polutant mean function
pollutantmean <- function(directory="specdata", pollutant, id=1:332) {
  dt <- getdata(directory, id) # get clean data
  mean(dt[[pollutant]], na.rm=TRUE) # calculate mean for the specific polutant
}