## Code for Getting and Cleaning Data course -Week 1
## jsousa 2026/06

## load Excel library
library(openxlsx)
## load the XML library
library(XML)
## load the data.table library
library(data.table)

## first a generic function to download files  
download_file <- function(url,file) {
  ## first setup the conditions
  if(!file.exists("data")) {  ## if directory does not exists -create it
    dir.create("data")
  }
  if(!file.exists(file)){ ## if file is not already there put it there
    download.file(url, destfile=file,method="curl")
  }
}
### a function to read the first set of data
get_first_data <- function() {
  url <- "https://d396qusza40orc.cloudfront.net/getdata%2Fdata%2Fss06hid.csv"
  file <- "data/first.csv"  ## name of the output file
  download_file(url, file) ## download a given file
  dt <- read.table(file, sep=",", header=TRUE) ## reads the file
}
## a function to read the second set of data
get_second_data <- function() {
  url <- "https://d396qusza40orc.cloudfront.net/getdata%2Fdata%2FDATA.gov_NGAP.xlsx"
  file = "data/second.xlsx" ## name of the output file
  rIdx <- 18:23 ## index for rows
  cIdx <- 7:15 ## index for columns
  download_file(url, file) ## download file for the second set of questions
  dt <- read.xlsx(file, sheet=1, rows=rIdx, cols=cIdx)
}
## a function for the third set of data
get_third_data <- function() {
  url = "https://d396qusza40orc.cloudfront.net/getdata%2Fdata%2Frestaurants.xml"
  file = "data/third.xml" ## name of the output file
  download_file(url,file) ## download file for third set of questions
  dt <- xmlTreeParse(file,useInternal=TRUE)
}
## a function for the fourth set of data 
get_fourth_data <- function() {
  url = "https://d396qusza40orc.cloudfront.net/getdata%2Fdata%2Fss06pid.csv"
  file = "data/fourth.csv"
  download_file(url, file) ## download the file 
  dt <- fread(file=file)
}
## returns the first exercise
exercise1 <- function() {
  dt <- get_first_data()
  filter <- dt[["VAL"]]
  return(filter[filter == 24 & !is.na(filter)])
}
## returns the second exercise
exercise2 <- function() {
  dt <- get_first_data()
  return(dt[["FES"]])
}
## returns the third exercise
exercise3 <- function() {
  dat <- get_second_data()
  return(sum(dat$Zip*dat$Ext,na.rm=T))
}
## returns the fourth exercise
exercise4 <- function() {
  r <- get_third_data() ## now I have my XML file I can filter
  root <- xmlRoot(r)
  filter <- getNodeSet(root, "//row[zipcode='21231']")
}
## returns the fifth and last exercise 
exercise5 <- function() {
  DT <- get_fourth_data()
}