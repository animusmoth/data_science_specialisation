telegram <- function(...){
  paste("START", ...)
  paste(...,"STOP")
}

print(telegram("Good", "morning"))


x <- 1:10
if(x > 5) {
  x <- 0
}