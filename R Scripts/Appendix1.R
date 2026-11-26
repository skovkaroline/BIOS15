# Simple programming: if and for loops #

x <- seq(1, 20, 2)
# [1] 1 3 5 7 9 11 13 15 17 19 

out <- NULL
for(i in 1:length(x)) {
  out[i] <- x[i]*2
}

out
# [1] 2 6 10 14 18 22 26 30 34 38

out <- NULL
for(i in 1:length(x)) {
  if(x[i]>10) {
    out[i] <- x[i]*2
  }
  else {
    out[i] <- 0
  }
}

out
# [1] 0 0 0 0 22 26 30 34 38

## Shortcut for if and else

ifelse(x>10, 1, 0)
# [1] 0 0 0 0 0 1 1 1 1 1 

## While function
out <- 0
while(out<21) {
  out <- out + floor(runif(1, 1, 10))
  print(out)
} # floor takes a single numeric argument, x,
# and returns a numeric vector containing
# the largest integers not greater than the
# corresponding elements of x. 

## Writing functions ##
computeSE <- function(data) {
  n = sum(!is.na(data), na.rm = TRUE)
  SE = sqrt(var(data, na.rm = TRUE) / n)
  return(SE)
}

set.seed(1)
x <- rnorm(200, 20, 2) # rnorm(n values, mean, sd)
computeSE(x)

